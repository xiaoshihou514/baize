{-# LANGUAGE DataKinds #-}

-- Mistral 流式响应的归一化，对应上游 api/mistral-conversations.ts 的 readMistralEvents、
-- parseMistralEvent、consumeChatStream、getMistralCachedPromptTokens 与 mapChatStopReason。
--
-- 每个 SSE 事件是一个 CompletionChunk：choices[0].delta 里的文本、思考块与工具调用增量，
-- 可选的 usage，以及 finish_reason。文本与思考各自连成一个块，工具调用按 index（没有时按 id）
-- 归并，流结束时才结束工具调用块。
module Baize.Api.Mistral.Stream
  ( StopOutcome (..)
  , mapChatStopReason
  , consumeChatStream
  ) where

import Baize.Adapter (forEachSse, observeProviderEvent)
import Baize.Api (ApiKind (MistralConversations))
import Baize.Api.Mistral.ToolCallId (deriveMistralToolCallId)
import Baize.Cost (withCalculatedCost)
import Baize.Errors (failWith)
import Baize.Fetch (HttpResponse)
import Baize.Json
import Baize.Options (StreamOptions)
import Baize.Response
import Baize.Sse (ServerSentEvent (..))
import Baize.StreamingJson
import Baize.Text (sanitizeSurrogates)
import Baize.Types
import Control.Monad (forM_, unless)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | 由 finish_reason 得到的结局：正常结束，或提供商以错误停止（带消息）。
data StopOutcome = StoppedWith !DoneReason | ProviderStopped !Text
  deriving (Eq, Show)

-- | 把 Mistral 的 finish_reason 映射成停止原因。未知的原因算作提供商错误。
mapChatStopReason :: Text -> StopOutcome
mapChatStopReason = \case
  "stop" -> StoppedWith DoneStop
  "length" -> StoppedWith DoneLength
  "model_length" -> StoppedWith DoneLength
  "tool_calls" -> StoppedWith DoneToolUse
  other -> ProviderStopped ("Provider stopped with: " <> other)

-- 正在增长的文本或思考块与它的内容下标。
data OpenBlock = OpenTextBlock !Int | OpenThinkingBlock !Int

-- 工具调用的归并键：增量带 index 时用它，否则用调用 id。
data ToolCallKey = KeyIndex !Int | KeyId !Text
  deriving (Eq, Ord)

-- 一个打开的工具调用：内容下标与参数流。参数原文留在这里，不进入部分消息。
data OpenToolCall = OpenToolCall
  { otcContentIndex :: !Int
  , otcArguments :: !ToolCallArgumentsStream
  }

data StreamState = StreamState
  { ssCurrent :: Maybe OpenBlock
  , ssToolCalls :: Map.Map ToolCallKey OpenToolCall
  , ssStop :: Maybe StopOutcome
  }

-- | 读完响应里的事件并归一化到回复上，返回最后一个 finish_reason 的结局（没有时为 Nothing）。
-- 遇到 "[DONE]" 即停止。不合法的事件抛出错误。
consumeChatStream :: Model 'MistralConversations -> StreamOptions ext -> Response -> HttpResponse -> IO (Maybe StopOutcome)
consumeChatStream model options response httpResponse = do
  state <- newIORef StreamState {ssCurrent = Nothing, ssToolCalls = Map.empty, ssStop = Nothing}
  forEachSse httpResponse $ \event -> do
    let payload = T.strip (sseData event)
    if
      | T.null payload -> pure True
      | payload == "[DONE]" -> pure False
      | otherwise -> do
          chunk <- parseChunk payload
          observeProviderEvent options (toAnyModel model) (A.Object chunk)
          handleChunk model response state chunk
          pure True
  finishCurrentBlock response state
  final <- readIORef state
  forM_ (sortOn otcContentIndex (Map.elems (ssToolCalls final))) $ \open ->
    closeToolCall response (otcContentIndex open) (finishArguments (otcArguments open))
  pure (ssStop final)

-- 一个事件必须是带 choices 数组的对象。
parseChunk :: Text -> IO JsonObject
parseChunk payload = case A.eitherDecodeStrict (TE.encodeUtf8 payload) of
  Left err -> failWith ("Invalid Mistral streaming event: " <> T.pack err)
  Right (A.Object chunk) | Just (A.Array _) <- jsonLookup "choices" chunk -> pure chunk
  Right _ -> failWith "Invalid Mistral streaming event"

-- 处理一个 CompletionChunk。
handleChunk :: Model 'MistralConversations -> Response -> IORef StreamState -> JsonObject -> IO ()
handleChunk model response state chunk = do
  -- 保留第一个非空的响应 id，与 OpenAI 式流里稳定的响应标识对应。
  forM_ (jsonLookup "id" chunk >>= jsonText) $ \responseId ->
    adjustResponse response $ \m ->
      if maybe True T.null (amResponseId m) then m {amResponseId = Just responseId} else m
  forM_ (jsonLookup "usage" chunk >>= jsonValueObject) $ \usage ->
    adjustResponse response (\m -> m {amUsage = withCalculatedCost model (applyUsage usage (amUsage m))})
  let choice = jsonLookup "choices" chunk >>= jsonList >>= listToMaybe >>= jsonValueObject
  forM_ choice $ \choiceObject -> do
    forM_ (jsonLookup "finish_reason" choiceObject >>= jsonText) $ \reason ->
      unless (T.null reason) $ do
        let outcome = mapChatStopReason reason
        modifyIORef' state (\s -> s {ssStop = Just outcome})
        adjustResponse response $ \m -> case outcome of
          StoppedWith done -> m {amRawStopReason = Just reason, amStopReason = doneReasonToStop done}
          ProviderStopped message -> m {amRawStopReason = Just reason, amStopReason = StopError, amErrorMessage = Just message}
    let delta = fromMaybe mempty (jsonLookup "delta" choiceObject >>= jsonValueObject)
    case jsonLookup "content" delta of
      Just (A.String text) -> handleContentItem response state (A.String text)
      Just items@(A.Array _) -> mapM_ (handleContentItem response state) (fromMaybe [] (jsonList items))
      _ -> pure ()
    mapM_ (handleToolCall response state) (fromMaybe [] (jsonLookup "tool_calls" delta >>= jsonList))

-- 用量：缓存命中的提示词元算作 cacheRead，不再计入 input。
applyUsage :: JsonObject -> Usage -> Usage
applyUsage usage current =
  current
    { usageInput = input
    , usageOutput = output
    , usageCacheRead = cached
    , usageCacheWrite = 0
    , usageTotalTokens = if total /= 0 then total else input + output + cached
    }
  where
    count key = maybe 0 round (jsonLookup key usage >>= jsonDouble) :: Int
    promptTokens = count "prompt_tokens"
    cached = cachedPromptTokens usage promptTokens
    input = max 0 (promptTokens - cached)
    output = count "completion_tokens"
    total = count "total_tokens"

-- 缓存命中的提示词元。SDK 与线格式的几种写法依次尝试，取第一个出现的值；它不是数时按 0 计，
-- 结果限制在 0 到提示词元数之间。
cachedPromptTokens :: JsonObject -> Int -> Int
cachedPromptTokens usage promptTokens = min promptTokens (max 0 cached)
  where
    nested outer inner = jsonLookup outer usage >>= jsonValueObject >>= jsonLookup inner
    candidates =
      [ nested "promptTokensDetails" "cachedTokens"
      , nested "prompt_tokens_details" "cached_tokens"
      , nested "promptTokenDetails" "cachedTokens"
      , nested "prompt_token_details" "cached_tokens"
      , jsonLookup "numCachedTokens" usage
      , jsonLookup "num_cached_tokens" usage
      ]
    present = filter (/= A.Null) (catMaybes candidates)
    cached = case present of
      (value : _) -> maybe 0 round (jsonDouble value)
      [] -> 0

-- delta.content 的一项：字符串或 text 块追加文本，thinking 块追加思考。空的增量被忽略：
-- Mistral 上的 GLM 模型在思考与工具调用前后发空内容，为它们开块会把思考拆成多块，回放时被拒绝（#9674）。
handleContentItem :: Response -> IORef StreamState -> JsonValue -> IO ()
handleContentItem response state = \case
  A.String text -> appendTextDelta (sanitizeSurrogates text)
  A.Object item -> case jsonLookup "type" item >>= jsonText of
    Just "thinking" ->
      let parts = maybe [] (mapMaybe partText) (jsonLookup "thinking" item >>= jsonList)
       in appendThinkingDelta (sanitizeSurrogates (T.concat parts))
    Just "text" -> appendTextDelta (sanitizeSurrogates (fromMaybe "" (jsonLookup "text" item >>= jsonText)))
    _ -> pure ()
  _ -> pure ()
  where
    partText part = jsonValueObject part >>= jsonLookup "text" >>= jsonText
    appendTextDelta delta = unless (T.null delta) $ do
      index <- ensureBlock response state isText (OpenTextBlock <$> openText response "")
      _ <- appendText response index delta
      pure ()
    appendThinkingDelta delta = unless (T.null delta) $ do
      index <- ensureBlock response state isThinking (OpenThinkingBlock <$> openThinking response (ThinkingContent "" Nothing False))
      _ <- appendThinking response index delta
      pure ()
    isText = \case
      OpenTextBlock index -> Just index
      OpenThinkingBlock _ -> Nothing
    isThinking = \case
      OpenThinkingBlock index -> Just index
      OpenTextBlock _ -> Nothing

-- 当前块是想要的种类时返回它的下标；否则结束当前块，打开一个新块。
ensureBlock :: Response -> IORef StreamState -> (OpenBlock -> Maybe Int) -> IO OpenBlock -> IO Int
ensureBlock response state wanted open = do
  current <- ssCurrent <$> readIORef state
  case current >>= wanted of
    Just index -> pure index
    Nothing -> do
      finishCurrentBlock response state
      block <- open
      modifyIORef' state (\s -> s {ssCurrent = Just block})
      pure (blockIndex block)
  where
    blockIndex = \case
      OpenTextBlock index -> index
      OpenThinkingBlock index -> index

-- 结束当前的文本或思考块（如果有）。
finishCurrentBlock :: Response -> IORef StreamState -> IO ()
finishCurrentBlock response state = do
  current <- ssCurrent <$> readIORef state
  modifyIORef' state (\s -> s {ssCurrent = Nothing})
  case current of
    Just (OpenTextBlock index) -> () <$ closeText response index
    Just (OpenThinkingBlock index) -> () <$ closeThinking response index
    Nothing -> pure ()

-- 一个工具调用增量。第一次见到它的键时打开工具调用块；参数原文逐段追加。
handleToolCall :: Response -> IORef StreamState -> JsonValue -> IO ()
handleToolCall response state value = do
  call <- maybe (failWith "Invalid Mistral streaming event") pure (jsonValueObject value)
  function <- maybe (failWith "Invalid Mistral streaming event") pure (jsonLookup "function" call >>= jsonValueObject)
  finishCurrentBlock response state
  let index = jsonLookup "index" call >>= jsonInt
      callId = case jsonLookup "id" call >>= jsonText of
        Just rawId | not (T.null rawId) && rawId /= "null" -> rawId
        _ -> deriveMistralToolCallId ("toolcall:" <> T.pack (show (fromMaybe 0 index))) 0
      key = maybe (KeyId callId) KeyIndex index
      argumentsDelta = case jsonLookup "arguments" function of
        Just (A.String text) -> text
        Just A.Null -> "{}"
        Just (A.Bool False) -> "{}"
        Just (A.Number 0) -> "{}"
        Just other -> TE.decodeUtf8 (BL.toStrict (A.encode other))
        Nothing -> "{}"
  existing <- Map.lookup key . ssToolCalls <$> readIORef state
  open <- case existing of
    Just open -> pure open
    Nothing -> do
      let name = fromMaybe "" (jsonLookup "name" function >>= jsonText)
      contentIndex <- openToolCall response (ToolCall callId name mempty Nothing Nothing Nothing)
      pure OpenToolCall {otcContentIndex = contentIndex, otcArguments = newToolCallArguments}
  let (partial, arguments') = appendArguments argumentsDelta (otcArguments open)
  modifyIORef' state (\s -> s {ssToolCalls = Map.insert key open {otcArguments = arguments'} (ssToolCalls s)})
  _ <- appendToolArguments response (otcContentIndex open) argumentsDelta partial
  pure ()
