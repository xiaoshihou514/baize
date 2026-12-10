{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

-- Google Generative AI 与 Vertex 共同的 generateContent 流程，代替上游里两个适配器各自调用的
-- @google/genai SDK（models.generateContentStream）。
--
-- 上游两个适配器的请求构造与流处理逐行相同，只有提供商名与客户端不同，这里写一次：
--
--   * 先按上游构造 SDK 形状的参数 {model, contents, config}，交给 onPayload（钩子看到的与上游相同）；
--   * 再按 SDK 的转换规则把它翻译成 REST 请求体：systemInstruction、tools、toolConfig 提到顶层，
--     其余的生成设置放进 generationConfig；
--   * POST 到 …:streamGenerateContent?alt=sse，把 SSE 里的 GenerateContentResponse 归一化成回复。
module Baize.Api.Google.GenerateContent
  ( GenerateContentOptions (..)
  , buildGenerateContentParams
  , prepareGenerateContent
  , toRestRequest
  , googleHeaders
  , streamGenerateContent
  , simpleThinking
  , simpleToolChoice
  , failedStream
  ) where

import Baize.Abort (Aborted (..), isAborted)
import Baize.Adapter
import Baize.Api (KnownApi)
import Baize.Api.Google.Shared
import Baize.Compat (CompatFor, GoogleCompat)
import Baize.Cost (withCalculatedCost)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse (..))
import Baize.Json
import Baize.ModelSchema (ModelThinkingLevel (..))
import Baize.Options
import Baize.Response
import Baize.Text (getSystemMessageText, sanitizeSurrogates)
import Baize.Thinking (clampThinkingLevel)
import Baize.Time (nowMillis)
import Baize.Transcript (getCurrentTools, getInitialSystemMessage)
import Baize.Types
import Baize.Validation.JsText (jsonStringify)
import Control.Exception (finally, throwIO)
import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import Data.IORef
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

-- | genai 与 Vertex 共同的专属选项。
data GenerateContentOptions = GenerateContentOptions
  { gcoToolChoice :: Maybe GoogleToolChoice
  , gcoThinking :: Maybe GoogleThinking
  }

-- | 构造 SDK 形状的请求参数 {model, contents, config}，对应上游的 buildParams。
-- 最后的参数是合成工具结果使用的时间戳。工具要求严格却做不到、或思考等级映射不合法时失败。
buildGenerateContentParams ::
  (CompatFor api ~ GoogleCompat) =>
  Model api ->
  TranscriptContext ->
  StreamOptions ext ->
  GenerateContentOptions ->
  Int ->
  Either Text JsonValue
buildGenerateContentParams model context options extra timestamp = do
  let messages = transcriptMessages context
      contents = convertMessages model context timestamp
      systemInstruction = maybe "" getSystemMessageText (getInitialSystemMessage messages)
      currentTools = getCurrentTools messages
      supportsStrictMode = supportsGoogleStrictToolSampling model
      reasoning = mfReasoning (modelFields model)
  functionCallingMode <-
    if null currentTools then Right Nothing else resolveGoogleFunctionCallingMode currentTools (gcoToolChoice extra) supportsStrictMode
  tools <- convertTools currentTools False supportsStrictMode
  thinkingConfig <- case gcoThinking extra of
    Just thinking
      | gtEnabled thinking && reasoning ->
          Right . Just $
            GoogleThinkingConfig
              { tcIncludeThoughts = Just True
              , tcThinkingLevel = gtLevel thinking
              , tcThinkingBudget = maybe (gtBudgetTokens thinking) (const Nothing) (gtLevel thinking)
              }
      | reasoning && not (gtEnabled thinking) -> Just <$> getDisabledGoogleThinkingConfig model
    _ -> Right Nothing
  let config =
        A.Object . objectFromList . catMaybes $
          [ ("temperature",) . A.toJSON <$> streamTemperature options
          , ("maxOutputTokens",) . A.toJSON <$> streamMaxTokens options
          , if T.null systemInstruction then Nothing else Just ("systemInstruction", A.String (sanitizeSurrogates systemInstruction))
          , ("tools",) . A.toJSON <$> tools
          , (\mode -> ("toolConfig", A.object [("functionCallingConfig", A.object [("mode", A.String (functionCallingModeText mode))])]))
              <$> functionCallingMode
          , -- 上游关掉了 SDK 的自动续接：CONTINUATION 结束本轮，停止原因为 length。
            Just ("automaticContinuation", A.Bool False)
          , ("thinkingConfig",) . thinkingConfigValue <$> thinkingConfig
          ]
  Right (A.object [("model", A.String (modelIdOf model)), ("contents", A.toJSON (map contentValue contents)), ("config", config)])

-- | 准备一次请求：构造参数、检查取消、经过 onPayload，再翻译成 REST 请求。返回模型名与请求体。
prepareGenerateContent ::
  (CompatFor api ~ GoogleCompat) =>
  AdapterContext ->
  Model api ->
  TranscriptContext ->
  StreamOptions ext ->
  GenerateContentOptions ->
  IO (Text, JsonValue)
prepareGenerateContent adapter model context options extra = do
  timestamp <- nowMillis
  params <- either failWith pure (buildGenerateContentParams model context options extra timestamp)
  aborted <- isAborted (adapterSignal adapter)
  when aborted (failWith "Request aborted")
  params' <- applyPayloadHook adapter params
  either failWith pure (toRestRequest params')

-- 留在 config 里、不发给服务的 SDK 选项。
sdkOnlyConfigKeys :: [Text]
sdkOnlyConfigKeys = ["httpOptions", "abortSignal", "automaticFunctionCalling", "automaticContinuation"]

-- 从 config 提到请求体顶层的字段。
topLevelConfigKeys :: [Text]
topLevelConfigKeys = ["tools", "toolConfig", "safetySettings", "cachedContent", "labels"]

-- | 把 SDK 参数翻译成 REST 请求：模型名与请求体。按 SDK 的转换规则，字符串形式的 systemInstruction
-- 变成 {role: "user", parts: [{text}]}；工具、工具设置、安全设置与缓存内容提到顶层；
-- 只在 SDK 里起作用的选项丢掉；其余字段放进 generationConfig。
toRestRequest :: JsonValue -> Either Text (Text, JsonValue)
toRestRequest params = do
  object <- maybe (Left "model is required and must be a string") Right (jsonValueObject params)
  modelName <- maybe (Left "model is required and must be a string") Right (jsonLookup "model" object >>= jsonText)
  let config = maybe [] jsonMembers (jsonLookup "config" object >>= jsonValueObject)
      systemInstruction = case lookup "systemInstruction" config of
        Just (A.String text) -> Just (A.object [("role", A.String "user"), ("parts", A.toJSON [A.object [("text", A.String text)]])])
        other -> other
      topLevel = [(name, value) | (name, value) <- config, name `elem` topLevelConfigKeys]
      generation =
        [ (name, value)
        | (name, value) <- config
        , name `notElem` topLevelConfigKeys
        , name `notElem` sdkOnlyConfigKeys
        , name /= "systemInstruction"
        ]
      body =
        objectFromList . catMaybes $
          [ ("contents",) <$> jsonLookup "contents" object
          , ("systemInstruction",) <$> systemInstruction
          ]
            ++ map Just topLevel
            ++ [if null generation then Nothing else Just ("generationConfig", A.Object (objectFromList generation))]
  Right (modelName, A.Object body)

-- | 请求头：身份请求头、内容类型、模型与选项的请求头，最后是认证头（与 SDK 一样，认证在用户的请求头之后加上）。
googleHeaders :: AdapterContext -> [(Text, Text)] -> [(Text, Text)]
googleHeaders adapter auth =
  [header | header@(name, _) <- buildHeaders adapter [("Content-Type", "application/json")], T.toLower name `notElem` authNames] ++ auth
  where
    authNames = map (T.toLower . fst) auth

-- 进程共用的工具调用计数，用于给没有 id 或 id 重复的工具调用生成 id。
toolCallCounter :: IORef Int
toolCallCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE toolCallCounter #-}

-- 正在增长的块：内容下标与目前的签名。
data CurrentBlock = CurrentText !Int (Maybe Text) | CurrentThinking !Int (Maybe Text)

-- | 发出请求并把 SSE 流归一化成回复。参数依次是适配器上下文、选项、模型、错误消息里的提供商名
-- （"Google" 或 "Google Vertex"）、网址、请求头与请求体。
streamGenerateContent ::
  KnownApi api =>
  AdapterContext ->
  StreamOptions ext ->
  Model api ->
  Text ->
  Text ->
  [(Text, Text)] ->
  JsonValue ->
  Sink 'Pending ->
  IO ()
streamGenerateContent adapter options model providerName url headers body sink = do
  httpResponse <- retryGoogleRequest adapter (postStreaming adapter (modelApiText model) url headers body)
  response <- startResponse sink
  current <- newIORef Nothing
  chunkCount <- newIORef (0 :: Int)
  promptBlockError <- newIORef Nothing
  let closeCurrent =
        readIORef current >>= \case
          Nothing -> pure ()
          Just block -> do
            writeIORef current Nothing
            case block of
              CurrentText index _ -> () <$ closeText response index
              CurrentThinking index _ -> () <$ closeThinking response index

      handleText part text = do
        let thinking = isThinkingPart part
            incoming = jsonLookup "thoughtSignature" part >>= jsonText
        block <-
          readIORef current >>= \case
            Just block@(CurrentThinking _ _) | thinking -> pure block
            Just block@(CurrentText _ _) | not thinking -> pure block
            _ -> do
              closeCurrent
              if thinking
                then (\index -> CurrentThinking index Nothing) <$> openThinking response (ThinkingContent "" Nothing False)
                else (\index -> CurrentText index Nothing) <$> openText response ""
        -- 签名在追加文字之前写入，增量事件带的快照里就有它，与上游相同。
        case block of
          CurrentThinking index existing -> do
            let signature = retainThoughtSignature existing incoming
            setSignature index signature
            writeIORef current (Just (CurrentThinking index signature))
            () <$ appendThinking response index text
          CurrentText index existing -> do
            let signature = retainThoughtSignature existing incoming
            setSignature index signature
            writeIORef current (Just (CurrentText index signature))
            () <$ appendText response index text

      setSignature index signature =
        adjustResponse response $ \m ->
          m
            { amContent =
                [ if i /= index
                    then block
                    else case block of
                      AText textBlock -> AText textBlock {txSignature = signature}
                      AThinking thinkingBlock -> AThinking thinkingBlock {thSignature = signature}
                      other -> other
                | (i, block) <- zip [0 ..] (amContent m)
                ]
            }

      handleFunctionCall part functionCall = do
        closeCurrent
        message <- currentMessage response
        let name = fromMaybe "" (jsonLookup "name" functionCall >>= jsonText)
            provided = case jsonLookup "id" functionCall >>= jsonText of
              Just identifier | not (T.null identifier) -> Just identifier
              _ -> Nothing
            duplicate identifier = or [tcId call == identifier | AToolCall call <- amContent message]
            arguments = fromMaybe mempty (jsonLookup "args" functionCall >>= jsonValueObject)
            signature = case jsonLookup "thoughtSignature" part >>= jsonText of
              Just value | not (T.null value) -> Just value
              _ -> Nothing
        identifier <- case provided of
          Just identifier | not (duplicate identifier) -> pure identifier
          _ -> do
            now <- nowMillis
            n <- atomicModifyIORef' toolCallCounter (\c -> (c + 1, c + 1))
            pure (name <> "_" <> T.pack (show now) <> "_" <> T.pack (show n))
        let call = ToolCall identifier name arguments signature Nothing Nothing
        index <- openToolCall response call
        _ <- appendToolArguments response index (jsonStringify (A.Object arguments)) arguments
        () <$ closeToolCall response index (ToolArguments arguments Nothing)

      handleChunk chunk = do
        observeProviderEvent options (toAnyModel model) (A.Object chunk)
        modifyIORef' chunkCount (+ 1)
        case jsonLookup "promptFeedback" chunk >>= jsonValueObject of
          Just feedback
            | Just reason <- jsonLookup "blockReason" feedback >>= jsonText
            , not (T.null reason) ->
                modifyIORef' promptBlockError (Just . fromMaybe (formatGooglePromptBlockError providerName feedback))
          _ -> pure ()
        -- responseId 是每个响应的标识；保留流里第一个非空的。
        forM_ (jsonLookup "responseId" chunk >>= jsonText) $ \responseIdentifier ->
          adjustResponse response $ \m -> case amResponseId m of
            Just existing | not (T.null existing) -> m
            _ -> m {amResponseId = Just responseIdentifier}
        let candidate = jsonLookup "candidates" chunk >>= jsonList >>= firstOf >>= jsonValueObject
            parts = fromMaybe [] (candidate >>= jsonLookup "content" >>= jsonValueObject >>= jsonLookup "parts" >>= jsonList)
        forM_ parts $ \partValue -> forM_ (jsonValueObject partValue) $ \part -> do
          forM_ (jsonLookup "text" part >>= jsonText) (handleText part)
          forM_ (jsonLookup "functionCall" part >>= jsonValueObject) (handleFunctionCall part)
        case candidate >>= jsonLookup "finishReason" >>= jsonText of
          Just raw | not (T.null raw) -> do
            mapped <- either failWith pure (mapStopReason raw)
            message <- currentMessage response
            let hasToolCall = or [True | AToolCall _ <- amContent message]
                reason = if hasToolCall && mapped == StopStop then StopToolUse else mapped
            adjustResponse response (\m -> m {amRawStopReason = Just raw, amStopReason = reason})
          _ -> pure ()
        forM_ (jsonLookup "usageMetadata" chunk >>= jsonValueObject) $ \metadata -> do
          let count name = fromMaybe 0 (jsonLookup name metadata >>= jsonInt)
              cached = count "cachedContentTokenCount"
              thoughts = count "thoughtsTokenCount"
              usage =
                zeroUsage
                  { usageInput = count "promptTokenCount" - cached
                  , usageOutput = count "candidatesTokenCount" + thoughts
                  , usageCacheRead = cached
                  , usageReasoning = Just thoughts
                  , usageTotalTokens = count "totalTokenCount"
                  }
          adjustResponse response (\m -> m {amUsage = withCalculatedCost model usage})

  ( forEachSseJson httpResponse $ \_ value -> do
      case value of
        A.Object chunk -> do
          failOnStreamError chunk
          handleChunk chunk
        _ -> pure ()
      pure True
    )
    `finally` responseClose httpResponse
  closeCurrent
  aborted <- isAborted (adapterSignal adapter)
  when aborted (throwIO (Aborted Nothing))
  message <- currentMessage response
  case amStopReason message of
    StopStop -> succeed response DoneStop
    StopLength -> succeed response DoneLength
    StopToolUse -> succeed response DoneToolUse
    StopPending -> do
      blocked <- readIORef promptBlockError
      count <- readIORef chunkCount
      failWith $
        fromMaybe
          ( providerName
              <> " stream ended without a finish reason after receiving "
              <> T.pack (show count)
              <> (if count == 1 then " chunk" else " chunks")
          )
          blocked
    _ -> failWith (maybe "An unknown error occurred" ("Provider stopped with: " <>) (amRawStopReason message))
  where
    firstOf = \case
      (x : _) -> Just x
      [] -> Nothing
    -- SDK 把流里带 HTTP 错误码的 error 对象当作 ApiError 抛出。
    failOnStreamError chunk = case jsonLookup "error" chunk >>= jsonValueObject of
      Just err
        | Just code <- jsonLookup "code" err >>= jsonInt
        , code >= 400 && code < 600 ->
            failWith
              ( "got status: "
                  <> maybe "undefined" id (jsonLookup "status" err >>= jsonText)
                  <> ". "
                  <> jsonStringify (A.Object chunk)
              )
      _ -> pure ()

-- | 统一接口的思考设置：没有请求推理或钳制到关闭时关闭思考；用 thinkingLevel 的模型发送等级，
-- 其余模型发送词元预算。
simpleThinking :: Model api -> SimpleExtra -> Either Text GoogleThinking
simpleThinking model extra = case seReasoning extra of
  Nothing -> Right disabled
  Just reasoning -> case clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) (MTLLevel reasoning) of
    MTLOff -> Right disabled
    MTLLevel clamped -> do
      resolved <- resolveGoogleThinkingLevel model clamped
      Right $
        if usesGoogleThinkingLevel model
          then GoogleThinking {gtEnabled = True, gtBudgetTokens = Nothing, gtLevel = Just (toGoogleThinkingLevel resolved)}
          else GoogleThinking {gtEnabled = True, gtBudgetTokens = Just (getGoogleBudget model resolved (seThinkingBudgets extra)), gtLevel = Nothing}
  where
    fields = modelFields model
    disabled = GoogleThinking {gtEnabled = False, gtBudgetTokens = Nothing, gtLevel = Nothing}

-- | 统一接口的工具选择对应的 Google 工具选择。
simpleToolChoice :: Maybe ToolChoice -> Maybe GoogleToolChoice
simpleToolChoice = fmap $ \case
  ToolChoiceAuto -> GoogleAuto
  ToolChoiceNone -> GoogleNone

-- | 一个在准备阶段就以给定消息失败的流。上游在 streamSimple 里同步抛出的错误在这里变成这样的流。
failedStream :: KnownApi api => Model api -> StreamOptions ext -> Text -> IO (EventStream 'Pending)
failedStream model options message = runAdapter model (streamBase options) Nothing (\_ _ -> failWith message)

