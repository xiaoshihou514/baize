{-# LANGUAGE DataKinds #-}

-- 用于测试与演示的内存提供商，回复按脚本给出，对应上游 providers/faux.ts。
--
-- 回复按请求开始的顺序从队列里取；队列空时得到一个 errorMessage 为
-- "No more faux responses queued" 的出错回复。文字、思考与工具参数按若干词元大小的片段流出，
-- 用量按约 4 个字符一个词元估算；带会话 id 且缓存保留不是 none 时模拟提示缓存的读写。
module Baize.Faux
  ( -- * 内容构造
    fauxText
  , fauxThinking
  , fauxToolCall
  , fauxAssistantMessage
  , FauxMessageOptions (..)
  , defaultFauxMessageOptions
    -- * 提供商
  , FauxModelDefinition (..)
  , fauxModelDefinition
  , FauxDeferredOptions (..)
  , FauxProviderOptions (..)
  , defaultFauxProviderOptions
  , FauxState (..)
  , FauxResponseStep (..)
  , FauxProviderHandle (..)
  , fauxProvider
  ) where

import Baize.Abort
import Baize.Api (ApiKind (CustomApi))
import Baize.Auth (keylessAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Json (JsonObject, ToolArguments (..))
import Baize.ModelSchema (CacheRetention (..), Modality (..), ModelCost, zeroCost)
import Baize.Options
import Baize.Provider
import Baize.Response
import Baize.StreamingJson (appendArguments, newToolCallArguments)
import Baize.Text (getSystemMessageText, utf16Length)
import Baize.Time (nowMillis)
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Exception
import Control.Monad (when)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.Random (randomRIO)

-- 内容构造

-- | 文本块。
fauxText :: Text -> AssistantContent
fauxText value = AText (TextContent value Nothing)

-- | 思考块。
fauxThinking :: Text -> AssistantContent
fauxThinking value = AThinking (ThinkingContent value Nothing False)

-- | 工具调用。没有给 id 时生成一个随机 id。
fauxToolCall :: Text -> JsonObject -> Maybe Text -> IO AssistantContent
fauxToolCall name arguments callId = do
  identifier <- maybe (randomId "tool") pure callId
  pure (AToolCall (ToolCall identifier name arguments Nothing Nothing Nothing))

-- | 『fauxAssistantMessage』的可选项。
data FauxMessageOptions = FauxMessageOptions
  { fmStopReason :: StopReason
  -- ^ 默认 stop。
  , fmDeferred :: Maybe DeferredHandle
  , fmErrorMessage :: Maybe Text
  , fmResponseId :: Maybe Text
  , fmTimestamp :: Maybe Int
  }

defaultFauxMessageOptions :: FauxMessageOptions
defaultFauxMessageOptions = FauxMessageOptions StopStop Nothing Nothing Nothing Nothing

-- | 一条脚本里的助手回复。api、提供商与模型在回放时换成请求的模型。
fauxAssistantMessage :: [AssistantContent] -> FauxMessageOptions -> IO AssistantMessage
fauxAssistantMessage content options = do
  now <- nowMillis
  let base = pendingAssistantMessage "faux" "faux" "faux-1" (maybe now id (fmTimestamp options))
  pure
    base
      { amContent = content
      , amStopReason = fmStopReason options
      , amDeferred = fmDeferred options
      , amErrorMessage = fmErrorMessage options
      , amResponseId = fmResponseId options
      }

-- 提供商

-- | 一个 faux 模型的定义；未给出的字段取默认值。
data FauxModelDefinition = FauxModelDefinition
  { fdId :: !Text
  , fdName :: Maybe Text
  , fdReasoning :: Bool
  , fdInput :: [Modality]
  , fdCost :: ModelCost
  , fdContextWindow :: Int
  , fdMaxTokens :: Int
  , fdRank :: Maybe Int
  , fdLabel :: Maybe Text
  }

-- | 只有 id 的定义：不推理、接受文字与图片、零价格、128000 的窗口与 16384 的输出上限。
fauxModelDefinition :: Text -> FauxModelDefinition
fauxModelDefinition modelId' = FauxModelDefinition modelId' Nothing False [TextModality, ImageModality] zeroCost 128000 16384 Nothing Nothing

-- | 延迟响应的模拟。
data FauxDeferredOptions = FauxDeferredOptions
  { fdoPendingFetches :: Int
  -- ^ 脚本回复就绪之前，有多少次取回仍返回原句柄。
  , fdoPollAfterMs :: Maybe Int
  }

-- | 『fauxProvider』的参数。
data FauxProviderOptions = FauxProviderOptions
  { foApi :: Maybe Text
  -- ^ 自定义 API 名；默认是随机生成的 "faux:..."。
  , foProvider :: Text
  -- ^ 提供商 id，默认 "faux"。
  , foModels :: [FauxModelDefinition]
  -- ^ 空列表时用一个 id 为 faux-1 的默认模型。
  , foDeferred :: Maybe FauxDeferredOptions
  , foTokensPerSecond :: Maybe Double
  -- ^ 按真实时间控制片段的节奏；默认不等待。
  , foTokenSize :: (Int, Int)
  -- ^ 每个片段的词元数范围，默认 3 到 5。
  }

defaultFauxProviderOptions :: FauxProviderOptions
defaultFauxProviderOptions = FauxProviderOptions Nothing "faux" [] Nothing Nothing (3, 5)

-- | 可观察的状态。
data FauxState = FauxState
  { fsCallCount :: !Int
  , fsDeferredFetchCount :: !Int
  , fsCancelledDeferred :: [DeferredHandle]
  }

-- | 脚本里的一步：固定的回复，或按请求生成回复的函数。
data FauxResponseStep
  = FauxReply AssistantMessage
  | FauxFactory (TranscriptContext -> SimpleStreamOptions -> FauxState -> Model 'CustomApi -> IO AssistantMessage)

-- | faux 提供商与操纵它的句柄。
data FauxProviderHandle = FauxProviderHandle
  { fauxProviderValue :: Provider
  , fauxApi :: Text
  , fauxModels :: [Model 'CustomApi]
  -- ^ 至少一个。
  , fauxGetModel :: Maybe Text -> Maybe (Model 'CustomApi)
  -- ^ Nothing 给出第一个模型。
  , fauxGetState :: IO FauxState
  , fauxSetResponses :: [FauxResponseStep] -> IO ()
  -- ^ 替换剩余的队列。
  , fauxAppendResponses :: [FauxResponseStep] -> IO ()
  , fauxPendingResponseCount :: IO Int
  }

-- 一次延迟提交的记录。
data DeferredEntry = DeferredEntry
  { deHandle :: DeferredHandle
  , deStep :: FauxResponseStep
  , deContext :: TranscriptContext
  , deOptions :: SimpleStreamOptions
  , deModel :: Model 'CustomApi
  , dePendingFetches :: Int
  , deCancelled :: Bool
  , deFinal :: Maybe AssistantMessage
  }

-- 随机 id："<前缀>:<毫秒>:<随机串>"。
randomId :: Text -> IO Text
randomId prefix = do
  now <- nowMillis
  suffix <- mapM (const (randomRIO ('a', 'z'))) [1 :: Int .. 10]
  pure (prefix <> ":" <> T.pack (show now) <> ":" <> T.pack suffix)

-- | 新建一个 faux 提供商。
fauxProvider :: FauxProviderOptions -> IO FauxProviderHandle
fauxProvider options = do
  api <- maybe (randomId "faux") pure (foApi options)
  queue <- newIORef []
  state <- newIORef (FauxState 0 0 [])
  promptCache <- newIORef Map.empty
  deferredResponses <- newIORef Map.empty
  let definitions = if null (foModels options) then [(fauxModelDefinition "faux-1") {fdName = Just "Faux Model"}] else foModels options
      models = map (toModel api) definitions
      (minSize, maxSize) =
        let low = max 1 (min (fst (foTokenSize options)) (snd (foTokenSize options)))
         in (low, max low (snd (foTokenSize options)))
      pacing = Pacing minSize maxSize (foTokensPerSecond options)
      resolve step context streamOpts model = do
        current <- readIORef state
        resolved <- case step of
          FauxReply message -> pure message
          FauxFactory factory -> factory context streamOpts current model
        withUsageEstimate (retarget api model resolved) context streamOpts promptCache
      streamFaux model context streamOpts = do
        step <- atomicModifyIORef' queue $ \case
          [] -> ([], Nothing)
          (next : rest) -> (rest, Just next)
        modifyIORef' state (\s -> s {fsCallCount = fsCallCount s + 1})
        streamWith api (modelProviderOf model) (modelIdOf model) $ \sink -> do
          reportOk (streamBase streamOpts) model
          case step of
            Nothing -> do
              message <- errorReply api model "No more faux responses queued"
              estimated <- withUsageEstimate message context streamOpts promptCache
              adjustSinkMessage sink (const estimated)
              emitError sink ErrorError
            Just next
              | Just _ <- seDeferred (streamExtra streamOpts) -> do
                  deferredId <- randomId "deferred"
                  let deferredHandle =
                        DeferredHandle (modelProviderOf model) (modelIdOf model) api deferredId Nothing (foDeferred options >>= fdoPollAfterMs) Nothing
                  modifyIORef' deferredResponses $
                    Map.insert deferredId (DeferredEntry deferredHandle next context streamOpts model (maybe 0 (max 0 . fdoPendingFetches) (foDeferred options)) False Nothing)
                  deferredMessage <- deferredReply api model deferredHandle
                  replay pacing (prSignal (streamBase streamOpts)) deferredMessage sink
              | otherwise -> do
                  message <- resolve next context streamOpts model `catch` \(e :: SomeException) -> errorReply api model (errorMessageOf e)
                  replay pacing (prSignal (streamBase streamOpts)) message sink
      fetchFaux model deferredHandle fetchOpts = do
        modifyIORef' state (\s -> s {fsDeferredFetchCount = fsDeferredFetchCount s + 1})
        streamWith api (modelProviderOf model) (modelIdOf model) $ \sink -> do
          reportOk (deferredBase fetchOpts) model
          entries <- readIORef deferredResponses
          entry <- case Map.lookup (deferredId deferredHandle) entries of
            Just found
              | deferredProvider (deHandle found) == deferredProvider deferredHandle
              , deferredModelId (deHandle found) == deferredModelId deferredHandle
              , deferredApi (deHandle found) == deferredApi deferredHandle ->
                  pure found
            _ -> failWith ("Unknown faux deferred response: " <> deferredId deferredHandle)
          when (deCancelled entry) $ failWith ("Faux deferred response was cancelled: " <> deferredId deferredHandle)
          if dePendingFetches entry > 0
            then do
              modifyIORef' deferredResponses (Map.insert (deferredId deferredHandle) entry {dePendingFetches = dePendingFetches entry - 1})
              pendingMessage <- deferredReply api model (deHandle entry)
              replay pacing (prSignal (deferredBase fetchOpts)) pendingMessage sink
            else do
              final <- case deFinal entry of
                Just done -> pure done
                Nothing -> do
                  -- 提交时的选项去掉 deferred、信号与 onResponse 之后用来生成最终回复。
                  let submission = (deOptions entry) {streamExtra = (streamExtra (deOptions entry)) {seDeferred = Nothing}}
                      submission' = submission {streamBase = (streamBase submission) {prSignal = Nothing, prOnResponse = Nothing}}
                  done <-
                    resolve (deStep entry) (deContext entry) submission' (deModel entry)
                      `catch` \(e :: SomeException) -> errorReply api (deModel entry) (errorMessageOf e)
                  modifyIORef' deferredResponses (Map.insert (deferredId deferredHandle) entry {deFinal = Just done})
                  pure done
              replay pacing (prSignal (deferredBase fetchOpts)) final sink
      cancelFaux model deferredHandle cancelOpts = do
        modifyIORef' state (\s -> s {fsCancelledDeferred = fsCancelledDeferred s ++ [deferredHandle]})
        modifyIORef' deferredResponses (Map.adjust (\entry -> entry {deCancelled = True}) (deferredId deferredHandle))
        reportOk (deferredBase cancelOpts) model
      chat =
        ChatApi
          { chatStream = \model context streamOpts -> streamFaux model context (fmap (const emptySimple) streamOpts)
          , chatStreamSimple = streamFaux
          , chatFetchDeferred = Just fetchFaux
          , chatCancelDeferred = Just cancelFaux
          }
  provider <-
    createProvider
      (createProviderOptions (foProvider options) (ApiKeyOnly (keylessAuth "Faux")) (ChatByApi [] (Map.singleton api chat)))
        { cpModels = map (AnyChat . SomeModel) models
        }
  pure
    FauxProviderHandle
      { fauxProviderValue = provider
      , fauxApi = api
      , fauxModels = models
      , fauxGetModel = \case
          Nothing -> case models of
            (first : _) -> Just first
            [] -> Nothing
          Just wanted -> case [model | model <- models, modelIdOf model == wanted] of
            (found : _) -> Just found
            [] -> Nothing
      , fauxGetState = readIORef state
      , fauxSetResponses = writeIORef queue
      , fauxAppendResponses = \more -> modifyIORef' queue (++ more)
      , fauxPendingResponseCount = length <$> readIORef queue
      }
  where
    toModel api definition =
      CustomModel
        api
        ModelFields
          { mfId = fdId definition
          , mfName = maybe (fdId definition) id (fdName definition)
          , mfProvider = foProvider options
          , mfBaseUrl = "http://localhost:0"
          , mfInput = fdInput definition
          , mfInputLimits = Nothing
          , mfCost = fdCost definition
          , mfHeaders = []
          , mfRank = fdRank definition
          , mfLabel = fdLabel definition
          , mfReasoning = fdReasoning definition
          , mfThinkingLevelMap = Nothing
          , mfPromptCache = Nothing
          , mfContextWindow = fdContextWindow definition
          , mfMaxTokens = fdMaxTokens definition
          , mfSamplingParams = Nothing
          , mfSamplingParamsByThinkingLevel = Nothing
          }
    emptySimple = SimpleExtra Nothing Nothing Nothing Nothing

-- 回调 onResponse：faux 总是"200，没有响应头"。
reportOk :: ProviderRequestOptions -> Model 'CustomApi -> IO ()
reportOk options model = case prOnResponse options of
  Nothing -> pure ()
  Just callback -> callback (ProviderResponse 200 []) (toAnyModel model)

-- 把脚本回复换成请求的模型的 api、提供商与 id。
retarget :: Text -> Model 'CustomApi -> AssistantMessage -> AssistantMessage
retarget api model message = message {amApi = api, amProvider = modelProviderOf model, amModel = modelIdOf model}

errorReply :: Text -> Model 'CustomApi -> Text -> IO AssistantMessage
errorReply api model message = do
  now <- nowMillis
  pure (pendingAssistantMessage api (modelProviderOf model) (modelIdOf model) now) {amStopReason = StopError, amErrorMessage = Just message}

deferredReply :: Text -> Model 'CustomApi -> DeferredHandle -> IO AssistantMessage
deferredReply api model deferredHandle = do
  now <- nowMillis
  pure (pendingAssistantMessage api (modelProviderOf model) (modelIdOf model) now) {amStopReason = StopDeferred, amDeferred = Just deferredHandle}

-- 用量估算

-- JSON 的文本，只用于估算长度与比较前缀。
jsonText :: A.ToJSON a => a -> Text
jsonText = TE.decodeUtf8With lenientDecode . BL.toStrict . A.encode

toolJson :: Tool -> A.Value
toolJson tool =
  A.object [("name", A.String (toolName tool)), ("description", A.String (toolDescription tool)), ("parameters", A.Object (toolParameters tool))]

userBlocksText :: [UserContentBlock] -> Text
userBlocksText blocks =
  T.intercalate "\n" $
    map
      ( \case
          UText block -> txText block
          UImage image -> "[image:" <> icMimeType image <> ":" <> T.pack (show (T.length (icData image))) <> "]"
      )
      blocks

assistantText :: [AssistantContent] -> Text
assistantText content =
  T.intercalate "\n" $
    map
      ( \case
          AText block -> txText block
          AThinking block -> thText block
          AToolCall call -> tcName call <> ":" <> jsonText (A.Object (tcArguments call))
      )
      content

messageText :: Message -> Text
messageText = \case
  MSystem message ->
    T.intercalate "\n" . filter (not . T.null) $
      [getSystemMessageText message]
        ++ ["tool-:" <> jsonText (A.object [("name", A.String (refName ref))]) | ref <- smToolsRemoved message]
        ++ ["tool+:" <> jsonText (toolJson tool) | tool <- smToolsAdded message]
  MUser UserMessage {umContent = UserText value} -> value
  MUser UserMessage {umContent = UserBlocks blocks} -> userBlocksText blocks
  MAssistant message -> assistantText (amContent message)
  MToolResult message -> T.intercalate "\n" (trToolName message : map (userBlocksText . pure) (trContent message))
  MCustom _ value -> jsonText value

-- 以空行连接的提示的长度。
joinedLength :: [Text] -> Int -> Int
joinedLength messages count = (if count > 0 then (count - 1) * 2 else 0) + sum (map utf16Length (take count messages))

-- 两个连接后的提示的公共前缀长度。相同的消息整条比较，只从第一条不同的消息开始逐字符比较。
commonPromptPrefixLength :: [Text] -> [Text] -> Int
commonPromptPrefixLength previous current =
  joinedLength previous index + commonPrefixLength (rest previous) (rest current)
  where
    index = length (takeWhile id (zipWith (==) previous current))
    rest messages
      | index == length messages = ""
      | otherwise = (if index > 0 then "\n\n" else "") <> T.intercalate "\n\n" (drop index messages)
    commonPrefixLength a b = utf16Length (fst' (T.commonPrefixes a b))
    fst' = maybe "" (\(prefix, _, _) -> prefix)

withUsageEstimate :: AssistantMessage -> TranscriptContext -> SimpleStreamOptions -> IORef (Map.Map Text [Text]) -> IO AssistantMessage
withUsageEstimate message context options promptCache = do
  let prompt = [messageRole m <> ":" <> messageText m | m <- transcriptMessages context]
      promptTokens = ceilingDiv (joinedLength prompt (length prompt)) 4
      outputTokens = ceilingDiv (utf16Length (assistantText (amContent message))) 4
  (input, cacheRead, cacheWrite) <- case streamSessionId options of
    Just sessionId | streamCacheRetention options /= Just CacheNone -> do
      previous <- Map.lookup sessionId <$> readIORef promptCache
      modifyIORef' promptCache (Map.insert sessionId prompt)
      -- 每个提示词元要么从模拟缓存读出，要么写入。
      pure $ case previous of
        Just earlier ->
          let cached = ceilingDiv (commonPromptPrefixLength earlier prompt) 4
           in (0, cached, max 0 (promptTokens - cached))
        Nothing -> (0, 0, promptTokens)
    _ -> pure (promptTokens, 0, 0)
  pure
    message
      { amUsage =
          zeroUsage
            { usageInput = input
            , usageOutput = outputTokens
            , usageCacheRead = cacheRead
            , usageCacheWrite = cacheWrite
            , usageTotalTokens = input + outputTokens + cacheRead + cacheWrite
            }
      }
  where
    ceilingDiv a b = (a + b - 1) `div` b

-- 回放

data Pacing = Pacing !Int !Int (Maybe Double)

-- 把文字切成若干词元大小的片段（一个词元约 4 个字符）。
splitByTokenSize :: Pacing -> Text -> IO [Text]
splitByTokenSize (Pacing minSize maxSize _) value = go value []
  where
    go remaining acc
      | T.null remaining = pure (if null acc then [""] else reverse acc)
      | otherwise = do
          tokens <- randomRIO (minSize, maxSize)
          let (chunk, rest) = T.splitAt (max 1 (tokens * 4)) remaining
          go rest (chunk : acc)

-- 按设定的速度等待一个片段。
schedule :: Pacing -> Text -> IO ()
schedule (Pacing _ _ rate) chunk = case rate of
  Just tokensPerSecond
    | tokensPerSecond > 0 ->
        threadDelay (round (fromIntegral (ceiling (fromIntegral (utf16Length chunk) / 4 :: Double) :: Int) / tokensPerSecond * 1_000_000))
  _ -> pure ()

-- 被取消：以已有的部分内容结束为 aborted。
abortWith' :: Sink phase -> IO ()
abortWith' sink = do
  now <- nowMillis
  adjustSinkMessage sink (\m -> m {amErrorMessage = Just "Request was aborted", amTimestamp = now})
  emitError sink ErrorAborted

-- 把一条完整的回复按片段流出。
replay :: Pacing -> Maybe AbortSignal -> AssistantMessage -> Sink 'Pending -> IO ()
replay pacing signalOption message sink = do
  let signal = maybe neverAborts id signalOption
      aborted = isAborted signal
  adjustSinkMessage sink (const message {amContent = [], amStopReason = StopPending})
  isAbortedNow <- aborted
  if isAbortedNow
    then abortWith' sink
    else do
      response <- startResponse sink
      let cancelled = do
            stop <- aborted
            when stop (abortWith' (responseSink response))
            pure stop
          stepBlocks [] = finishReply response message
          stepBlocks (block : rest) = do
            stop <- cancelled
            if stop
              then pure ()
              else do
                continue <- streamBlock pacing response cancelled block
                if continue then stepBlocks rest else pure ()
      stepBlocks (amContent message)

-- 流出一个块；被取消时返回 False。
streamBlock :: Pacing -> Response -> IO Bool -> AssistantContent -> IO Bool
streamBlock pacing response cancelled = \case
  AThinking block -> do
    index <- openThinking response (ThinkingContent "" Nothing False)
    chunks <- splitByTokenSize pacing (thText block)
    ok <- emitChunks chunks (\chunk -> appendThinking response index chunk >> pure ())
    when ok $ do
      _ <- updateBlockThinking index block
      _ <- closeThinking response index
      pure ()
    pure ok
  AText block -> do
    index <- openText response ""
    chunks <- splitByTokenSize pacing (txText block)
    ok <- emitChunks chunks (\chunk -> appendText response index chunk >> pure ())
    when ok (closeText response index >> pure ())
    pure ok
  AToolCall call -> do
    index <- openToolCall response call {tcArguments = mempty}
    chunks <- splitByTokenSize pacing (jsonText (A.Object (tcArguments call)))
    argumentsStream <- newIORef newToolCallArguments
    ok <- emitChunks chunks $ \chunk -> do
      partial <- atomicModifyIORef' argumentsStream (\s -> let (args, s') = appendArguments chunk s in (s', args))
      _ <- appendToolArguments response index chunk partial
      pure ()
    when ok (closeToolCall response index (ToolArguments (tcArguments call) (tcArgumentsError call)) >> pure ())
    pure ok
  where
    emitChunks [] _ = pure True
    emitChunks (chunk : rest) emit = do
      schedule pacing chunk
      stop <- cancelled
      if stop then pure False else emit chunk >> emitChunks rest emit
    -- 思考块结束时保留脚本里的签名与屏蔽标记。
    updateBlockThinking index block = adjustResponse response $ \m ->
      m {amContent = [if i == index then AThinking block else b | (i, b) <- zip [0 ..] (amContent m)]}

-- 内容流完之后按脚本的停止原因结束。
finishReply :: Response -> AssistantMessage -> IO ()
finishReply response message = do
  let restore m = m {amContent = amContent message, amUsage = amUsage message}
  adjustResponse response (\m -> (restore m) {amErrorMessage = amErrorMessage message, amResponseId = amResponseId message, amDeferred = amDeferred message})
  case amStopReason message of
    StopPending -> failWith "Faux response ended without a stop reason"
    StopError -> emitError (responseSink response) ErrorError
    StopAborted -> emitError (responseSink response) ErrorAborted
    StopStop -> succeed response DoneStop
    StopLength -> succeed response DoneLength
    StopToolUse -> succeed response DoneToolUse
    StopDeferred -> succeed response DoneDeferred
