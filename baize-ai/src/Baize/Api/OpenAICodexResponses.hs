{-# LANGUAGE DataKinds #-}

-- OpenAI Codex Responses API（ChatGPT 订阅的 Codex 后端），对应上游 api/openai-codex-responses.ts。
--
-- 两种传输：WebSocket（默认 auto 先试它）与 SSE。WebSocket 连接按会话与账户缓存，同一连接上的
-- 下一次请求在输入以上一次请求加回复为前缀时只发增量与 previous_response_id；WebSocket 在
-- 回复开始之前失败时回退到 SSE，此后这个会话一直用 SSE。SSE 请求有自己的重试规则。
--
-- SSE 的请求体与上游在 Node 上一样用 zstd 压缩（等级 3，Content-Encoding: zstd）：后端会解压。
-- WebSocket 发送未压缩的 JSON 帧，与官方 Codex 客户端相同；它不经过 HTTP 代理。
module Baize.Api.OpenAICodexResponses
  ( openAICodexResponsesApi
  , streamOpenAICodexResponses
  , streamOpenAICodexResponsesSimple
    -- * 可替换的传输
  , CodexHooks (..)
  , defaultCodexHooks
  , streamOpenAICodexResponsesWith
  , streamOpenAICodexResponsesSimpleWith
    -- * WebSocket
  , CodexSocket (..)
  , SocketEvent (..)
  , WebSocketConnector
  , defaultWebSocketConnector
  , OpenAICodexWebSocketDebugStats (..)
  , getOpenAICodexWebSocketDebugStats
  , resetOpenAICodexWebSocketDebugStats
  , closeOpenAICodexWebSocketSessions
    -- * 错误
  , CodexApiError (..)
  , CodexProtocolError (..)
  ) where

import Baize.Abort
import Baize.Adapter
import Baize.Api (ApiKind (OpenAICodexResponses))
import Baize.Api.OpenAICodexResponses.WebSocket
import Baize.Api.OpenAIResponses (mapReasoningEffort, reasoningEffortFromLevel, responsesToolChoiceValue, serviceTierText)
import Baize.Api.OpenAIResponses.Client (withHeaderTimeout)
import Baize.Api.OpenAIResponses.Convert
import Baize.Api.OpenAIResponses.Stream
import Baize.Api.Shared.OpenAIPromptCache (clampOpenAIPromptCacheKey)
import Baize.Compat (OpenAIResponsesCompat (..))
import Baize.ConstrainedSampling (createGrammarToolInputProperties)
import Baize.Diagnostic (appendDiagnostic, newDiagnostic)
import Baize.Errors (failWith, formatThrownValue)
import Baize.EventStream
import Baize.Fetch
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (fetchFor, readBodyText, responseHeader)
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.Response (succeed)
import Baize.Sse (ServerSentEvent (..), sseEventsOf)
import Baize.SimpleOptions (buildBaseOptions)
import Baize.Thinking (clampThinkingLevel)
import Baize.Time (nowMillis)
import Baize.Transcript (getDeclaredTools, resolveTranscript)
import Baize.Types
import Baize.Validation.JsText (jsStringToNumber, jsonStringify)
import Baize.Validation.Regex (JsRegex, jsRegexCaseless, regexTest)
import Control.Exception
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as BL
import qualified Codec.Compression.Zstd as Z
import Data.Bits (shiftR, (.&.), (.|.))
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Data.Word (Word8)
import Numeric (showHex)
import System.Random (randomIO)

-- | Codex 的实现。
openAICodexResponsesApi :: ChatApi 'OpenAICodexResponses
openAICodexResponsesApi =
  ChatApi
    { chatStream = streamOpenAICodexResponses
    , chatStreamSimple = streamOpenAICodexResponsesSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- | 可替换的外部依赖：WebSocket 连接、可取消的睡眠与墙钟。测试用它们换掉真实的网络与时间。
data CodexHooks = CodexHooks
  { codexConnector :: WebSocketConnector
  , codexSleep :: AbortSignal -> Int -> IO ()
  -- ^ 睡给定的毫秒；信号触发时提前以它的原因结束。
  , codexNow :: IO Int
  -- ^ Unix 毫秒。
  }

-- | 真实的网络与时钟。
defaultCodexHooks :: CodexHooks
defaultCodexHooks = CodexHooks defaultWebSocketConnector sleepAbort nowMillis

-- 配置

defaultCodexBaseUrl :: Text
defaultCodexBaseUrl = "https://chatgpt.com/backend-api"

jwtClaimPath :: A.Key
jwtClaimPath = "https://api.openai.com/auth"

defaultMaxRetries :: Int
defaultMaxRetries = 0

-- SSE 请求体的 zstd 压缩等级，与上游的 REQUEST_COMPRESSION_ZSTD_LEVEL 相同。
requestCompressionZstdLevel :: Int
requestCompressionZstdLevel = 3

baseDelayMs :: Int
baseDelayMs = 1000

defaultMaxRetryDelayMs :: Int
defaultMaxRetryDelayMs = 60_000

codexToolCallProviders :: Set.Set Text
codexToolCallProviders = Set.fromList ["openai", "openai-codex", "opencode"]

websocketConnectionLimitReachedCode :: Text
websocketConnectionLimitReachedCode = "websocket_connection_limit_reached"

previousResponseNotFoundCode :: Text
previousResponseNotFoundCode = "previous_response_not_found"

-- Responses API 拒绝小于 16 的 max_output_tokens（#6265）。
minOutputTokens :: Int
minOutputTokens = 16

openAIBetaResponsesWebSockets :: Text
openAIBetaResponsesWebSockets = "responses_websockets=2026-02-06"

-- 错误

-- | Codex 后端报告的错误（error 事件、response.failed）。不触发 SSE 回退。
data CodexApiError = CodexApiError
  { codexErrorMessage :: !Text
  , codexErrorCode :: Maybe Text
  }
  deriving (Show)

instance Exception CodexApiError where
  displayException = T.unpack . codexErrorMessage

-- | 后端发来了无法解析的数据。不触发 SSE 回退。
newtype CodexProtocolError = CodexProtocolError Text
  deriving (Show)

instance Exception CodexProtocolError where
  displayException (CodexProtocolError message) = T.unpack message

-- 调用方的 onProviderStreamEvent 失败了。不进入 WebSocket 的重试与 SSE 回退。
newtype ProviderStreamEventCallbackError = ProviderStreamEventCallbackError SomeException
  deriving (Show)

instance Exception ProviderStreamEventCallbackError where
  displayException (ProviderStreamEventCallbackError cause) = T.unpack (formatThrownValue cause)

-- 服务端要求的重试延迟超过上限。
newtype RetryDelayExceeded = RetryDelayExceeded Text
  deriving (Show)

instance Exception RetryDelayExceeded where
  displayException (RetryDelayExceeded message) = T.unpack message

isCodexNonTransportError :: SomeException -> Bool
isCodexNonTransportError e =
  isJust (fromException e :: Maybe CodexApiError)
    || isJust (fromException e :: Maybe CodexProtocolError)
    || isJust (fromException e :: Maybe ProviderStreamEventCallbackError)

hasCodexErrorCode :: Text -> SomeException -> Bool
hasCodexErrorCode code e = case fromException e of
  Just err -> codexErrorCode err == Just code
  Nothing -> False

-- 重试

terminalRateLimitPattern :: JsRegex
terminalRateLimitPattern =
  jsRegexCaseless "GoUsageLimitError|FreeUsageLimitError|Monthly usage limit reached|available balance|insufficient_quota|out of budget|quota exceeded|billing"

retryableTextPattern :: JsRegex
retryableTextPattern = jsRegexCaseless "rate.?limit|overloaded|service.?unavailable|upstream.?connect|connection.?refused"

isRetryableError :: Int -> Text -> Bool
isRetryableError status errorText
  | status == 429 && regexTest terminalRateLimitPattern errorText = False
  | status `elem` [429, 500, 502, 503, 504] = True
  | otherwise = regexTest retryableTextPattern errorText

-- 服务端要求的延迟：retry-after-ms 优先，其次 retry-after（秒数或 HTTP 日期）。
getRetryAfterDelayMs :: Int -> HttpResponse -> Maybe Int
getRetryAfterDelayMs now response
  | Just value <- responseHeader "retry-after-ms" response
  , Just millis <- finite (jsStringToNumber value) =
      Just (max 0 (ceiling' millis))
  | Just value <- responseHeader "retry-after" response
  , not (T.null value) =
      case finite (jsStringToNumber value) of
        Just seconds -> Just (max 0 (ceiling' (seconds * 1000)))
        Nothing -> case parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S %Z" (T.unpack value) of
          Just date -> Just (max 0 (floor (utcTimeToPOSIXSeconds date * 1000) - now))
          Nothing -> Nothing
  | otherwise = Nothing
  where
    finite = \case
      Just n | not (isNaN n || isInfinite n) -> Just n
      _ -> Nothing
    ceiling' :: Double -> Int
    ceiling' = ceiling

-- 延迟超过上限时失败（默认 60 秒；0 表示不限）。
validateRetryDelayMs :: Int -> ProviderRequestOptions -> IO Int
validateRetryDelayMs delayMs options = do
  let maxDelay = fromMaybe defaultMaxRetryDelayMs (prMaxRetryDelayMs options)
  when (maxDelay > 0 && delayMs > maxDelay) $
    throwIO . RetryDelayExceeded $
      "Server requested " <> T.pack (show (ceilingSeconds delayMs)) <> "s retry delay (max: " <> T.pack (show (ceilingSeconds maxDelay)) <> "s)"
  pure delayMs
  where
    ceilingSeconds ms = (ms + 999) `div` 1000

normalizeTimeoutMs :: Maybe Int -> IO (Maybe Int)
normalizeTimeoutMs = \case
  Just value | value < 0 -> failWith ("Invalid timeoutMs: " <> T.pack (show value))
  other -> pure other

-- 错误响应的友好说明：用量上限时说明计划与重置时间。
parseErrorResponse :: Int -> Int -> Text -> Text -> (Text, Maybe Text)
parseErrorResponse now status statusText raw =
  case A.eitherDecodeStrict (TE.encodeUtf8 raw) of
    Right (A.Object parsed)
      | Just err <- jsonLookup "error" parsed >>= jsonValueObject ->
          let code = case (truthyText "code" err, truthyText "type" err) of
                (Just value, _) -> value
                (Nothing, Just value) -> value
                _ -> ""
              friendly
                | regexTest usageLimitPattern code || status == 429 =
                    let plan = maybe "" (\p -> " (" <> T.toLower p <> " plan)") (truthyText "plan_type" err)
                        minutes = case jsonLookup "resets_at" err >>= jsonDouble of
                          Just resetsAt | resetsAt /= 0 -> Just (max 0 (jsRound ((resetsAt * 1000 - fromIntegral now) / 60000)))
                          _ -> Nothing
                        when' = maybe "" (\m -> " Try again in ~" <> T.pack (show m) <> " min.") minutes
                     in Just (T.strip ("You have hit your ChatGPT usage limit" <> plan <> "." <> when'))
                | otherwise = Nothing
              message = case truthyText "message" err of
                Just value -> value
                Nothing -> fromMaybe fallback friendly
           in (message, friendly)
    _ -> (fallback, Nothing)
  where
    fallback
      | not (T.null raw) = raw
      | not (T.null statusText) = statusText
      | otherwise = "Request failed"
    usageLimitPattern = jsRegexCaseless "usage_limit_reached|usage_not_included|rate_limit_exceeded"
    jsRound :: Double -> Int
    jsRound x = floor (x + 0.5)
    truthyText name object = case jsonLookup name object >>= jsonText of
      Just value | not (T.null value) -> Just value
      _ -> Nothing

-- 认证与请求头

extractAccountId :: Text -> IO Text
extractAccountId token = maybe (failWith "Failed to extract accountId from token") pure $ do
  payloadPart <- case T.splitOn "." token of
    [_, payload, _] -> Just payload
    _ -> Nothing
  let padded = payloadPart <> T.replicate ((4 - T.length payloadPart `mod` 4) `mod` 4) "="
  bytes <- either (const Nothing) Just (Base64.decode (TE.encodeUtf8 padded))
  payload <- either (const Nothing) Just (A.eitherDecodeStrict bytes) >>= jsonValueObject
  auth <- KeyMap.lookup jwtClaimPath payload >>= jsonValueObject
  accountId <- jsonLookup "chatgpt_account_id" auth >>= jsonText
  if T.null accountId then Nothing else Just accountId

-- 请求头：身份请求头（含 originator）在下，模型与调用方的请求头可以覆盖它们；认证与账户在上。
-- 名字规范成小写，与 Headers 对象一致。
codexHeaders :: [(Text, Text)] -> [(Text, Text)] -> Maybe ProviderHeaders -> Text -> Text -> [(Text, Maybe Text)] -> [(Text, Text)]
codexHeaders defaults modelHeaders additional accountId token overrides =
  [ (T.toLower name, value)
  | (name, value) <-
      fromMaybe [] $
        providerHeadersToRecord
          [ Just (fromPairs defaults)
          , Just (fromPairs modelHeaders)
          , additional
          , Just (fromPairs [("authorization", "Bearer " <> token), ("chatgpt-account-id", accountId)])
          , Just (ProviderHeaders overrides)
          ]
  ]
  where
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]

-- 网址

resolveCodexUrl :: Text -> Text
resolveCodexUrl baseUrl
  | "/codex/responses" `T.isSuffixOf` normalized = normalized
  | "/codex" `T.isSuffixOf` normalized = normalized <> "/responses"
  | otherwise = normalized <> "/codex/responses"
  where
    raw = if T.null (T.strip baseUrl) then defaultCodexBaseUrl else baseUrl
    normalized = T.dropWhileEnd (== '/') raw

resolveCodexWebSocketUrl :: Text -> Text
resolveCodexWebSocketUrl baseUrl
  | Just rest <- T.stripPrefix "https:" url = "wss:" <> rest
  | Just rest <- T.stripPrefix "http:" url = "ws:" <> rest
  | otherwise = url
  where
    url = resolveCodexUrl baseUrl

-- 请求体

-- 某个请求等级的提供商值；模型对它不接受 reasoning 字段时为 Nothing。
resolveReasoningEffort :: Model 'OpenAICodexResponses -> OpenAIReasoningEffort -> Maybe Text
resolveReasoningEffort model = \case
  OpenAIEffortNone -> case mfThinkingLevelMap (modelFields model) >>= Map.lookup MTLOff of
    Nothing -> Just "none"
    Just off -> off
  effort -> Just (mapReasoningEffort model effort)

-- configuration_update 条目里发送的努力等级；Nothing 表示作为 reasoning.effort 发送。
getConfigurationUpdateEffort :: Model 'OpenAICodexResponses -> OpenAICodexResponsesExtra -> Maybe Text
getConfigurationUpdateEffort model extra
  | fromMaybe False (modelCompat model >>= orSupportsMidConvoEffort) = ocReasoningEffort extra >>= resolveReasoningEffort model
  | otherwise = Nothing

codexSummaryText :: CodexReasoningSummary -> Text
codexSummaryText = \case
  CodexAuto -> "auto"
  CodexConcise -> "concise"
  CodexDetailed -> "detailed"
  CodexOff -> "off"
  CodexOn -> "on"

verbosityText :: TextVerbosity -> Text
verbosityText = \case
  VerbosityLow -> "low"
  VerbosityMedium -> "medium"
  VerbosityHigh -> "high"

buildRequestBody ::
  Model 'OpenAICodexResponses ->
  TranscriptContext ->
  ApiStreamOptions 'OpenAICodexResponses ->
  Maybe Text ->
  Map.Map Text Text ->
  Maybe Text ->
  Either Text JsonValue
buildRequestBody model context options cacheSessionId grammarProperties configurationUpdateEffort = do
  -- 系统提示放在开头的 developer 条目里，不放顶层 instructions：GPT-6.2 起 instructions 被接在
  -- input 之后，跨轮次的缓存无法复用（#12273）。Codex 后端上 medium 加一个 high 的更新可能比请求
  -- 级的 high 推理得少（#12361），所以固定起始的努力等级。
  prompt <-
    prepareResponsesPrompt
      (responsesTargetOf model)
      context
      codexToolCallProviders
      defaultConvertOptions
        { convGrammarToolInputProperties = grammarProperties
        , convSupportsMidConvoSystemMessages = flag orSupportsMidConvoSystemMessages False
        , convSupportsAdditionalTools = flag orSupportsAdditionalTools False
        , convSupportsToolSearch = flag orSupportsToolSearch False
        , convToolOptions =
            ToolsOptions
              { toolsDefaultStrict = Nothing
              , toolsSupportsStrictMode = flag orSupportsStrictMode True
              , toolsSupportsGrammarTools = flag orSupportsOpenAIGrammarTools False
              , toolsSearchResult = False
              }
        , convConfigurationUpdateEffort = configurationUpdateEffort
        , convEffortBaseline = EffortBaselineInitial
        }
  let extra = streamExtra options
      summary = maybe "auto" codexSummaryText (ocReasoningSummary extra >>= id)
      reasoning = case ocReasoningEffort extra of
        Just effort -> case maybe (resolveReasoningEffort model effort) Just (promptEffortBaseline prompt) of
          Just value -> Just (A.object [("effort", A.String value), ("summary", A.String summary)])
          Nothing -> Nothing
        Nothing
          | mfReasoning (modelFields model) -> case mfThinkingLevelMap (modelFields model) >>= Map.lookup MTLOff of
              Just Nothing -> Nothing
              Just (Just off) -> Just (A.object [("effort", A.String off)])
              Nothing -> Just (A.object [("effort", "none")])
          | otherwise -> Nothing
  pure . A.Object . objectFromList . catMaybes $
    [ Just ("model", A.String (modelIdOf model))
    , Just ("store", A.Bool False)
    , Just ("stream", A.Bool True)
    , Just ("input", A.toJSON (promptInput prompt))
    , Just ("text", A.object [("verbosity", A.String (maybe "low" verbosityText (ocTextVerbosity extra)))])
    , Just ("include", A.toJSON ["reasoning.encrypted_content" :: Text])
    , ("prompt_cache_key",) . A.String <$> cacheSessionId
    , Just ("tool_choice", maybe "auto" responsesToolChoiceValue (ocToolChoice extra))
    , Just ("parallel_tool_calls", A.Bool True)
    , case streamMaxTokens options of
        Just maxTokens | maxTokens /= 0, flag orSupportsMaxOutputTokens True -> Just ("max_output_tokens", A.toJSON (max maxTokens minOutputTokens))
        _ -> Nothing
    , ("temperature",) . A.toJSON <$> streamTemperature options
    , ("service_tier",) . maybe A.Null (A.String . serviceTierText) <$> ocServiceTier extra
    , if null (promptTools prompt) then Nothing else Just ("tools", A.toJSON (promptTools prompt))
    , ("reasoning",) <$> reasoning
    ]
  where
    flag field fallback = fromMaybe fallback (modelCompat model >>= field)

-- 服务层级

serviceTierMultiplier :: Model 'OpenAICodexResponses -> Maybe Text -> Double
serviceTierMultiplier model = \case
  Just "flex" -> 0.5
  Just "priority" -> if modelIdOf model == "gpt-5.5" then 2.5 else 2
  _ -> 1

-- Codex 回显 default 时用客户端发出的 flex 或 priority。
resolveCodexServiceTier :: Maybe Text -> Maybe Text -> Maybe Text
resolveCodexServiceTier responseTier requestTier
  | responseTier == Just "default", requestTier `elem` [Just "flex", Just "priority"] = requestTier
  | otherwise = maybe requestTier Just responseTier

-- 事件

-- Codex 事件的归一化：调用方的观察者先看到原始事件；error 与 response.failed 变成
-- 『CodexApiError』；response.done、response.completed、response.incomplete 变成一个
-- response.completed，之后流结束。
codexEvents :: Maybe (JsonValue -> IO ()) -> ResponsesOutput -> IO (Maybe JsonValue) -> IO (IO (Maybe JsonValue))
codexEvents observer output next = do
  finished <- newIORef False
  let loop = do
        done <- readIORef finished
        if done
          then pure Nothing
          else
            next >>= \case
              Nothing -> pure Nothing
              Just event -> do
                -- 回调的失败不进入 WebSocket 重试与 SSE 回退。
                forM_ observer $ \callback ->
                  callback event `catch` \(e :: SomeException) -> throwIO (ProviderStreamEventCallbackError e)
                let object = fromMaybe KeyMap.empty (jsonValueObject event)
                case jsonLookup "type" object >>= jsonText of
                  Nothing -> loop
                  Just "error" -> do
                    let nested = jsonLookup "error" object >>= jsonValueObject
                        pick name = case jsonLookup name object >>= jsonText of
                          Just value -> Just value
                          Nothing -> nested >>= jsonLookup name >>= jsonText
                        code = pick "code"
                        message = pick "message"
                        shown = case (nonEmpty message, nonEmpty code) of
                          (Just value, _) -> value
                          (Nothing, Just value) -> value
                          _ -> jsonStringify event
                    throwIO (CodexApiError ("Codex error: " <> shown) code)
                  Just "response.failed" -> do
                    let err = jsonLookup "response" object >>= jsonValueObject >>= jsonLookup "error" >>= jsonValueObject
                        code = err >>= jsonLookup "code" >>= jsonText
                        message = nonEmpty (err >>= jsonLookup "message" >>= jsonText)
                    throwIO (CodexApiError (fromMaybe "Codex response failed" message) code)
                  Just kind
                    | kind `elem` ["response.done", "response.completed", "response.incomplete"] -> do
                        let response = jsonLookup "response" object >>= jsonValueObject
                        forM_ (response >>= jsonLookup "end_turn" >>= jsonBool) $ \endTurn ->
                          adjustResponsesOutput output (\m -> m {amEndTurn = Just endTurn})
                        let normalizeStatus r = case jsonLookup "status" r >>= jsonText of
                              Just status | status `elem` codexStatuses -> KeyMap.insert "status" (A.String status) r
                              _ -> KeyMap.delete "status" r
                            normalized =
                              KeyMap.insert "type" "response.completed" $
                                maybe (KeyMap.delete "response" object) (\r -> KeyMap.insert "response" (A.Object (normalizeStatus r)) object) response
                        writeIORef finished True
                        pure (Just (A.Object normalized))
                  Just _ -> pure (Just event)
  pure loop
  where
    codexStatuses = ["completed", "incomplete", "failed", "cancelled", "queued", "in_progress"] :: [Text]
    nonEmpty = \case
      Just value | not (T.null value) -> Just value
      _ -> Nothing

-- SSE 响应体里的事件。
codexSseSource :: AbortSignal -> HttpResponse -> IO (IO (Maybe JsonValue))
codexSseSource signal response = do
  next <- sseEventsOf response
  let loop = do
        throwIfAborted signal
        event <- next
        throwIfAborted signal
        case event of
          Nothing -> pure Nothing
          Just sse -> do
            let payload = T.strip (sseData sse)
            if T.null payload || payload == "[DONE]"
              then loop
              else case A.eitherDecodeStrict (TE.encodeUtf8 payload) of
                Right value -> pure (Just value)
                Left err -> throwIO (CodexProtocolError ("Invalid Codex SSE JSON: " <> T.pack err))
  pure loop

-- WebSocket 上的事件，直到终止事件之后连接关闭或流结束。
webSocketSource :: CodexSocket -> AbortSignal -> Maybe Int -> IO (IO (Maybe JsonValue))
webSocketSource socket signal idleTimeoutMs = do
  sawCompletion <- newIORef False
  let loop =
        awaitSocketEvent socket signal idleTimeoutMs >>= \case
          WaitAborted reason -> throwIO reason
          WaitIdle -> do
            closeSocketSilently socket 1000 "idle_timeout"
            failWith ("WebSocket idle timeout after " <> T.pack (show (fromMaybe 0 idleTimeoutMs)) <> "ms")
          WaitEvent (SocketMessage text)
            | T.null text -> loop
            | otherwise -> case A.eitherDecodeStrict (TE.encodeUtf8 text) of
                Left err -> throwIO (CodexProtocolError ("Invalid Codex WebSocket JSON: " <> T.pack err))
                Right value -> do
                  let kind = jsonValueObject value >>= jsonLookup "type" >>= jsonText
                  when (kind `elem` map Just ["response.completed", "response.done", "response.incomplete"]) $
                    writeIORef sawCompletion True
                  pure (Just value)
          WaitEvent (SocketError message) -> failWith (if T.null message then "WebSocket error" else message)
          WaitEvent (SocketClosed code reason) -> do
            completed <- readIORef sawCompletion
            if completed then pure Nothing else failWith (closeEventMessage code reason)
  pure loop

-- 第一个事件到达时调用一次『onStart』。
onFirstEvent :: IO () -> IO (Maybe JsonValue) -> IO (IO (Maybe JsonValue))
onFirstEvent onStart next = do
  started <- newIORef False
  pure $
    next >>= \case
      Nothing -> pure Nothing
      Just event -> do
        already <- atomicModifyIORef' started (True,)
        unless already onStart
        pure (Just event)

-- WebSocket 续接

-- max_output_tokens 只限制新回复：钳制到上下文窗口时它随输入增长而变，而 OpenAI 把变了的上限
-- 用在续接的回复上（#12444）。
requestBodyWithoutInput :: JsonObject -> JsonObject
requestBodyWithoutInput = KeyMap.delete "input" . KeyMap.delete "previous_response_id" . KeyMap.delete "max_output_tokens"

inputItems :: JsonObject -> [JsonValue]
inputItems body = case KeyMap.lookup "input" body of
  Just (A.Array items) -> foldr (:) [] items
  _ -> []

cachedInputDelta :: JsonObject -> Continuation -> Maybe [JsonValue]
cachedInputDelta body continuation = do
  lastBody <- jsonValueObject (contLastRequestBody continuation)
  if requestBodyWithoutInput body /= requestBodyWithoutInput lastBody
    then Nothing
    else do
      let current = inputItems body
          baseline = inputItems lastBody ++ contLastResponseItems continuation
      if length current < length baseline || take (length baseline) current /= baseline
        then Nothing
        else Just (drop (length baseline) current)

-- 有续接状态且输入以它为前缀时，只发增量与 previous_response_id；否则清掉续接状态。
buildCachedWebSocketRequestBody :: IORef (Maybe Continuation) -> JsonValue -> IO JsonValue
buildCachedWebSocketRequestBody continuationRef body =
  readIORef continuationRef >>= \case
    Nothing -> pure body
    Just continuation -> case jsonValueObject body of
      Just object
        | Just delta <- cachedInputDelta object continuation
        , not (T.null (contLastResponseId continuation)) ->
            pure (A.Object (KeyMap.insert "input" (A.toJSON delta) (KeyMap.insert "previous_response_id" (A.String (contLastResponseId continuation)) object)))
      _ -> do
        writeIORef continuationRef Nothing
        pure body

-- 流式请求

-- | 以 Codex 的完整选项流式请求。
streamOpenAICodexResponses :: Model 'OpenAICodexResponses -> TranscriptContext -> ApiStreamOptions 'OpenAICodexResponses -> IO (EventStream 'Pending)
streamOpenAICodexResponses = streamOpenAICodexResponsesWith defaultCodexHooks

-- | 同『streamOpenAICodexResponses』，WebSocket 连接、睡眠与时钟由参数给出。
streamOpenAICodexResponsesWith :: CodexHooks -> Model 'OpenAICodexResponses -> TranscriptContext -> ApiStreamOptions 'OpenAICodexResponses -> IO (EventStream 'Pending)
streamOpenAICodexResponsesWith hooks model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let extra = streamExtra options
        signal = adapterSignal adapter
        normalized = resolveTranscript (fromMaybe False (modelCompat model >>= orSupportsMidConvoSystemMessages)) context
        messages = transcriptMessages normalized
        configurationUpdateEffort = getConfigurationUpdateEffort model extra
    forM_ configurationUpdateEffort $ \effort -> adjustSinkMessage sink (\m -> m {amProviderThinkingLevel = Just effort})
    apiKey <- case prApiKey base of
      Just key | not (T.null key) -> pure key
      _ -> failWith ("No API key for provider: " <> modelProviderOf model)
    accountId <- extractAccountId apiKey
    grammarProperties <-
      either failWith pure $
        createGrammarToolInputProperties (getDeclaredTools messages) (fromMaybe False (modelCompat model >>= orSupportsOpenAIGrammarTools))
    let cacheSessionId = if streamCacheRetention options == Just CacheNone then Nothing else streamSessionId options
        codexSessionId = clampOpenAIPromptCacheKey cacheSessionId
    body0 <- either failWith pure (buildRequestBody model normalized options codexSessionId grammarProperties configurationUpdateEffort)
    body <- applyPayloadHook adapter body0
    websocketRequestId <- maybe uuidv7 pure codexSessionId
    -- Codex 要求每个请求都带 originator；它不是归属信息。
    let identity = ("originator", "pi") : getIdentityHeaders (ClientIdentityTarget (modelProviderOf model) (modelBaseUrlOf model)) (prIdentity base)
        sseHeaders =
          codexHeaders identity (modelHeadersOf model) (prHeaders base) accountId apiKey $
            [ ("openai-beta", Just "responses=experimental")
            , ("accept", Just "text/event-stream")
            , ("content-type", Just "application/json")
            ]
              ++ concat [[("session-id", Just sessionId), ("x-client-request-id", Just sessionId)] | Just sessionId <- [codexSessionId]]
        websocketHeaders =
          codexHeaders
            identity
            (modelHeadersOf model)
            (prHeaders base)
            accountId
            apiKey
            [ ("accept", Nothing)
            , ("content-type", Nothing)
            , ("openai-beta", Just openAIBetaResponsesWebSockets)
            , ("x-client-request-id", Just websocketRequestId)
            , ("session-id", Just websocketRequestId)
            ]
        -- 诊断里的 requestBytes 记原始 JSON 的长度，与上游一致；压缩只改变发出去的请求体。
        bodyBytes = BL.toStrict (A.encode body)
        -- 压缩一次，每次重试用同一份字节。
        compressedBody = Z.compress requestCompressionZstdLevel bodyBytes
        sseRequestHeaders = ("content-encoding", "zstd") : sseHeaders
    httpTimeoutMs <- normalizeTimeoutMs (prTimeoutMs base)
    websocketConnectTimeoutMs <- normalizeTimeoutMs (streamWebsocketConnectTimeoutMs options)
    let transport = fromMaybe TransportAuto (streamTransport options)
    output <- newResponsesOutput sink
    disabledForSession <-
      if transport /= TransportSse then isWebSocketSseFallbackActive cacheSessionId else pure False
    when disabledForSession $ recordWebSocketSseFallback cacheSessionId
    let processOptions =
          defaultResponsesStreamOptions
            { rsServiceTier = fmap serviceTierText =<< ocServiceTier extra
            , rsGrammarToolInputProperties = grammarProperties
            , rsResolveServiceTier = Just resolveCodexServiceTier
            , rsApplyServiceTierPricing = Just (\tier -> applyServiceTierMultiplier (serviceTierMultiplier model tier))
            }
        observer = (\callback event -> callback event (toAnyModel model)) <$> streamOnProviderStreamEvent options
        finishSuccessfully = do
          aborted <- isAborted signal
          when aborted $ throwIO (Aborted Nothing)
          message <- responsesOutputMessage output
          response <- startResponsesOutput output
          case amStopReason message of
            StopPending -> failWith "Codex stream ended without a stop reason"
            StopError -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
            StopAborted -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
            StopStop -> succeed response DoneStop
            StopLength -> succeed response DoneLength
            StopToolUse -> succeed response DoneToolUse
            StopDeferred -> succeed response DoneDeferred

        -- 一次 WebSocket 请求。
        processWebSocketStream onStart = do
          acquired <-
            acquireWebSocket
              (codexConnector hooks)
              (codexNow hooks)
              (resolveCodexWebSocketUrl (modelBaseUrlOf model))
              websocketHeaders
              cacheSessionId
              accountId
              signal
              websocketConnectTimeoutMs
          let socket = acquiredSocket acquired
              entry = acquiredEntry acquired
              useCachedContext = transport `elem` [TransportWebsocketCached, TransportAuto]
          -- ChatGPT 的 Codex Responses 拒绝 store: true；续接靠连接内的 previous_response_id 状态。
          requestBody <- case entry of
            Just cached | useCachedContext -> buildCachedWebSocketRequestBody (connectionContinuation cached) body
            _ -> pure body
          let requestObject = fromMaybe KeyMap.empty (jsonValueObject requestBody)
              itemCount = length (inputItems requestObject)
              previousResponseId = jsonLookup "previous_response_id" requestObject >>= jsonText
          forM_ cacheSessionId $ \sessionId ->
            modifyDebugStats sessionId $ \s ->
              let counted =
                    s
                      { statsRequests = statsRequests s + 1
                      , statsConnectionsReused = statsConnectionsReused s + (if acquiredReused acquired then 1 else 0)
                      , statsConnectionsCreated = statsConnectionsCreated s + (if acquiredReused acquired then 0 else 1)
                      , statsCachedContextRequests = statsCachedContextRequests s + (if useCachedContext then 1 else 0)
                      , statsStoreTrueRequests = statsStoreTrueRequests s + (if jsonLookup "store" requestObject == Just (A.Bool True) then 1 else 0)
                      , statsLastInputItems = itemCount
                      }
               in case previousResponseId of
                    Just responseId | not (T.null responseId) ->
                      counted {statsDeltaRequests = statsDeltaRequests counted + 1, statsLastDeltaInputItems = Just itemCount, statsLastPreviousResponseId = Just responseId}
                    _ ->
                      counted {statsFullContextRequests = statsFullContextRequests counted + 1, statsLastDeltaInputItems = Nothing, statsLastPreviousResponseId = Nothing}
          keepRef <- newIORef True
          let run = do
                drainSocketEvents socket
                socketSend socket (TE.decodeUtf8With lenientDecode (BL.toStrict (A.encode (A.Object (KeyMap.union requestObject (KeyMap.singleton "type" "response.create"))))))
                raw <- webSocketSource socket signal httpTimeoutMs
                mapped <- codexEvents observer output raw
                events <- onFirstEvent onStart mapped
                processResponsesStream model processOptions output events
                aborted <- isAborted signal
                message <- responsesOutputMessage output
                if aborted
                  then writeIORef keepRef False
                  else forM_ ((,) <$> entry <*> amResponseId message) $ \(cached, responseId) ->
                    when useCachedContext $ do
                      items <-
                        either failWith pure $
                          convertResponsesMessages
                            (responsesTargetOf model)
                            (normalizeContext (Context Nothing [MAssistant message] []))
                            codexToolCallProviders
                            defaultConvertOptions {convGrammarToolInputProperties = grammarProperties}
                      let isOutput item = (jsonValueObject item >>= jsonLookup "type") `elem` map Just ["function_call_output", "custom_tool_call_output"]
                      writeIORef
                        (connectionContinuation cached)
                        (Just (Continuation body responseId (filter (not . isOutput) items)))
          ( run `onException` do
              forM_ entry $ \cached -> writeIORef (connectionContinuation cached) Nothing
              writeIORef keepRef False
            )
            `finally` (readIORef keepRef >>= acquiredRelease acquired)

        websocketLoop retriedConnectionLimit retriedMissingContinuation = do
          startedRef <- newIORef False
          let onStart = do
                writeIORef startedRef True
                void (startResponsesOutput output)
          outcome <- try (processWebSocketStream onStart >> finishSuccessfully)
          case outcome of
            Right () -> pure True
            Left e -> do
              aborted <- isAborted signal
              started <- readIORef startedRef
              let connectionLimitBeforeStart = not started && hasCodexErrorCode websocketConnectionLimitReachedCode e
                  previousResponseNotFound = hasCodexErrorCode previousResponseNotFoundCode e
              if
                | not aborted && previousResponseNotFound && not retriedMissingContinuation ->
                    websocketLoop retriedConnectionLimit True
                | not aborted && connectionLimitBeforeStart && not retriedConnectionLimit ->
                    websocketLoop True retriedMissingContinuation
                | aborted || (isCodexNonTransportError e && not connectionLimitBeforeStart) -> throwIO e
                | otherwise -> do
                    diagnostic <-
                      newDiagnostic "provider_transport_failure" e . Just . objectFromList $
                        [("configuredTransport", A.String (transportText transport))]
                          ++ [("fallbackTransport", "sse") | not started]
                          ++ [ ("eventsEmitted", A.Bool started)
                             , ("phase", if started then "after_message_stream_start" else "before_message_stream_start")
                             , ("requestBytes", A.toJSON (B.length bodyBytes))
                             ]
                    adjustSinkMessage sink (\m -> m {amDiagnostics = Just (appendDiagnostic diagnostic (fromMaybe [] (amDiagnostics m)))})
                    recordWebSocketFailure cacheSessionId (formatThrownValue e)
                    when started $ throwIO e
                    recordWebSocketSseFallback cacheSessionId
                    pure False

        -- SSE 请求，带 Codex 自己的重试规则。
        fetchWithRetry attempt = do
          throwIfAborted signal
          let maxRetries = fromMaybe defaultMaxRetries (prMaxRetries base)
              oneAttempt = do
                response <-
                  withHeaderTimeout signal httpTimeoutMs (\requestSignal -> runFetch (fetchFor base) (request requestSignal))
                    `catch` \(timedOut :: TimedOut) -> do
                      callerAborted <- isAborted signal
                      if callerAborted
                        then throwIO timedOut
                        else failWith ("Codex SSE response headers timed out after " <> T.pack (show (fromMaybe 0 httpTimeoutMs)) <> "ms")
                forM_ (prOnResponse base) $ \callback ->
                  callback ProviderResponse {responseStatus = responseStatusCode response, responseHeaders = responseHeaderList response} (toAnyModel model)
                let status = responseStatusCode response
                if status >= 200 && status < 300
                  then pure (Just response)
                  else do
                    errorText <- readBodyText response
                    if attempt < maxRetries && isRetryableError status errorText
                      then do
                        now <- codexNow hooks
                        delayMs <- case getRetryAfterDelayMs now response of
                          Nothing -> pure (baseDelayMs * 2 ^ attempt)
                          Just delay -> validateRetryDelayMs delay base
                        codexSleep hooks signal delayMs
                        pure Nothing
                      else do
                        now <- codexNow hooks
                        let (message, friendly) = parseErrorResponse now status (responseStatusText response) errorText
                        failWith (fromMaybe message friendly)
          result <- try oneAttempt
          case result of
            Right (Just response) -> pure response
            Right Nothing -> fetchWithRetry (attempt + 1)
            Left e
              | Just (aborted :: Aborted) <- fromException e -> throwIO aborted
              | attempt < maxRetries
              , not (isJust (fromException e :: Maybe RetryDelayExceeded))
              , not ("usage limit" `T.isInfixOf` formatThrownValue e) -> do
                  -- 网络错误也重试。
                  codexSleep hooks signal (baseDelayMs * 2 ^ attempt)
                  fetchWithRetry (attempt + 1)
              | otherwise -> throwIO e
        request requestSignal =
          HttpRequest
            { requestMethod = "POST"
            , requestUrl = resolveCodexUrl (modelBaseUrlOf model)
            , requestHeaders = sseRequestHeaders
            , requestBody = compressedBody
            , requestSignal = requestSignal
            }

    completed <-
      if transport /= TransportSse && not disabledForSession
        then websocketLoop False False
        else pure False
    unless completed $ do
      response <- fetchWithRetry 0
      void (startResponsesOutput output)
      raw <- codexSseSource signal response
      events <- codexEvents observer output raw
      processResponsesStream model processOptions output events `finally` responseClose response
      finishSuccessfully
  where
    base = streamBase options

-- 第 7 版 UUID：48 位毫秒时间戳加随机位。
uuidv7 :: IO Text
uuidv7 = do
  now <- nowMillis
  randomBytes <- mapM (const (randomIO :: IO Word8)) [1 .. 10 :: Int]
  let timeBytes = [fromIntegral ((now `shiftR` (8 * shift)) .&. 0xff) | shift <- [5, 4, 3, 2, 1, 0]] :: [Word8]
      bytes = case randomBytes of
        (r0 : r1 : r2 : rest) -> timeBytes ++ [0x70 .|. (r0 .&. 0x0f), r1, 0x80 .|. (r2 .&. 0x3f)] ++ rest
        _ -> timeBytes
      hex = T.concat [T.justifyRight 2 '0' (T.pack (showHex byte "")) | byte <- bytes]
  pure (T.intercalate "-" [T.take 8 hex, T.take 4 (T.drop 8 hex), T.take 4 (T.drop 12 hex), T.take 4 (T.drop 16 hex), T.drop 20 hex])

-- | 统一接口：思考等级钳制到模型支持的等级；关闭时推理模型发 none，这样用 configuration_update
-- 切换到关闭也保持缓存。
streamOpenAICodexResponsesSimple :: Model 'OpenAICodexResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamOpenAICodexResponsesSimple = streamOpenAICodexResponsesSimpleWith defaultCodexHooks

-- | 同『streamOpenAICodexResponsesSimple』，外部依赖由参数给出。
streamOpenAICodexResponsesSimpleWith :: CodexHooks -> Model 'OpenAICodexResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamOpenAICodexResponsesSimpleWith hooks model context options =
  streamOpenAICodexResponsesWith
    hooks
    model
    context
    (buildBaseOptions model (transcriptMessages context) (prApiKey (streamBase options)) options)
      { streamExtra =
          OpenAICodexResponsesExtra
            { ocReasoningEffort = case clamped of
                MTLLevel level -> Just (reasoningEffortFromLevel level)
                MTLOff | mfReasoning fields -> Just OpenAIEffortNone
                MTLOff -> Nothing
            , ocReasoningSummary = Nothing
            , ocServiceTier = Nothing
            , ocTextVerbosity = Nothing
            , ocToolChoice =
                ( \case
                    ToolChoiceAuto -> ResponseToolAuto
                    ToolChoiceNone -> ResponseToolNone
                )
                  <$> seToolChoice simple
            }
      }
  where
    simple = streamExtra options
    fields = modelFields model
    clamped = maybe MTLOff (clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) . MTLLevel) (seReasoning simple)
