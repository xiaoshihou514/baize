{-# LANGUAGE DataKinds #-}

-- Anthropic Messages API，对应上游 api/anthropic-messages.ts。
--
-- 上游经由 Anthropic SDK 调用 client.beta.messages.create；白泽直接发出 SDK 会发出的 HTTP 请求：
-- POST {baseUrl}/v1/messages?beta=true，带 anthropic-version: 2023-06-01，请求体里的 betas 移到
-- anthropic-beta 请求头。认证有四种：API 密钥（X-Api-Key）、Claude Code 的 OAuth 令牌与
-- GitHub Copilot 的令牌（Authorization: Bearer）、工作负载身份联合换来的访问令牌。
-- 请求体的构造见 "Baize.Api.Anthropic.Request"，消息线程见 "Baize.Api.Anthropic.Threads"。
module Baize.Api.AnthropicMessages
  ( anthropicMessagesApi
  , streamAnthropicMessages
  , streamAnthropicMessagesSimple
  , mapThinkingLevelToEffort
  ) where

import Baize.Abort
import Baize.Adapter
import Baize.Api (ApiKind (AnthropicMessages))
import Baize.Api.Anthropic.Federation
import Baize.Api.Anthropic.Request
import Baize.Api.Anthropic.Threads
import Baize.Api.Shared.CopilotHeaders (buildCopilotDynamicHeaders, hasCopilotVisionInput)
import Baize.Api.Shared.StrictToolLimits
import Baize.Compat (AnthropicAllowedFallbackModel (..), SessionAffinityFormat (..))
import Baize.Cost
import Baize.Diagnostic
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse)
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (fetchFor, openStreaming)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json
import Baize.ModelSchema (CacheRetention (..), ModelCost, ModelThinkingLevel (..), ThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.ProviderRetry (RetryConfig (..), retryProviderRequest)
import Baize.Response
import Baize.SimpleOptions (adjustMaxTokensForThinking, buildBaseOptions, clampMaxTokensToContext)
import Baize.Sse (ServerSentEvent (..))
import Baize.StreamingJson
import Baize.Time (nowMillis)
import Baize.Transcript (getCurrentTools, resolveTranscript)
import Baize.TransformMessages (transformMessages)
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Exception
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | Anthropic Messages 的实现。
anthropicMessagesApi :: ChatApi 'AnthropicMessages
anthropicMessagesApi =
  ChatApi
    { chatStream = streamAnthropicMessages
    , chatStreamSimple = streamAnthropicMessagesSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 认证

-- 请求如何认证。
data ClientAuth
  = CopilotAuth (Maybe Text)
  -- ^ GitHub Copilot：Bearer 令牌，加 Copilot 的动态请求头。
  | OAuthAuth !Text
  -- ^ Claude Code 的 OAuth 令牌：Bearer 认证，Claude Code 的身份请求头代替客户端身份。
  | KeyAuth (Maybe Text)
  -- ^ API 密钥（X-Api-Key），或由请求头自带的认证。
  | FederatedAuth !FederationConfig
  -- ^ 工作负载身份联合换来的访问令牌。

-- OAuth 令牌的标志。
isOAuthToken :: Text -> Bool
isOAuthToken = T.isInfixOf "sk-ant-oat"

-- 没有任何认证时抛出与上游相同的错误。
requireAuth :: Text -> Maybe Text -> Maybe ProviderHeaders -> Maybe FederationConfig -> IO ()
requireAuth provider apiKey headers federation =
  unless (isJust federation || hasRequestAuth apiKey headers) $
    failWith ("No API key for provider: " <> provider)

resolveAuth :: Text -> Maybe Text -> Maybe FederationConfig -> ClientAuth
resolveAuth provider apiKey federation
  | provider == "github-copilot" = CopilotAuth apiKey
  | Just key <- apiKey, isOAuthToken key = OAuthAuth key
  | Just config <- federation = FederatedAuth config
  | otherwise = KeyAuth apiKey

isOAuth :: ClientAuth -> Bool
isOAuth OAuthAuth {} = True
isOAuth _ = False

-- 流式请求

-- SDK 自己的默认请求头（X-Stainless-* 遥测请求头不发送）。
sdkDefaultHeaders :: [(Text, Text)]
sdkDefaultHeaders =
  [ ("Accept", "application/json")
  , ("User-Agent", "Anthropic/JS 0.129.0")
  , ("anthropic-dangerous-direct-browser-access", "true")
  , ("anthropic-version", "2023-06-01")
  ]

-- 最终发往线上的请求头，优先级从低到高：SDK 的默认值、认证、客户端身份、适配器的默认值、
-- 会话亲和、模型的请求头、Copilot 的动态请求头、请求的请求头，最后是 SDK 按请求体加的请求头。
-- 『federatedToken』是联合认证此刻的访问令牌。
requestHeaders :: AdapterContext -> ClientAuth -> [(Text, Text)] -> Maybe Text -> Maybe Text -> JsonObject -> [(Text, Text)]
requestHeaders adapter auth dynamicHeaders sessionAffinity federatedToken body =
  appendOAuthBeta . fromMaybe [] . providerHeadersToRecord $
    map (Just . fromPairs) lower ++ [prHeaders options] ++ [Just (fromPairs bodyHeaders)]
  where
    options = adapterOptions adapter
    identity = getIdentityHeaders (ClientIdentityTarget (adapterProvider adapter) (adapterBaseUrl adapter)) (prIdentity options)
    piDefaults = [("accept", "application/json"), ("anthropic-dangerous-direct-browser-access", "true")]
    bearer token = [("Authorization", "Bearer " <> token)]
    lower = case auth of
      CopilotAuth key -> [sdkDefaultHeaders, maybe [] bearer key, identity, piDefaults, adapterModelHeaders adapter, dynamicHeaders]
      OAuthAuth key ->
        [ sdkDefaultHeaders
        , bearer key
        , piDefaults ++ [("user-agent", "claude-cli/" <> claudeCodeVersion), ("x-app", "cli")]
        , adapterModelHeaders adapter
        ]
      KeyAuth key -> [sdkDefaultHeaders, maybe [] (\k -> [("X-Api-Key", k)]) key, identity, piDefaults, affinity, adapterModelHeaders adapter]
      FederatedAuth _ -> [sdkDefaultHeaders, maybe [] bearer federatedToken, identity, piDefaults, affinity, adapterModelHeaders adapter]
    affinity = maybe [] pure sessionAffinity
    -- SDK 把 betas、user_profile_id 与 workspace_id 从请求体移到请求头。
    bodyHeaders =
      [("anthropic-beta", value) | Just value <- [jsonLookup "betas" body >>= betasText]]
        ++ [("anthropic-user-profile-id", value) | Just value <- [jsonLookup "user_profile_id" body >>= jsonText]]
        ++ [("anthropic-workspace-id", value) | Just value <- [jsonLookup "workspace_id" body >>= jsonText]]
        ++ [("content-type", "application/json")]
    betasText = \case
      A.String value -> Just value
      A.Array values -> Just (T.intercalate "," (mapMaybe jsonText (foldr (:) [] values)))
      _ -> Nothing
    -- 用联合令牌时 SDK 在合并完所有请求头之后补上 OAuth 的 beta。
    appendOAuthBeta headers = case auth of
      FederatedAuth _ ->
        let existing = [value | (name, value) <- headers, T.toLower name == "anthropic-beta"]
            features = concatMap (map T.strip . T.splitOn ",") existing
            others = filter ((/= "anthropic-beta") . T.toLower . fst) headers
         in if "oauth-2025-04-20" `elem` features
              then headers
              else others ++ [("anthropic-beta", T.intercalate "," (features ++ ["oauth-2025-04-20"]))]
      _ -> headers
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]

-- 发送前从请求体里去掉 SDK 移到请求头的字段。
wireBody :: JsonObject -> JsonObject
wireBody = KeyMap.delete "betas" . KeyMap.delete "user_profile_id" . KeyMap.delete "workspace_id"

-- 一次被拒绝的请求的消息，与 Anthropic SDK 的 APIError.message 同形："<状态> <响应体>"。
apiErrorMessage :: HttpStatusError -> Text
apiErrorMessage statusError
  | T.null body = status <> " status code (no body)"
  | otherwise = status <> " " <> body
  where
    status = T.pack (show (httpErrorStatus statusError))
    body = T.strip (httpErrorBody statusError)

-- 错误响应体里的 error.type。
apiErrorType :: HttpStatusError -> Maybe Text
apiErrorType statusError = case parseJsonWithRepair (httpErrorBody statusError) of
  Right (A.Object body) -> jsonLookup "error" body >>= jsonValueObject >>= jsonLookup "type" >>= jsonText
  _ -> Nothing

-- 给回复追加一条诊断。错误只记消息。
addDiagnostic :: Sink phase -> Text -> Maybe Text -> [(Text, JsonValue)] -> IO ()
addDiagnostic sink kind errorMessage details = do
  now <- nowMillis
  let diagnostic =
        mkDiagnostic
          now
          kind
          ((\message -> DiagnosticErrorInfo Nothing message Nothing Nothing) <$> errorMessage)
          (Just (objectFromList details))
  adjustSinkMessage sink (\m -> m {amDiagnostics = Just (appendDiagnostic diagnostic (fromMaybe [] (amDiagnostics m)))})

-- | 以 Anthropic Messages 的完整选项流式请求。
streamAnthropicMessages :: Model 'AnthropicMessages -> TranscriptContext -> ApiStreamOptions 'AnthropicMessages -> IO (EventStream 'Pending)
streamAnthropicMessages model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let compat = anthropicCompat model
        fields = modelFields model
        provider = mfProvider fields
        messages = transcriptMessages (resolveTranscript (acMidConvoSystemMessages compat) context)
        currentTools = getCurrentTools messages
        signal = adapterSignal adapter
        apiKey = case prApiKey base of
          Just key | not (T.null key) -> Just key
          _ -> Nothing
    retention <- fromMaybe CacheShort <$> resolveCacheRetention (streamCacheRetention options) (prEnv base) (Just CacheShort)
    let cacheSessionId = if retention == CacheNone then Nothing else streamSessionId options
        -- 会话的请求可以使用线程。端点拒绝过线程的会话仍然发送线程 beta（关闭线程的那次重发
        -- 带着它被接受了），只是不再发送 thread 字段。
        threadSessionId = if acMessageThreads compat then cacheSessionId else Nothing
        threadKey = ThreadPrefixKey provider (mfBaseUrl fields)
    federation <- getAnthropicFederation provider apiKey (prHeaders base) (prEnv base)
    requireAuth provider apiKey (prHeaders base) federation
    let auth = resolveAuth provider apiKey federation
        oauth = isOAuth auth
        dynamicHeaders = case auth of
          CopilotAuth _ -> buildCopilotDynamicHeaders messages (hasCopilotVisionInput messages)
          _ -> []
        sessionAffinity = do
          sessionId <- cacheSessionId
          if acSessionAffinityHeaders compat
            then Just (if acSessionAffinityFormat compat == Just SAFOpenRouter then "x-session-id" else "x-session-affinity", sessionId)
            else Nothing
        url = appendPath (mfBaseUrl fields) "/v1/messages?beta=true"
        open headers body = do
          let request = openStreaming ("anthropic-messages" :: Text) model base signal "POST" url headers (BL.toStrict (A.encode (A.Object body)))
          case prTimeoutMs base of
            Nothing -> request
            -- 与 SDK 一样，超时只覆盖到响应头到达为止。
            Just milliseconds ->
              race (threadDelay (max 0 milliseconds * 1000)) request
                >>= either (const (throwIO (TimedOut milliseconds))) pure
        attempt body refreshed = do
          token <- case auth of
            FederatedAuth config -> Just <$> federatedAccessToken (fetchFor base) signal (mfBaseUrl fields) config
            _ -> pure Nothing
          result <- try @HttpStatusError (open (requestHeaders adapter auth dynamicHeaders sessionAffinity token body) (wireBody body))
          case (result, auth) of
            -- 服务端说令牌无效（即使它看起来还新鲜）：丢掉缓存的令牌，重新交换后再试一次。
            (Left statusError, FederatedAuth config)
              | httpErrorStatus statusError == 401
              , not refreshed -> do
                  invalidateFederatedToken (mfBaseUrl fields) config
                  attempt body True
            (Left statusError, _) -> throwIO statusError
            (Right response, _) -> pure response
        send body =
          retryProviderRequest
            RetryConfig
              { retryMaxRetries = fromMaybe 0 (prMaxRetries base)
              , retryMaxDelayMs = prMaxRetryDelayMs base
              , retrySignal = signal
              , retryNoRetryStatuses = []
              , -- 每次响应（包括错误响应）已经由 openStreaming 报告给 onResponse。
                retryOnErrorResponse = \_ -> pure ()
              }
            (attempt body False)
        -- 发送线程请求。关于线程的拒绝（从不是已经开始的流）完整地重发一次：旧线程不能续接时
        -- 新开线程，端点不能使用线程时不带 thread 重发，并为这个会话关闭线程。其余错误照常抛出。
        sendThread thread params = do
          result <- try (send (ptBody thread))
          case result of
            Right response -> pure (response, Just thread)
            Left statusError -> do
              aborted <- isAborted signal
              let message = apiErrorMessage statusError
              case classifyThreadRejection statusError message of
                _ | aborted -> throwIO statusError
                NotAboutThread -> throwIO statusError
                StartNewThread code -> do
                  -- 在重发之前记下，重发失败也保留它。
                  addDiagnostic sink "anthropic_thread_fallback" (Just message) [("reason", A.String code)]
                  let created = createThreadRequest (ptSessionId thread) params
                  response <- send (ptBody created)
                  pure (response, Just created)
                ThreadsUnsupported reason -> do
                  addDiagnostic sink "anthropic_thread_fallback" (Just message) [("reason", A.String reason)]
                  -- 带着线程 beta，不带 thread 的请求就是普通请求。
                  response <- send params
                  disableThreads (ptSessionId thread)
                  pure (response, Nothing)
        loop disablePreferredStrict = do
          aborted <- isAborted signal
          when aborted (throwIO (Aborted Nothing))
          now <- nowMillis
          built <-
            either failWith pure . buildParams $
              BuildInput
                { biModel = model
                , biCompat = compat
                , biMessages = messages
                , biOAuth = oauth
                , biOptions = options
                , biCacheControl = cacheControlFor compat retention
                , biDisablePreferredStrict = disablePreferredStrict
                , biMessageThreads = isJust threadSessionId
                , biTimestamp = now
                }
          forM_ (bpProviderThinkingLevel built) $ \effort ->
            adjustSinkMessage sink (\m -> m {amProviderThinkingLevel = Just (effortText effort)})
          payload <- applyPayloadHook adapter (A.Object (bpParams built))
          params <- case payload of
            A.Object object -> pure (KeyMap.insert "stream" (A.Bool True) object)
            _ -> failWith "Anthropic request payload must be a JSON object"
          prepared <- case threadSessionId of
            Just sessionId | streamDisableContinuation options /= Just True -> prepareThreadRequest threadKey sessionId params
            _ -> pure Nothing
          outcome <- try $ case prepared of
            Just thread -> sendThread thread params
            Nothing -> (,Nothing) <$> send params
          case outcome of
            Right (response, thread) -> pure (response, thread, params)
            Left statusError -> do
              aborted' <- isAborted signal
              let message = apiErrorMessage statusError
              -- 只对被拒绝的请求降级，从不对已经开始的流。
              if aborted'
                || disablePreferredStrict
                || not (bpHasPreferredStrictTools built)
                || httpErrorStatus statusError /= 400
                || apiErrorType statusError /= Just "invalid_request_error"
                || not (isStrictToolLimitErrorMessage message)
                then throwIO statusError
                else do
                  markStrictToolLimitsExceeded (streamSessionId options)
                  addDiagnostic sink "anthropic_strict_tools_fallback" (Just message) [("reason", "strict_tool_limits_exceeded")]
                  loop True
    disablePreferred <- hasExceededStrictToolLimits (streamSessionId options)
    (httpResponse, thread, params) <- loop disablePreferred
    response <- startResponse sink
    state <- newStreamState model
    readEvents options model oauth currentTools signal state response httpResponse
    -- 流结束后的判定。
    aborted <- isAborted signal
    when aborted (throwIO (Aborted Nothing))
    stopOutcome <- readIORef (ssStop state)
    doneReason <- case stopOutcome of
      Nothing -> failWith "Anthropic stream ended without a stop reason"
      Just (StopFailed message) -> failWith (if T.null message then "An unknown error occurred" else message)
      Just (StopDone reason) -> pure reason
    forM_ thread $ \prepared -> recordThreadReply model compat oauth threadKey prepared params response
    transformations <- readIORef (ssTransformations state)
    unless (null transformations) $
      addDiagnostic (responseSink response) "anthropic_input_transformations" Nothing [("transformations", A.toJSON (map transformationValue transformations))]
    succeed response doneReason
  where
    base = streamBase options
    transformationValue value =
      A.Object . objectFromList $
        [ (key, field)
        | Just object <- [jsonValueObject value]
        , key <- ["type", "path", "reason"]
        , Just field <- [jsonLookup key object]
        , field /= A.Null
        ]

-- 记下会话下一次请求可以续接的位置：在这次线程请求的干净回复之后。只有回退模型回答时才设置
-- responseModel，服务端不保存那些回复，所以不能续接。
recordThreadReply :: Model 'AnthropicMessages -> AnthropicCompat -> Bool -> ThreadPrefixKey -> PreparedThread -> JsonObject -> Response -> IO ()
recordThreadReply model compat oauth key thread params response = do
  message <- currentMessage response
  now <- nowMillis
  let fields = modelFields model
      -- 像下一次请求那样转换回复，只保留助手消息（transformMessages 给末尾的工具调用补了占位结果）。
      transformed = transformMessages (mfInput fields) (mfProvider fields) "anthropic-messages" (mfId fields) (Just normalizeToolCallId) now [MAssistant message]
      settings =
        ConvertSettings
          { csOAuth = oauth
          , csCacheControl = Nothing
          , csAllowEmptySignature = acAllowEmptySignature compat
          , csManagedProvider = Nothing
          , csToolDefinitions = Nothing
          }
  case (amResponseId message, amResponseModel message, convertMessages settings transformed) of
    (Just replyId, Nothing, Right converted) -> do
      let reply = [wireMessageValue (cmMessage c) | c <- converted, wmRole (cmMessage c) == "assistant"]
          prefix = fromMaybe [] (jsonLookup "messages" params >>= jsonList) ++ reply
      recordThreadEntry
        (ptSessionId thread)
        ThreadEntry
          { tePrefixCount = length prefix
          , tePrefixHash = hashThreadPrefix key params prefix
          , teReplyId = replyId
          }
    _ -> pure ()

-- 事件

-- 流的结局：正常结束的原因，或提供商报告的失败（拒绝、安全过滤）。
data StopOutcome = StopDone !DoneReason | StopFailed !Text

-- 一个开放的 Anthropic 块：内容下标与它的种类。流状态放在内容块之外，不会进入部分消息。
data OpenBlock = OpenBlock
  { obContentIndex :: !Int
  , obKind :: !OpenKind
  }

data OpenKind = OpenText | OpenThinking | OpenToolCall !ToolCallArgumentsStream

-- 读事件时的状态。
data StreamState = StreamState
  { ssOpenBlocks :: IORef (IntMap.IntMap OpenBlock)
  -- ^ Anthropic 的块下标到开放的块。
  , ssUsageCost :: IORef ModelCost
  -- ^ 计费用的单价：回退模型回答时是它的价格。
  , ssTransformations :: IORef [JsonValue]
  -- ^ 服务端报告的最近一次输入变换。
  , ssStop :: IORef (Maybe StopOutcome)
  , ssSawStart :: IORef Bool
  , ssSawStop :: IORef Bool
  }

newStreamState :: Model 'AnthropicMessages -> IO StreamState
newStreamState model =
  StreamState
    <$> newIORef IntMap.empty
    <*> newIORef (modelCostOf model)
    <*> newIORef []
    <*> newIORef Nothing
    <*> newIORef False
    <*> newIORef False

-- 归一化的事件类型；其他 SSE 事件（ping、代理附加的统计）被跳过。
anthropicMessageEvents :: [Text]
anthropicMessageEvents = ["message_start", "message_delta", "message_stop", "content_block_start", "content_block_delta", "content_block_stop"]

-- 读完响应体里的事件。
readEvents :: ApiStreamOptions 'AnthropicMessages -> Model 'AnthropicMessages -> Bool -> [Tool] -> AbortSignal -> StreamState -> Response -> HttpResponse -> IO ()
readEvents options model oauth currentTools signal state response httpResponse = do
  forEachSse httpResponse $ \sse -> do
    aborted <- isAborted signal
    when aborted (throwIO (Aborted Nothing))
    case sseEvent sse of
      Just "error" -> failWith (sseData sse)
      Just name | name `elem` anthropicMessageEvents -> do
        event <- case parseJsonWithRepair (sseData sse) of
          Right (A.Object object) -> pure object
          Right _ -> parseFailure sse name "event is not a JSON object"
          Left err -> parseFailure sse name (T.pack err)
        observeProviderEvent options (toAnyModel model) (A.Object event)
        handleEvent model oauth currentTools state response event
        pure True
      _ -> pure True
  sawStart <- readIORef (ssSawStart state)
  sawStop <- readIORef (ssSawStop state)
  when (sawStart && not sawStop) $ failWith "Anthropic stream ended before message_stop"
  where
    parseFailure sse name message =
      failWith
        ( "Could not parse Anthropic SSE event "
            <> name
            <> ": "
            <> message
            <> "; data="
            <> sseData sse
            <> "; raw="
            <> T.intercalate "\\n" (sseRaw sse)
        )

-- 处理一个事件。
handleEvent :: Model 'AnthropicMessages -> Bool -> [Tool] -> StreamState -> Response -> JsonObject -> IO ()
handleEvent model oauth currentTools state response event = case jsonLookup "type" event >>= jsonText of
  Just "message_start" -> do
    writeIORef (ssSawStart state) True
    let message = fromMaybe mempty (object "message" event)
        responseModel = jsonLookup "model" message >>= jsonText
        usage = fromMaybe mempty (object "usage" message)
        count name = fromMaybe 0 (jsonLookup name usage >>= jsonInt)
        fallbackCost
          | responseModel == Just (modelIdOf model) = Nothing
          | otherwise =
              afmCost
                <$> find
                  (\fallback -> afmProvider fallback == modelProviderOf model && Just (afmModel fallback) == responseModel)
                  (acAllowedFallbackModels (anthropicCompat model))
        usageCost = fromMaybe (modelCostOf model) fallbackCost
    recordTransformations message
    writeIORef (ssUsageCost state) usageCost
    adjustResponse response $ \m ->
      let usage' =
            (amUsage m)
              { usageInput = count "input_tokens"
              , usageOutput = count "output_tokens"
              , usageCacheRead = count "cache_read_input_tokens"
              , usageCacheWrite = count "cache_creation_input_tokens"
              , usageCacheWrite1h = Just (fromMaybe 0 (object "cache_creation" usage >>= jsonLookup "ephemeral_1h_input_tokens" >>= jsonInt))
              }
       in m
            { amResponseId = jsonLookup "id" message >>= jsonText
            , amResponseModel = if responseModel == Just (modelIdOf model) then amResponseModel m else responseModel
            , amUsage = withTotals usageCost usage'
            }
  Just "content_block_start" -> do
    let contentBlock = fromMaybe mempty (object "content_block" event)
        text name = jsonLookup name contentBlock >>= jsonText
    index <- blockIndex
    message <- currentMessage response
    case text "type" of
      Just "fallback"
        | not (null (amContent message)) -> failWith "Anthropic performed an unsupported mid-output model fallback"
        | otherwise -> pure ()
      Just "text" -> do
        contentIndex <- openText response (fromMaybe "" (text "text"))
        remember index (OpenBlock contentIndex OpenText)
      Just "thinking" -> do
        contentIndex <- openThinking response (ThinkingContent (fromMaybe "" (text "thinking")) (Just (fromMaybe "" (text "signature"))) False)
        remember index (OpenBlock contentIndex OpenThinking)
      Just "redacted_thinking" -> do
        contentIndex <- openThinking response (ThinkingContent "[Reasoning redacted]" (text "data") True)
        remember index (OpenBlock contentIndex OpenThinking)
      Just "tool_use" -> do
        let name = fromMaybe "" (text "name")
        contentIndex <-
          openToolCall
            response
            ToolCall
              { tcId = fromMaybe "" (text "id")
              , tcName = if oauth then fromClaudeCodeName currentTools name else name
              , tcArguments = fromMaybe mempty (object "input" contentBlock)
              , tcThoughtSignature = Nothing
              , tcNamespace = Nothing
              , tcArgumentsError = Nothing
              }
        remember index (OpenBlock contentIndex (OpenToolCall newToolCallArguments))
      _ -> pure ()
  Just "content_block_delta" -> do
    index <- blockIndex
    open <- IntMap.lookup index <$> readIORef (ssOpenBlocks state)
    let delta = fromMaybe mempty (object "delta" event)
        text name = fromMaybe "" (jsonLookup name delta >>= jsonText)
    case (jsonLookup "type" delta >>= jsonText, open) of
      (Just "text_delta", Just (OpenBlock contentIndex OpenText)) -> () <$ appendText response contentIndex (text "text")
      (Just "thinking_delta", Just (OpenBlock contentIndex OpenThinking)) -> () <$ appendThinking response contentIndex (text "thinking")
      (Just "input_json_delta", Just (OpenBlock contentIndex (OpenToolCall arguments))) -> do
        let partialJson = text "partial_json"
            (partial, arguments') = appendArguments partialJson arguments
        remember index (OpenBlock contentIndex (OpenToolCall arguments'))
        () <$ appendToolArguments response contentIndex partialJson partial
      (Just "signature_delta", Just (OpenBlock contentIndex OpenThinking)) -> () <$ appendThinkingSignature response contentIndex (text "signature")
      _ -> pure ()
  Just "content_block_stop" -> do
    index <- blockIndex
    open <- IntMap.lookup index <$> readIORef (ssOpenBlocks state)
    modifyIORef' (ssOpenBlocks state) (IntMap.delete index)
    case open of
      Just (OpenBlock contentIndex OpenText) -> () <$ closeText response contentIndex
      Just (OpenBlock contentIndex OpenThinking) -> () <$ closeThinking response contentIndex
      Just (OpenBlock contentIndex (OpenToolCall arguments)) -> () <$ closeToolCall response contentIndex (finishArguments arguments)
      Nothing -> pure ()
  Just "message_delta" -> do
    recordTransformations event
    let delta = fromMaybe mempty (object "delta" event)
    case jsonLookup "stop_reason" delta >>= jsonText of
      Just reason | not (T.null reason) -> do
        outcome <- mapStopReason reason (object "stop_details" delta)
        writeIORef (ssStop state) (Just outcome)
        adjustResponse response $ \m -> case outcome of
          StopDone done -> m {amRawStopReason = Just reason, amStopReason = doneReasonToStop done}
          StopFailed message -> m {amRawStopReason = Just reason, amStopReason = StopError, amErrorMessage = Just message}
      _ -> pure ()
    usageCost <- readIORef (ssUsageCost state)
    -- 只更新出现了的用量字段：代理在 message_delta 里省略 input_tokens 时保留 message_start 的值。
    let usageObject = object "usage" event
        update name current = fromMaybe current (usageObject >>= jsonLookup name >>= jsonInt)
        updateMaybe name path current = maybe current Just (usageObject >>= object path >>= jsonLookup name >>= jsonInt)
        applyUsage usage = case usageObject of
          Nothing -> usage
          Just _ ->
            usage
              { usageInput = update "input_tokens" (usageInput usage)
              , usageOutput = update "output_tokens" (usageOutput usage)
              , usageCacheRead = update "cache_read_input_tokens" (usageCacheRead usage)
              , usageCacheWrite = update "cache_creation_input_tokens" (usageCacheWrite usage)
              , -- Vercel AI 网关在增量里给出按保留时长的拆分。
                usageCacheWrite1h = updateMaybe "ephemeral_1h_input_tokens" "cache_creation" (usageCacheWrite1h usage)
              , -- Anthropic 把推理词元报告为输出词元的子集。
                usageReasoning = updateMaybe "thinking_tokens" "output_tokens_details" (usageReasoning usage)
              }
        openRouter = isOpenRouterTarget (modelProviderOf model) (modelBaseUrlOf model)
        reported usage = case usageObject of
          -- OpenRouter 在流式的 message_delta 用量里附带计费字段。
          Just accounting | openRouter -> usage {usageCost = applyOpenRouterReportedCost (usageCost usage) (openRouterAccounting accounting)}
          _ -> usage
    adjustResponse response (\m -> m {amUsage = reported (withTotals usageCost (applyUsage (amUsage m)))})
  Just "message_stop" -> writeIORef (ssSawStop state) True
  _ -> pure ()
  where
    object name source = jsonLookup name source >>= jsonValueObject
    blockIndex = case jsonLookup "index" event >>= jsonInt of
      Just index -> pure index
      Nothing -> failWith "Anthropic stream event is missing the block index"
    remember index block = modifyIORef' (ssOpenBlocks state) (IntMap.insert index block)
    recordTransformations source = case jsonLookup "input_transformations" source >>= jsonList of
      Just transformations -> writeIORef (ssTransformations state) transformations
      Nothing -> pure ()

-- Anthropic 不给 total_tokens，由各项相加；再按单价算成本。
withTotals :: ModelCost -> Usage -> Usage
withTotals cost usage =
  let totals = usage {usageTotalTokens = usageInput usage + usageOutput usage + usageCacheRead usage + usageCacheWrite usage}
   in totals {usageCost = calculateCost cost totals}

-- OpenRouter 的计费字段。
openRouterAccounting :: JsonObject -> OpenRouterUsageAccounting
openRouterAccounting usage =
  OpenRouterUsageAccounting
    { orCost = jsonLookup "cost" usage >>= jsonDouble
    , orIsByok = jsonLookup "is_byok" usage >>= jsonBool
    , orCostDetails = do
        details <- jsonLookup "cost_details" usage >>= jsonValueObject
        let number name = jsonLookup name details >>= jsonDouble
        Just
          OpenRouterCostDetails
            { upstreamInferenceCost = number "upstream_inference_cost"
            , upstreamInferencePromptCost = number "upstream_inference_prompt_cost"
            , upstreamInferenceCompletionsCost = number "upstream_inference_completions_cost"
            }
    }

-- Anthropic 的停止原因。不认识的原因（API 可能新增）报错。
mapStopReason :: Text -> Maybe JsonObject -> IO StopOutcome
mapStopReason reason stopDetails = case reason of
  "end_turn" -> pure (StopDone DoneStop)
  "max_tokens" -> pure (StopDone DoneLength)
  "tool_use" -> pure (StopDone DoneToolUse)
  "refusal" ->
    pure . StopFailed $ case stopDetails >>= jsonLookup "explanation" >>= jsonText of
      Just explanation | not (T.null explanation) -> explanation
      _ -> "The model refused to complete the request"
  -- 停止就够了，调用方会重新提交。
  "pause_turn" -> pure (StopDone DoneStop)
  -- 白泽不设置停止序列，这不应该发生。
  "stop_sequence" -> pure (StopDone DoneStop)
  -- 内容被安全过滤标记（SDK 的类型里还没有）。
  "sensitive" -> pure (StopFailed "Provider stopped with: sensitive")
  other -> failWith ("Unhandled stop reason: " <> other)

-- 统一接口

-- | 思考等级换成自适应思考的努力等级：模型的映射优先，否则按等级的名字。
mapThinkingLevelToEffort :: Model 'AnthropicMessages -> ThinkingLevel -> AnthropicEffort
mapThinkingLevelToEffort model level =
  case mfThinkingLevelMap (modelFields model) >>= Map.lookup (MTLLevel level) of
    Just (Just mapped) | Just effort <- effortFromText mapped -> effort
    _ -> case level of
      TLMinimal -> EffortLow
      TLLow -> EffortLow
      TLMedium -> EffortMedium
      TLHigh -> EffortHigh
      _ -> EffortHigh

-- | 统一接口：推理等级换成自适应思考的努力等级，或旧模型的思考预算。
streamAnthropicMessagesSimple :: Model 'AnthropicMessages -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamAnthropicMessagesSimple model context options = do
  let request = streamBase options
      fields = modelFields model
      messages = transcriptMessages context
      simple = streamExtra options
  federation <- getAnthropicFederation (mfProvider fields) (prApiKey request) (prHeaders request) (prEnv request)
  requireAuth (mfProvider fields) (prApiKey request) (prHeaders request) federation
  let baseOptions = buildBaseOptions model messages (prApiKey request) options
      extra =
        AnthropicExtra
          { aeThinkingEnabled = Nothing
          , aeThinkingBudgetTokens = Nothing
          , aeEffort = Nothing
          , aeThinkingDisplay = Nothing
          , aeInterleavedThinking = Nothing
          , aeToolChoice =
              ( \case
                  ToolChoiceAuto -> ChoiceAuto
                  ToolChoiceNone -> ChoiceNone
              )
                <$> seToolChoice simple
          }
      with extra' overrides = streamAnthropicMessages model context (overrides (mapStreamOptions (const extra') baseOptions))
  case seReasoning simple of
    Nothing -> with extra {aeThinkingEnabled = Just False} id
    Just reasoning
      -- 自适应思考的模型用努力等级。
      | acForceAdaptiveThinking (anthropicCompat model) ->
          with extra {aeThinkingEnabled = Just True, aeEffort = Just (mapThinkingLevelToEffort model reasoning)} id
      -- 旧模型用思考预算。
      | otherwise -> do
          let (adjusted, budget) = adjustMaxTokensForThinking (streamMaxTokens baseOptions) (mfMaxTokens fields) reasoning (seThinkingBudgets simple)
              maxTokens = clampMaxTokensToContext (mfContextWindow fields) messages adjusted
          with
            extra {aeThinkingEnabled = Just True, aeThinkingBudgetTokens = Just (min budget (max 0 (maxTokens - 1024)))}
            (\o -> o {streamMaxTokens = Just maxTokens})
