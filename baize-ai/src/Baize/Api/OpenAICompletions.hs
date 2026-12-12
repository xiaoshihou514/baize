{-# LANGUAGE DataKinds #-}

-- OpenAI 兼容的 Chat Completions API，对应上游 api/openai-completions.ts。
--
-- 这是最多提供商共用的 API。上游经 openai SDK 发请求，白泽直接 POST {baseUrl}/chat/completions，
-- 按 SDK 的规则拼请求头与错误消息：
--
--   * 请求头：SDK 的默认头（Authorization、Content-Type、Accept）< 身份头 < 模型头 < Copilot 动态头
--     < 会话亲和头 < 请求选项的头；
--   * 非 2xx：保留服务端错误及其细节；白泽产生的说明使用中文；
--   * 流里带 error 字段的事件按 SDK 的做法变成错误。
--
-- 兼容性推断见 "Baize.Api.OpenAICompletions.Compat"，消息转换见 "Baize.Api.OpenAICompletions.Messages"，
-- 请求体见 "Baize.Api.OpenAICompletions.Params"，推理回放数据见 "Baize.Api.OpenAICompletions.Reasoning"。
module Baize.Api.OpenAICompletions
  ( openAICompletionsApi
  , openAICompletionsKeylessApi
  , streamOpenAICompletions
  , streamOpenAICompletionsSimple
  , chatCompletionsUrl
  ) where

import Baize.Abort
import Baize.Adapter
import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Api.OpenAICompletions.Compat
import Baize.Api.OpenAICompletions.OrderedJson
import Baize.Api.OpenAICompletions.Params
import Baize.Api.OpenAICompletions.Reasoning
import Baize.Api.Shared.CopilotHeaders (buildCopilotDynamicHeaders, hasCopilotVisionInput)
import Baize.Compat (SessionAffinityFormat (..))
import Baize.ConstrainedSampling
import Baize.Cost (OpenRouterCostDetails (..), OpenRouterUsageAccounting (..), applyOpenRouterReportedCost, calculateCost, isOpenRouterTarget)
import Baize.Diagnostic (appendDiagnostic, mkDiagnostic)
import Baize.ErrorBody (maxProviderErrorBodyChars, truncateErrorText)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse)
import Baize.Headers (providerHeadersToRecord)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json (JsonObject, JsonValue, ToolArguments (..))
import Baize.ModelSchema
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.ProviderRetry (RetryConfig (..), RetryDelayTooLong (..), retryProviderRequest)
import Baize.Response
import Baize.Sse (ServerSentEvent (..))
import Baize.SimpleOptions (buildBaseOptions)
import Baize.StreamingJson
import Baize.Thinking (clampThinkingLevel)
import Baize.Transcript (getDeclaredTools, resolveTranscript)
import Baize.Types
import Baize.Validation.JsText (jsTrim)
import Control.Exception
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T

-- | 要求密钥或认证请求头的 OpenAI Chat Completions 实现。
openAICompletionsApi :: ChatApi 'OpenAICompletions
openAICompletionsApi = openAICompletionsApiWith RequireAuth

-- | 允许在没有密钥或认证请求头时请求显式配置的网址。只用于明确无需认证的兼容服务；
-- 与模型集合一起使用时，可为提供商选用 @ApiKeyOnly (keylessAuth ...)@。
-- 不生成占位认证；仍按通常的优先级应用显式密钥和请求头。
openAICompletionsKeylessApi :: ChatApi 'OpenAICompletions
openAICompletionsKeylessApi = openAICompletionsApiWith AllowKeyless

data CompletionsAuth = RequireAuth | AllowKeyless

openAICompletionsApiWith :: CompletionsAuth -> ChatApi 'OpenAICompletions
openAICompletionsApiWith auth =
  ChatApi
    { chatStream = streamOpenAICompletionsWith auth Nothing
    , chatStreamSimple = streamOpenAICompletionsSimpleWith auth
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- SDK 没有设置超时时的默认值：10 分钟，只覆盖到响应头到达为止。
defaultTimeoutMs :: Int
defaultTimeoutMs = 600000

-- | 请求的网址：{baseUrl}/chat/completions。baseUrl 为空时用 OpenAI 的默认地址，与 SDK 相同。
chatCompletionsUrl :: Text -> Text
chatCompletionsUrl baseUrl
  | "/" `T.isSuffixOf` base = base <> "chat/completions"
  | otherwise = base <> "/chat/completions"
  where
    base = if T.null baseUrl then "https://api.openai.com/v1" else baseUrl

-- 一次工具调用的流式状态，不放在内容块上，免得进入 partial：JSON 参数，或语法（custom）工具的输入。
data ToolInput
  = JsonInput ToolCallArgumentsStream
  | CustomInput Text GrammarToolInputJsonBuffer

data ToolState = ToolState
  { tsStreamIndex :: Maybe Int
  , tsInput :: ToolInput
  }

-- 流的解析状态。
data StreamState = StreamState
  { ssText :: Maybe Int
  , ssThinking :: Maybe Int
  , ssToolsByIndex :: Map Int Int
  , ssToolsById :: Map Text Int
  , ssToolStates :: IntMap.IntMap ToolState
  , ssHasFinishReason :: Bool
  , ssNativeFinishReason :: Maybe Text
  -- ^ OpenRouter 的 native_finish_reason，只对 OpenRouter 模型记录。跨块保留：后面只重复 finish_reason 的块不会丢掉它。
  }

initialState :: StreamState
initialState = StreamState Nothing Nothing Map.empty Map.empty IntMap.empty False Nothing

-- reasoning_details 与 reasoning_opaque 是回放用的元数据，不是给用户看的增量：流式期间留在内存里，
-- 块结束时一次写进签名。Copilot 每段推理发一个不透明值，与它的 VS Code 客户端一样回放最新的那个。
data Replay = Replay
  { rpDetails :: Maybe [ReasoningDetail]
  -- ^ 倒序。
  , rpField :: Maybe ReasoningField
  , rpOpaque :: Maybe Text
  }

-- 两者都没有时，块保留创建时的推理字段名。
replaySignature :: Replay -> Maybe Text
replaySignature replay = case (rpDetails replay, rpOpaque replay) of
  (Just details, _) -> Just (encodeThinkingSignature (SignatureDetails (reverse details)))
  (Nothing, Just opaque) -> Just (encodeThinkingSignature (SignatureOpaque (rpField replay) opaque))
  _ -> Nothing

-- | 以 Chat Completions 的完整选项流式请求。
streamOpenAICompletions :: Model 'OpenAICompletions -> TranscriptContext -> ApiStreamOptions 'OpenAICompletions -> IO (EventStream 'Pending)
streamOpenAICompletions = streamOpenAICompletionsWith RequireAuth Nothing

streamOpenAICompletionsWith :: CompletionsAuth -> Maybe (ModelThinkingLevel, ModelThinkingLevel) -> Model 'OpenAICompletions -> TranscriptContext -> ApiStreamOptions 'OpenAICompletions -> IO (EventStream 'Pending)
streamOpenAICompletionsWith auth adjustment model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    forM_ adjustment $ \(requested, effective) ->
      adjustSinkMessage sink $ \message ->
        let details = KeyMap.fromList [("requested", String (modelThinkingLevelText requested)), ("effective", String (modelThinkingLevelText effective))]
            diagnostic = mkDiagnostic (amTimestamp message) "thinking_level_adjusted" Nothing (Just details)
         in message {amDiagnostics = Just (appendDiagnostic diagnostic (fromMaybe [] (amDiagnostics message)))}
    replay <- newIORef (Replay Nothing Nothing Nothing)
    run adapter sink replay `catch` \(e :: SomeException) -> do
      -- 出错时也把已收到的回放数据写进思考块。
      signature <- replaySignature <$> readIORef replay
      forM_ signature $ \value ->
        adjustSinkMessage sink $ \message ->
          message {amContent = [case block of AThinking thinking -> AThinking thinking {thSignature = Just value}; other -> other | block <- amContent message]}
      throwIO e
  where
    base = streamBase options
    compat = resolveCompat model
    normalized = resolveTranscript (rcSupportsMidConvoSystemMessages compat) context
    messages = transcriptMessages normalized

    run adapter sink replay = do
      cacheRetention <- fromMaybe CacheShort <$> resolveCacheRetention (streamCacheRetention options) (prEnv base) (Just CacheShort)
      let cacheSessionId = if cacheRetention == CacheNone then Nothing else streamSessionId options
          headers = requestHeaders adapter cacheSessionId
      ensureAuth headers
      grammarToolInputProperties <-
        either failWith pure (createGrammarToolInputProperties (getDeclaredTools messages) (rcSupportsOpenAIGrammarTools compat))
      params <- buildParams model normalized options compat cacheRetention grammarToolInputProperties
      payload <- applyPayloadHook adapter (Object params)
      response <- openRequest adapter headers payload
      output <- startResponse sink
      state <- newIORef initialState
      forEachSse response $ \event -> do
        let payloadText = sseData event
        if T.null (T.strip payloadText) || "[DONE]" `T.isPrefixOf` payloadText
          then pure True
          else case parseOrderedJsonText payloadText of
            Nothing -> failWith ("无法解析 SSE 事件 " <> fromMaybe "message" (sseEvent event) <> "：data=" <> payloadText)
            Just chunk -> handleChunk output state replay grammarToolInputProperties chunk >> pure True
      finishStream adapter output state replay

    apiKey = case prApiKey base of
      Just key | not (T.null (T.strip key)) -> Just key
      _ -> Nothing

    -- 只认合并后实际存在的认证请求头；Cloudflare 网关凭据不需要另造一个 Bearer 值。
    ensureAuth headers
      | isJust apiKey || any isAuthHeader headers = pure ()
      | otherwise = case auth of
          RequireAuth -> failWith ("未设置 API 密钥，提供商：" <> modelProviderOf model)
          AllowKeyless -> when (T.null (T.strip (modelBaseUrlOf model))) $
            failWith "不使用身份认证的聊天补全请求必须显式指定服务地址"
    isAuthHeader (name, value) =
      T.toLower name `elem` ["authorization", "cf-aig-authorization"] && not (T.null (T.strip value))

    requestHeaders adapter cacheSessionId =
      fromMaybe [] $
        providerHeadersToRecord
          [ Just (headerSet ([("Accept", "application/json"), ("Content-Type", "application/json")] ++ [("Authorization", "Bearer " <> key) | Just key <- [apiKey]]))
          , Just (headerSet (getIdentityHeaders (ClientIdentityTarget (modelProviderOf model) (modelBaseUrlOf model)) (prIdentity (adapterOptions adapter))))
          , Just (headerSet (modelHeadersOf model))
          , Just (headerSet copilotHeaders)
          , Just (headerSet (affinityHeaders cacheSessionId))
          , prHeaders base
          ]
    headerSet pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]
    copilotHeaders
      | modelProviderOf model == "github-copilot" = buildCopilotDynamicHeaders messages (hasCopilotVisionInput messages)
      | otherwise = []
    affinityHeaders = \case
      Just sessionId | rcSendSessionAffinityHeaders compat -> case rcSessionAffinityFormat compat of
        SAFOpenRouter -> [("x-session-id", sessionId)]
        SAFOpenAI -> [("session_id", sessionId), ("x-client-request-id", sessionId), ("x-session-affinity", sessionId)]
        SAFNoSession -> [("x-client-request-id", sessionId), ("x-session-affinity", sessionId)]
      _ -> []

    -- 发请求：每次尝试有自己的超时，失败按提供商的重试规则重试，HTTP 错误换成 SDK 的消息。
    openRequest :: AdapterContext -> [(Text, Text)] -> JsonValue -> IO HttpResponse
    openRequest adapter headers payload = do
      lastError <- newIORef Nothing
      let url = chatCompletionsUrl (modelBaseUrlOf model)
          timeoutMs = fromMaybe defaultTimeoutMs (prTimeoutMs base)
          attempt =
            withTimeoutSignal timeoutMs (\timer -> raceAbort timer (postStreaming adapter "openai-completions" url headers payload))
              `catch` \(e :: HttpStatusError) -> writeIORef lastError (Just e) >> throwIO e
          config =
            RetryConfig
              { retryMaxRetries = fromMaybe 0 (prMaxRetries base)
              , retryMaxDelayMs = prMaxRetryDelayMs base
              , retrySignal = adapterSignal adapter
              , retryNoRetryStatuses = []
              , -- 错误响应已经由 openStreaming 报告给 onResponse。
                retryOnErrorResponse = \_ -> pure ()
              }
      retryProviderRequest config attempt
        `catches` [ Handler \(e :: HttpStatusError) -> failWith (formatHttpError e)
                  , Handler \(e :: RetryDelayTooLong) -> do
                      previous <- readIORef lastError
                      throwIO e {providerMessage = maybe (providerMessage e) (fst . apiErrorOf) previous}
                  , Handler \(_ :: TimedOut) -> failWith "请求超时"
                  ]

    handleChunk :: Response -> IORef StreamState -> IORef Replay -> Map Text Text -> OrderedJson -> IO ()
    handleChunk output state replay grammarToolInputProperties chunk = do
      -- SDK 遇到带 error 的事件就抛出 APIError。
      forM_ (orderedMember "error" chunk) $ \errorValue ->
        when (isTruthy errorValue) (failWith (streamErrorMessage errorValue))
      let value = orderedToValue chunk
      observeProviderEvent options (toAnyModel model) value
      forM_ (objectOf value) $ \object -> do
        -- 每个块带着同一个 id（OpenAI 文档里的补全标识）。
        case KeyMap.lookup "id" object of
          Just (String chunkId) -> adjustResponse output \m -> m {amResponseId = if maybe True T.null (amResponseId m) then Just chunkId else amResponseId m}
          _ -> pure ()
        case KeyMap.lookup "model" object of
          Just (String routed)
            | not (T.null routed), routed /= modelIdOf model ->
                adjustResponse output \m -> m {amResponseModel = Just (fromMaybe routed (amResponseModel m))}
          _ -> pure ()
        let chunkUsage = KeyMap.lookup "usage" object >>= objectOf
        forM_ chunkUsage $ \usage -> adjustResponse output \m -> m {amUsage = parseChunkUsage usage}
        let choice = case KeyMap.lookup "choices" object of
              Just (Array choices) | (Object first : _) <- foldr (:) [] choices -> Just first
              _ -> Nothing
            orderedDelta = case orderedMember "choices" chunk of
              Just (OArray (first : _)) -> orderedMember "delta" first
              _ -> Nothing
        forM_ choice $ \choiceObject -> do
          -- 有的提供商（例如 Moonshot）把用量放在 choice.usage 里。
          when (isNothing chunkUsage) $
            forM_ (KeyMap.lookup "usage" choiceObject >>= objectOf) $ \usage ->
              adjustResponse output \m -> m {amUsage = parseChunkUsage usage}
          when isOpenRouter $ case KeyMap.lookup "native_finish_reason" choiceObject of
            Just (String native) | not (T.null native) -> modifyIORef' state \s -> s {ssNativeFinishReason = Just native}
            _ -> pure ()
          case KeyMap.lookup "finish_reason" choiceObject of
            Just (String reason) | not (T.null reason) -> do
              native <- ssNativeFinishReason <$> readIORef state
              let (stopReason, errorMessage) = mapStopReason reason
              adjustResponse output \m ->
                applyNativeFinishReason reason native m
                  { amRawStopReason = Just reason
                  , amStopReason = stopReason
                  , amErrorMessage = maybe (amErrorMessage m) Just errorMessage
                  }
              modifyIORef' state \s -> s {ssHasFinishReason = True}
            _ -> pure ()
          forM_ (KeyMap.lookup "delta" choiceObject >>= objectOf) $ \delta ->
            handleDelta output state replay grammarToolInputProperties delta orderedDelta

    applyNativeFinishReason reason native message = case native of
      Just nativeReason | nativeReason /= reason ->
        message
          { amRawStopReason = Just (reason <> "." <> nativeReason)
          , amErrorMessage = case amErrorMessage message of
              -- 追加而不是替换：重试判定依赖 finish_reason 消息的前缀。
              Just err | amStopReason message == StopError, not (T.null err) -> Just (err <> " (native_finish_reason: " <> nativeReason <> ")")
              other -> other
          }
      _ -> message

    handleDelta output state replay grammarToolInputProperties delta orderedDelta = do
      -- 推理先于内容处理：有的代理（例如 LiteLLM）把推理与回答放进同一个增量，思考块必须在文本块之前。
      -- 有的端点用 reasoning_content（llama.cpp），有的用 reasoning；取第一个非空的字段，
      -- 避免重复（例如 chutes.ai 两个字段都发同样的内容）。
      let found =
            [ (field, text)
            | field <- reasoningFields
            , Just (String text) <- [KeyMap.lookup (Key.fromText (reasoningFieldName field)) delta]
            , not (T.null text)
            ]
      case found of
        (field, text) : _ -> do
          let signatureField
                | modelProviderOf model == "opencode-go" && field == FieldReasoning = FieldReasoningContent
                | otherwise = field
          modifyIORef' replay \r -> r {rpField = Just signatureField}
          index <- ensureThinking output state (reasoningFieldName signatureField)
          _ <- appendThinking output index text
          pure ()
        [] -> pure ()
      case KeyMap.lookup "reasoning_opaque" delta of
        Just (String opaque) | not (T.null opaque) -> do
          _ <- ensureThinking output state ""
          modifyIORef' replay \r -> r {rpOpaque = Just opaque}
        _ -> pure ()
      case orderedDelta >>= orderedMember "reasoning_details" of
        Just (OArray rawDetails) -> forM_ rawDetails $ \rawDetail -> forM_ (parseReasoningDetail rawDetail) $ \detail -> do
          _ <- ensureThinking output state ""
          modifyIORef' replay \r -> r {rpDetails = Just (appendReasoningDetail detail (fromMaybe [] (rpDetails r)))}
        _ -> pure ()
      case KeyMap.lookup "content" delta of
        Just (String text) | not (T.null text) -> do
          index <- ensureText output state
          _ <- appendText output index text
          pure ()
        _ -> pure ()
      case KeyMap.lookup "tool_calls" delta of
        Just (Array calls) -> forM_ calls $ \case
          Object call -> handleToolCallDelta output state grammarToolInputProperties call
          _ -> pure ()
        _ -> pure ()

    ensureText output state =
      ssText <$> readIORef state >>= \case
        Just index -> pure index
        Nothing -> do
          index <- openText output ""
          modifyIORef' state \s -> s {ssText = Just index}
          pure index

    ensureThinking output state signature =
      ssThinking <$> readIORef state >>= \case
        Just index -> pure index
        Nothing -> do
          index <- openThinking output (ThinkingContent "" (Just signature) False)
          modifyIORef' state \s -> s {ssThinking = Just index}
          pure index

    handleToolCallDelta output state grammarToolInputProperties call = do
      let streamIndex = case KeyMap.lookup "index" call of
            Just (Number n) -> Just (truncate n)
            _ -> Nothing
          callId = case KeyMap.lookup "id" call of
            Just (String text) | not (T.null text) -> Just text
            _ -> Nothing
          function = KeyMap.lookup "function" call >>= objectOf
          custom = KeyMap.lookup "custom" call >>= objectOf
          stringIn key o = case KeyMap.lookup key o of
            Just (String text) -> Just text
            _ -> Nothing
          name = case function >>= stringIn "name" of
            Just text -> Just text
            Nothing -> custom >>= stringIn "name"
          isCustom = isJust custom && isNothing function
          thoughtSignature = captureGoogleToolSignature (modelBaseUrlOf model) call
      before <- readIORef state
      let existing = case streamIndex >>= (`Map.lookup` ssToolsByIndex before) of
            Just index -> Just index
            Nothing -> callId >>= (`Map.lookup` ssToolsById before)
      index <- case existing of
        Just index -> pure index
        Nothing -> do
          -- 模型编造了不认识的工具时，"input" 至少给它的输入一个落脚处。
          let customProperty = if isCustom then Just (Map.findWithDefault "input" (fromMaybe "" name) grammarToolInputProperties) else Nothing
              arguments = maybe KeyMap.empty (\property -> KeyMap.singleton (Key.fromText property) (String "")) customProperty
          index <- openToolCall output (ToolCall (fromMaybe "" callId) (fromMaybe "" name) arguments thoughtSignature Nothing Nothing)
          let input = maybe (JsonInput newToolCallArguments) (\property -> CustomInput property emptyGrammarToolInputJsonBuffer) customProperty
          modifyIORef' state \s ->
            s
              { ssToolStates = IntMap.insert index (ToolState streamIndex input) (ssToolStates s)
              , ssToolsByIndex = maybe id (`Map.insert` index) streamIndex (ssToolsByIndex s)
              }
          pure index
      modifyIORef' state \s ->
        let toolState = IntMap.lookup index (ssToolStates s)
            registerIndex = case (streamIndex, tsStreamIndex <$> toolState) of
              (Just streamIdx, Just Nothing) ->
                s
                  { ssToolStates = IntMap.adjust (\t -> t {tsStreamIndex = Just streamIdx}) index (ssToolStates s)
                  , ssToolsByIndex = Map.insert streamIdx index (ssToolsByIndex s)
                  }
              _ -> s
         in registerIndex {ssToolsById = maybe id (`Map.insert` index) callId (ssToolsById registerIndex)}
      _ <- updateToolCall output index \tool ->
        tool
          { tcId = if T.null (tcId tool) then fromMaybe "" callId else tcId tool
          , tcName = if T.null (tcName tool) then fromMaybe "" name else tcName tool
          , tcThoughtSignature = case tcThoughtSignature tool of
              Just previous -> Just previous
              Nothing -> thoughtSignature
          }
      -- 先前按 JSON 开始的调用后来以 custom 形式到达：换成语法工具的输入。
      current <- currentToolCall output index
      toolState <- IntMap.lookup index . ssToolStates <$> readIORef state
      case toolState of
        Just ToolState {tsInput = JsonInput _} | isCustom -> do
          let property = Map.findWithDefault "input" (maybe "" tcName current) grammarToolInputProperties
          _ <- updateToolCall output index \tool -> tool {tcArguments = KeyMap.singleton (Key.fromText property) (String "")}
          modifyIORef' state \s -> s {ssToolStates = IntMap.adjust (\t -> t {tsInput = CustomInput property emptyGrammarToolInputJsonBuffer}) index (ssToolStates s)}
        _ -> pure ()
      toolState' <- IntMap.lookup index . ssToolStates <$> readIORef state
      case (function >>= stringIn "arguments", custom >>= stringIn "input", tsInput <$> toolState') of
        (Just delta, _, Just (JsonInput arguments))
          | not (T.null delta) -> do
              let (partialArguments, arguments') = appendArguments delta arguments
              setInput state index (JsonInput arguments')
              _ <- appendToolArguments output index delta partialArguments
              pure ()
        (_, Just inputDelta, Just (CustomInput property buffer))
          | not (T.null inputDelta) -> do
              (buffer', delta) <- either failWith pure (appendGrammarToolInputJsonDelta buffer property inputDelta)
              setInput state index (CustomInput property buffer')
              _ <- appendToolArguments output index (fromMaybe "" delta) (KeyMap.singleton (Key.fromText property) (String (grammarToolInput buffer')))
              pure ()
        _ -> do
          arguments <- maybe KeyMap.empty tcArguments <$> currentToolCall output index
          _ <- appendToolArguments output index "" arguments
          pure ()

    setInput state index input = modifyIORef' state \s -> s {ssToolStates = IntMap.adjust (\t -> t {tsInput = input}) index (ssToolStates s)}

    currentToolCall output index = do
      message <- currentMessage output
      pure $ case drop index (amContent message) of
        (AToolCall call : _) -> Just call
        _ -> Nothing

    finishStream adapter output state replay = do
      message <- currentMessage output
      final <- readIORef state
      signature <- replaySignature <$> readIORef replay
      forM_ (zip [0 ..] (amContent message)) $ \(index, block) -> case block of
        AText _ -> () <$ closeText output index
        AThinking _ -> do
          forM_ signature $ \value ->
            adjustResponse output \m -> m {amContent = [if i == index then setSignature value b else b | (i, b) <- zip [0 ..] (amContent m)]}
          () <$ closeThinking output index
        AToolCall call -> case tsInput <$> IntMap.lookup index (ssToolStates final) of
          Just (CustomInput property buffer) -> do
            (_, delta) <- either failWith pure (closeGrammarToolInputJson buffer property Nothing)
            forM_ delta $ \text -> appendToolArguments output index text (tcArguments call)
            () <$ closeToolCall output index (ToolArguments (tcArguments call) Nothing)
          Just (JsonInput arguments) -> () <$ closeToolCall output index (finishArguments arguments)
          Nothing -> () <$ closeToolCall output index (ToolArguments (tcArguments call) (tcArgumentsError call))
      aborted <- isAborted (adapterSignal adapter)
      when aborted (throwIO (Aborted Nothing))
      unless (ssHasFinishReason final || rcSupportsFinishReason compat) $
        adjustResponse output \m ->
          m {amStopReason = if any isToolCall (amContent m) then StopToolUse else StopStop}
      forM_ (ssNativeFinishReason final) $ \native -> adjustResponse output (flagOpenRouterEmptyStop native)
      result <- currentMessage output
      when (amStopReason result == StopError) $
        failWith (maybe "提供商返回了表示错误的停止原因" (\m -> if T.null m then "提供商返回了表示错误的停止原因" else m) (amErrorMessage result))
      when (rcSupportsFinishReason compat && not (ssHasFinishReason final)) $ failWith "流结束时未收到 finish_reason"
      case amStopReason result of
        StopStop -> succeed output DoneStop
        StopLength -> succeed output DoneLength
        StopToolUse -> succeed output DoneToolUse
        _ -> failWith "流结束时未收到 finish_reason"

    setSignature value = \case
      AThinking thinking -> AThinking thinking {thSignature = Just value}
      other -> other

    isToolCall = \case
      AToolCall _ -> True
      _ -> False

    isOpenRouter = isOpenRouterTarget (modelProviderOf model) (modelBaseUrlOf model)

    -- OpenAI 的 completion_tokens 已经包含 reasoning_tokens。cached_tokens 是缓存命中的词元：
    -- OpenAI/OpenRouter 放在 prompt_tokens_details.cached_tokens，DeepSeek 用 prompt_cache_hit_tokens，
    -- Kimi 在最后的用量块里给顶层的 cached_tokens。cache_write_tokens 是另算的写入数，不从命中数里减去。
    parseChunkUsage :: JsonObject -> Usage
    parseChunkUsage raw =
      let details = KeyMap.lookup "prompt_tokens_details" raw >>= objectOf
          completionDetails = KeyMap.lookup "completion_tokens_details" raw >>= objectOf
          promptTokens = orZero (numberIn "prompt_tokens" raw)
          cacheRead = fromMaybe 0 (firstJust [details >>= numberIn "cached_tokens", numberIn "prompt_cache_hit_tokens" raw, numberIn "cached_tokens" raw])
          cacheWrite = orZero (details >>= numberIn "cache_write_tokens")
          input = max 0 (promptTokens - cacheRead - cacheWrite)
          outputTokens = orZero (numberIn "completion_tokens" raw)
          reasoningTokens = case orZero (completionDetails >>= numberIn "reasoning_tokens") of
            0 -> orZero (numberIn "reasoning_tokens" raw)
            n -> n
          usage =
            Usage
              { usageInput = input
              , usageOutput = outputTokens
              , usageCacheRead = cacheRead
              , usageCacheWrite = cacheWrite
              , usageCacheWrite1h = Nothing
              , usageReasoning = Just reasoningTokens
              , usageImageOutput = Nothing
              , usageTotalTokens = input + outputTokens + cacheRead + cacheWrite
              , usageCost = zeroCostValue
              }
          cost = calculateCost (modelCostOf model) usage
       in usage {usageCost = if isOpenRouter then applyOpenRouterReportedCost cost (openRouterAccounting raw) else cost}

-- OpenRouter 在流式用量上附带的计费字段。
openRouterAccounting :: JsonObject -> OpenRouterUsageAccounting
openRouterAccounting raw =
  OpenRouterUsageAccounting
    { orCost = doubleIn "cost" raw
    , orIsByok = case KeyMap.lookup "is_byok" raw of
        Just (Bool b) -> Just b
        _ -> Nothing
    , orCostDetails = case KeyMap.lookup "cost_details" raw of
        Just (Object details) -> Just $ case KeyMap.lookup "upstream_inference_cost" details of
          Just (Number n) -> OpenRouterCostDetails (Just (realToFrac n)) Nothing Nothing
          -- 只有总额明确为 null 时才用提示与补全之和；缺席或类型不对时上游放弃。
          Just Null -> OpenRouterCostDetails Nothing (doubleIn "upstream_inference_prompt_cost" details) (doubleIn "upstream_inference_completions_cost" details)
          _ -> OpenRouterCostDetails Nothing Nothing Nothing
        _ -> Nothing
    }

doubleIn :: Text -> JsonObject -> Maybe Double
doubleIn key object = case KeyMap.lookup (Key.fromText key) object of
  Just (Number n) -> Just (realToFrac n)
  _ -> Nothing

-- 数值字段，取整到词元数。
numberIn :: Text -> JsonObject -> Maybe Int
numberIn key object = round <$> doubleIn key object

-- `value || 0`。
orZero :: Maybe Int -> Int
orZero = fromMaybe 0

firstJust :: [Maybe a] -> Maybe a
firstJust = foldr (\candidate rest -> maybe rest Just candidate) Nothing

objectOf :: JsonValue -> Maybe JsonObject
objectOf = \case
  Object o -> Just o
  _ -> Nothing

-- finish_reason 到停止原因；非标准的值是错误，消息里带原值。
mapStopReason :: Text -> (StopReason, Maybe Text)
mapStopReason = \case
  "stop" -> (StopStop, Nothing)
  "end" -> (StopStop, Nothing)
  "length" -> (StopLength, Nothing)
  "function_call" -> (StopToolUse, Nothing)
  "tool_calls" -> (StopToolUse, Nothing)
  other -> (StopError, Just ("提供商的 finish_reason：" <> other))

-- OpenRouter 把 Gemini 短暂的 MALFORMED_RESPONSE 报成 finish_reason: "stop"（推理已经流出时），
-- 这一轮会只剩一个思考块悄悄结束。没有可见输出时把它变成可重试的错误，消息与 OpenRouter 自己的
-- 空响应一样被外层重试策略识别；其他空的 stop 保持不变。
flagOpenRouterEmptyStop :: Text -> AssistantMessage -> AssistantMessage
flagOpenRouterEmptyStop native message
  | amStopReason message /= StopStop || T.toLower native /= "malformed_response" = message
  | any visible (amContent message) = message
  | otherwise =
      message
        { amStopReason = StopError
        , amErrorMessage = Just ("OpenRouter 返回了空响应（native_finish_reason：" <> native <> "）")
        }
  where
    visible = \case
      AToolCall _ -> True
      AText block -> not (T.null (jsTrim (txText block)))
      AThinking _ -> False

-- SDK 的 APIError：body.error 字段（JSON 时）与它的消息。返回消息与 error 字段。
apiErrorOf :: HttpStatusError -> (Text, Maybe OrderedJson)
apiErrorOf statusError = (statusText <> " " <> fromMaybe "状态码（无响应体）" detail, errorField)
  where
    statusText = T.pack (show (httpErrorStatus statusError))
    parsed = parseOrderedJsonText (httpErrorBody statusError)
    errorField = parsed >>= orderedMember "error"
    detail = case parsed of
      -- 响应体是 JSON：消息取自 error.message，否则是整个 error 的 JSON；都没有时没有消息。
      Just _ -> nonEmpty =<< (errorField >>= errorFieldMessage)
      -- 不是 JSON：消息是响应体原文。
      Nothing -> nonEmpty (httpErrorBody statusError)
    nonEmpty text = if T.null text then Nothing else Just text

-- error 字段的消息：error.message（字符串原样，否则 JSON），否则整个 error 的 JSON。
errorFieldMessage :: OrderedJson -> Maybe Text
errorFieldMessage errorValue = case orderedMember "message" errorValue of
  Just message | isTruthy message -> Just (fromMaybe (stringifyOrdered message) (orderedText message))
  _ | isTruthy errorValue -> Just (stringifyOrdered errorValue)
  _ -> Nothing

-- 非 2xx 响应的错误消息：SDK 的消息经上游 normalizeProviderError 与 formatProviderError 处理之后的文字。
-- error 字段是非空对象而消息里没有它的 JSON 时，显示 "<状态>: <error 的 JSON>"。
formatHttpError :: HttpStatusError -> Text
formatHttpError statusError = withRawMetadata errorField formatted
  where
    (message, errorField) = apiErrorOf statusError
    body = case errorField of
      Just value@(OObject (_ : _)) -> Just (truncateErrorText (T.strip (stringifyOrdered value)) maxProviderErrorBodyChars)
      _ -> Nothing
    formatted = case body of
      Just text
        | not (text `T.isInfixOf` message), not (T.null text) -> T.pack (show (httpErrorStatus statusError)) <> ": " <> text
      _ -> message

-- 流里带 error 的事件：SDK 以没有状态码的 APIError 抛出，消息就是 error 的消息。
streamErrorMessage :: OrderedJson -> Text
streamErrorMessage errorValue = withRawMetadata (Just errorValue) (fromMaybe "没有状态码或响应体" (errorFieldMessage errorValue))

-- 经 OpenRouter 的提供商在 error.metadata.raw 里给出更多信息；消息里还没有它时附上。
withRawMetadata :: Maybe OrderedJson -> Text -> Text
withRawMetadata errorField message = case errorField >>= orderedMember "metadata" >>= orderedMember "raw" of
  Just raw
    | isTruthy raw, not (jsString raw `T.isInfixOf` message) -> message <> "\n" <> jsString raw
  _ -> message

-- | 统一接口：思考等级钳制到模型支持的等级后作为推理努力等级，工具选择与预算原样传下。
streamOpenAICompletionsSimple :: Model 'OpenAICompletions -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamOpenAICompletionsSimple = streamOpenAICompletionsSimpleWith RequireAuth

streamOpenAICompletionsSimpleWith :: CompletionsAuth -> Model 'OpenAICompletions -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamOpenAICompletionsSimpleWith auth model context options =
  streamOpenAICompletionsWith auth adjustment model context (mapStreamOptions (const extra) base)
  where
    base = buildBaseOptions model (transcriptMessages context) (prApiKey (streamBase options)) options
    simple = streamExtra options
    fields = modelFields model
    requested = MTLLevel <$> seReasoning simple
    effective = clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) <$> requested
    adjustment = case (requested, effective) of
      (Just from, Just to) | from /= to -> Just (from, to)
      _ -> Nothing
    reasoningEffort = do
      level <- effective
      case level of
        MTLOff -> Nothing
        MTLLevel clamped -> Just (levelEffort clamped)
    extra =
      OpenAICompletionsExtra
        { ocpToolChoice =
            ( \case
                ToolChoiceAuto -> FunctionAuto
                ToolChoiceNone -> FunctionNone
            )
              <$> seToolChoice simple
        , ocpReasoningEffort = reasoningEffort
        , ocpThinkingBudgets = seThinkingBudgets simple
        }
