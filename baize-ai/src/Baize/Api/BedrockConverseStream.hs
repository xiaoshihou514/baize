{-# LANGUAGE DataKinds #-}

-- Amazon Bedrock Converse Stream API，对应上游 api/bedrock-converse-stream.ts。
--
-- 上游经 AWS SDK（BedrockRuntimeClient 与 ConverseStreamCommand）发请求；白泽直接发 HTTP：
--
--   * 请求：POST <端点>/model/<模型 id>/converse-stream，JSON 请求体见 "Baize.Api.Bedrock.Request"；
--   * 认证：Bedrock API 密钥（Bearer）或 SigV4 签名（"Baize.Api.Bedrock.SigV4"），凭据、区域与端点的
--     解析见 "Baize.Api.Bedrock.Config"；
--   * 响应：AWS 二进制事件流（"Baize.Api.Bedrock.EventStream"），按 :event-type 分派。
--
-- 与上游的有意差异：SDK 没有 fetch 钩子，上游拒绝自定义 fetch；这里直接发 HTTP，所以支持它。
module Baize.Api.BedrockConverseStream
  ( bedrockConverseStreamApi
  , streamBedrock
  , streamBedrockWith
  , streamBedrockSimple
  , BedrockServiceError (..)
  , BedrockStreamError (..)
  , formatBedrockError
  ) where

import Baize.Abort (Aborted (..), isAborted)
import Baize.Adapter
import Baize.Api (ApiKind (BedrockConverseStream))
import Baize.Api.Bedrock.Config
import Baize.Api.Bedrock.EventStream
import Baize.Api.Bedrock.Request
import Baize.Api.Bedrock.SigV4
import Baize.Api.Shared.StrictToolLimits (hasExceededStrictToolLimits, isStrictToolLimitErrorMessage, markStrictToolLimitsExceeded)
import Baize.Compat (BedrockCompat (..))
import Baize.Cost (withCalculatedCost)
import Baize.Diagnostic
import Baize.Empty (Empty (..))
import Baize.ErrorBody (maxProviderErrorBodyChars, truncateErrorText)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse (..))
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (fetchFor, openStreaming)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Identity (ClientIdentity (..), UserAgentMode (..), getClientVersion)
import Baize.Json
import Baize.ModelSchema (CacheRetention (..), ThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.ProviderRetry (RetryConfig (..), retryProviderRequest)
import Baize.Response
import Baize.SimpleOptions (adjustMaxTokensForThinking, buildBaseOptions, clampMaxTokensToContext, clampReasoning)
import Baize.StreamingJson
import Baize.Text (getSystemMessageText)
import Baize.Time (nowMillis)
import Baize.Transcript (collapseSystemMessages, getCurrentTools, getInitialSystemMessage)
import Baize.Types
import Control.Exception
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as BL
import Data.Char (toUpper)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (getCurrentTime)
import Network.URI (URI (..), URIAuth (..), parseURI)

-- | Amazon Bedrock Converse Stream 的实现。
bedrockConverseStreamApi :: ChatApi 'BedrockConverseStream
bedrockConverseStreamApi =
  ChatApi
    { chatStream = streamBedrock
    , chatStreamSimple = streamBedrockSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 错误

-- | Bedrock 的服务异常：非 2xx 响应，或事件流里有模型的异常消息。名字是 AWS 的错误码，
-- 例如 ValidationException。对应 SDK 的 BedrockRuntimeServiceException。
data BedrockServiceError = BedrockServiceError
  { bseName :: !Text
  , bseMessage :: !Text
  , bseStatus :: Maybe Int
  , bseRequestId :: Maybe Text
  }
  deriving (Show)

instance Exception BedrockServiceError where
  displayException e = T.unpack (errorPrefix (bseName e) <> ": " <> bseMessage e)

-- | 事件流里没有对应模型的错误（:message-type 为 error，或未知的异常类型）。名字是它的错误码。
data BedrockStreamError = BedrockStreamError
  { bseCode :: !Text
  , bseText :: !Text
  }
  deriving (Show)

instance Exception BedrockStreamError where
  displayException = T.unpack . bseText

-- 已经格式化好的失败，交给『runAdapter』原样写进回复。
newtype BedrockFailure = BedrockFailure Text
  deriving (Show)

instance Exception BedrockFailure where
  displayException (BedrockFailure message) = T.unpack message

-- 服务异常名字的可读前缀。下游的重试判定匹配 server.?error、service.?unavailable 与
-- "throttling error:"，所以保留这些措辞而不是原始的异常名。
errorPrefix :: Text -> Text
errorPrefix = \case
  "InternalServerException" -> "Internal server error"
  "ModelStreamErrorException" -> "Model stream error"
  "ValidationException" -> "Validation error"
  "ThrottlingException" -> "Throttling error"
  "ServiceUnavailableException" -> "Service unavailable"
  other -> other

-- 有些模型拒绝账户配置的数据保留模式，指给用户说明如何配置的文档。
dataRetentionDocsUrl :: Text
dataRetentionDocsUrl = "https://docs.aws.amazon.com/bedrock/latest/userguide/data-retention.html"

-- | 失败的展示文本：服务异常带可读前缀，提到数据保留模式时附上文档链接。
formatBedrockError :: SomeException -> Text
formatBedrockError e = prefixed <> hint
  where
    (prefix, core) = case fromException e of
      Just service -> (Just (errorPrefix (bseName service)), bseMessage service)
      Nothing -> (Nothing, errorMessageOf e)
    prefixed = maybe core (\label -> label <> ": " <> core) prefix
    hint
      | "data retention mode" `T.isInfixOf` T.toLower core = " See " <> dataRetentionDocsUrl <> " for supported data retention modes."
      | otherwise = ""

-- 诊断里来自响应头的值超过这个长度就丢弃：截断的请求 id 不是请求 id。
maxDiagnosticValueChars :: Int
maxDiagnosticValueChars = 200

normalizeDiagnosticValue :: Maybe Text -> Maybe Text
normalizeDiagnosticValue value = case T.strip <$> value of
  Just trimmed | not (T.null trimmed), T.length trimmed <= maxDiagnosticValueChars -> Just trimmed
  _ -> Nothing

-- 失败的结构化元数据：状态、错误码（AWS 的错误码都以 Exception 结尾）与请求 id。
-- 未知的字段省略而不是猜测；errorMessage 保持不变，因为重试判定匹配它。
failureDiagnosticDetails :: SomeException -> Maybe Text -> [(Text, JsonValue)]
failureDiagnosticDetails e fallbackRequestId =
  maybe [] (\value -> [("status", A.toJSON value)]) status
    ++ maybe [] (\value -> [("errorCode", A.String value)]) errorCode
    ++ maybe [] (\value -> [("requestId", A.String value)]) (normalizeDiagnosticValue requestIdOf <|> fallbackRequestId)
  where
    service = fromException e :: Maybe BedrockServiceError
    status = service >>= bseStatus
    name = case service of
      Just s -> Just (bseName s)
      Nothing -> bseCode <$> fromException e
    errorCode = case name of
      Just code | "Exception" `T.isSuffixOf` code -> normalizeDiagnosticValue (Just code)
      _ -> Nothing
    requestIdOf = service >>= bseRequestId
    a <|> b = maybe b Just a

-- 从非 2xx 响应构造服务异常，与 SDK 的 REST JSON 错误解析相同：错误码取 x-amzn-errortype，
-- 其次响应体的 __type 或 code；消息取响应体的 message。没有消息时给出状态与响应体。
serviceErrorFromHttp :: HttpStatusError -> BedrockServiceError
serviceErrorFromHttp statusError =
  BedrockServiceError
    { bseName = fromMaybe "Unknown" code
    , bseMessage = message
    , bseStatus = Just (httpErrorStatus statusError)
    , bseRequestId = requestId
    }
  where
    headers = httpErrorHeaders statusError
    body = T.strip (httpErrorBody statusError)
    bodyObject = case A.eitherDecodeStrict (TE.encodeUtf8 body) of
      Right (A.Object object) -> Just object
      _ -> Nothing
    bodyField name = bodyObject >>= jsonLookup name >>= jsonText
    code = fmap sanitizeErrorCode (lookup "x-amzn-errortype" headers `orElse` bodyField "__type" `orElse` bodyField "code" `orElse` bodyField "Code")
    message = case bodyField "message" `orElse` bodyField "Message" of
      Just text -> text
      Nothing
        | T.null body -> "UnknownError"
        | otherwise -> T.pack (show (httpErrorStatus statusError)) <> ": " <> truncateErrorText body maxProviderErrorBodyChars
    requestId = lookup "x-amzn-requestid" headers `orElse` lookup "x-amzn-request-id" headers `orElse` lookup "x-amz-request-id" headers
    orElse a b = maybe b Just a

-- 错误码的规整，与 SDK 的 sanitizeErrorCode 相同：去掉逗号与冒号之后的部分，取 # 之后的部分。
sanitizeErrorCode :: Text -> Text
sanitizeErrorCode raw = afterHash (beforeColon (beforeComma raw))
  where
    beforeComma = fst . T.breakOn ","
    beforeColon = fst . T.breakOn ":"
    afterHash value = case T.breakOn "#" value of
      (_, rest) | not (T.null rest) -> T.takeWhile (/= '#') (T.drop 1 rest)
      _ -> value

-- 请求

-- 客户端身份作为 User-Agent。SDK 把它追加在自己的 User-Agent 之后，详细形式只保留名字与版本。
bedrockUserAgent :: Maybe ClientIdentity -> Text
bedrockUserAgent identity = case identity >>= identityUserAgent of
  Just (UACustom value) -> value
  Just UAShort -> "pi"
  _ -> "pi/" <> getClientVersion identity

-- 调用方不能覆盖的请求头：host 与 x-amz-* 参与 SigV4 签名，authorization 属于签名或 Bearer 认证。
isReservedHeader :: Text -> Bool
isReservedHeader name = "x-amz-" `T.isPrefixOf` lower || lower `elem` ["authorization", "host"]
  where
    lower = T.toLower name

-- 已解析的认证：Bearer 令牌或签名用的凭据与区域。
data ResolvedAuth = BearerToken Text | SigV4 AwsCredentials Text

-- | 以 Bedrock 的完整选项流式请求。
streamBedrock :: Model 'BedrockConverseStream -> TranscriptContext -> ApiStreamOptions 'BedrockConverseStream -> IO (EventStream 'Pending)
streamBedrock = streamBedrockWith processEnvironment

-- | 同『streamBedrock』，进程环境可替换：测试用固定的表代替真实环境，凭据与区域的解析都从它读。
streamBedrockWith :: AmbientEnv -> Model 'BedrockConverseStream -> TranscriptContext -> ApiStreamOptions 'BedrockConverseStream -> IO (EventStream 'Pending)
streamBedrockWith ambient model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    state <- newIORef (StreamState Nothing IntMap.empty)
    requestIdRef <- newIORef Nothing
    let signal = adapterSignal adapter
    produce adapter sink state requestIdRef `catch` \(e :: SomeException) -> do
      flushOpenBlocks sink state
      aborted <- isAborted signal
      fallbackRequestId <- readIORef requestIdRef
      unless aborted $ do
        let details = failureDiagnosticDetails e fallbackRequestId
        unless (null details) $ do
          now <- nowMillis
          appendSinkDiagnostic sink (mkDiagnostic now "bedrock_response_failure" Nothing (Just (objectFromList details)))
      case fromException e of
        Just (abortedError :: Aborted) -> throwIO abortedError
        Nothing -> throwIO (BedrockFailure (formatBedrockError e))
  where
    base = streamBase options
    extra = streamExtra options
    env = prEnv base
    -- Bedrock 不接受对话中途的系统消息：折进开头的提示。
    normalized = collapseSystemMessages context
    messages = transcriptMessages normalized

    produce adapter sink state requestIdRef = do
      config <-
        resolveClientConfig ambient (modelIdOf model) (modelBaseUrlOf model) env (beRegion extra) (beProfile extra) (beBearerToken extra) (prApiKey base)
      forceCache <- (== Just "1") <$> scopedEnvValue ambient env "AWS_BEDROCK_FORCE_CACHE"
      region <- configuredRegion ambient env (beRegion extra)
      let modelId = T.toLower (modelIdOf model)
          govCloud = maybe False (("us-gov-" `T.isPrefixOf`) . T.toLower) region || "us-gov." `T.isPrefixOf` modelId || "arn:aws-us-gov:" `T.isPrefixOf` modelId
      retention <- fromMaybe CacheShort <$> resolveCacheRetention (streamCacheRetention options) env Nothing
      timestamp <- nowMillis
      let caching = supportsPromptCaching model forceCache
          claude = isAnthropicClaudeModel model
          supportsStrictMode = fromMaybe False (modelCompat model >>= bcSupportsStrictMode)
          maxTokens = case streamMaxTokens options of
            Just value -> Just value
            Nothing | claude -> Just (mfMaxTokens (modelFields model))
            Nothing -> Nothing
          systemPrompt = getSystemMessageText <$> getInitialSystemMessage messages
          tools = getCurrentTools messages
      convertedMessages <- either failWith pure (convertMessages model retention caching timestamp messages)
      authRef <- newIORef Nothing
      let resolveAuth = readIORef authRef >>= \case
            Just auth -> pure auth
            Nothing -> do
              auth <- case ccBearerToken config of
                Just token -> pure (BearerToken token)
                Nothing -> do
                  credentials <- resolveCredentials ambient env (fetchFor base) (adapterSignal adapter) config
                  SigV4 credentials <$> resolveRegion ambient env config
              writeIORef authRef (Just auth)
              pure auth
          payloadFor toolConfig =
            A.object $
              [ ("modelId", A.String (modelIdOf model))
              , ("messages", A.toJSON convertedMessages)
              ]
                ++ maybe [] (\blocks -> [("system", A.toJSON blocks)]) (buildSystemPrompt retention caching systemPrompt)
                ++ [ ( "inferenceConfig"
                     , A.object (maybe [] (\value -> [("maxTokens", A.toJSON value)]) maxTokens ++ maybe [] (\value -> [("temperature", A.toJSON value)]) (streamTemperature options))
                     )
                   ]
                ++ maybe [] (\value -> [("toolConfig", value)]) (toolConfigValue toolConfig)
                ++ maybe [] (\value -> [("additionalModelRequestFields", value)]) (buildAdditionalModelRequestFields model govCloud extra)
                ++ maybe [] (\pairs -> [("requestMetadata", A.object [(Key.fromText key, A.String value) | (key, value) <- pairs])]) (beRequestMetadata extra)
          -- Bedrock 在开始流之前检查工具 schema，所以重试不会重复已流出的内容。
          attempt disablePreferred = do
            toolConfig <- either failWith pure (convertToolConfig tools (beToolChoice extra) supportsStrictMode disablePreferred)
            payload <- applyPayloadHook adapter (payloadFor toolConfig)
            result <- try (send adapter config resolveAuth payload)
            case result of
              Right response -> pure response
              Left serviceError -> do
                aborted <- isAborted (adapterSignal adapter)
                if aborted
                  || disablePreferred
                  || not (hasPreferredStrictTools toolConfig)
                  || bseName serviceError /= "ValidationException"
                  || not (isStrictToolLimitErrorMessage (bseMessage serviceError))
                  then throwIO serviceError
                  else do
                    markStrictToolLimitsExceeded (streamSessionId options)
                    now <- nowMillis
                    appendSinkDiagnostic
                      sink
                      ( mkDiagnostic
                          now
                          "bedrock_strict_tools_fallback"
                          (Just (DiagnosticErrorInfo Nothing (bseMessage serviceError) Nothing Nothing))
                          (Just (objectFromList [("reason", "strict_tool_limits_exceeded")]))
                      )
                    attempt True
      disablePreferred <- hasExceededStrictToolLimits (streamSessionId options)
      response <- attempt disablePreferred
      writeIORef requestIdRef (normalizeDiagnosticValue (lookup "x-amzn-requestid" (responseHeaderList response)))
      let context' = EventContext {ecModel = model, ecOptions = options, ecSink = sink, ecState = state}
      forEachEventMessage (responseReadChunk response) (handleMessage context') `finally` responseClose response
      aborted <- isAborted (adapterSignal adapter)
      when aborted (failWith "Request was aborted")
      message <- sinkMessage sink
      doneReason <- case amStopReason message of
        StopPending -> failWith "Bedrock stream ended without a stop reason"
        StopStop -> pure DoneStop
        StopLength -> pure DoneLength
        StopToolUse -> pure DoneToolUse
        _ -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
      -- 流可能在没有停止每个块的情况下结束，这里也收尾。
      flushOpenBlocks sink state
      response' <- ensureStarted context'
      succeed response' doneReason

    -- 发出请求；非 2xx 变成服务异常。限流与 5xx 按提供商的重试规则重试，每次重新签名。
    send adapter config resolveAuth payload = do
      auth <- resolveAuth
      let payloadObject = fromMaybe KeyMap.empty (jsonValueObject payload)
          requestModelId = fromMaybe (modelIdOf model) (jsonLookup "modelId" payloadObject >>= jsonText)
          body = BL.toStrict (A.encode (A.Object (KeyMap.delete "modelId" payloadObject)))
          endpoint = case (ccEndpoint config, auth) of
            (Just explicit, _) -> explicit
            (Nothing, SigV4 _ region) -> runtimeEndpoint region
            (Nothing, BearerToken _) -> runtimeEndpoint (fromMaybe "us-east-1" (ccRegion config))
          url = appendPath endpoint ("model/" <> uriEncode requestModelId <> "/converse-stream")
      (host, path) <- maybe (failWith ("Invalid Bedrock endpoint: " <> endpoint)) pure (hostAndPath url)
      let defaults = [("host", host), ("content-type", "application/json"), ("user-agent", bedrockUserAgent (prIdentity base))]
          custom = (\(ProviderHeaders entries) -> ProviderHeaders [entry | entry@(name, _) <- entries, not (isReservedHeader name)]) <$> prHeaders base
          headers = fromMaybe [] (providerHeadersToRecord [Just (ProviderHeaders [(name, Just value) | (name, value) <- defaults]), custom])
          attemptOnce = do
            signed <- case auth of
              BearerToken token -> pure (headers ++ [("authorization", "Bearer " <> token)])
              SigV4 credentials region -> do
                now <- getCurrentTime
                pure $
                  signRequest
                    SigningParams {spCredentials = credentials, spRegion = region, spService = "bedrock", spTime = now}
                    SigningRequest
                      { srMethod = "POST"
                      , srPath = path
                      , srQuery = []
                      , srHeaders = headers ++ [("x-amz-content-sha256", sha256Hex body)]
                      , srPayload = body
                      }
            openStreaming "Amazon Bedrock" model base (adapterSignal adapter) "POST" url signed body
      retryProviderRequest
        RetryConfig
          { retryMaxRetries = fromMaybe 2 (prMaxRetries base)
          , retryMaxDelayMs = prMaxRetryDelayMs base
          , retrySignal = adapterSignal adapter
          , retryNoRetryStatuses = []
          , retryOnErrorResponse = \_ -> pure ()
          }
        attemptOnce
        `catch` \(statusError :: HttpStatusError) -> throwIO (serviceErrorFromHttp statusError)

-- 网址的 Host 请求头（非默认端口时带端口）与已编码的路径。
hostAndPath :: Text -> Maybe (Text, Text)
hostAndPath url = do
  uri <- parseURI (T.unpack url)
  authority <- uriAuthority uri
  let port = uriPort authority
      defaultPort = (uriScheme uri == "https:" && port == ":443") || (uriScheme uri == "http:" && port == ":80")
      host = T.pack (uriRegName authority) <> (if defaultPort then "" else T.pack port)
      path = T.pack (uriPath uri)
  pure (host, if T.null path then "/" else path)

appendSinkDiagnostic :: Sink phase -> AssistantMessageDiagnostic -> IO ()
appendSinkDiagnostic sink diagnostic =
  adjustSinkMessage sink (\m -> m {amDiagnostics = Just (appendDiagnostic diagnostic (fromMaybe [] (amDiagnostics m)))})

-- 事件

-- 一个打开的 Bedrock 内容块的流式状态，按 contentBlockIndex 存放，不放在内容块上，
-- 所以不会出现在部分消息里。
data OpenBlock = OpenBlock
  { obContentIndex :: !Int
  , obArguments :: Maybe ToolCallArgumentsStream
  , obRedactedChunks :: [B.ByteString]
  -- ^ 反序的加密推理片段，块结束时拼成 thinkingSignature。
  }

data StreamState = StreamState
  { ssResponse :: Maybe Response
  , ssOpen :: IntMap.IntMap OpenBlock
  }

data EventContext = EventContext
  { ecModel :: Model 'BedrockConverseStream
  , ecOptions :: ApiStreamOptions 'BedrockConverseStream
  , ecSink :: Sink 'Pending
  , ecState :: IORef StreamState
  }

-- 与 Anthropic 一侧相同的被屏蔽思考的占位文字。
redactedThinkingPlaceholder :: Text
redactedThinkingPlaceholder = "[Reasoning redacted]"

-- 回复开始之前就到来的块事件也需要已经开始的回复。
ensureStarted :: EventContext -> IO Response
ensureStarted context = do
  current <- ssResponse <$> readIORef (ecState context)
  case current of
    Just response -> pure response
    Nothing -> do
      response <- startResponse (ecSink context)
      modifyIORef' (ecState context) (\s -> s {ssResponse = Just response})
      pure response

-- 把块的加密推理片段编成 base64 写进 thinkingSignature。
flushRedacted :: Sink phase -> OpenBlock -> IO ()
flushRedacted sink open
  | null (obRedactedChunks open) = pure ()
  | otherwise =
      adjustSinkMessage sink $ \m ->
        m
          { amContent =
              [ case block of
                  AThinking thinking | i == obContentIndex open -> AThinking thinking {thSignature = Just signature}
                  other -> other
              | (i, block) <- zip [0 ..] (amContent m)
              ]
          }
  where
    signature = TE.decodeUtf8 (Base64.encode (B.concat (reverse (obRedactedChunks open))))

-- 结束流没有停止的块的流式状态。
flushOpenBlocks :: Sink phase -> IORef StreamState -> IO ()
flushOpenBlocks sink state = do
  open <- ssOpen <$> readIORef state
  mapM_ (flushRedacted sink) (IntMap.elems open)
  modifyIORef' state (\s -> s {ssOpen = IntMap.empty})

-- 处理一条事件流消息。返回 True 继续读。
handleMessage :: EventContext -> EventMessage -> IO Bool
handleMessage context message = case headerText ":message-type" message of
  Just "event" -> do
    let eventType = fromMaybe "" (headerText ":event-type" message)
    payload <- parsePayload
    observe eventType (A.Object payload)
    handleEvent context eventType payload
    pure True
  Just "exception" -> do
    let exceptionType = fromMaybe "" (headerText ":exception-type" message)
    if exceptionType `elem` modeledExceptions
      then do
        payload <- parsePayload
        observe exceptionType (A.Object payload)
        throwIO
          BedrockServiceError
            { bseName = capitalize exceptionType
            , bseMessage = fromMaybe "UnknownError" (jsonLookup "message" payload >>= jsonText)
            , bseStatus = Nothing
            , bseRequestId = Nothing
            }
      else throwIO (BedrockStreamError exceptionType (TE.decodeUtf8With lenientDecode (messagePayload message)))
  Just "error" ->
    throwIO
      ( BedrockStreamError
          (fromMaybe "" (headerText ":error-code" message))
          (fromMaybe "UnknownError" (headerText ":error-message" message))
      )
  _ -> pure True
  where
    parsePayload = case A.eitherDecodeStrict (messagePayload message) of
      Right (A.Object object) -> pure (KeyMap.delete "p" object)
      Right _ -> failWith "Invalid Bedrock event payload: expected an object"
      Left err -> failWith ("Invalid Bedrock event payload: " <> T.pack err)
    -- 上游把 SDK 的流条目（{ <事件类型>: 内容 }）交给观察者；这里给出同样形状的 JSON。
    observe name value =
      observeProviderEvent (ecOptions context) (toAnyModel (ecModel context)) (A.object [(Key.fromText name, value)])
    capitalize name = case T.uncons name of
      Just (c, rest) -> T.cons (toUpper c) rest
      Nothing -> name

-- ConverseStream 有模型的流异常。
modeledExceptions :: [Text]
modeledExceptions =
  ["internalServerException", "modelStreamErrorException", "validationException", "throttlingException", "serviceUnavailableException"]

-- 分派一个 :event-type。
handleEvent :: EventContext -> Text -> JsonObject -> IO ()
handleEvent context eventType payload = case eventType of
  "messageStart" -> do
    when ((jsonLookup "role" payload >>= jsonText) /= Just "assistant") $
      failWith "Unexpected assistant message start but got user message start instead"
    _ <- ensureStarted context
    pure ()
  "contentBlockStart" -> case objectAt ["start", "toolUse"] payload of
    Just toolUse -> do
      response <- ensureStarted context
      contentIndex <-
        openToolCall
          response
          ToolCall
            { tcId = fromMaybe "" (textAt ["toolUseId"] toolUse)
            , tcName = fromMaybe "" (textAt ["name"] toolUse)
            , tcArguments = KeyMap.empty
            , tcThoughtSignature = Nothing
            , tcNamespace = Nothing
            , tcArgumentsError = Nothing
            }
      setOpen (OpenBlock contentIndex (Just newToolCallArguments) [])
    Nothing -> pure ()
  "contentBlockDelta" -> handleDelta
  "contentBlockStop" -> do
    open <- IntMap.lookup blockIndex . ssOpen <$> readIORef (ecState context)
    case open of
      Nothing -> pure ()
      Just block -> do
        modifyIORef' (ecState context) (\s -> s {ssOpen = IntMap.delete blockIndex (ssOpen s)})
        response <- ensureStarted context
        current <- blockAt (obContentIndex block)
        case current of
          Just AText {} -> () <$ closeText response (obContentIndex block)
          Just AThinking {} -> do
            flushRedacted (ecSink context) block
            () <$ closeThinking response (obContentIndex block)
          Just AToolCall {} -> case obArguments block of
            Just arguments -> () <$ closeToolCall response (obContentIndex block) (finishArguments arguments)
            Nothing -> pure ()
          Nothing -> pure ()
  "messageStop" -> do
    let raw = textAt ["stopReason"] payload
        (stopReason, errorMessage) = mapStopReason raw
    adjustSinkMessage (ecSink context) $ \m ->
      m {amRawStopReason = raw, amStopReason = stopReason, amErrorMessage = maybe (amErrorMessage m) Just errorMessage}
  "metadata" -> case objectAt ["usage"] payload of
    Just usage -> do
      let count name = fromMaybe 0 (jsonLookup name usage >>= jsonInt)
          input = count "inputTokens"
          output = count "outputTokens"
          cacheWrite1h = case jsonLookup "cacheDetails" usage >>= jsonList of
            Just details -> Just (sum [fromMaybe 0 (jsonLookup "inputTokens" detail >>= jsonInt) | Just detail <- map jsonValueObject details, jsonLookup "ttl" detail == Just "1h"])
            Nothing -> Nothing
          total = count "totalTokens"
      adjustSinkMessage (ecSink context) $ \m ->
        m
          { amUsage =
              withCalculatedCost
                (ecModel context)
                (amUsage m)
                  { usageInput = input
                  , usageOutput = output
                  , usageCacheRead = count "cacheReadInputTokens"
                  , usageCacheWrite = count "cacheWriteInputTokens"
                  , usageCacheWrite1h = cacheWrite1h
                  , usageTotalTokens = if total == 0 then input + output else total
                  }
          }
    Nothing -> pure ()
  _ -> pure ()
  where
    blockIndex = fromMaybe 0 (jsonLookup "contentBlockIndex" payload >>= jsonInt)
    setOpen block = modifyIORef' (ecState context) (\s -> s {ssOpen = IntMap.insert blockIndex block (ssOpen s)})
    blockAt index = do
      message <- sinkMessage (ecSink context)
      pure (case drop index (amContent message) of block : _ -> Just block; [] -> Nothing)

    handleDelta = do
      let delta = fromMaybe KeyMap.empty (objectAt ["delta"] payload)
      open <- IntMap.lookup blockIndex . ssOpen <$> readIORef (ecState context)
      response <- ensureStarted context
      case () of
        _
          -- 文本块没有 contentBlockStart，第一个片段到来时新建。
          | Just text <- textAt ["text"] delta -> do
              block <- case open of
                Just block -> pure block
                Nothing -> do
                  contentIndex <- openText response ""
                  let block = OpenBlock contentIndex Nothing []
                  setOpen block
                  pure block
              current <- blockAt (obContentIndex block)
              case current of
                Just AText {} -> () <$ appendText response (obContentIndex block) text
                _ -> pure ()
          | Just toolUse <- objectAt ["toolUse"] delta -> case open of
              Just block@OpenBlock {obArguments = Just arguments} -> do
                current <- blockAt (obContentIndex block)
                case current of
                  Just AToolCall {} -> do
                    let input = fromMaybe "" (textAt ["input"] toolUse)
                        (partial, arguments') = appendArguments input arguments
                    setOpen block {obArguments = Just arguments'}
                    () <$ appendToolArguments response (obContentIndex block) input partial
                  _ -> pure ()
              _ -> pure ()
          | Just reasoning <- objectAt ["reasoningContent"] delta -> do
              block <- case open of
                Just block -> pure block
                Nothing -> do
                  contentIndex <- openThinking response (ThinkingContent "" (Just "") False)
                  let block = OpenBlock contentIndex Nothing []
                  setOpen block
                  pure block
              current <- blockAt (obContentIndex block)
              case current of
                Just (AThinking thinking) -> handleReasoning response block (thRedacted thinking) reasoning
                _ -> pure ()
          | otherwise -> pure ()

    handleReasoning response block redacted reasoning = do
      let index = obContentIndex block
      case textAt ["text"] reasoning of
        Just text | not (T.null text) -> () <$ appendThinking response index text
        _ -> pure ()
      -- thinkingSignature 要么是 Anthropic 的签名，要么是不透明的加密载荷，不能混在一起。
      case textAt ["signature"] reasoning of
        Just signature | not (T.null signature), not redacted -> () <$ appendThinkingSignature response index signature
        _ -> pure ()
      -- 非 Anthropic 模型（例如 OpenAI GPT-5.6）的加密推理：原样保存，下一轮回放。
      case textAt ["redactedContent"] reasoning >>= either (const Nothing) Just . Base64.decode . TE.encodeUtf8 of
        Just bytes | not (B.null bytes) -> do
          unless redacted $ do
            adjustResponse response $ \m ->
              m
                { amContent =
                    [ case content of
                        AThinking thinking | i == index -> AThinking thinking {thRedacted = True, thSignature = Just ""}
                        other -> other
                    | (i, content) <- zip [0 ..] (amContent m)
                    ]
                }
            () <$ appendThinking response index redactedThinkingPlaceholder
          modifyIORef' (ecState context) $ \s ->
            s {ssOpen = IntMap.adjust (\o -> o {obRedactedChunks = bytes : obRedactedChunks o}) blockIndex (ssOpen s)}
        _ -> pure ()

-- 嵌套路径上的对象与字符串。
objectAt :: [Text] -> JsonObject -> Maybe JsonObject
objectAt [] object = Just object
objectAt (key : rest) object = jsonLookup key object >>= jsonValueObject >>= objectAt rest

textAt :: [Text] -> JsonObject -> Maybe Text
textAt path object = case reverse path of
  [] -> Nothing
  key : parents -> objectAt (reverse parents) object >>= jsonLookup key >>= jsonText

-- Bedrock 的停止原因映射到白泽的停止原因；其余原因算出错并带上原始值。
mapStopReason :: Maybe Text -> (StopReason, Maybe Text)
mapStopReason = \case
  Just "end_turn" -> (StopStop, Nothing)
  Just "stop_sequence" -> (StopStop, Nothing)
  Just "max_tokens" -> (StopLength, Nothing)
  Just "model_context_window_exceeded" -> (StopLength, Nothing)
  Just "tool_use" -> (StopToolUse, Nothing)
  Just reason | not (T.null reason) -> (StopError, Just ("Provider stopped with: " <> reason))
  _ -> (StopError, Nothing)

-- | 统一接口：推理等级换算成 Bedrock 的思考设置。按预算思考的 Claude 模型把思考放进输出上限。
streamBedrockSimple :: Model 'BedrockConverseStream -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamBedrockSimple model context options = streamBedrock model context (fmap (const extra) base')
  where
    simple = streamExtra options
    messages = transcriptMessages context
    fields = modelFields model
    base = buildBaseOptions model messages Nothing options
    toolChoice =
      ( \case
          ToolChoiceAuto -> ChoiceAuto
          ToolChoiceNone -> ChoiceNone
      )
        <$> seToolChoice simple
    plain = (emptyValue :: BedrockExtra) {beToolChoice = toolChoice}
    (base', extra) = case seReasoning simple of
      Nothing -> (base, plain)
      Just level
        | isAnthropicClaudeModel model && not (supportsAdaptiveThinking model) ->
            -- 调用方没有给输出上限时让辅助函数用模型的上限；不要当成 0，否则思考预算会占满整个上限。
            let (adjustedMax, adjustedBudget) = adjustMaxTokensForThinking (streamMaxTokens base) (mfMaxTokens fields) level (seThinkingBudgets simple)
                maxTokens = clampMaxTokensToContext (mfContextWindow fields) messages adjustedMax
                budget = min adjustedBudget (max 0 (maxTokens - 1024))
             in ( base {streamMaxTokens = Just maxTokens}
                , plain {beReasoning = Just level, beThinkingBudgets = Just (setBudget (clampReasoning level) budget (fromMaybe noBudgets (seThinkingBudgets simple)))}
                )
        | otherwise -> (base, plain {beReasoning = Just level, beThinkingBudgets = seThinkingBudgets simple})
    noBudgets = ThinkingBudgets Nothing Nothing Nothing Nothing
    setBudget level budget budgets = case level of
      TLMinimal -> budgets {budgetMinimal = Just budget}
      TLLow -> budgets {budgetLow = Just budget}
      TLMedium -> budgets {budgetMedium = Just budget}
      _ -> budgets {budgetHigh = Just budget}

