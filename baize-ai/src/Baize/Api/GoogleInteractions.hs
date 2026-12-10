{-# LANGUAGE DataKinds #-}

-- Google AI Ultra 计划上的 Interactions API，对应上游 api/google-interactions.ts。
--
-- POST <baseUrl>/interactions:createPerUserQuota，OAuth 访问令牌在 Authorization 请求头里（由提供商的认证设置）。
-- 只用无状态的方式：每次请求都发 store: false 与以类型化步骤表示的完整对话（user_input、thought、
-- function_call、function_result、model_output）。响应是步骤事件（step.start、step.delta、step.stop）
-- 组成的 SSE 流，以 interaction.completed 结束。
module Baize.Api.GoogleInteractions
  ( googleInteractionsApi
  , streamGoogleInteractions
  , streamGoogleInteractionsSimple
  , buildInteractionRequest
  ) where

import Baize.Abort
import Baize.Adapter
import Baize.Api (ApiKind (GoogleInteractions))
import Baize.Api.Google.GenerateContent (failedStream)
import Baize.Api.Google.InteractionsErrors
import Baize.Api.Google.Shared (resolveGoogleThinkingLevel, resolvedThinkingLevel, retryOnStatus)
import Baize.Cost (withCalculatedCost)
import Baize.Errors (ProviderFailure (..), failWith)
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.Fetch (HttpResponse (..))
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (openStreaming)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json
import Baize.ModelSchema (ModelThinkingLevel (..), thinkingLevelText)
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.ProviderRetry (RetryConfig (..))
import Baize.Response
import Baize.SimpleOptions (buildBaseOptions)
import Baize.StreamingJson
import Baize.Text (getSystemMessageText, sanitizeSurrogates)
import Baize.Thinking (clampThinkingLevel)
import Baize.Time (nowMillis)
import Baize.Transcript (collapseSystemMessages, getCurrentTools, getInitialSystemMessage, withoutInitialSystemMessage)
import Baize.TransformMessages (transformMessages)
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception
import Control.Monad (forM_, unless, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | Google Interactions 的实现。
googleInteractionsApi :: ChatApi 'GoogleInteractions
googleInteractionsApi =
  ChatApi
    { chatStream = streamGoogleInteractions
    , chatStreamSimple = streamGoogleInteractionsSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- | 以 Google Interactions 的完整选项流式请求。
streamGoogleInteractions :: Model 'GoogleInteractions -> TranscriptContext -> ApiStreamOptions 'GoogleInteractions -> IO (EventStream 'Pending)
streamGoogleInteractions model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let hasAuthorization = any ((== "authorization") . T.toLower . fst) (maybe [] providerHeaderEntries (prHeaders base))
    unless hasAuthorization $ failWith ("No credentials for provider: " <> modelProviderOf model)
    let url = trimTrailingSlashes (modelBaseUrlOf model) <> "/interactions:createPerUserQuota"
    timestamp <- nowMillis
    payload <- applyPayloadHook adapter (buildInteractionRequest model context (streamMaxTokens options) (streamExtra options) timestamp)
    -- 与上游一致：身份请求头 < 默认请求头 < 选项的请求头；模型的请求头不参与。
    let headers =
          fromMaybe [] . providerHeadersToRecord $
            [ Just (fromPairs (getIdentityHeaders (ClientIdentityTarget (modelProviderOf model) (modelBaseUrlOf model)) (prIdentity base)))
            , Just (fromPairs [("accept", "text/event-stream"), ("content-type", "application/json")])
            , prHeaders base
            ]
        body = BL.toStrict (A.encode payload)
    httpResponse <- requestInteraction model base (adapterSignal adapter) url headers body
    response <- startResponse sink
    state <- newConverterState
    let onEvent _ value = do
          observeProviderEvent options (toAnyModel model) value
          forM_ (jsonValueObject value) (handleEvent model response state)
          -- interaction.completed 之后不再读：Google 随后只发 [DONE]。
          not . isJust <$> readIORef (csStatus state)
    forEachSseJson httpResponse onEvent `finally` responseClose httpResponse
    aborted <- isAborted (adapterSignal adapter)
    when aborted (throwIO (Aborted Nothing))
    -- 在 interaction.completed 之前关闭的流是被打断的一轮，不是一个短的回答。
    status <- readIORef (csStatus state) >>= maybe (failWith "Google stream ended before interaction.completed") pure
    adjustResponse response (\m -> m {amRawStopReason = Just status})
    case status of
      "completed" -> succeed response DoneStop
      "requires_action" -> succeed response DoneToolUse
      "incomplete" -> succeed response DoneLength
      _ -> failWith ("Interaction ended with status " <> status)
  where
    base = streamBase options
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]

-- | 统一接口：推理等级钳制到模型支持的等级（Gemini 4 不能关闭思考，钳制选最接近的等级）。
streamGoogleInteractionsSimple :: Model 'GoogleInteractions -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamGoogleInteractionsSimple model context options =
  case clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) (maybe MTLOff MTLLevel (seReasoning simple)) of
    MTLOff -> streamGoogleInteractions model context (withExtra Nothing)
    MTLLevel level -> case resolveGoogleThinkingLevel model level of
      Left message -> failedStream model options message
      Right resolved -> streamGoogleInteractions model context (withExtra (Just (resolvedThinkingLevel resolved)))
  where
    fields = modelFields model
    simple = streamExtra options
    withExtra thinkingLevel =
      (buildBaseOptions model (transcriptMessages context) Nothing options)
        { streamExtra =
            GoogleInteractionsExtra
              { giToolChoice = (\case ToolChoiceAuto -> GoogleAuto; ToolChoiceNone -> GoogleNone) <$> seToolChoice simple
              , giThinkingLevel = thinkingLevel
              }
        }

-- 发出请求：每次尝试只给等待响应头的时间设超时，错误响应先分类，不能重试的立即失败。
requestInteraction :: Model 'GoogleInteractions -> ProviderRequestOptions -> AbortSignal -> Text -> [(Text, Text)] -> B.ByteString -> IO HttpResponse
requestInteraction model base callerSignal url headers body =
  retryOnStatus config attempt `catch` \(e :: HttpStatusError) -> failWith (statusMessage e)
  where
    config =
      RetryConfig
        { retryMaxRetries = fromMaybe 0 (prMaxRetries base)
        , retryMaxDelayMs = prMaxRetryDelayMs base
        , retrySignal = callerSignal
        , retryNoRetryStatuses = []
        , retryOnErrorResponse = \_ -> pure ()
        }
    attempt =
      withHeaderTimeout (prTimeoutMs base) callerSignal (\signal -> openStreaming "google-interactions" model base signal "POST" url headers body)
        `catch` \(e :: HttpStatusError) -> do
          let classified = classifyGoogleInteractionsError (httpErrorStatus e) (httpErrorHeaders e) (httpErrorBody e) (modelIdOf model)
              statusPrefix = T.pack (show (httpErrorStatus e))
          if gieFinal classified
            then failWith (gieMessage classified)
            else -- 留给重试的失败：响应体换成分类后的消息（去掉开头的状态码），重试照旧看状态与响应头。
              throwIO e {httpErrorBody = T.strip (fromMaybe (gieMessage classified) (T.stripPrefix statusPrefix (gieMessage classified)))}
    statusMessage e = T.unwords (filter (not . T.null) [T.pack (show (httpErrorStatus e)), httpErrorBody e])

-- 超时只覆盖等待响应头，与其他 API 一样：一轮可以流式输出许多分钟，响应体里的停顿交给 HTTP
-- 客户端的空闲超时。调用方的信号一直挂着，所以取消仍然能停下流；响应关闭时解除挂接。
withHeaderTimeout :: Maybe Int -> AbortSignal -> (AbortSignal -> IO HttpResponse) -> IO HttpResponse
withHeaderTimeout timeoutMs callerSignal action = case timeoutMs of
  Just ms | ms > 0 -> do
    controller <- newAbortController
    unlink <- onAbort callerSignal (controllerAbortWith controller)
    let timer = do
          threadDelay (ms * 1000)
          controllerAbortWith controller (toException (ProviderFailure ("Google response headers timed out after " <> T.pack (show ms) <> "ms")))
    response <- withAsync timer (\_ -> action (controllerSignal controller)) `onException` unlink
    pure response {responseClose = responseClose response >> unlink}
  _ -> action callerSignal

-- | Interactions 的请求体。参数依次是模型、上下文、输出上限、专属选项与合成工具结果的时间戳。
buildInteractionRequest :: Model 'GoogleInteractions -> TranscriptContext -> Maybe Int -> GoogleInteractionsExtra -> Int -> JsonValue
buildInteractionRequest model context maxTokens extra timestamp =
  A.Object . objectFromList . catMaybes $
    [ Just ("model", A.String (modelIdOf model))
    , Just ("store", A.Bool False)
    , Just ("stream", A.Bool True)
    , if T.null systemInstruction then Nothing else Just ("system_instruction", A.String (sanitizeSurrogates systemInstruction))
    , if null tools then Nothing else Just ("tools", A.toJSON (map toolValue tools))
    , if null generationConfig then Nothing else Just ("generation_config", A.Object (objectFromList generationConfig))
    , Just ("input", A.toJSON (map stepValue (convertMessages model normalized timestamp)))
    ]
  where
    normalized = collapseSystemMessages context
    messages = transcriptMessages normalized
    systemInstruction = maybe "" getSystemMessageText (getInitialSystemMessage messages)
    tools = getCurrentTools messages
    generationConfig =
      concat
        [ maybe [] (\level -> [("thinking_level", A.String (thinkingLevelText level)), ("thinking_summaries", A.String "auto")]) (giThinkingLevel extra)
        , maybe [] (\tokens -> [("max_output_tokens", A.toJSON tokens)]) maxTokens
        , case giToolChoice extra of
            Just choice | not (null tools) -> [("tool_choice", A.String (toolChoiceText choice))]
            _ -> []
        ]
    toolChoiceText = \case
      GoogleAuto -> "auto"
      GoogleNone -> "none"
      GoogleAny -> "any"
    toolValue tool =
      A.object
        [ ("type", A.String "function")
        , ("name", A.String (toolName tool))
        , ("description", A.String (toolDescription tool))
        , ("parameters", A.Object (toolParameters tool))
        ]

-- 一个对话步骤。
data Step
  = UserInput [JsonValue]
  | Thought (Maybe Text) (Maybe Text)
  -- ^ 签名与思考摘要。
  | ModelOutput [Text]
  | FunctionCall !Text !Text !JsonObject
  | FunctionResult !Text !Text !JsonValue !Bool

stepValue :: Step -> JsonValue
stepValue = \case
  UserInput content -> A.object [("type", A.String "user_input"), ("content", A.toJSON content)]
  Thought signature summary ->
    A.Object . objectFromList . catMaybes $
      [ Just ("type", A.String "thought")
      , ("signature",) . A.String <$> signature
      , (\text -> ("summary", A.toJSON [textValue text])) <$> summary
      ]
  ModelOutput texts -> A.object [("type", A.String "model_output"), ("content", A.toJSON (map textValue texts))]
  FunctionCall identifier name arguments ->
    A.object [("type", A.String "function_call"), ("id", A.String identifier), ("name", A.String name), ("arguments", A.Object arguments)]
  FunctionResult callId name result isError ->
    A.Object . objectFromList $
      [("type", A.String "function_result"), ("call_id", A.String callId), ("name", A.String name), ("result", result)]
        ++ [("is_error", A.Bool True) | isError]

textValue :: Text -> JsonValue
textValue text = A.object [("type", A.String "text"), ("text", A.String (sanitizeSurrogates text))]

contentBlockValue :: UserContentBlock -> JsonValue
contentBlockValue = \case
  UText block -> textValue (txText block)
  UImage image -> A.object [("type", A.String "image"), ("mime_type", A.String (icMimeType image)), ("data", A.String (icData image))]

-- Google 为回放模型没有签名的函数调用规定的签名值。
skipThoughtSignature :: Text
skipThoughtSignature = "skip_thought_signature_validator"

-- 把转录转换成步骤。带签名的思考步骤只对同一模型保留（transformMessages 已丢掉其他模型的思考与签名）。
convertMessages :: Model 'GoogleInteractions -> TranscriptContext -> Int -> [Step]
convertMessages model context timestamp = reverse (foldl' step [] messages)
  where
    messages =
      transformMessages
        (modelInputOf model)
        (modelProviderOf model)
        (modelApiText model)
        (modelIdOf model)
        Nothing
        timestamp
        (withoutInitialSystemMessage (transcriptMessages context))
    step acc = \case
      MUser message -> case umContent message of
        UserText text -> UserInput [textValue text] : acc
        UserBlocks [] -> acc
        UserBlocks blocks -> UserInput (map contentBlockValue blocks) : acc
      MAssistant message -> snd (foldl' assistantStep (False, acc) (amContent message))
      MToolResult message ->
        let images = [UImage image | UImage image <- trContent message]
            text = T.intercalate "\n" [txText block | UText block <- trContent message]
            result
              | null images = A.String (sanitizeSurrogates text)
              | otherwise = A.toJSON ([textValue text | not (T.null text)] ++ map contentBlockValue images)
         in FunctionResult (trToolCallId message) (trToolName message) result (trIsError message) : acc
      _ -> acc
    assistantStep (signed, acc) = \case
      AThinking block ->
        let signature = case thSignature block of
              Just value | not (T.null value) -> Just value
              _ -> Nothing
            summary = if T.null (T.strip (thText block)) then Nothing else Just (thText block)
         in (signed || isJust signature, Thought signature summary : acc)
      AText block
        | T.null (txText block) -> (signed, acc)
        | otherwise -> case acc of
            ModelOutput texts : rest -> (signed, ModelOutput (texts ++ [txText block]) : rest)
            _ -> (signed, ModelOutput [txText block] : acc)
      -- Gemini 拒绝本轮里前面没有带签名思考步骤的函数调用，例如工具循环中途换了模型之后。
      -- Google 的哨兵值跳过这项检查。
      AToolCall call ->
        let call' = FunctionCall (tcId call) (tcName call) (tcArguments call)
         in if signed then (True, call' : acc) else (True, call' : Thought (Just skipThoughtSignature) Nothing : acc)

-- 流事件转换的状态。
data ConverterState = ConverterState
  { csBlocks :: IORef (IntMap.IntMap Int)
  -- ^ 线上的步骤下标到内容下标。
  , csArguments :: IORef (IntMap.IntMap ToolCallArgumentsStream)
  , csStatus :: IORef (Maybe Text)
  -- ^ interaction.completed 给出的最终状态。
  }

newConverterState :: IO ConverterState
newConverterState = ConverterState <$> newIORef IntMap.empty <*> newIORef IntMap.empty <*> newIORef Nothing

-- 处理一个线上事件。服务端工具步骤（代码执行、网址上下文、搜索）暂不发送也不显示。
handleEvent :: Model 'GoogleInteractions -> Response -> ConverterState -> JsonObject -> IO ()
handleEvent model response state event = case jsonLookup "event_type" event >>= jsonText of
  Just "step.start" -> forM_ stepIndex $ \index -> forM_ (jsonLookup "step" event >>= jsonValueObject) $ \stepObject ->
    case jsonLookup "type" stepObject >>= jsonText of
      Just "thought" -> do
        let signature = case jsonLookup "signature" stepObject >>= jsonText of
              Just value | not (T.null value) -> Just value
              _ -> Nothing
        openThinking response (ThinkingContent "" signature False) >>= register index
      Just "model_output" -> openText response "" >>= register index
      Just "function_call" -> do
        let field name = fromMaybe "" (jsonLookup name stepObject >>= jsonText)
        contentIndex <- openToolCall response (ToolCall (field "id") (field "name") mempty Nothing Nothing Nothing)
        register index contentIndex
        modifyIORef' (csArguments state) (IntMap.insert index newToolCallArguments)
      _ -> pure ()
  Just "step.delta" -> forM_ stepIndex $ \index -> withBlock index $ \contentIndex block ->
    forM_ (jsonLookup "delta" event >>= jsonValueObject) $ \delta -> do
      let text name = jsonLookup name delta >>= jsonText
      case (jsonLookup "type" delta >>= jsonText, block) of
        (Just "text", AText _) -> () <$ appendText response contentIndex (fromMaybe "" (text "text"))
        (Just "thought_summary", AThinking _) -> do
          let summary = case jsonLookup "content" delta >>= jsonValueObject of
                Just content | jsonLookup "type" content == Just (A.String "text") -> fromMaybe "" (jsonLookup "text" content >>= jsonText)
                _ -> ""
          unless (T.null summary) (() <$ appendThinking response contentIndex summary)
        (Just "thought_signature", AThinking _) -> () <$ appendThinkingSignature response contentIndex (fromMaybe "" (text "signature"))
        (Just "arguments_delta", AToolCall _) -> do
          streams <- readIORef (csArguments state)
          case (IntMap.lookup index streams, text "arguments") of
            (Just argumentsStream, Just chunk) | not (T.null chunk) -> do
              let (partial, argumentsStream') = appendArguments chunk argumentsStream
              modifyIORef' (csArguments state) (IntMap.insert index argumentsStream')
              () <$ appendToolArguments response contentIndex chunk partial
            _ -> pure ()
        _ -> pure ()
  Just "step.stop" -> forM_ stepIndex $ \index -> withBlock index $ \contentIndex block -> do
    modifyIORef' (csBlocks state) (IntMap.delete index)
    case block of
      AText _ -> () <$ closeText response contentIndex
      AThinking _ -> () <$ closeThinking response contentIndex
      AToolCall _ -> do
        streams <- readIORef (csArguments state)
        modifyIORef' (csArguments state) (IntMap.delete index)
        () <$ closeToolCall response contentIndex (maybe (parseToolCallArguments Nothing) finishArguments (IntMap.lookup index streams))
  Just "interaction.completed" -> forM_ (jsonLookup "interaction" event >>= jsonValueObject) $ \interaction -> do
    forM_ (jsonLookup "id" interaction >>= jsonText) $ \identifier ->
      adjustResponse response $ \m -> case amResponseId m of
        Just existing | not (T.null existing) -> m
        _ -> m {amResponseId = Just identifier}
    forM_ (jsonLookup "usage" interaction >>= jsonValueObject) $ \usage -> do
      let count name = fromMaybe 0 (jsonLookup name usage >>= jsonInt)
          cached = count "total_cached_tokens"
          thought = count "total_thought_tokens"
          converted =
            zeroUsage
              { usageInput = count "total_input_tokens" - cached
              , usageOutput = count "total_output_tokens" + thought
              , usageCacheRead = cached
              , usageReasoning = Just thought
              , usageTotalTokens = count "total_tokens"
              }
      adjustResponse response (\m -> m {amUsage = withCalculatedCost model converted})
    forM_ (jsonLookup "status" interaction >>= jsonText) (writeIORef (csStatus state) . Just)
  Just "error" ->
    failWith (fromMaybe "Google stream error" (jsonLookup "error" event >>= jsonValueObject >>= jsonLookup "message" >>= jsonText))
  _ -> pure ()
  where
    stepIndex = jsonLookup "index" event >>= jsonInt
    register index contentIndex = modifyIORef' (csBlocks state) (IntMap.insert index contentIndex)
    -- 已开始的步骤对应的内容块。
    withBlock index k = do
      blocks <- readIORef (csBlocks state)
      forM_ (IntMap.lookup index blocks) $ \contentIndex -> do
        message <- currentMessage response
        case drop contentIndex (amContent message) of
          (block : _) -> k contentIndex block
          [] -> pure ()
