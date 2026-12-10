{-# LANGUAGE DataKinds #-}

-- OpenAI Responses API，对应上游 api/openai-responses.ts。
--
-- 请求是一次 POST <baseUrl>/responses，响应是 Responses 流事件组成的 SSE。上游经由 openai SDK
-- 发请求；这里直接发 HTTP，SDK 的网址、请求头、超时与错误消息的写法见
-- "Baize.Api.OpenAIResponses.Client"。上游不支持延迟响应，这里也不支持。
module Baize.Api.OpenAIResponses
  ( openAIResponsesApi
  , streamOpenAIResponses
  , streamOpenAIResponsesSimple
    -- * 共用的选项换算
  , reasoningEffortText
  , reasoningEffortFromLevel
  , mapReasoningEffort
  , reasoningSummaryText
  , serviceTierText
  , responsesToolChoiceValue
  , simpleToolChoice
  , simpleResponsesExtra
  , samplingThinkingLevel
  ) where

import Baize.Abort (Aborted (..), isAborted)
import Baize.Adapter
import Baize.Api (ApiKind (OpenAIResponses))
import Baize.Api.OpenAIResponses.Client
import Baize.Api.OpenAIResponses.Convert
import Baize.Api.OpenAIResponses.Stream
import Baize.Api.Shared.CopilotHeaders (buildCopilotDynamicHeaders, hasCopilotVisionInput)
import Baize.Api.Shared.OpenAIPromptCache (clampOpenAIPromptCacheKey)
import Baize.Compat (OpenAIResponsesCompat (..), PromptCacheKeyMode (..), SessionAffinityFormat (..))
import Baize.ConstrainedSampling (createGrammarToolInputProperties)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse (..))
import Baize.Headers (hasHeader)
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json (JsonValue, objectFromList)
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..), ThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.Response (succeed)
import Baize.SimpleOptions (buildBaseOptions, resolveSamplingParams)
import Baize.Thinking (clampThinkingLevel)
import Baize.Transcript (getDeclaredTools, resolveTranscript)
import Baize.Types
import Control.Exception (finally, throwIO)
import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | OpenAI Responses 的实现。
openAIResponsesApi :: ChatApi 'OpenAIResponses
openAIResponsesApi =
  ChatApi
    { chatStream = streamOpenAIResponses
    , chatStreamSimple = streamOpenAIResponsesSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 这些提供商的工具调用 id 带着 Responses 的条目 id，可以原样回放。
openAIToolCallProviders :: Set.Set Text
openAIToolCallProviders = Set.fromList ["openai", "openai-codex", "opencode"]

-- OpenAI Responses 拒绝小于 16 的 max_output_tokens（#6265）。
minOutputTokens :: Int
minOutputTokens = 16

chatGPTUsageUrl :: Text
chatGPTUsageUrl = "https://chatgpt.com/settings/usage"

chatGPTWorkspaceLimitHint :: Text
chatGPTWorkspaceLimitHint =
  "You've reached your ChatGPT workspace's usage limit. Ask your workspace admin to increase it at admin.openai.com → Workspace → Usage limits."

-- configuration_update 条目承载思考等级时，固定的 reasoning.effort。
configurationUpdateRequestEffort :: Text
configurationUpdateRequestEffort = "medium"

-- 选项换算

-- | 推理努力等级的线格式。
reasoningEffortText :: OpenAIReasoningEffort -> Text
reasoningEffortText = \case
  OpenAIEffortNone -> "none"
  OpenAIEffortMinimal -> "minimal"
  OpenAIEffortLow -> "low"
  OpenAIEffortMedium -> "medium"
  OpenAIEffortHigh -> "high"
  OpenAIEffortXhigh -> "xhigh"
  OpenAIEffortMax -> "max"

-- | 统一接口的思考等级对应的努力等级。
reasoningEffortFromLevel :: ThinkingLevel -> OpenAIReasoningEffort
reasoningEffortFromLevel = \case
  TLMinimal -> OpenAIEffortMinimal
  TLLow -> OpenAIEffortLow
  TLMedium -> OpenAIEffortMedium
  TLHigh -> OpenAIEffortHigh
  TLXhigh -> OpenAIEffortXhigh
  TLMax -> OpenAIEffortMax

-- 努力等级在思考等级映射里的键；none 不是思考等级。
effortLevel :: OpenAIReasoningEffort -> Maybe ModelThinkingLevel
effortLevel = \case
  OpenAIEffortNone -> Nothing
  OpenAIEffortMinimal -> Just (MTLLevel TLMinimal)
  OpenAIEffortLow -> Just (MTLLevel TLLow)
  OpenAIEffortMedium -> Just (MTLLevel TLMedium)
  OpenAIEffortHigh -> Just (MTLLevel TLHigh)
  OpenAIEffortXhigh -> Just (MTLLevel TLXhigh)
  OpenAIEffortMax -> Just (MTLLevel TLMax)

-- | 模型的思考等级映射给出的提供商值，没有映射（或映射为 null）时用努力等级本身，
-- 对应上游的 `model.thinkingLevelMap?.[effort] ?? effort`。
mapReasoningEffort :: Model api -> OpenAIReasoningEffort -> Text
mapReasoningEffort model effort =
  case effortLevel effort >>= \level -> mfThinkingLevelMap (modelFields model) >>= Map.lookup level of
    Just (Just value) -> value
    _ -> reasoningEffortText effort

-- | 推理摘要的线格式。
reasoningSummaryText :: ReasoningSummary -> Text
reasoningSummaryText = \case
  SummaryAuto -> "auto"
  SummaryDetailed -> "detailed"
  SummaryConcise -> "concise"

-- | 服务层级的线格式。
serviceTierText :: ServiceTier -> Text
serviceTierText = \case
  TierAuto -> "auto"
  TierDefault -> "default"
  TierFlex -> "flex"
  TierPriority -> "priority"
  TierScale -> "scale"
  TierFast -> "fast"

-- | Responses API 的 tool_choice。
responsesToolChoiceValue :: ResponsesToolChoice -> JsonValue
responsesToolChoiceValue = \case
  ResponseToolNone -> "none"
  ResponseToolAuto -> "auto"
  ResponseToolRequired -> "required"
  ResponseToolFunction name -> A.object [("type", "function"), ("name", A.String name)]
  ResponseToolOf kind name -> A.Object (objectFromList ([("type", A.String kind)] ++ [("name", A.String value) | Just value <- [name]]))

-- | 统一接口的工具选择。
simpleToolChoice :: ToolChoice -> ResponsesToolChoice
simpleToolChoice = \case
  ToolChoiceAuto -> ResponseToolAuto
  ToolChoiceNone -> ResponseToolNone

-- 兼容性设置

-- 补上默认值的兼容性设置，对应上游的 getCompat。
data Compat = Compat
  { cSupportsMidConvoSystemMessages :: Bool
  , cSessionAffinityFormat :: SessionAffinityFormat
  , cPromptCacheKeyMode :: PromptCacheKeyMode
  , cSupportsLongCacheRetention :: Bool
  , cSupportsStrictMode :: Bool
  , cSupportsOpenAIGrammarTools :: Bool
  , cSupportsAdditionalTools :: Bool
  , cSupportsToolSearch :: Bool
  , cSupportsExplicitPromptCacheMode :: Bool
  , cSupportsMaxOutputTokens :: Bool
  , cSupportsMidConvoEffort :: Bool
  }

getCompat :: Model 'OpenAIResponses -> Compat
getCompat model =
  Compat
    { cSupportsMidConvoSystemMessages = flag orSupportsMidConvoSystemMessages False
    , cSessionAffinityFormat = fromMaybe detectedAffinity (compat >>= orSessionAffinityFormat)
    , cPromptCacheKeyMode = fromMaybe PCKAuto (compat >>= orPromptCacheKeyMode)
    , cSupportsLongCacheRetention = flag orSupportsLongCacheRetention True
    , cSupportsStrictMode = flag orSupportsStrictMode False
    , cSupportsOpenAIGrammarTools = flag orSupportsOpenAIGrammarTools False
    , cSupportsAdditionalTools = flag orSupportsAdditionalTools False
    , cSupportsToolSearch = flag orSupportsToolSearch False
    , cSupportsExplicitPromptCacheMode = flag orSupportsExplicitPromptCacheMode False
    , cSupportsMaxOutputTokens = flag orSupportsMaxOutputTokens True
    , cSupportsMidConvoEffort = flag orSupportsMidConvoEffort False
    }
  where
    compat = modelCompat model
    flag field fallback = fromMaybe fallback (compat >>= field)
    detectedAffinity
      | modelProviderOf model == "openrouter" || "openrouter.ai" `T.isInfixOf` modelBaseUrlOf model = SAFOpenRouter
      | otherwise = SAFOpenAI

-- OpenAI 的 API 密钥以 sk- 开头；直接发给 OpenAI 的其他凭据是以 ChatGPT 登录的访问令牌。
isChatGPTSignIn :: Model 'OpenAIResponses -> Maybe Text -> Bool
isChatGPTSignIn model apiKey =
  modelProviderOf model == "openai"
    && modelBaseUrlOf model == "https://api.openai.com/v1"
    && maybe False (not . ("sk-" `T.isPrefixOf`)) apiKey

-- configuration_update 条目里发送的努力等级；Nothing 表示作为 reasoning.effort 发送。
getConfigurationUpdateEffort :: Model 'OpenAIResponses -> ApiStreamOptions 'OpenAIResponses -> Compat -> Maybe Text
getConfigurationUpdateEffort model options compat = do
  effort <- orReasoningEffort (streamExtra options)
  -- 以 ChatGPT 登录拒绝 configuration_update 条目。
  if not (cSupportsMidConvoEffort compat) || isChatGPTSignIn model (prApiKey (streamBase options))
    then Nothing
    else Just (mapReasoningEffort model effort)

-- 流式请求

-- | 以 OpenAI Responses 的完整选项流式请求。
streamOpenAIResponses :: Model 'OpenAIResponses -> TranscriptContext -> ApiStreamOptions 'OpenAIResponses -> IO (EventStream 'Pending)
streamOpenAIResponses model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let compat = getCompat model
        configurationUpdateEffort = getConfigurationUpdateEffort model options compat
        normalized = resolveTranscript (cSupportsMidConvoSystemMessages compat) context
        messages = transcriptMessages normalized
        errorPrefix = (if modelProviderOf model == "openai" then "OpenAI" else modelProviderOf model) <> " API error"
    forM_ configurationUpdateEffort $ \effort -> adjustSinkMessage sink (\m -> m {amProviderThinkingLevel = Just effort})
    rethrowWithMessage (withUsageLimitHint . formatSdkError (Just errorPrefix)) $ do
      apiKey <- getClientApiKey
      cacheRetention <- fromMaybe CacheShort <$> resolveCacheRetention (streamCacheRetention options) (prEnv base) (Just CacheShort)
      let cacheSessionId = if cacheRetention == CacheNone then Nothing else streamSessionId options
      grammarProperties <-
        either failWith pure (createGrammarToolInputProperties (getDeclaredTools messages) (cSupportsOpenAIGrammarTools compat))
      params <- buildParams model normalized options compat grammarProperties configurationUpdateEffort cacheRetention
      payload <- applyPayloadHook adapter params
      let identity = getIdentityHeaders (ClientIdentityTarget (modelProviderOf model) (modelBaseUrlOf model)) (prIdentity base)
          copilot
            | modelProviderOf model == "github-copilot" = buildCopilotDynamicHeaders messages (hasCopilotVisionInput messages)
            | otherwise = []
          affinity = case cacheSessionId of
            Nothing -> []
            Just sessionId -> case cSessionAffinityFormat compat of
              SAFOpenRouter -> [("x-session-id", sessionId)]
              SAFOpenAI -> [("session-id", sessionId), ("x-client-request-id", sessionId)]
              SAFNoSession -> [("x-client-request-id", sessionId)]
          headers =
            sdkHeaders
              [ Just (fromPairs [("authorization", "Bearer " <> apiKey), ("content-type", "application/json"), ("accept", "application/json")])
              , Just (fromPairs identity)
              , Just (fromPairs (modelHeadersOf model))
              , Just (fromPairs (copilot ++ affinity))
              , prHeaders base
              ]
          url = sdkUrl (modelBaseUrlOf model) "/responses" []
      response <- openSdkStream model base url headers payload
      output <- newResponsesOutput sink
      started <- startResponsesOutput output
      nextEvent <- sdkEventSource response
      let processOptions =
            defaultResponsesStreamOptions
              { rsOnProviderStreamEvent = (\observer event -> observer event (toAnyModel model)) <$> streamOnProviderStreamEvent options
              , rsServiceTier = fmap serviceTierText =<< orServiceTier (streamExtra options)
              , rsGrammarToolInputProperties = grammarProperties
              , rsApplyServiceTierPricing = Just (\tier -> applyServiceTierMultiplier (serviceTierMultiplier model tier))
              }
      processResponsesStream model processOptions output nextEvent `finally` responseClose response
      aborted <- isAborted (adapterSignal adapter)
      when aborted $ throwIO (Aborted Nothing)
      message <- responsesOutputMessage output
      case amStopReason message of
        StopPending -> failWith "OpenAI Responses stream ended without a stop reason"
        StopError -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
        StopAborted -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
        StopStop -> succeed started DoneStop
        StopLength -> succeed started DoneLength
        StopToolUse -> succeed started DoneToolUse
        StopDeferred -> succeed started DoneDeferred
  where
    base = streamBase options
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]
    getClientApiKey = case prApiKey base of
      Just key | not (T.null key) -> pure key
      _
        | hasHeader [prHeaders base] "authorization" || hasHeader [prHeaders base] "cf-aig-authorization" -> pure "unused"
        | otherwise -> failWith ("No API key for provider: " <> modelProviderOf model)
    -- 以 ChatGPT 登录时与其他应用共享订阅的用量上限；Business 计划的工作区管理员还设了每人的上限。
    withUsageLimitHint message
      | "subscription_sharing_usage_limit_exceeded" `T.isInfixOf` message = message <> "\nCheck your ChatGPT usage: " <> chatGPTUsageUrl
      | "subscription_sharing_workplace_individual_usage_limit_exceeded" `T.isInfixOf` message = message <> "\n" <> chatGPTWorkspaceLimitHint
      | otherwise = message

-- 服务层级的计价倍数。
serviceTierMultiplier :: Model 'OpenAIResponses -> Maybe Text -> Double
serviceTierMultiplier model = \case
  Just "flex" -> 0.5
  Just tier | tier `elem` ["priority", "fast"] -> if modelIdOf model == "gpt-5.5" then 2.5 else 2
  _ -> 1

buildParams ::
  Model 'OpenAIResponses ->
  TranscriptContext ->
  ApiStreamOptions 'OpenAIResponses ->
  Compat ->
  Map.Map Text Text ->
  Maybe Text ->
  CacheRetention ->
  IO JsonValue
buildParams model context options compat grammarProperties configurationUpdateEffort cacheRetention = do
  prompt <-
    either failWith pure $
      prepareResponsesPrompt
        (responsesTargetOf model)
        context
        openAIToolCallProviders
        defaultConvertOptions
          { convGrammarToolInputProperties = grammarProperties
          , convSupportsMidConvoSystemMessages = cSupportsMidConvoSystemMessages compat
          , convSupportsAdditionalTools = cSupportsAdditionalTools compat
          , convSupportsToolSearch = cSupportsToolSearch compat
          , convToolOptions =
              defaultToolsOptions
                { toolsSupportsStrictMode = cSupportsStrictMode compat
                , toolsSupportsGrammarTools = cSupportsOpenAIGrammarTools compat
                }
          , convConfigurationUpdateEffort = configurationUpdateEffort
          }
  let extra = streamExtra options
      fields = modelFields model
      sendPromptCacheKey = cacheRetention /= CacheNone && cPromptCacheKeyMode compat /= PCKDisabled
      -- 以 ChatGPT 登录拒绝这些请求字段。
      omitUnsupportedFields = isChatGPTSignIn model (prApiKey (streamBase options))
      promptCacheRetention =
        [ ("prompt_cache_retention", "24h")
        | not omitUnsupportedFields
        , cacheRetention == CacheLong
        , cSupportsLongCacheRetention compat
        , not (cSupportsExplicitPromptCacheMode compat)
        ]
      promptCacheOptions
        | omitUnsupportedFields || not (cSupportsExplicitPromptCacheMode compat) = []
        | cacheRetention == CacheNone = [("prompt_cache_options", A.object [("mode", "explicit")])]
        | cacheRetention == CacheLong && cSupportsLongCacheRetention compat = [("prompt_cache_options", A.object [("ttl", "30m")])]
        | otherwise = []
      requestedEffort = reasoningEffortText <$> orReasoningEffort extra
      -- 只要求摘要时用 medium。
      reasoningEffort = case (requestedEffort, orReasoningSummary extra) of
        (Just effort, _) -> Just effort
        (Nothing, Just (Just _)) -> Just "medium"
        _ -> Nothing
      summary = maybe "auto" reasoningSummaryText (orReasoningSummary extra >>= id)
      includeEncrypted = ("include", A.toJSON ["reasoning.encrypted_content" :: Text])
      reasoning
        | not (mfReasoning fields) = []
        | Just effort <- reasoningEffort =
            let mapped = maybe effort (mapReasoningEffort model) (orReasoningEffort extra)
                sent = maybe mapped (const configurationUpdateRequestEffort) configurationUpdateEffort
             in [("reasoning", A.object [("effort", A.String sent), ("summary", A.String summary)]), includeEncrypted]
        | modelProviderOf model /= "github-copilot" =
            case mfThinkingLevelMap fields >>= Map.lookup MTLOff of
              Just Nothing -> []
              Just (Just off) -> [("reasoning", A.object [("effort", A.String off)])]
              Nothing -> [("reasoning", A.object [("effort", "none")])]
        | otherwise = []
      xaiInclude = [includeEncrypted | mfReasoning fields, modelProviderOf model == "xai"]
      params =
        objectFromList . catMaybes $
          [ Just ("model", A.String (modelIdOf model))
          , Just ("input", A.toJSON (promptInput prompt))
          , Just ("stream", A.Bool True)
          , ("prompt_cache_key",) . A.String <$> (if sendPromptCacheKey then clampOpenAIPromptCacheKey (streamSessionId options) else Nothing)
          , Just ("store", A.Bool False)
          , case streamMaxTokens options of
              Just maxTokens
                | maxTokens /= 0
                , cSupportsMaxOutputTokens compat
                , not omitUnsupportedFields ->
                    Just ("max_output_tokens", A.toJSON (max maxTokens minOutputTokens))
              _ -> Nothing
          , if omitUnsupportedFields then Nothing else ("temperature",) . A.toJSON <$> streamTemperature options
          , ("service_tier",) . maybe A.Null (A.String . serviceTierText) <$> orServiceTier extra
          , if null (promptTools prompt) then Nothing else Just ("tools", A.toJSON (promptTools prompt))
          , ("tool_choice",) . responsesToolChoiceValue <$> orToolChoice extra
          ]
            ++ map Just (promptCacheRetention ++ promptCacheOptions ++ reasoning ++ xaiInclude)
      samplingLevel = samplingThinkingLevel reasoningEffort
      -- 放在最后，让模型与请求的采样参数覆盖同名的请求字段。
      sampling = fromMaybe KeyMap.empty (resolveSamplingParams model samplingLevel (streamSamplingParams options))
  pure (A.Object (KeyMap.union sampling params))

-- | 采样参数按哪个思考等级选取：请求的努力等级对应的等级，没有时为关闭，
-- 对应上游的 `reasoningEffort ?? "off"`。
samplingThinkingLevel :: Maybe Text -> ModelThinkingLevel
samplingThinkingLevel effort =
  fromMaybe MTLOff (effort >>= \value -> lookup value [(reasoningEffortText e, level) | e <- [minBound .. maxBound], Just level <- [effortLevel e]])

-- | 统一接口：思考等级钳制到模型支持的等级，关闭时不发努力等级。
streamOpenAIResponsesSimple :: Model 'OpenAIResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamOpenAIResponsesSimple model context options =
  streamOpenAIResponses
    model
    context
    (buildBaseOptions model (transcriptMessages context) (prApiKey (streamBase options)) options) {streamExtra = simpleResponsesExtra model (streamExtra options)}

-- | 统一接口的专属部分换算成 Responses 的专属选项：工具选择原样换算，思考等级钳制到模型
-- 支持的等级，关闭时不发努力等级。
simpleResponsesExtra :: Model api -> SimpleExtra -> OpenAIResponsesExtra
simpleResponsesExtra model simple =
  OpenAIResponsesExtra
    { orToolChoice = simpleToolChoice <$> seToolChoice simple
    , orReasoningEffort = case clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) . MTLLevel <$> seReasoning simple of
        Just (MTLLevel level) -> Just (reasoningEffortFromLevel level)
        _ -> Nothing
    , orReasoningSummary = Nothing
    , orServiceTier = Nothing
    }
  where
    fields = modelFields model
