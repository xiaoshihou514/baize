{-# LANGUAGE DataKinds #-}

-- Azure OpenAI Responses API，对应上游 api/azure-openai-responses.ts。
--
-- 与 OpenAI Responses 的差别：端点按请求解析（见 "Baize.Api.AzureOpenAIResponses.Config"），
-- 请求体的 model 是部署名，网址带 ?api-version，认证用 api-key 请求头（上游的 AzureOpenAI SDK
-- 客户端这样发送），没有服务层级、会话亲和请求头与 configuration_update。
module Baize.Api.AzureOpenAIResponses
  ( azureOpenAIResponsesApi
  , streamAzureOpenAIResponses
  , streamAzureOpenAIResponsesSimple
  ) where

import Baize.Abort (Aborted (..), isAborted)
import Baize.Adapter
import Baize.Api (ApiKind (AzureOpenAIResponses))
import Baize.Api.AzureOpenAIResponses.Config
import Baize.Api.OpenAIResponses
  ( mapReasoningEffort
  , reasoningEffortText
  , reasoningSummaryText
  , responsesToolChoiceValue
  , samplingThinkingLevel
  , simpleResponsesExtra
  )
import Baize.Api.OpenAIResponses.Client
import Baize.Api.OpenAIResponses.Convert
import Baize.Api.OpenAIResponses.Stream
import Baize.Api.Shared.OpenAIPromptCache (clampOpenAIPromptCacheKey)
import Baize.Compat (OpenAIResponsesCompat (..), PromptCacheKeyMode (..))
import Baize.ConstrainedSampling (createGrammarToolInputProperties)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse (..))
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json (JsonValue, objectFromList)
import Baize.ModelSchema (ModelThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.Response (succeed)
import Baize.SimpleOptions (buildBaseOptions, resolveSamplingParams)
import Baize.Transcript (getDeclaredTools, resolveTranscript)
import Baize.Types
import Control.Exception (finally, throwIO)
import Control.Monad (when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Azure OpenAI Responses 的实现。
azureOpenAIResponsesApi :: ChatApi 'AzureOpenAIResponses
azureOpenAIResponsesApi =
  ChatApi
    { chatStream = streamAzureOpenAIResponses
    , chatStreamSimple = streamAzureOpenAIResponsesSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 这些提供商的工具调用 id 带着 Responses 的条目 id，可以原样回放。
azureToolCallProviders :: Set.Set Text
azureToolCallProviders = Set.fromList ["openai", "openai-codex", "opencode", "azure"]

-- Responses API 拒绝小于 16 的 max_output_tokens（#6265）。
minOutputTokens :: Int
minOutputTokens = 16

-- | 以 Azure OpenAI Responses 的完整选项流式请求。
streamAzureOpenAIResponses :: Model 'AzureOpenAIResponses -> TranscriptContext -> ApiStreamOptions 'AzureOpenAIResponses -> IO (EventStream 'Pending)
streamAzureOpenAIResponses model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let extra = streamExtra options
        normalized = resolveTranscript (flag orSupportsMidConvoSystemMessages False) context
        messages = transcriptMessages normalized
    deploymentName <- resolveDeploymentName (modelIdOf model) (azDeploymentName extra) (prEnv base)
    rethrowWithMessage (formatSdkError (Just "Azure OpenAI API error")) $ do
      apiKey <- case prApiKey base of
        Just key | not (T.null key) -> pure key
        _ -> failWith ("No API key for provider: " <> modelProviderOf model)
      config <- resolveAzureConfig (modelBaseUrlOf model) (azBaseUrl extra) (azResourceName extra) (azApiVersion extra) (prEnv base)
      grammarProperties <-
        either failWith pure (createGrammarToolInputProperties (getDeclaredTools messages) (flag orSupportsOpenAIGrammarTools False))
      params <- buildParams model normalized options deploymentName grammarProperties
      payload <- applyPayloadHook adapter params
      let identity = getIdentityHeaders (ClientIdentityTarget (modelProviderOf model) (modelBaseUrlOf model)) (prIdentity base)
          headers =
            sdkHeaders
              [ Just (fromPairs [("api-key", apiKey), ("content-type", "application/json"), ("accept", "application/json")])
              , Just (fromPairs identity)
              , Just (fromPairs (modelHeadersOf model))
              , prHeaders base
              ]
          url = sdkUrl (azureBaseUrl config) "/responses" [("api-version", azureApiVersion config)]
      response <- openSdkStream model base url headers payload
      output <- newResponsesOutput sink
      started <- startResponsesOutput output
      nextEvent <- sdkEventSource response
      let processOptions =
            defaultResponsesStreamOptions
              { rsOnProviderStreamEvent = (\observer event -> observer event (toAnyModel model)) <$> streamOnProviderStreamEvent options
              , rsGrammarToolInputProperties = grammarProperties
              }
      processResponsesStream model processOptions output nextEvent `finally` responseClose response
      aborted <- isAborted (adapterSignal adapter)
      when aborted $ throwIO (Aborted Nothing)
      message <- responsesOutputMessage output
      case amStopReason message of
        StopPending -> failWith "Azure OpenAI Responses stream ended without a stop reason"
        StopError -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
        StopAborted -> failWith (fromMaybe "An unknown error occurred" (amErrorMessage message))
        StopStop -> succeed started DoneStop
        StopLength -> succeed started DoneLength
        StopToolUse -> succeed started DoneToolUse
        StopDeferred -> succeed started DoneDeferred
  where
    base = streamBase options
    flag field fallback = fromMaybe fallback (modelCompat model >>= field)
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]

buildParams ::
  Model 'AzureOpenAIResponses ->
  TranscriptContext ->
  ApiStreamOptions 'AzureOpenAIResponses ->
  Text ->
  Map.Map Text Text ->
  IO JsonValue
buildParams model context options deploymentName grammarProperties = do
  prompt <-
    either failWith pure $
      prepareResponsesPrompt
        (responsesTargetOf model)
        context
        azureToolCallProviders
        defaultConvertOptions
          { convGrammarToolInputProperties = grammarProperties
          , convSupportsMidConvoSystemMessages = flag orSupportsMidConvoSystemMessages False
          , convSupportsAdditionalTools = flag orSupportsAdditionalTools False
          , convSupportsToolSearch = flag orSupportsToolSearch False
          , convToolOptions =
              defaultToolsOptions
                { toolsSupportsStrictMode = flag orSupportsStrictMode True
                , toolsSupportsGrammarTools = flag orSupportsOpenAIGrammarTools False
                }
          }
  let extra = azResponses (streamExtra options)
      fields = modelFields model
      promptCacheKey
        | (modelCompat model >>= orPromptCacheKeyMode) == Just PCKDisabled = Nothing
        | otherwise = clampOpenAIPromptCacheKey (streamSessionId options)
      reasoningEffort = case (orReasoningEffort extra, orReasoningSummary extra) of
        (Just effort, _) -> Just (reasoningEffortText effort)
        (Nothing, Just (Just _)) -> Just "medium"
        _ -> Nothing
      summary = maybe "auto" reasoningSummaryText (orReasoningSummary extra >>= id)
      reasoning
        | not (mfReasoning fields) = []
        | Just effort <- reasoningEffort =
            [ ("reasoning", A.object [("effort", A.String (maybe effort (mapReasoningEffort model) (orReasoningEffort extra))), ("summary", A.String summary)])
            , ("include", A.toJSON ["reasoning.encrypted_content" :: Text])
            ]
        | otherwise = case mfThinkingLevelMap fields >>= Map.lookup MTLOff of
            Just Nothing -> []
            Just (Just off) -> [("reasoning", A.object [("effort", A.String off)])]
            Nothing -> [("reasoning", A.object [("effort", "none")])]
      params =
        objectFromList . catMaybes $
          [ Just ("model", A.String deploymentName)
          , Just ("input", A.toJSON (promptInput prompt))
          , Just ("stream", A.Bool True)
          , ("prompt_cache_key",) . A.String <$> promptCacheKey
          , Just ("store", A.Bool False)
          , case streamMaxTokens options of
              Just maxTokens | maxTokens /= 0 -> Just ("max_output_tokens", A.toJSON (max maxTokens minOutputTokens))
              _ -> Nothing
          , ("temperature",) . A.toJSON <$> streamTemperature options
          , if null (promptTools prompt) then Nothing else Just ("tools", A.toJSON (promptTools prompt))
          , ("tool_choice",) . responsesToolChoiceValue <$> orToolChoice extra
          ]
            ++ map Just reasoning
      samplingLevel = samplingThinkingLevel reasoningEffort
      -- 放在最后，让模型与请求的采样参数覆盖同名的请求字段。
      sampling = fromMaybe KeyMap.empty (resolveSamplingParams model samplingLevel (streamSamplingParams options))
  pure (A.Object (KeyMap.union sampling params))
  where
    flag field fallback = fromMaybe fallback (modelCompat model >>= field)

-- | 统一接口：工具选择与思考等级的换算同 OpenAI Responses。
streamAzureOpenAIResponsesSimple :: Model 'AzureOpenAIResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamAzureOpenAIResponsesSimple model context options =
  streamAzureOpenAIResponses
    model
    context
    (buildBaseOptions model (transcriptMessages context) (prApiKey (streamBase options)) options)
      { streamExtra =
          AzureOpenAIResponsesExtra
            { azResponses = simpleResponsesExtra model (streamExtra options)
            , azApiVersion = Nothing
            , azResourceName = Nothing
            , azBaseUrl = Nothing
            , azDeploymentName = Nothing
            }
      }
