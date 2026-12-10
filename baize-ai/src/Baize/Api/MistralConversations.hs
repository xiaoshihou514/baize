{-# LANGUAGE DataKinds #-}

-- mistral-conversations API，对应上游 api/mistral-conversations.ts。
--
-- 直接向 Mistral 原生的 Chat Completions 端点（<baseUrl>/v1/chat/completions）发 POST，读 SSE。
-- 请求体的组装与线格式改写在 "Baize.Api.Mistral.Payload"，事件的归一化在 "Baize.Api.Mistral.Stream"，
-- 工具调用 id 的改写在 "Baize.Api.Mistral.ToolCallId"。这里负责传输：请求头、只覆盖等待响应头的超时、
-- HTTP 错误的格式，以及统一接口的选项换算。上游不在适配器里重试；可重试的错误由调用方按
-- 『Baize.Retry.isRetryableAssistantError』判断（例如 finish_reason 为 error，#10487）。
module Baize.Api.MistralConversations
  ( mistralConversationsApi
  , streamMistral
  , streamMistralSimple
  , mistralChatUrl
  , formatMistralHttpError
  ) where

import Baize.Abort
import Baize.Adapter
import Baize.Api (ApiKind (MistralConversations))
import Baize.Api.Mistral.Payload (buildChatPayload, reasoningEffortFromText, toMistralWirePayload)
import Baize.Api.Mistral.Stream (StopOutcome (..), consumeChatStream)
import Baize.Api.Mistral.ToolCallId (mistralToolCallIdNormalizer)
import Baize.Compat (MistralConversationsCompat (..))
import Baize.ErrorBody (truncateErrorText)
import Baize.Errors (failWith)
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.Fetch (HttpResponse (..))
import Baize.Http.Status (HttpStatusError (..))
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.Response (startResponse, succeed)
import Baize.SimpleOptions (buildBaseOptions)
import Baize.Thinking (clampThinkingLevel)
import Baize.Time (nowMillis)
import Baize.Transcript (resolveTranscript)
import Baize.TransformMessages (transformMessages)
import Baize.Types
import Control.Exception
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | mistral-conversations 的实现。
mistralConversationsApi :: ChatApi 'MistralConversations
mistralConversationsApi =
  ChatApi
    { chatStream = streamMistral
    , chatStreamSimple = streamMistralSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 等待响应头的默认超时，毫秒。
defaultHeaderTimeoutMs :: Int
defaultHeaderTimeoutMs = 60_000

-- 错误消息里响应体的最大长度。
maxMistralErrorBodyChars :: Int
maxMistralErrorBodyChars = 4000

-- | 以 Mistral 的完整选项流式请求。
streamMistral :: Model 'MistralConversations -> TranscriptContext -> ApiStreamOptions 'MistralConversations -> IO (EventStream 'Pending)
streamMistral model context options = do
  let compat = modelCompat model
      resolved = resolveTranscript (fromMaybe False (compat >>= mcSupportsMidConvoSystemMessages)) context
  runAdapter model (streamBase options) Nothing $ \adapter sink -> do
    apiKey <- requireApiKey adapter
    now <- nowMillis
    let messages = transcriptMessages resolved
        api = modelApiText model
        normalizeId = mistralToolCallIdNormalizer (modelProviderOf model) api (modelIdOf model) messages
        transformed = transformMessages (modelInputOf model) (modelProviderOf model) api (modelIdOf model) (Just normalizeId) now messages
    payload <- either failWith pure (buildChatPayload model messages transformed options)
    payload' <- applyPayloadHook adapter payload
    let headers = buildHeaders adapter (mistralDefaultHeaders model apiKey options)
        callerSignal = adapterSignal adapter
    -- 请求自己的信号：调用方的取消贯穿整个请求，等待响应头的超时只在发出请求到响应头到达之间有效。
    -- 长的流（例如长时间的思考）不能被固定的期限截断；响应体停滞交给 HTTP 客户端的空闲超时（#10609）。
    requestController <- newAbortController
    bracket (onAbort callerSignal (controllerAbortWith requestController)) id $ \_ -> do
      let requestAdapter = adapter {adapterSignal = controllerSignal requestController}
          timeoutMs = fromMaybe defaultHeaderTimeoutMs (prTimeoutMs (streamBase options))
      response <- withHeaderTimeout callerSignal requestController timeoutMs $
        postStreaming requestAdapter "mistral-conversations" (mistralChatUrl (modelBaseUrlOf model)) headers (toMistralWirePayload payload')
          `catch` \(statusError :: HttpStatusError) -> failWith (formatMistralHttpError statusError)
      started <- startResponse sink
      outcome <- consumeChatStream model options started response `finally` responseClose response
      aborted <- isAborted callerSignal
      if
        | aborted -> throwIO (Aborted Nothing)
        | otherwise -> case outcome of
            Nothing -> failWith "Mistral stream ended without a finish reason"
            Just (ProviderStopped message) -> failWith message
            Just (StoppedWith reason) -> succeed started reason

-- 在等待响应头的超时之下运行请求。超时触发时中断请求；调用方没有取消时报告上游的超时消息。
withHeaderTimeout :: AbortSignal -> AbortController -> Int -> IO a -> IO a
withHeaderTimeout callerSignal requestController timeoutMs action =
  withTimeoutSignal timeoutMs $ \timeoutSig -> do
    result <- try (bracket (onAbort timeoutSig (controllerAbortWith requestController)) id (const action))
    case result of
      Right value -> pure value
      Left (e :: SomeException) -> do
        timedOut <- isAborted timeoutSig
        callerAborted <- isAborted callerSignal
        if timedOut && not callerAborted
          then failWith ("Mistral response headers timed out after " <> T.pack (show timeoutMs) <> "ms")
          else throwIO e

-- | 聊天端点：基础网址的路径去掉末尾斜杠后接 v1/chat/completions。与 URL 的相对解析一样，
-- 基础网址里的查询串与片段被丢弃。
mistralChatUrl :: Text -> Text
mistralChatUrl baseUrl = appendPath (T.takeWhile (\c -> c /= '?' && c /= '#') baseUrl) "v1/chat/completions"

-- 适配器的默认请求头。启用提示缓存且模型与请求都没有显式给出 x-affinity 时，以会话 id 作为亲和键。
mistralDefaultHeaders :: Model 'MistralConversations -> Text -> ApiStreamOptions 'MistralConversations -> [(Text, Text)]
mistralDefaultHeaders model apiKey options =
  [ ("accept", "text/event-stream")
  , ("authorization", "Bearer " <> apiKey)
  , ("content-type", "application/json")
  ]
    ++ [("x-affinity", sessionId) | Just sessionId <- [promptCacheSession options], not hasExplicitAffinity]
  where
    isAffinity name = T.toLower name == "x-affinity"
    hasExplicitAffinity =
      any (isAffinity . fst) (modelHeadersOf model)
        || any (isAffinity . fst) (maybe [] providerHeaderEntries (prHeaders (streamBase options)))

-- 提示缓存用的会话 id：缓存保留不是 none 且有非空的会话 id 时才有。
promptCacheSession :: StreamOptions ext -> Maybe Text
promptCacheSession options = case streamSessionId options of
  Just sessionId | streamCacheRetention options /= Just CacheNone && not (T.null sessionId) -> Just sessionId
  _ -> Nothing

-- | HTTP 错误的消息："Mistral API error (<状态>): <截断的响应体>"；响应体为空时用状态短语，
-- 没有状态短语时用 "Request failed with status <状态>"。
formatMistralHttpError :: HttpStatusError -> Text
formatMistralHttpError statusError = "Mistral API error (" <> status <> "): " <> detail
  where
    status = T.pack (show (httpErrorStatus statusError))
    body = T.strip (httpErrorBody statusError)
    detail
      | not (T.null body) = truncateErrorText body maxMistralErrorBodyChars
      | not (T.null (httpErrorStatusText statusError)) = httpErrorStatusText statusError
      | otherwise = "Request failed with status " <> status

-- | 统一接口：工具选择原样传递；带思考等级映射的模型用 reasoning_effort，其他推理模型用 prompt_mode。
streamMistralSimple :: Model 'MistralConversations -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamMistralSimple model context options =
  streamMistral model context (fmap (const extra) (buildBaseOptions model (transcriptMessages context) Nothing options))
  where
    fields = modelFields model
    simple = streamExtra options
    reasoning = case clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) . MTLLevel <$> seReasoning simple of
      Just (MTLLevel level) -> Just level
      _ -> Nothing
    effortMap = if mfReasoning fields then mfThinkingLevelMap fields else Nothing
    mapped level levels = case Map.lookup level levels of
      Just (Just effort) -> Just effort
      _ -> Nothing
    reasoningEffort = do
      levels <- effortMap
      case reasoning of
        Just level -> Just (fromMaybe "high" (mapped (MTLLevel level) levels))
        Nothing -> mapped MTLOff levels
    extra =
      MistralExtra
        { miToolChoice =
            ( \case
                ToolChoiceAuto -> MistralAuto
                ToolChoiceNone -> MistralNone
            )
              <$> seToolChoice simple
        , miPromptMode =
            if mfReasoning fields && not (isJust effortMap) && isJust reasoning then Just MistralPromptReasoning else Nothing
        , miReasoningEffort = reasoningEffort >>= reasoningEffortFromText
        }
