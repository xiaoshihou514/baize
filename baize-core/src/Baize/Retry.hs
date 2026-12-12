-- 可重试错误的分类与有界重试，对应上游 utils/retry.ts。
module Baize.Retry
  ( -- * 分类
    isRetryableAssistantError
    -- * 重试策略
  , RetryPolicy (..)
  , defaultMaxAgentRetryDelayMs
  , retryDelayMs
    -- * 重试循环
  , RetryCallbacks (..)
  , noRetryCallbacks
  , retryAssistantCall
  ) where

import Baize.Abort (AbortSignal, isAborted, neverAborts, sleepAbort)
import Baize.Types (AssistantMessage (..), StopReason (..))
import Baize.Validation.Regex (JsRegex, jsRegexCaseless, regexTest)
import Control.Exception (SomeException, throwIO, try)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 把若干模式拼成一个大小写不敏感的正则。
buildProviderErrorPattern :: [Text] -> JsRegex
buildProviderErrorPattern = jsRegexCaseless . T.intercalate "|"

-- 额度、预算与计费耗尽：不是瞬时的限流，重试没有用。
nonRetryableProviderLimitErrorPattern :: JsRegex
nonRetryableProviderLimitErrorPattern =
  buildProviderErrorPattern
    [ -- OpenCode Go 与免费档的额度，以 429 的 JSON 错误类型返回。是订阅与账户额度，不是瞬时限流。
      "GoUsageLimitError"
    , "FreeUsageLimitError"
    , -- OpenCode Go 的订阅额度用完后，提示用户启用余额付费。
      "Monthly usage limit reached"
    , "available balance"
    , -- 通用的额度、预算与计费耗尽。insufficient_quota 是 OpenAI 的额度与计费错误码。
      "insufficient_quota"
    , "out of budget"
    , "quota exceeded"
    , "billing"
    , -- 以 ChatGPT 登录：订阅共享的用量上限，数小时后才重置。
      "subscription_sharing_usage_limit_exceeded"
    , -- 以 ChatGPT 登录的 Business 计划：工作区管理员设的用量上限，只有管理员能提高。
      "subscription_sharing_workplace_individual_usage_limit_exceeded"
    , -- 智谱/Z.ai 的错误码 1308：计划的用量上限，以 429 返回，数小时后重置（#11537）。
      "\"code\"\\s*:\\s*\"?1308(?![0-9])"
    , -- Google AI Ultra 计划：所有计划模型共享的月度额度，以及计划不含的模型（额度为 0 的 429）。
      "reached (?:your monthly|today's) .*?(?:allowance|limit)"
    , "Monthly Google AI Ultra allowance reached"
    , "is not available on the Google AI Ultra plan"
    , "已达到 Google AI Ultra 月度用量上限"
    , "不在 Google AI Ultra 方案内"
    ]
{-# NOINLINE nonRetryableProviderLimitErrorPattern #-}

-- 瞬时的提供商与传输错误。
retryableProviderErrorPattern :: JsRegex
retryableProviderErrorPattern =
  buildProviderErrorPattern
    [ -- 通用的负载、HTTP 状态与服务端瞬时失败。
      "overloaded"
    , "server_busy"
    , "servers are currently busy"
    , "currently experiencing high demand"
    , "model is at capacity"
    , -- 在提供商队列里等待过久的请求。
      "admission ceiling"
    , "rate.?limit"
    , "too many requests"
    , -- formatBedrockError 对 ThrottlingException 用这个前缀。
      "^throttling error:"
    , -- OpenAI 的 429 slow_down（Codex）与通义千问的限流措辞（#12240、#2952）。
      "rate increased too quickly"
    , -- 状态码不能是更长的词或数的一部分，例如请求 id 或字节数（#11057）。
      -- 520、524、525 是 Cloudflare 的：未知错误、超时、与源站的 TLS 握手失败。
      "(?<![a-z0-9])(?:429|500|502|503|504|520|524|525)(?![a-z0-9])"
    , -- 也匹配 "The service is temporarily unavailable"（#10965）。
      "service.?(?:is.?)?(?:temporarily.?)?unavailable"
    , -- 网关措辞，如 "The provider is temporarily unavailable. Retry shortly."（#12227）。
      -- 必须有 temporarily：单纯的 "provider unavailable" 常是持久的路由错误。
      "provider.?(?:is.?)?temporarily.?unavailable"
    , "server.?error"
    , "internal.?error"
    , -- 包装层与提供商对上游瞬时失败的措辞，包括 OpenRouter 的 "Provider returned error"（#2264）
      -- 与网关的 "The upstream provider returned an error"（#10842）。
      "provider.?returned.?(?:an.?)?error"
    , -- Anthropic 的内部错误：流开始前以 HTTP 500 发出，流开始后以不带状态码的事件发出。
      "\"type\"\\s*:\\s*\"api_error\""
    , "exceeded request buffer limit while retrying upstream"
    , -- 网关转发上游响应流失败，以不带错误码的 OpenAI Responses response.failed 事件发出（#10920）。
      "unable to forward upstream"
    , -- 其他以 response.failed 错误码转发的网关上游失败（#10920）。
      "upstream.?request.?failed"
    , "upstream_stream_read_error"
    , "stream was interrupted"
    , "http/?2 stream failed"
    , -- 例如 "upstream_error: upstream SSE stream failed"（#12605）。
      "upstream.?sse.?stream.?failed"
    , -- 网络、代理与 fetch 传输失败（#733、#3317）。
      "network.?error"
    , "connection.?error"
    , "connection.?refused"
    , "connection.?lost"
    , -- 网关在流中途断开，如 "Connection closed."（#12064）。
      "connection.?closed"
    , "other side closed"
    , "fetch failed"
    , -- node-fetch 的系统错误，例如 google-vertex 刷新 OAuth 令牌，原因常为空（#10996）。
      "request to \\S+ failed, reason:"
    , "getaddrinfo"
    , -- 只报告错误码的 Node 套接字错误，如 "read ECONNRESET"（#12128）。错误码不能是更长标识符的一部分。
      "(?<![a-z0-9_])(?:ECONNRESET|ECONNABORTED|ECONNREFUSED|ETIMEDOUT|EPIPE)(?![a-z0-9_])"
    , "connection reset by peer"
    , "ENOTFOUND"
    , "EAI_AGAIN"
    , "upstream.?connect"
    , "reset before headers"
    , "socket hang up"
    , "socket connection was closed"
    , "timed? out"
    , "timeout"
    , "terminated"
    , -- WebSocket 传输报告的关闭与错误。
      "websocket.?closed"
    , "websocket.?error"
    , -- Codex 的 WebSocket 连接 60 分钟寿命上限；重试会开新连接（#12124）。
      "websocket.?connection.?limit.?reached"
    , -- SDK 与传输层过早结束的流（#4433、#3594）。
      "ended without"
    , "stream ended before message_stop"
    , "stream ended before a terminal response event"
    , "http2 request did not get a response"
    , -- OpenAI 兼容流以 finish_reason: "error" 结束，OpenRouter 在提供商中途失败时这样发。
      "provider finish_reason: error"
    , -- Mistral 瞬时服务端失败的 finish_reason: "error"（#10487）。
      "provider stopped with: error"
    , -- Gemini 原生适配器上瞬时的 MALFORMED_RESPONSE（#12622）。
      "provider stopped with: malformed_response"
    , -- OpenRouter 的空响应，以及提供商放弃时它的包装消息。
      "returned an empty response"
    , "stopped before completing the response"
    , -- 代理转发的 Codex CLI 中途断开（#11057）。
      "stream disconnected before completion"
    , -- Magpie 网关转发的上游 Anthropic 流中断（#11879）。
      "cut short after the reply had begun"
    , -- 网关以 SSE 的 error 帧转发、不带状态码的中途失败（#12227）。
      "ended the response before it was complete"
    , "connection to the provider was reset"
    , "reported a failure while generating the response"
    , -- Node 的 ERR_HTTP2_STREAM_CANCEL：请求发出前 HTTP/2 会话已死（#10379）。
      "pending stream has been canceled"
    , -- 提供商要求的重试延迟超过上限时的失败，交给外层的重试策略（#1123）。
      "retry delay"
    , -- OpenAI Responses 与 Bedrock 流异常里明确的重试提示（#6019）。
      "you can retry your request"
    , "try your request again"
    , "please retry your request"
    , "repeat the request later"
    , -- 基于 gRPC 的提供商（如 NVIDIA NIM）。
      "ResourceExhausted"
    , -- 以 ChatGPT 登录：用量或用户数据暂不可用，可能在流中途到达。
      "subscription_sharing_usage_unavailable"
    , "subscription_sharing_user_unavailable"
    , -- 白泽自己的中文说明；上游和旧版的英文原文继续按上面的规则识别。
      "^限流错误："
    , "^服务暂不可用："
    , "^服务器内部错误："
    , "连接错误："
    , "(?:操作|请求|响应头)(?:在等待 [0-9]+ 毫秒后)?超时"
    , "WebSocket (?:空闲|连接在等待) [0-9]+ 毫秒后超时"
    , "WebSocket (?:连接已关闭|连接提前关闭|错误)"
    , "流(?:结束时未收到|在收到 .+ 前结束)"
    , "提供商返回了表示错误的停止原因"
    , "提供商的 finish_reason：error"
    , "提供商停止，原因：(error|malformed_response)"
    , "返回了空响应"
    , "未完成响应就停止"
    , "重试延迟上限"
    ]
{-# NOINLINE retryableProviderErrorPattern #-}

-- | 一条失败的助手消息是否像瞬时的提供商或传输错误，调用方据此决定是否重做最后一轮。
-- 不实现重试策略；调用方应先单独处理上下文溢出。
isRetryableAssistantError :: AssistantMessage -> Bool
isRetryableAssistantError message = case (amStopReason message, amErrorMessage message) of
  (StopError, Just text)
    | not (T.null text) ->
        not (regexTest nonRetryableProviderLimitErrorPattern text) && regexTest retryableProviderErrorPattern text
  _ -> False

-- | 重试策略：有界的次数与指数退避（baseDelayMs * 2^(attempt-1)）。
data RetryPolicy = RetryPolicy
  { rpEnabled :: !Bool
  , rpMaxRetries :: !Int
  -- ^ 最多重试几次（0 为不重试）。第一次调用不算重试。
  , rpBaseDelayMs :: !Int
  -- ^ 第 attempt 次重试的延迟是 baseDelayMs * 2^(attempt-1)。
  , rpMaxAgentDelayMs :: !(Maybe Int)
  -- ^ 每次延迟的上限，默认 60 秒。
  }
  deriving (Eq, Show)

-- | 默认的单次重试延迟上限：60 秒。
defaultMaxAgentRetryDelayMs :: Int
defaultMaxAgentRetryDelayMs = 60_000

-- | 第 attempt 次重试（从 1 起）的延迟，不超过上限。
retryDelayMs :: RetryPolicy -> Int -> Int
retryDelayMs policy attempt =
  let delay = toInteger (rpBaseDelayMs policy) * 2 ^ max 0 (attempt - 1)
      maxSafeInteger = 9_007_199_254_740_991 :: Integer
      safeDelay = if abs delay <= maxSafeInteger then delay else maxSafeInteger
      cap = toInteger (fromMaybe defaultMaxAgentRetryDelayMs (rpMaxAgentDelayMs policy))
   in fromInteger (min safeDelay cap)

-- | 重试循环在每次重试前后调用的回调。
data RetryCallbacks = RetryCallbacks
  { onRetryScheduled :: Int -> Int -> Int -> Text -> IO ()
  -- ^ 每次重试的退避开始前：第几次（从 1 起）、最多几次、延迟毫秒、错误消息。
  , onRetryAttemptStart :: IO ()
  -- ^ 退避结束后、重试的调用开始前。
  , onRetryFinished :: Bool -> Int -> Maybe Text -> IO ()
  -- ^ 循环结束时一次：之后的某次调用是否正常完成、重试了几次、最后的错误。
  }

-- | 什么也不做的回调。
noRetryCallbacks :: RetryCallbacks
noRetryCallbacks = RetryCallbacks (\_ _ _ _ -> pure ()) (pure ()) (\_ _ _ -> pure ())

-- | 运行一个产生助手消息的调用，在瞬时错误上做有界重试。
--
--   * 成功的回复立刻返回。取消是终局的，从不重试；发生在安排过重试之后时报告为未成功。
--     退避期间的取消也规范化成一条 aborted 的助手消息（去掉错误消息），调用方不必关心取消发生在何时；
--   * 不可重试的错误（见『isRetryableAssistantError』，包括额度与计费耗尽）立刻返回；
--   * 否则最多重试 maxRetries 次，指数退避。
--
-- 策略为 Nothing 或未启用时，返回第一次的回复。
retryAssistantCall :: IO AssistantMessage -> Maybe RetryPolicy -> Maybe AbortSignal -> RetryCallbacks -> IO AssistantMessage
retryAssistantCall produce policy signal callbacks = loop 0 Nothing
  where
    abortSignal = fromMaybe neverAborts signal
    maxAttempts = case policy of
      Just p | rpEnabled p -> rpMaxRetries p
      _ -> 0
    loop :: Int -> Maybe Int -> IO AssistantMessage
    loop attempt lastRetry = do
      response <- produce
      case amStopReason response of
        StopAborted -> do
          mapM_ (\n -> onRetryFinished callbacks False n Nothing) lastRetry
          pure response
        StopError
          | attempt >= maxAttempts || not (isRetryableAssistantError response) -> do
              mapM_ (\n -> onRetryFinished callbacks False n (amErrorMessage response)) lastRetry
              pure response
          | otherwise -> do
              let attempt' = attempt + 1
                  errorMessage = case amErrorMessage response of
                    Just e | not (T.null e) -> e
                    _ -> "未知错误"
                  delay = maybe 0 (`retryDelayMs` attempt') policy
              onRetryScheduled callbacks attempt' maxAttempts delay errorMessage
              slept <- try @SomeException (sleepAbort abortSignal delay)
              case slept of
                Right () -> do
                  onRetryAttemptStart callbacks
                  loop attempt' (Just attempt')
                Left e -> do
                  onRetryFinished callbacks False attempt' (Just errorMessage)
                  aborted <- isAborted abortSignal
                  if aborted
                    then pure response {amStopReason = StopAborted, amErrorMessage = Nothing}
                    else throwIO e
        _ -> do
          mapM_ (\n -> onRetryFinished callbacks True n Nothing) lastRetry
          pure response
