-- Retry 的测试，移植自上游 test/retry.test.ts。退避用很小的延迟，不真的等待。
module Baize.Test.RetryTests (tests) where

import Baize.Abort
import Baize.Retry
import Baize.Types
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (void)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

errorReply :: Text -> AssistantMessage
errorReply text = (pendingAssistantMessage "faux" "faux" "faux" 0) {amStopReason = StopError, amErrorMessage = Just text}

textReply :: Text -> AssistantMessage
textReply text =
  (pendingAssistantMessage "faux" "faux" "faux" 0)
    { amStopReason = StopStop
    , amContent = [AText (TextContent text Nothing)]
    }

abortedReply :: AssistantMessage
abortedReply = (pendingAssistantMessage "faux" "faux" "faux" 0) {amStopReason = StopAborted}

retryable :: Text -> Bool
retryable = isRetryableAssistantError . errorReply

cases :: String -> Bool -> [Text] -> TestTree
cases name expected inputs =
  testGroup name [testCase (T.unpack t) (retryable t @?= expected) | t <- inputs]

enabled :: RetryPolicy
enabled = RetryPolicy True 3 0 Nothing

disabled :: RetryPolicy
disabled = RetryPolicy False 3 0 Nothing

-- 记录回调的调用。
data Recorded = Recorded
  { scheduled :: IORef [(Int, Int, Int, Text)]
  , starts :: IORef Int
  , finished :: IORef [(Bool, Int, Maybe Text)]
  }

recording :: IO (Recorded, RetryCallbacks)
recording = do
  s <- newIORef []
  a <- newIORef 0
  f <- newIORef []
  let callbacks =
        RetryCallbacks
          { onRetryScheduled = \attempt maxAttempts delay message -> modifyIORef s (++ [(attempt, maxAttempts, delay, message)])
          , onRetryAttemptStart = modifyIORef' a (+ 1)
          , onRetryFinished = \ok attempt final -> modifyIORef f (++ [(ok, attempt, final)])
          }
  pure (Recorded s a f, callbacks)

-- 按调用次数给出回复的生产者，并数调用次数。
counting :: (Int -> AssistantMessage) -> IO (IORef Int, IO AssistantMessage)
counting reply = do
  n <- newIORef 0
  pure (n, atomicModifyIORef' n (\k -> (k + 1, k + 1)) >>= pure . reply)

tests :: TestTree
tests =
  testGroup
    "Retry"
    [ testGroup
        "错误分类"
        [ cases
            "Codex 的 WebSocket 连接寿命上限"
            True
            [ "Codex error: Responses websocket connection limit reached (60 minutes). Create a new websocket connection to continue."
            , "Codex error: websocket_connection_limit_reached"
            ]
        , cases "一般的连接上限不重试" False ["connection limit reached"]
        , cases
            "明确的重试提示"
            True
            [ "An error occurred while processing your request. You can retry your request, or contact us through our help center at help.openai.com if the error persists. Please include the request ID req_******** in your message."
            , "{\"message\":\"The system encountered an unexpected error during processing. Try your request again.\"}"
            , "ResourceExhausted: Worker local total request limit reached (288/48)"
            ]
        , cases "Bun fetch 的套接字断开" True ["The socket connection was closed unexpectedly. For more information, pass `verbose: true` in the second argument to fetch()"]
        , cases "上游请求缓冲耗尽" True ["Error: exceeded request buffer limit while retrying upstream"]
        , cases
            "DNS 传输失败"
            True
            [ "The pending stream has been canceled (caused by: getaddrinfo ENOTFOUND bedrock-runtime.us-east-1.amazonaws.com)"
            , "connect ENOTFOUND api.example.com"
            , "EAI_AGAIN api.example.com"
            , "getaddrinfo failed for api.example.com"
            ]
        , cases
            "Node 套接字错误码"
            True
            ["read ECONNRESET", "connect ETIMEDOUT 140.82.113.3:443", "write EPIPE", "connect ECONNREFUSED 127.0.0.1:443", "ECONNABORTED", "Connection reset by peer"]
        , cases "更长标识符里的套接字错误码不算" False ["Invalid value EXECONNRESET", "Unknown field ETIMEDOUTX", "Invalid key ERR_EPIPE_ID"]
        , cases "HTTP/2 待发流被取消" True ["The pending stream has been canceled", "The pending stream has been canceled (caused by: socket closed)"]
        , cases
            "服务不可用"
            True
            ["The service is temporarily unavailable. Please retry later.", "Service unavailable: The service is temporarily unavailable."]
        , cases
            "node-fetch 的请求失败"
            True
            ["request to https://oauth2.googleapis.com/token failed, reason:", "request to https://oauth2.googleapis.com/token failed, reason: connect ECONNREFUSED 127.0.0.1:9"]
        , cases
            "网关的上游失败"
            True
            [ "unknown: Unable to forward upstream stream"
            , "upstream_error: Upstream request failed"
            , "upstream_stream_read_error: Upstream response stream was interrupted"
            , "Upstream HTTP/2 stream failed"
            , "upstream_error: upstream SSE stream failed"
            ]
        , cases "回复中途被截断" True ["Claude Code's stream from Anthropic was cut short after the reply had begun"]
        , cases
            "网关的提供商失败"
            True
            [ "The provider is temporarily unavailable. Retry shortly."
            , "The upstream provider is temporarily unavailable. Try again shortly."
            , "The provider ended the response before it was complete."
            , "The connection to the provider was reset. Retry shortly."
            , "The provider reported a failure while generating the response."
            ]
        , cases "持久的提供商不可用不重试" False ["Provider unavailable for this model", "The provider is unavailable in your region"]
        , cases "连接关闭" True ["{\"type\":\"error\",\"error\":{\"type\":\"api_error\",\"message\":\"Connection closed.\"}}"]
        , cases
            "请求速率增长过快"
            True
            [ "Your request rate increased too quickly"
            , "Request rate increased too quickly. To ensure system stability, please adjust your client logic to scale requests more smoothly over time."
            ]
        , cases "OpenAI Responses 流在终止事件前结束" True ["OpenAI Responses stream ended before a terminal response event"]
        , cases
            "Azure 高峰负载"
            True
            ["The system is currently experiencing high demand and cannot process your request. Your request exceeds the maximum usage size allowed during peak load. For improved capacity reliability, consider switching to Provisioned Throughput."]
        , cases "额度耗尽不重试" False ["429 quota exceeded"]
        , cases
            "ChatGPT 订阅用量上限不重试"
            False
            [ "OpenAI API error (429): {\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"Usage limit reached.\"}"
            , "OpenAI API error (429): {\"code\":\"subscription_sharing_workplace_individual_usage_limit_exceeded\",\"message\":\"Usage limit reached.\"}"
            ]
        , cases
            "ChatGPT 订阅的暂时错误重试"
            True
            ["subscription_sharing_usage_unavailable: Usage cannot be checked.", "subscription_sharing_user_unavailable: User cannot be loaded."]
        , cases
            "状态码与过载"
            True
            ["overloaded_error", "520 status code (no body)", "524 status code (no body)", "525 <!DOCTYPE html><title>SSL handshake failed</title>"]
        , testCase "不是错误的消息不重试" $ isRetryableAssistantError (textReply "not an error") @?= False
        , cases
            "id 或更长数字里的状态码不算"
            False
            [ "401 {\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"invalid x-api-key\"},\"request_id\":\"req_011CU503xyz\"}"
            , "400 image exceeds 5 MB maximum: 5316784 bytes > 5242880 bytes"
            ]
        , cases
            "提供商的暂时失败"
            True
            [ "Unable to process request. Repeat the request later."
            , "waited 73.4s in queue, reaching this model's admission ceiling of 60s; retry after the hinted delay"
            , "{\"type\":\"error\",\"error\":{\"details\":null,\"type\":\"api_error\",\"message\":\"Unable to complete this request right now. Please try again.\"},\"request_id\":\"req_011CgfE1bTgPTDsor4TsApFv\"}"
            , "Provider finish_reason: error"
            , "Provider stopped with: MALFORMED_RESPONSE"
            , "Provider returned an empty response"
            , "Upstream error from Relace: The model stopped before completing the response."
            ]
        , cases
            "Bedrock 限流"
            True
            ["Throttling error: Too many tokens, please wait before trying again.", "Throttling error: Too many requests, please wait before trying again."]
        , cases
            "不重试"
            False
            [ "Validation error: unexpected Throttling error: prefix"
            , "The operation was aborted"
            , "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"messages: at least one message is required\"}}"
            , "Provider finish_reason: content_filter"
            , "Provider stopped with: MALFORMED_FUNCTION_CALL"
            , "Provider stopped with: SAFETY"
            , "{\"type\":\"error\",\"error\":{\"type\":\"api_error\",\"message\":\"Monthly quota exceeded\"}}"
            ]
        , cases "智谱 1308 用量上限不重试" False ["429 {\"code\":\"1308\",\"message\":\"usage limit\"}"]
        , cases "智谱 13080 不是 1308" True ["429 {\"code\":\"13080\"}"]
        , cases
            "白泽的中文错误保持可重试"
            True
            [ "Anthropic 流结束时未收到 message_stop"
            , "请求在等待 5 毫秒后超时"
            , "WebSocket 空闲 50 毫秒后超时"
            , "提供商停止，原因：MALFORMED_RESPONSE"
            , "服务端要求等待 20 秒后重试（重试延迟上限为 1 秒）"
            , "限流错误：Too many tokens"
            , "服务器内部错误：服务端没有给出原因"
            ]
        , cases
            "白泽的中文错误保持不可重试"
            False
            [ "429 已达到 Google AI Ultra 月度用量上限"
            , "429 模型「gemini」不在 Google AI Ultra 方案内，请选择其他模型。"
            , "请求已取消"
            , "提供商停止，原因：MALFORMED_FUNCTION_CALL"
            ]
        ]
    , testCase "退避延迟有上限" do
        retryDelayMs (RetryPolicy True 0 2000 Nothing) 6 @?= 60000
        retryDelayMs (RetryPolicy True 0 2000 (Just 5000)) 5 @?= 5000
        retryDelayMs (RetryPolicy True 0 2000 (Just 0)) 5 @?= 0
        retryDelayMs (RetryPolicy True 0 2000 Nothing) 1 @?= 2000
        retryDelayMs (RetryPolicy True 0 2000 (Just maxBound)) 200 @?= 9_007_199_254_740_991
    , testGroup
        "有界重试"
        [ testCase "成功的回复立刻返回，不重试" do
            (n, produce) <- counting (const (textReply "ok"))
            reply <- retryAssistantCall produce (Just enabled) Nothing noRetryCallbacks
            amContent reply @?= [AText (TextContent "ok" Nothing)]
            readIORef n >>= (@?= 1)
        , testCase "取消的消息不重试" do
            (n, produce) <- counting (const abortedReply)
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just enabled) Nothing callbacks
            amStopReason reply @?= StopAborted
            readIORef n >>= (@?= 1)
            readIORef (scheduled recorded) >>= (@?= [])
        , testCase "不可重试的错误（额度、计费）不重试" do
            (n, produce) <- counting (const (errorReply "insufficient_quota"))
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just enabled) Nothing callbacks
            amStopReason reply @?= StopError
            readIORef n >>= (@?= 1)
            readIORef (scheduled recorded) >>= (@?= [])
            readIORef (finished recorded) >>= (@?= [])
        , testCase "瞬时错误重试到上限后返回最后的错误" do
            (n, produce) <- counting (const (errorReply "terminated"))
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just enabled) Nothing callbacks
            amStopReason reply @?= StopError
            readIORef n >>= (@?= 4)
            length <$> readIORef (scheduled recorded) >>= (@?= 3)
            readIORef (starts recorded) >>= (@?= 3)
            readIORef (finished recorded) >>= (@?= [(False, 3, Just "terminated")])
        , testCase "报告有上限的退避延迟" do
            (_, produce) <- counting \k -> if k < 5 then errorReply "terminated" else textReply "recovered"
            (recorded, callbacks) <- recording
            _ <- retryAssistantCall produce (Just (RetryPolicy True 4 10 (Just 15))) Nothing callbacks
            map (\(_, _, d, _) -> d) <$> readIORef (scheduled recorded) >>= (@?= [10, 15, 15, 15])
        , testCase "调用成功后停止重试" do
            controller <- newAbortController
            (n, produce) <- counting \k -> if k < 4 then errorReply "terminated" else textReply "recovered"
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just enabled) (Just (controllerSignal controller)) callbacks
            amContent reply @?= [AText (TextContent "recovered" Nothing)]
            readIORef n >>= (@?= 4)
            readIORef (finished recorded) >>= (@?= [(True, 3, Nothing)])
        , testCase "重试后被取消的调用报告为未成功" do
            (n, produce) <- counting \k -> if k == 1 then errorReply "terminated" else abortedReply
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just enabled) Nothing callbacks
            amStopReason reply @?= StopAborted
            readIORef n >>= (@?= 2)
            readIORef (finished recorded) >>= (@?= [(False, 1, Nothing)])
        , testCase "策略未启用时不重试" do
            (n, produce) <- counting (const (errorReply "terminated"))
            (recorded, callbacks) <- recording
            reply <- retryAssistantCall produce (Just disabled) Nothing callbacks
            amStopReason reply @?= StopError
            readIORef n >>= (@?= 1)
            readIORef (scheduled recorded) >>= (@?= [])
            readIORef (finished recorded) >>= (@?= [])
        , testCase "没有策略时返回第一次的回复" do
            (n, produce) <- counting (const (errorReply "terminated"))
            reply <- retryAssistantCall produce Nothing Nothing noRetryCallbacks
            amStopReason reply @?= StopError
            readIORef n >>= (@?= 1)
        , testCase "退避之后、每次重试之前调用 onRetryAttemptStart" do
            events <- newIORef []
            let note e = modifyIORef events (++ [e])
            counter <- newIORef (0 :: Int)
            let produce = do
                  k <- readIORef counter
                  note ("produce:" <> T.pack (show k))
                  writeIORef counter (k + 1)
                  pure (if k + 1 < 3 then errorReply "terminated" else textReply "recovered")
                callbacks =
                  noRetryCallbacks
                    { onRetryScheduled = \attempt _ _ _ -> note ("retry:" <> T.pack (show attempt))
                    , onRetryAttemptStart = note "attempt-start"
                    }
            reply <- retryAssistantCall produce (Just enabled) Nothing callbacks
            amContent reply @?= [AText (TextContent "recovered" Nothing)]
            readIORef events >>= (@?= ["produce:0", "retry:1", "attempt-start", "produce:1", "retry:2", "attempt-start", "produce:2" :: Text])
        , testCase "退避期间取消：返回去掉错误消息的 aborted 消息，并报告未成功" do
            controller <- newAbortController
            (n, produce) <- counting (const (errorReply "terminated"))
            (recorded, callbacks) <- recording
            -- 退避开始后在另一个线程里取消；延迟是 10 秒，测试不会真的等。
            let abortSoon = callbacks {onRetryScheduled = \a m d e -> onRetryScheduled callbacks a m d e >> void (forkIO (threadDelay 20_000 >> abort (controllerSignal controller)))}
            reply <- retryAssistantCall produce (Just (RetryPolicy True 5 10_000 Nothing)) (Just (controllerSignal controller)) abortSoon
            amStopReason reply @?= StopAborted
            amErrorMessage reply @?= Nothing
            readIORef n >>= (@?= 1)
            readIORef (finished recorded) >>= (@?= [(False, 1, Just "terminated")])
        , testCase "信号在退避前已触发时立刻返回 aborted" do
            controller <- newAbortController
            abort (controllerSignal controller)
            (n, produce) <- counting (const (errorReply "terminated"))
            reply <- retryAssistantCall produce (Just (RetryPolicy True 5 10_000 Nothing)) (Just (controllerSignal controller)) noRetryCallbacks
            amStopReason reply @?= StopAborted
            readIORef n >>= (@?= 1)
        ]
    ]
