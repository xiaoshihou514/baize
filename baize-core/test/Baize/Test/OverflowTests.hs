-- Overflow 的测试，移植自上游 test/overflow.test.ts。
module Baize.Test.OverflowTests (tests) where

import Baize.Overflow
import Baize.Types
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

errorMessageFrom :: Text -> Text -> AssistantMessage
errorMessageFrom provider text =
  (pendingAssistantMessage "openai-completions" provider "qwen3.5:35b" 0)
    { amStopReason = StopError
    , amErrorMessage = Just text
    }

errorMessage :: Text -> AssistantMessage
errorMessage = errorMessageFrom "ollama"

lengthStop :: Int -> Int -> Int -> AssistantMessage
lengthStop input cacheRead output =
  (pendingAssistantMessage "openai-completions" "test-provider" "test-model" 0)
    { amStopReason = StopLength
    , amUsage = zeroUsage {usageInput = input, usageCacheRead = cacheRead, usageOutput = output}
    }

cases :: String -> [Text] -> (Text -> Assertion) -> TestTree
cases name inputs check = testGroup name [testCase (T.unpack t) (check t) | t <- inputs]

tests :: TestTree
tests =
  testGroup
    "Overflow"
    [ cases
        "与提供商无关的请求大小溢出（413）"
        [ "github-copilot API error (413): {\"message\":\"failed to parse request\",\"code\":\"\"}"
        , "custom-provider API error (413): Payload Too Large"
        , "custom-provider API 错误 (413): Payload Too Large"
        , "413 {\"error\":{\"message\":\"failed to parse request\",\"code\":\"\"}}"
        , "413: {\"code\":\"plugin_request_too_large\",\"message\":\"request too large\"}"
        , "413"
        ]
        \t -> do
          isContextOverflow (errorMessage t) (Just 1_000_000) @?= True
          isContextOverflow (errorMessage t) Nothing @?= True
    , testCase "OpenCode Go 以 HTTP 400 报告的请求体大小溢出" $
        isContextOverflow
          ( errorMessageFrom
              "opencode-go"
              "400: {\"param\":null,\"type\":\"invalid_request_error\",\"code\":\"invalid_request_error\",\"message\":\"Upstream request failed: [invalid_request_error] decoded body exceeds 50331648 bytes (request_id: gw-ede9672ddf8c-33635dd)\"}"
          )
          (Just 1_000_000)
          @?= True
    , cases
        "完整的 request_too_large 错误码"
        [ "request_too_large"
        , "400 {\"error\":{\"type\":\"request_too_large\",\"message\":\"Request exceeds the maximum size\"}}"
        , "Anthropic error: REQUEST_TOO_LARGE"
        ]
        \t -> isContextOverflow (errorMessage t) Nothing @?= True
    , cases
        "更长标识符里的 request_too_large 不算"
        [ "400 {\"code\":\"plugin_request_too_large\",\"message\":\"plugin input rejected\"}"
        , "400 invalid_request_error: my_plugin_request_too_large_flag was set"
        , "Unknown error code xrequest_too_large"
        , "Unknown error code request_too_large2"
        , "Unknown error code request_too_large_flag"
        ]
        \t -> isContextOverflow (errorMessage t) (Just 200000) @?= False
    , cases
        "无关的错误不算请求大小溢出"
        [ "github-copilot API error (400): {\"message\":\"failed to parse request\",\"code\":\"\"}"
        , "custom-provider API error (429): Too many requests"
        , "github-copilot API error (400): {\"message\":\"failed to parse request: invalid value 413\"}"
        , "custom-provider API error (400): upstream mentioned OpenAI API error (413): invalid input"
        , "custom-provider API error (4130): invalid input"
        , "4130 failed to parse request"
        ]
        \t -> isContextOverflow (errorMessage t) Nothing @?= False
    , testCase "HTTP 状态只对失败的回复生效" do
        let message = errorMessage "OpenAI API error (413): {\"message\":\"failed to parse request\"}"
        isContextOverflow message {amStopReason = StopAborted} Nothing @?= False
        isContextOverflow message {amStopReason = StopStop} Nothing @?= False
    , testCase "Ollama 明确的提示过长" $
        isContextOverflow (errorMessage "400 `prompt too long; exceeded max context length by 100918 tokens`") (Just 32768) @?= True
    , testCase "z.ai 的提示过长" $
        isContextOverflow (errorMessageFrom "zai" "400 {\"code\":\"1261\",\"message\":\"Prompt too long\"}") (Just 1048576) @?= True
    , testCase "z.ai 国内端点的超长" $
        isContextOverflow (errorMessageFrom "zai" "400 {\"code\":\"1261\",\"message\":\"Prompt exceeds max length\"}") (Just 1048576) @?= True
    , testCase "Together AI 的上下文长度" $
        isContextOverflow (errorMessage "400 The input (516368 tokens) is longer than the model's context length (262144 tokens).") (Just 262144) @?= True
    , testCase "LiteLLM 包装的 OpenAI 最大上下文长度" $
        isContextOverflow
          (errorMessage "Error: 503 litellm.ServiceUnavailableError: litellm.MidStreamFallbackError: litellm.APIConnectionError: APIConnectionError: OpenAIException - Requested token count exceeds the model's maximum context length of 131072 tokens.")
          (Just 131072)
          @?= True
    , testCase "LiteLLM 调用前的 ContextWindowExceededError" $
        isContextOverflow
          (errorMessage "400: {\"message\":\"litellm.ContextWindowExceededError: litellm.BadRequestError: litellm._pre_call_checks: Context Window exceeded for given call. No models have context window large enough for this call.\nModel=Qwen3.8-Flash-Next, Max Input Tokens=262144, Got=265262\nmodel=Qwen3.8-Flash-Next. context_window_fallbacks=None. fallbacks=[].\"}")
          (Just 262144)
          @?= True
    , testCase "OpenAI 兼容的带括号最大上下文长度" $
        isContextOverflow (errorMessage "Error: 400 Input length (265330) exceeds model's maximum context length (262144).") (Just 262144) @?= True
    , testCase "OpenRouter Poolside 的最大输入长度" $
        isContextOverflow (errorMessage "Provider returned error: Input length 131393 exceeds the maximum allowed input length of 131040 tokens.") (Just 131072) @?= True
    , testCase "DS4 的配置上下文大小" do
        isContextOverflow (errorMessage "400 Prompt has 256468 tokens, but the configured context size is 256000 tokens") (Just 256000) @?= True
        isContextOverflow (errorMessage "Prompt has 5,958,968 tokens, but the configured context size is 256,000 tokens") (Just 256000) @?= True
    , testCase "Ollama 的一般错误不算溢出" $
        isContextOverflow (errorMessage "500 `model runner crashed unexpectedly`") (Just 32768) @?= False
    , testCase "不带消息体的 400 只对 Cerebras 算溢出" do
        isContextOverflow (errorMessageFrom "cerebras" "400 status code (no body)") (Just 131072) @?= True
        isContextOverflow (errorMessageFrom "cerebras" "400 状态码（无响应体）") (Just 131072) @?= True
        isContextOverflow (errorMessageFrom "opencode-go" "400 status code (no body)") (Just 1000000) @?= False
    , testCase "Bedrock 限流的 Too many tokens 不算溢出" do
        isContextOverflow (errorMessage "Throttling error: Too many tokens, please wait before trying again.") (Just 200000) @?= False
        isContextOverflow (errorMessage "限流错误：Too many tokens, please wait before trying again.") (Just 200000) @?= False
    , testCase "Bedrock 服务不可用不算溢出" $
        isContextOverflow (errorMessage "Service unavailable: The service is temporarily unavailable.") (Just 200000) @?= False
    , testCase "一般的限流不算溢出" $
        isContextOverflow (errorMessage "Rate limit exceeded, please retry after 30 seconds.") (Just 200000) @?= False
    , testCase "HTTP 429 措辞不算溢出" $
        isContextOverflow (errorMessage "Too many requests. Please slow down.") (Just 200000) @?= False
    , testCase "小米式溢出：以 length 停止、输出为零、上下文填满" $
        isContextOverflow (lengthStop 58 1048512 0) (Just 1048576) @?= True
    , testCase "低于期望输出上限的 length 停止可以恢复" $
        isRecoverableLength (lengthStop 3 253584 16) 128000 @?= True
    , testCase "达到期望输出上限的 length 停止不能恢复" $
        isRecoverableLength (lengthStop 4062 0 1024) 1024 @?= False
    , testCase "没有上下文信息时零输出的 length 停止可以恢复" $
        isRecoverableLength (lengthStop 100 0 0) 128000 @?= True
    , testCase "有输出的普通 length 停止不是溢出" $
        isContextOverflow (lengthStop 1000 0 4096) (Just 200000) @?= False
    , testCase "远低于上下文的零输出 length 停止不是溢出" $
        isContextOverflow (lengthStop 100 0 0) (Just 200000) @?= False
    , testCase "静默溢出：成功但用量超过上下文窗口" do
        let message = (pendingAssistantMessage "openai-completions" "zai" "glm" 0) {amStopReason = StopStop, amUsage = zeroUsage {usageInput = 150, usageCacheRead = 60}}
        isContextOverflow message (Just 200) @?= True
        isContextOverflow message (Just 0) @?= False
        isContextOverflow message Nothing @?= False
    , testCase "各提供商的典型溢出消息" do
        let samples =
              [ "prompt is too long: 213462 tokens > 200000 maximum"
              , "Your input exceeds the context window of this model"
              , "The input token count (1196265) exceeds the maximum number of tokens allowed (1048575)"
              , "This model's maximum prompt length is 131072 but the request contains 537812 tokens"
              , "Please reduce the length of the messages or completion"
              , "This endpoint's maximum context length is 128000 tokens. However, you requested about 200000 tokens"
              , "the request exceeds the available context size, try increasing it"
              , "tokens to keep from the initial prompt is greater than the context length"
              , "prompt token count of 200000 exceeds the limit of 128000"
              , "invalid params, context window exceeds limit"
              , "Your request exceeded model token limit: 262144 (requested: 300000)"
              , "Prompt contains 300000 tokens ... too large for model with 131072 maximum context length"
              , "Range of input length should be [1, 98304]"
              , "model_context_window_exceeded"
              ]
        mapM_ (\t -> assertBool (T.unpack t) (isContextOverflow (errorMessage t) Nothing)) samples
    , testCase "溢出模式共 28 个" $ length getOverflowPatterns @?= 28
    ]
