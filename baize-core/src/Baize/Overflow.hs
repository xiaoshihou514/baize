-- 上下文溢出的判定，对应上游 utils/overflow.ts。
--
-- 各提供商在输入超出上下文窗口或请求超出字节上限时返回的错误消息各不相同，这里按正则识别
-- （示例见每个模式旁的注释）。正则以 PCRE 实现，大小写不敏感，在模块顶层编译一次。
module Baize.Overflow
  ( isContextOverflow
  , isRecoverableLength
  , getOverflowPatterns
  ) where

import Baize.Types (AssistantMessage (..), StopReason (..), Usage (..))
import Baize.Validation.Regex (JsRegex, jsRegexCaseless, regexTest)

-- 识别溢出错误的模式。
overflowPatterns :: [JsRegex]
overflowPatterns =
  map
    jsRegexCaseless
    [ "prompt (?:is )?too long" -- Anthropic 与 z.ai 的词元溢出
    , "prompt exceeds max length" -- z.ai 国内端点的词元溢出
    , "(?<![a-z0-9_])request_too_large(?![a-z0-9_])" -- Anthropic 的请求字节上限错误码，不能是更长标识符的一部分
    , "decoded body exceeds \\d+ bytes" -- OpenCode Go 的请求字节上限，以 HTTP 400 返回
    , "input is too long for requested model" -- Amazon Bedrock
    , "exceeds the context window" -- OpenAI（Completions 与 Responses）
    , "exceeds (?:the )?(?:model'?s )?maximum context length(?: of [\\d,]+ tokens?|\\s*\\([\\d,]+\\))" -- OpenAI 兼容的代理（LiteLLM）
    , "context window exceeded" -- LiteLLM 调用前的检查（ContextWindowExceededError）
    , "input token count.*exceeds the maximum" -- Google（Gemini）
    , "maximum prompt length is \\d+" -- xAI（Grok）
    , "reduce the length of the messages" -- Groq
    , "maximum context length is \\d+ tokens" -- OpenRouter（多数后端）
    , "exceeds (?:the )?maximum allowed input length of [\\d,]+ tokens?" -- OpenRouter/Poolside
    , "input \\(\\d+ tokens\\) is longer than the model'?s context length \\(\\d+ tokens\\)" -- Together AI
    , "exceeds the limit of \\d+" -- GitHub Copilot
    , "exceeds the available context size" -- llama.cpp 服务器
    , "greater than the context length" -- LM Studio
    , "context window exceeds limit" -- MiniMax
    , "exceeded model token limit" -- Kimi For Coding
    , "too large for model with \\d+ maximum context length" -- Mistral
    , "prompt has [\\d,]+ tokens?, but the configured context size is [\\d,]+ tokens?" -- DS4 服务器
    , "model_context_window_exceeded" -- z.ai 以错误文本给出的非标准 finish_reason
    , "prompt too long; exceeded (?:max )?context length" -- Ollama 明确的溢出错误
    , "range of input length should be" -- DashScope / 通义千问 Token Plan
    , "context[_ ]length[_ ]exceeded" -- 通用兜底
    , "too many tokens" -- 通用兜底
    , "token limit exceeded" -- 通用兜底
    , -- HTTP 413 表示请求大小溢出，与提供商与消息体无关。匹配原始 SDK 错误与 formatProviderError 的前缀，
      -- 不匹配消息体里提到的状态码。
      "^(?:[\\w -]+ API (?:error|错误) \\(413\\):|413(?:\\s|:|$))"
    ]
{-# NOINLINE overflowPatterns #-}

-- Cerebras 不带消息体的 400/413。
cerebrasBodylessOverflowPattern :: JsRegex
cerebrasBodylessOverflowPattern = jsRegexCaseless "^4(?:00|13)\\s*(?:(?:status code)?\\s*\\(no body\\)|状态码（无响应体）)"
{-# NOINLINE cerebrasBodylessOverflowPattern #-}

-- 表示非溢出错误（限流、服务端错误）的模式。匹配这些的消息即使也匹配溢出模式，也不算溢出。
-- 例如 Bedrock 把限流写成 "ThrottlingException: Too many tokens, please wait before trying again."，
-- 它会匹配 /too many tokens/。
nonOverflowPatterns :: [JsRegex]
nonOverflowPatterns =
  map
    jsRegexCaseless
    [ "^(?:(?:Throttling error|Service unavailable):|(?:限流错误|服务暂不可用)：)" -- AWS Bedrock 的非溢出错误（formatBedrockError 的可读前缀）
    , "rate limit" -- 通用限流
    , "too many requests" -- 通用的 HTTP 429 措辞
    ]
{-# NOINLINE nonOverflowPatterns #-}

-- | 一条助手消息是否表示上下文溢出。三种情形：
--
--   1. 出错且错误消息匹配某个提供商的溢出模式（多数提供商）；
--   2. 静默溢出：请求成功，但 input + cacheRead 超过上下文窗口（z.ai）；
--   3. 长度停止溢出：服务端截断超长输入填满窗口，以 length 停止且输出为 0（小米 MiMo）。
--
-- 后两种需要给出上下文窗口（0 视同未给出）。
isContextOverflow :: AssistantMessage -> Maybe Int -> Bool
isContextOverflow message contextWindow = errorOverflow || silentOverflow || lengthStopOverflow
  where
    usage = amUsage message
    inputTokens = usageInput usage + usageCacheRead usage
    window = case contextWindow of
      Just w | w /= 0 -> Just w
      _ -> Nothing
    errorOverflow = case (amStopReason message, amErrorMessage message) of
      (StopError, Just text)
        | text /= "" && not (any (`regexTest` text) nonOverflowPatterns) ->
            any (`regexTest` text) overflowPatterns
              || (amProvider message == "cerebras" && regexTest cerebrasBodylessOverflowPattern text)
      _ -> False
    silentOverflow = case window of
      Just w -> amStopReason message == StopStop && inputTokens > w
      Nothing -> False
    lengthStopOverflow = case window of
      Just w ->
        amStopReason message == StopLength
          && usageOutput usage == 0
          && (fromIntegral inputTokens :: Double) >= fromIntegral w * 0.99
      Nothing -> False

-- | 以 length 停止、但输出低于期望上限：可能是上下文压力或提供商截断，调用方可以压缩后重试一次。
-- 『desiredMaxOutput』必须是按上下文收紧之前的原始上限。
isRecoverableLength :: AssistantMessage -> Int -> Bool
isRecoverableLength message desiredMaxOutput =
  amStopReason message == StopLength && desiredMaxOutput > 0 && usageOutput (amUsage message) < desiredMaxOutput

-- | 溢出模式，供测试使用。
getOverflowPatterns :: [JsRegex]
getOverflowPatterns = overflowPatterns
