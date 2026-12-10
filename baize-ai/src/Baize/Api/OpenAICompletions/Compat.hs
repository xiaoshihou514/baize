{-# LANGUAGE DataKinds #-}

-- OpenAI 兼容 Chat Completions 的兼容性解析，对应上游 openai-completions.ts 的 detectCompat 与 getCompat。
--
-- 几十家提供商说这个 API，各家在细节上不同：按提供商 id 与 baseUrl 推断一组默认值，
-- 模型的 compat 里写明的字段覆盖推断值。
module Baize.Api.OpenAICompletions.Compat
  ( ResolvedCompat (..)
  , detectCompat
  , resolveCompat
  ) where

import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Compat
import Baize.Types
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 解析后的兼容性设置。上游里可选的几个字段在这里仍是 Maybe 或有明确的缺省。
data ResolvedCompat = ResolvedCompat
  { rcSupportsStore :: !Bool
  , rcSupportsDeveloperRole :: !Bool
  , rcSupportsReasoningEffort :: !Bool
  , rcSupportsUsageInStreaming :: !Bool
  , rcSupportsFinishReason :: !Bool
  , rcMaxTokensField :: !MaxTokensField
  , rcRequiresToolResultName :: !Bool
  , rcRequiresAssistantAfterToolResult :: !Bool
  , rcRequiresNonNullAssistantContent :: !Bool
  , rcRequiresToolsWithToolHistory :: !Bool
  , rcRequiresThinkingAsText :: !Bool
  , rcRequiresReasoningContentOnAssistantMessages :: !Bool
  , rcThinkingFormat :: !ThinkingFormat
  -- ^ 已弃用的 FormatAntLing 在解析时换成 FormatDeepSeek。
  , rcOpenRouterRouting :: Maybe OpenRouterRouting
  , rcVercelGatewayRouting :: Maybe VercelGatewayRouting
  , rcChatTemplateKwargs :: Map Text ChatTemplateKwargValue
  , rcChatTemplateArgs :: Map Text ChatTemplateKwargValue
  , rcZaiToolStream :: !Bool
  , rcSupportsThinkingTokenBudget :: !Bool
  , rcThinkingTokenBudgetField :: Maybe ThinkingTokenBudgetField
  , rcSupportsStrictMode :: !Bool
  , rcSupportsOpenAIGrammarTools :: !Bool
  , rcSupportsMidConvoSystemMessages :: !Bool
  , rcSupportsMidConvoToolAdditions :: !Bool
  , rcCacheControlFormat :: Maybe CacheControlFormat
  , rcSendSessionAffinityHeaders :: !Bool
  , rcSessionAffinityFormat :: !SessionAffinityFormat
  , rcSupportsLongCacheRetention :: !Bool
  , rcPromptCacheKeyMode :: Maybe PromptCacheKeyMode
  -- ^ 未设置时按 auto 处理。
  , rcVllmPriority :: Maybe Double
  }
  deriving (Eq, Show)

-- | 由提供商 id 与 baseUrl 推断兼容性设置。模型没有 compat 时就用它；有 compat 时它是被覆盖的底子。
detectCompat :: Model 'OpenAICompletions -> ResolvedCompat
detectCompat model =
  ResolvedCompat
    { rcSupportsStore = not isNonStandard
    , rcSupportsDeveloperRole = isOpenAI
    , rcSupportsReasoningEffort =
        not isGrok && not isZai && not isMoonshot && not isTogether && not isCloudflareAiGateway && not isNvidia && not isAntLing
    , rcSupportsUsageInStreaming = True
    , rcSupportsFinishReason = True
    , rcMaxTokensField = if useMaxTokens then MaxTokens else MaxCompletionTokens
    , rcRequiresToolResultName = False
    , rcRequiresAssistantAfterToolResult = False
    , rcRequiresNonNullAssistantContent = False
    , rcRequiresToolsWithToolHistory = False
    , rcRequiresThinkingAsText = False
    , rcRequiresReasoningContentOnAssistantMessages = isDeepSeek
    , rcThinkingFormat = thinkingFormat
    , rcOpenRouterRouting = Nothing
    , rcVercelGatewayRouting = Nothing
    , rcChatTemplateKwargs = Map.empty
    , rcChatTemplateArgs = Map.empty
    , rcZaiToolStream = False
    , rcSupportsThinkingTokenBudget = False
    , rcThinkingTokenBudgetField = Nothing
    , -- 兼容 OpenAI 并不意味着支持严格的 JSON Schema 工具。
      rcSupportsStrictMode = False
    , rcSupportsOpenAIGrammarTools = False
    , rcSupportsMidConvoSystemMessages = False
    , rcSupportsMidConvoToolAdditions = False
    , rcCacheControlFormat =
        if provider == "openrouter" && "anthropic/" `T.isPrefixOf` modelIdOf model then Just CacheControlAnthropic else Nothing
    , rcSendSessionAffinityHeaders = isOpenRouter
    , rcSessionAffinityFormat = if isOpenRouter then SAFOpenRouter else SAFOpenAI
    , rcSupportsLongCacheRetention =
        not (isTogether || isCloudflareWorkersAI || isCloudflareAiGateway || isNvidia || isAntLing)
    , rcPromptCacheKeyMode = Nothing
    , rcVllmPriority = Nothing
    }
  where
    provider = modelProviderOf model
    baseUrl = modelBaseUrlOf model
    has fragment = fragment `T.isInfixOf` baseUrl
    isZai = provider `elem` ["zai", "zai-coding-cn"] || has "api.z.ai" || has "open.bigmodel.cn"
    isTogether = provider == "together" || has "api.together.ai" || has "api.together.xyz"
    isMoonshot = provider `elem` ["moonshotai", "moonshotai-cn"] || has "api.moonshot."
    isOpenRouter = provider == "openrouter" || has "openrouter.ai"
    isCloudflareWorkersAI = provider == "cloudflare-workers-ai" || has "api.cloudflare.com"
    isCloudflareAiGateway = provider == "cloudflare-ai-gateway" || has "gateway.ai.cloudflare.com"
    isNvidia = provider == "nvidia" || has "integrate.api.nvidia.com"
    isAntLing = provider == "ant-ling" || has "api.ant-ling.com"
    isCerebras = provider == "cerebras" || has "cerebras.ai"
    isDeepSeek = provider == "deepseek" || "deepseek.com" `T.isInfixOf` T.toLower baseUrl
    isGrok = provider == "xai" || has "api.x.ai"
    -- developer 角色是 OpenAI 自己的。别家的聊天模板常常拒绝它（#10741），而每家都接受 system，
    -- 所以默认只有 OpenAI 自己的 API 用 developer。
    isOpenAI = provider == "openai" || has "api.openai.com"
    isNonStandard =
      isNvidia
        || isCerebras
        || isGrok
        || isTogether
        || has "chutes.ai"
        || isDeepSeek
        || isZai
        || isMoonshot
        || provider == "opencode"
        || has "opencode.ai"
        || isCloudflareWorkersAI
        || isCloudflareAiGateway
        || isAntLing
    useMaxTokens =
      has "chutes.ai" || isDeepSeek || isMoonshot || isCloudflareAiGateway || isTogether || isNvidia || isAntLing || isZai
    thinkingFormat
      | isDeepSeek || isAntLing = FormatDeepSeek
      | isZai = FormatZai
      | isTogether = FormatTogether
      | isOpenRouter = FormatOpenRouter
      | otherwise = FormatOpenAI

-- | 模型的兼容性设置：先按提供商与 baseUrl 推断，再用模型 compat 里写明的字段覆盖。
resolveCompat :: Model 'OpenAICompletions -> ResolvedCompat
resolveCompat model = case modelCompat model of
  Nothing -> detected
  Just compat ->
    ResolvedCompat
      { rcSupportsStore = pick ocSupportsStore rcSupportsStore
      , rcSupportsDeveloperRole = pick ocSupportsDeveloperRole rcSupportsDeveloperRole
      , rcSupportsReasoningEffort = pick ocSupportsReasoningEffort rcSupportsReasoningEffort
      , rcSupportsUsageInStreaming = pick ocSupportsUsageInStreaming rcSupportsUsageInStreaming
      , rcSupportsFinishReason = pick ocSupportsFinishReason rcSupportsFinishReason
      , rcMaxTokensField = pick ocMaxTokensField rcMaxTokensField
      , rcRequiresToolResultName = pick ocRequiresToolResultName rcRequiresToolResultName
      , rcRequiresAssistantAfterToolResult = pick ocRequiresAssistantAfterToolResult rcRequiresAssistantAfterToolResult
      , rcRequiresNonNullAssistantContent = pick ocRequiresNonNullAssistantContent rcRequiresNonNullAssistantContent
      , rcRequiresToolsWithToolHistory = pick ocRequiresToolsWithToolHistory rcRequiresToolsWithToolHistory
      , rcRequiresThinkingAsText = pick ocRequiresThinkingAsText rcRequiresThinkingAsText
      , rcRequiresReasoningContentOnAssistantMessages =
          pick ocRequiresReasoningContentOnAssistantMessages rcRequiresReasoningContentOnAssistantMessages
      , rcThinkingFormat = case ocThinkingFormat compat of
          Just FormatAntLing -> FormatDeepSeek
          Just format -> format
          Nothing -> rcThinkingFormat detected
      , rcOpenRouterRouting = ocOpenRouterRouting compat
      , rcVercelGatewayRouting = maybeOverride ocVercelGatewayRouting rcVercelGatewayRouting
      , rcChatTemplateKwargs = pick ocChatTemplateKwargs rcChatTemplateKwargs
      , rcChatTemplateArgs = pick ocChatTemplateArgs rcChatTemplateArgs
      , rcZaiToolStream = pick ocZaiToolStream rcZaiToolStream
      , rcSupportsThinkingTokenBudget = pick ocSupportsThinkingTokenBudget rcSupportsThinkingTokenBudget
      , rcThinkingTokenBudgetField = maybeOverride ocThinkingTokenBudgetField rcThinkingTokenBudgetField
      , rcSupportsStrictMode = pick ocSupportsStrictMode rcSupportsStrictMode
      , rcSupportsOpenAIGrammarTools = pick ocSupportsOpenAIGrammarTools rcSupportsOpenAIGrammarTools
      , rcSupportsMidConvoSystemMessages = pick ocSupportsMidConvoSystemMessages rcSupportsMidConvoSystemMessages
      , rcSupportsMidConvoToolAdditions = pick ocSupportsMidConvoToolAdditions rcSupportsMidConvoToolAdditions
      , rcCacheControlFormat = maybeOverride ocCacheControlFormat rcCacheControlFormat
      , rcSendSessionAffinityHeaders = pick ocSendSessionAffinityHeaders rcSendSessionAffinityHeaders
      , rcSessionAffinityFormat = pick ocSessionAffinityFormat rcSessionAffinityFormat
      , rcSupportsLongCacheRetention = pick ocSupportsLongCacheRetention rcSupportsLongCacheRetention
      , rcPromptCacheKeyMode = ocPromptCacheKeyMode compat
      , rcVllmPriority = ocVllmPriority compat
      }
    where
      pick :: (OpenAICompletionsCompat -> Maybe a) -> (ResolvedCompat -> a) -> a
      pick field fallback = fromMaybe (fallback detected) (field compat)
      maybeOverride :: (OpenAICompletionsCompat -> Maybe a) -> (ResolvedCompat -> Maybe a) -> Maybe a
      maybeOverride field fallback = maybe (fallback detected) Just (field compat)
  where
    detected = detectCompat model
