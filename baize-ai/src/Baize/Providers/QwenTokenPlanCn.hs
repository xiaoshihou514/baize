-- Qwen Token Plan Team CN 提供商，对应上游 providers/qwen-token-plan-cn.ts。
module Baize.Providers.QwenTokenPlanCn (qwenTokenPlanCnProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Qwen Token Plan Team CN 提供商：环境变量 QWEN_TOKEN_PLAN_TEAM_CN_API_KEY / QWEN_TOKEN_PLAN_CN_API_KEY 或存储的密钥，模型取自内置目录。
qwenTokenPlanCnProvider :: IO Provider
qwenTokenPlanCnProvider =
  createProvider $
    builtinProviderOptions
      "qwen-token-plan-cn"
      "Qwen Token Plan Team CN"
      (Just "https://token-plan.maas.qianwenaiapi.com/compatible-mode/v1")
      (ApiKeyOnly (envApiKeyAuth "Qwen Token Plan Team CN API key" ["QWEN_TOKEN_PLAN_TEAM_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
