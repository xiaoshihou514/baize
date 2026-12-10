-- Xiaomi Token Plan CN 提供商，对应上游 providers/xiaomi-token-plan-cn.ts。
module Baize.Providers.XiaomiTokenPlanCn (xiaomiTokenPlanCnProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Xiaomi Token Plan CN 提供商：环境变量 XIAOMI_TOKEN_PLAN_CN_API_KEY 或存储的密钥，模型取自内置目录。
xiaomiTokenPlanCnProvider :: IO Provider
xiaomiTokenPlanCnProvider =
  createProvider $
    builtinProviderOptions
      "xiaomi-token-plan-cn"
      "Xiaomi Token Plan CN"
      (Just "https://token-plan-cn.xiaomimimo.com/v1")
      (ApiKeyOnly (envApiKeyAuth "Xiaomi Token Plan CN API key" ["XIAOMI_TOKEN_PLAN_CN_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
