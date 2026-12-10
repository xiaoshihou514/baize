-- Xiaomi Token Plan AMS 提供商，对应上游 providers/xiaomi-token-plan-ams.ts。
module Baize.Providers.XiaomiTokenPlanAms (xiaomiTokenPlanAmsProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Xiaomi Token Plan AMS 提供商：环境变量 XIAOMI_TOKEN_PLAN_AMS_API_KEY 或存储的密钥，模型取自内置目录。
xiaomiTokenPlanAmsProvider :: IO Provider
xiaomiTokenPlanAmsProvider =
  createProvider $
    builtinProviderOptions
      "xiaomi-token-plan-ams"
      "Xiaomi Token Plan AMS"
      (Just "https://token-plan-ams.xiaomimimo.com/v1")
      (ApiKeyOnly (envApiKeyAuth "Xiaomi Token Plan AMS API key" ["XIAOMI_TOKEN_PLAN_AMS_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
