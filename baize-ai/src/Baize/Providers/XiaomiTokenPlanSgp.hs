-- Xiaomi Token Plan SGP 提供商，对应上游 providers/xiaomi-token-plan-sgp.ts。
module Baize.Providers.XiaomiTokenPlanSgp (xiaomiTokenPlanSgpProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Xiaomi Token Plan SGP 提供商：环境变量 XIAOMI_TOKEN_PLAN_SGP_API_KEY 或存储的密钥，模型取自内置目录。
xiaomiTokenPlanSgpProvider :: IO Provider
xiaomiTokenPlanSgpProvider =
  createProvider $
    builtinProviderOptions
      "xiaomi-token-plan-sgp"
      "Xiaomi Token Plan SGP"
      (Just "https://token-plan-sgp.xiaomimimo.com/v1")
      (ApiKeyOnly (envApiKeyAuth "Xiaomi Token Plan SGP API key" ["XIAOMI_TOKEN_PLAN_SGP_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
