-- Qwen Token Plan Individual 提供商，对应上游 providers/qwen-token-plan-individual.ts。
module Baize.Providers.QwenTokenPlanIndividual (qwenTokenPlanIndividualProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Qwen Token Plan Individual 提供商：环境变量 QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY / QWEN_TOKEN_PLAN_API_KEY 或存储的密钥，模型取自内置目录。
qwenTokenPlanIndividualProvider :: IO Provider
qwenTokenPlanIndividualProvider =
  createProvider $
    builtinProviderOptions
      "qwen-token-plan-individual"
      "Qwen Token Plan Individual"
      (Just "https://token-plan.maas.qwencloudapi.com/compatible-mode/v1")
      (ApiKeyOnly (envApiKeyAuth "Qwen Token Plan Individual API key" ["QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY", "QWEN_TOKEN_PLAN_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
