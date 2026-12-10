-- Qwen Token Plan Individual CN 提供商，对应上游 providers/qwen-token-plan-individual-cn.ts。
module Baize.Providers.QwenTokenPlanIndividualCn (qwenTokenPlanIndividualCnProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Qwen Token Plan Individual CN 提供商：环境变量 QWEN_TOKEN_PLAN_INDIVIDUAL_CN_API_KEY / QWEN_TOKEN_PLAN_CN_API_KEY 或存储的密钥，模型取自内置目录。
qwenTokenPlanIndividualCnProvider :: IO Provider
qwenTokenPlanIndividualCnProvider =
  createProvider $
    builtinProviderOptions
      "qwen-token-plan-individual-cn"
      "Qwen Token Plan Individual CN"
      (Just "https://token-plan.maas.qianwenaiapi.com/compatible-mode/v1")
      (ApiKeyOnly (envApiKeyAuth "Qwen Token Plan Individual CN API key" ["QWEN_TOKEN_PLAN_INDIVIDUAL_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
