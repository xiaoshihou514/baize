-- Xiaomi 提供商，对应上游 providers/xiaomi.ts。
module Baize.Providers.Xiaomi (xiaomiProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Xiaomi 提供商：环境变量 XIAOMI_API_KEY 或存储的密钥，模型取自内置目录。
xiaomiProvider :: IO Provider
xiaomiProvider =
  createProvider $
    builtinProviderOptions
      "xiaomi"
      "Xiaomi"
      (Just "https://api.xiaomimimo.com/v1")
      (ApiKeyOnly (envApiKeyAuth "Xiaomi API key" ["XIAOMI_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
