-- Cerebras 提供商，对应上游 providers/cerebras.ts。
module Baize.Providers.Cerebras (cerebrasProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Cerebras 提供商：环境变量 CEREBRAS_API_KEY 或存储的密钥，模型取自内置目录。
cerebrasProvider :: IO Provider
cerebrasProvider =
  createProvider $
    builtinProviderOptions
      "cerebras"
      "Cerebras"
      (Just "https://api.cerebras.ai/v1")
      (ApiKeyOnly (envApiKeyAuth "Cerebras API key" ["CEREBRAS_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
