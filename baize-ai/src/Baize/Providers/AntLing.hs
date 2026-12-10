-- Ant Ling 提供商，对应上游 providers/ant-ling.ts。
module Baize.Providers.AntLing (antLingProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Ant Ling 提供商：环境变量 ANT_LING_API_KEY 或存储的密钥，模型取自内置目录。
antLingProvider :: IO Provider
antLingProvider =
  createProvider $
    builtinProviderOptions
      "ant-ling"
      "Ant Ling"
      (Just "https://api.ant-ling.com/v1")
      (ApiKeyOnly (envApiKeyAuth "Ant Ling API key" ["ANT_LING_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
