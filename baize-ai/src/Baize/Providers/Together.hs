-- Together 提供商，对应上游 providers/together.ts。
module Baize.Providers.Together (togetherProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Together 提供商：环境变量 TOGETHER_API_KEY 或存储的密钥，模型取自内置目录。
togetherProvider :: IO Provider
togetherProvider =
  createProvider $
    builtinProviderOptions
      "together"
      "Together"
      (Just "https://api.together.ai/v1")
      (ApiKeyOnly (envApiKeyAuth "Together API key" ["TOGETHER_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
