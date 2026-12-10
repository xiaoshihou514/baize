-- DeepSeek 提供商，对应上游 providers/deepseek.ts。
module Baize.Providers.DeepSeek (deepseekProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | DeepSeek 提供商：环境变量 DEEPSEEK_API_KEY 或存储的密钥，模型取自内置目录。
deepseekProvider :: IO Provider
deepseekProvider =
  createProvider $
    builtinProviderOptions
      "deepseek"
      "DeepSeek"
      (Just "https://api.deepseek.com")
      (ApiKeyOnly (envApiKeyAuth "DeepSeek API key" ["DEEPSEEK_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
