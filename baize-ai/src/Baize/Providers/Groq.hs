-- Groq 提供商，对应上游 providers/groq.ts。
module Baize.Providers.Groq (groqProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Groq 提供商：环境变量 GROQ_API_KEY 或存储的密钥，模型取自内置目录。
groqProvider :: IO Provider
groqProvider =
  createProvider $
    builtinProviderOptions
      "groq"
      "Groq"
      (Just "https://api.groq.com/openai/v1")
      (ApiKeyOnly (envApiKeyAuth "Groq API key" ["GROQ_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
