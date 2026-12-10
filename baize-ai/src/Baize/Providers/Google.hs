-- Google 提供商，对应上游 providers/google.ts。
module Baize.Providers.Google (googleProvider) where

import Baize.Api.GoogleGenerativeAI (googleGenerativeAIApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Google 提供商：环境变量 GEMINI_API_KEY 或存储的密钥，模型取自内置目录。
googleProvider :: IO Provider
googleProvider =
  createProvider $
    builtinProviderOptions
      "google"
      "Google"
      (Just "https://generativelanguage.googleapis.com/v1beta")
      (ApiKeyOnly (envApiKeyAuth "Gemini API key" ["GEMINI_API_KEY"]))
      (chatByApi [someChatApi googleGenerativeAIApi])
