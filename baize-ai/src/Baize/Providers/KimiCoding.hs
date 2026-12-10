-- Kimi For Coding 提供商，对应上游 providers/kimi-coding.ts：API 密钥或订阅登录。
module Baize.Providers.KimiCoding (kimiCodingProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.OAuth.KimiCoding (kimiCodingOAuth)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)

-- | Kimi For Coding 提供商：环境变量 KIMI_API_KEY、存储的密钥或 OAuth 订阅。
kimiCodingProvider :: IO Provider
kimiCodingProvider =
  createProvider $
    builtinProviderOptions
      "kimi-coding"
      "Kimi For Coding"
      (Just "https://api.kimi.com/coding/v1")
      ( ApiKeyAndOAuth
          (envApiKeyAuth "Kimi API key" ["KIMI_API_KEY"])
          (oauthLabels "Kimi Code (subscription)" True (Just "Sign in with Kimi Code") Nothing kimiCodingOAuth)
      )
      (chatByApi [someChatApi openAICompletionsApi])
