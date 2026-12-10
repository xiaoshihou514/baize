-- xAI 提供商，对应上游 providers/xai.ts：API 密钥或订阅登录。
module Baize.Providers.XAI (xaiProvider) where

import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.OAuth.XAI (xaiOAuth)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)

-- | xAI 提供商：环境变量 XAI_API_KEY、存储的密钥或 OAuth 订阅。
xaiProvider :: IO Provider
xaiProvider =
  createProvider $
    builtinProviderOptions
      "xai"
      "xAI"
      (Just "https://api.x.ai/v1")
      ( ApiKeyAndOAuth
          (envApiKeyAuth "xAI API key" ["XAI_API_KEY"])
          (oauthLabels "xAI (Grok/X subscription)" True (Just "Sign in with SuperGrok or X Premium") Nothing xaiOAuth)
      )
      (chatByApi [someChatApi openAIResponsesApi])
