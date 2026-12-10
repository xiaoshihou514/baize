-- Meta 提供商，对应上游 providers/meta.ts：API 密钥或订阅登录。
module Baize.Providers.Meta (metaProvider) where

import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.OAuth.Meta (metaOAuth)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)

-- | Meta 提供商：环境变量 META_API_KEY、存储的密钥或 OAuth 订阅。
metaProvider :: IO Provider
metaProvider =
  createProvider $
    builtinProviderOptions
      "meta"
      "Meta"
      (Just "https://api.meta.ai/v1")
      ( ApiKeyAndOAuth
          (envApiKeyAuth "Meta Model API key" ["META_API_KEY"])
          (oauthLabels "Meta (Muse subscription)" True (Just "Sign in with Meta") Nothing metaOAuth)
      )
      (chatByApi [someChatApi openAIResponsesApi])
