-- Mistral 提供商，对应上游 providers/mistral.ts。
module Baize.Providers.Mistral (mistralProvider) where

import Baize.Api.MistralConversations (mistralConversationsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Mistral 提供商：环境变量 MISTRAL_API_KEY 或存储的密钥，模型取自内置目录。
mistralProvider :: IO Provider
mistralProvider =
  createProvider $
    builtinProviderOptions
      "mistral"
      "Mistral"
      (Just "https://api.mistral.ai")
      (ApiKeyOnly (envApiKeyAuth "Mistral API key" ["MISTRAL_API_KEY"]))
      (chatByApi [someChatApi mistralConversationsApi])
