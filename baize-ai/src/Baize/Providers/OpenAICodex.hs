-- OpenAI Codex 提供商，对应上游 providers/openai-codex.ts：只能用 ChatGPT Plus/Pro 订阅登录。
module Baize.Providers.OpenAICodex (openaiCodexProvider) where

import Baize.Api.OpenAICodexResponses (openAICodexResponsesApi)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.OAuth.OpenAICodex (openaiCodexOAuth)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)

-- | OpenAI Codex 提供商。
openaiCodexProvider :: IO Provider
openaiCodexProvider =
  createProvider $
    builtinProviderOptions
      "openai-codex"
      "OpenAI Codex"
      (Just "https://chatgpt.com/backend-api")
      (OAuthOnly (oauthLabels "OpenAI (ChatGPT Plus/Pro)" True Nothing Nothing openaiCodexOAuth))
      (chatByApi [someChatApi openAICodexResponsesApi])
