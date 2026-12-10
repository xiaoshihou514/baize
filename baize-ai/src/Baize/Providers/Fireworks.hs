-- Fireworks 提供商，对应上游 providers/fireworks.ts。按模型的 API 分派到 Anthropic Messages 或 OpenAI Completions。
module Baize.Providers.Fireworks (fireworksProvider) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Fireworks 提供商：环境变量 FIREWORKS_API_KEY 或存储的密钥，模型取自内置目录。
fireworksProvider :: IO Provider
fireworksProvider =
  createProvider $
    builtinProviderOptions
      "fireworks"
      "Fireworks"
      (Just "https://api.fireworks.ai/inference")
      (ApiKeyOnly (envApiKeyAuth "Fireworks API key" ["FIREWORKS_API_KEY"]))
      (chatByApi [someChatApi anthropicMessagesApi, someChatApi openAICompletionsApi])
