-- MiniMax 提供商，对应上游 providers/minimax.ts。
module Baize.Providers.MiniMax (minimaxProvider) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | MiniMax 提供商：环境变量 MINIMAX_API_KEY 或存储的密钥，模型取自内置目录。
minimaxProvider :: IO Provider
minimaxProvider =
  createProvider $
    builtinProviderOptions
      "minimax"
      "MiniMax"
      (Just "https://api.minimax.io/anthropic")
      (ApiKeyOnly (envApiKeyAuth "MiniMax API key" ["MINIMAX_API_KEY"]))
      (chatByApi [someChatApi anthropicMessagesApi])
