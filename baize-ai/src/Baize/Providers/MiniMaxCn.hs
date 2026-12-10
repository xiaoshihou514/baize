-- MiniMax CN 提供商，对应上游 providers/minimax-cn.ts。
module Baize.Providers.MiniMaxCn (minimaxCnProvider) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | MiniMax CN 提供商：环境变量 MINIMAX_CN_API_KEY 或存储的密钥，模型取自内置目录。
minimaxCnProvider :: IO Provider
minimaxCnProvider =
  createProvider $
    builtinProviderOptions
      "minimax-cn"
      "MiniMax CN"
      (Just "https://api.minimaxi.com/anthropic")
      (ApiKeyOnly (envApiKeyAuth "MiniMax CN API key" ["MINIMAX_CN_API_KEY"]))
      (chatByApi [someChatApi anthropicMessagesApi])
