-- Moonshot AI CN 提供商，对应上游 providers/moonshotai-cn.ts。
module Baize.Providers.MoonshotAICn (moonshotaiCnProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Moonshot AI CN 提供商：环境变量 MOONSHOT_API_KEY 或存储的密钥，模型取自内置目录。
moonshotaiCnProvider :: IO Provider
moonshotaiCnProvider =
  createProvider $
    builtinProviderOptions
      "moonshotai-cn"
      "Moonshot AI CN"
      (Just "https://api.moonshot.cn/v1")
      (ApiKeyOnly (envApiKeyAuth "Moonshot AI API key" ["MOONSHOT_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
