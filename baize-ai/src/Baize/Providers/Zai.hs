-- Z.AI 提供商，对应上游 providers/zai.ts。
module Baize.Providers.Zai (zaiProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Z.AI 提供商：环境变量 ZAI_API_KEY 或存储的密钥，模型取自内置目录。
zaiProvider :: IO Provider
zaiProvider =
  createProvider $
    builtinProviderOptions
      "zai"
      "Z.AI"
      (Just "https://api.z.ai/api/coding/paas/v4")
      (ApiKeyOnly (envApiKeyAuth "Z.AI API key" ["ZAI_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
