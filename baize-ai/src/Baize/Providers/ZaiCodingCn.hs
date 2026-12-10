-- Z.AI Coding CN 提供商，对应上游 providers/zai-coding-cn.ts。
module Baize.Providers.ZaiCodingCn (zaiCodingCnProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Z.AI Coding CN 提供商：环境变量 ZAI_CODING_CN_API_KEY 或存储的密钥，模型取自内置目录。
zaiCodingCnProvider :: IO Provider
zaiCodingCnProvider =
  createProvider $
    builtinProviderOptions
      "zai-coding-cn"
      "Z.AI Coding CN"
      (Just "https://open.bigmodel.cn/api/coding/paas/v4")
      (ApiKeyOnly (envApiKeyAuth "Z.AI Coding CN API key" ["ZAI_CODING_CN_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
