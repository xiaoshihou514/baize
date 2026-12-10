-- NVIDIA 提供商，对应上游 providers/nvidia.ts。
module Baize.Providers.Nvidia (nvidiaProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | NVIDIA 提供商：环境变量 NVIDIA_API_KEY 或存储的密钥，模型取自内置目录。
nvidiaProvider :: IO Provider
nvidiaProvider =
  createProvider $
    builtinProviderOptions
      "nvidia"
      "NVIDIA"
      (Just "https://integrate.api.nvidia.com/v1")
      (ApiKeyOnly (envApiKeyAuth "NVIDIA API key" ["NVIDIA_API_KEY"]))
      (chatByApi [someChatApi openAICompletionsApi])
