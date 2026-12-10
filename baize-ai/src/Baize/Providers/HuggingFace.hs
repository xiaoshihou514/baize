-- Hugging Face 提供商，对应上游 providers/huggingface.ts。
module Baize.Providers.HuggingFace (huggingfaceProvider) where

import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Hugging Face 提供商：环境变量 HF_TOKEN 或存储的密钥，模型取自内置目录。
huggingfaceProvider :: IO Provider
huggingfaceProvider =
  createProvider $
    builtinProviderOptions
      "huggingface"
      "Hugging Face"
      (Just "https://router.huggingface.co/v1")
      (ApiKeyOnly (envApiKeyAuth "Hugging Face token" ["HF_TOKEN"]))
      (chatByApi [someChatApi openAICompletionsApi])
