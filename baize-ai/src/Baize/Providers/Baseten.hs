-- Baseten 提供商，对应上游 providers/baseten.ts。Baseten 在 /v1/systemone 提供 TypeSafe 的 System One 协议。
module Baize.Providers.Baseten (basetenProvider) where

import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import Baize.Types (ClassifierApi (TypesafeSystemOne), classifierApiText)
import qualified Data.Map.Strict as Map

-- | Baseten 提供商：环境变量 BASETEN_API_KEY 或存储的密钥。
basetenProvider :: IO Provider
basetenProvider =
  createProvider
    ( builtinProviderOptions
        "baseten"
        "Baseten"
        (Just "https://inference.baseten.co/v1")
        (ApiKeyOnly (envApiKeyAuth "Baseten API key" ["BASETEN_API_KEY"]))
        (chatByApi [someChatApi openAICompletionsApi])
    )
      { cpClassifiers = Map.fromList [(classifierApiText TypesafeSystemOne, typesafeSystemOneApi)]
      }
