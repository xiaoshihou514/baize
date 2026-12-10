-- TypeSafe 提供商，对应上游 providers/typesafe.ts：只有分类模型。
module Baize.Providers.Typesafe (typesafeProvider) where

import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions)
import Baize.Types (ClassifierApi (TypesafeSystemOne), classifierApiText)
import qualified Data.Map.Strict as Map

-- | TypeSafe 提供商：环境变量 TYPESAFE_API_KEY 或存储的密钥。没有默认的 baseUrl，模型自带。
typesafeProvider :: IO Provider
typesafeProvider =
  createProvider
    ( builtinProviderOptions
        "typesafe"
        "TypeSafe"
        Nothing
        (ApiKeyOnly (envApiKeyAuth "TypeSafe API key" ["TYPESAFE_API_KEY"]))
        NoChat
    )
      { cpClassifiers = Map.fromList [(classifierApiText TypesafeSystemOne, typesafeSystemOneApi)]
      }
