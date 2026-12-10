-- Vercel AI Gateway 提供商，对应上游 providers/vercel-ai-gateway.ts。AI Gateway 在 /typesafe/v1/systemone 提供 TypeSafe 的 System One 协议。
module Baize.Providers.VercelAIGateway (vercelAIGatewayProvider) where

import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import Baize.Types (ClassifierApi (TypesafeSystemOne), classifierApiText)
import qualified Data.Map.Strict as Map

-- | Vercel AI Gateway 提供商：环境变量 AI_GATEWAY_API_KEY 或存储的密钥。
vercelAIGatewayProvider :: IO Provider
vercelAIGatewayProvider =
  createProvider
    ( builtinProviderOptions
        "vercel-ai-gateway"
        "Vercel AI Gateway"
        (Just "https://ai-gateway.vercel.sh")
        (ApiKeyOnly (envApiKeyAuth "Vercel AI Gateway API key" ["AI_GATEWAY_API_KEY"]))
        (chatByApi [someChatApi anthropicMessagesApi])
    )
      { cpClassifiers = Map.fromList [(classifierApiText TypesafeSystemOne, typesafeSystemOneApi)]
      }
