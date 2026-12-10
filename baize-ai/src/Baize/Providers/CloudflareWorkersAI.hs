-- Cloudflare Workers AI 提供商，对应上游 providers/cloudflare-workers-ai.ts。
module Baize.Providers.CloudflareWorkersAI (cloudflareWorkersAIProvider) where

import Baize.Api.CloudflareWorkersAISystemOne (cloudflareWorkersAISystemOneApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider
import Baize.Providers.CloudflareAuth (cloudflareWorkersAIAuth)
import Baize.Providers.CloudflareStream (cloudflareClassifier, cloudflareStreams)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import Baize.Types (ClassifierApi (CloudflareWorkersAISystemOne), classifierApiText)
import qualified Data.Map.Strict as Map

-- | Cloudflare Workers AI 提供商：端点里的账户 id 来自解析出的提供商 env。
cloudflareWorkersAIProvider :: IO Provider
cloudflareWorkersAIProvider =
  createProvider
    ( builtinProviderOptions
        "cloudflare-workers-ai"
        "Cloudflare Workers AI"
        Nothing
        (ApiKeyOnly cloudflareWorkersAIAuth)
        (chatByApi [someChatApi (cloudflareStreams openAICompletionsApi)])
    )
      { cpClassifiers =
          Map.fromList [(classifierApiText CloudflareWorkersAISystemOne, cloudflareClassifier cloudflareWorkersAISystemOneApi)]
      }
