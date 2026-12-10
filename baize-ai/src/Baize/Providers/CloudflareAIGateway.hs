-- Cloudflare AI Gateway 提供商，对应上游 providers/cloudflare-ai-gateway.ts。
module Baize.Providers.CloudflareAIGateway (cloudflareAIGatewayProvider) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.CloudflareAuth (cloudflareAIGatewayAuth)
import Baize.Providers.CloudflareStream (cloudflareStreams)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)

-- | Cloudflare AI Gateway 提供商。
--
-- 分派表固定包含三种 API：models.dev 的网关目录会时有时无地列出 workers-ai/*
-- （openai-completions）条目，只按目录推断会在目录恰好没有这类条目时拒绝它们。
cloudflareAIGatewayProvider :: IO Provider
cloudflareAIGatewayProvider =
  createProvider $
    builtinProviderOptions
      "cloudflare-ai-gateway"
      "Cloudflare AI Gateway"
      Nothing
      (ApiKeyOnly cloudflareAIGatewayAuth)
      ( chatByApi
          [ someChatApi (cloudflareStreams anthropicMessagesApi)
          , someChatApi (cloudflareStreams openAICompletionsApi)
          , someChatApi (cloudflareStreams openAIResponsesApi)
          ]
      )
