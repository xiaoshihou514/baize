-- OpenCode Go 提供商，对应上游 providers/opencode-go.ts：四种聊天 API 都带上 OpenCode 的会话头。
module Baize.Providers.OpenCodeGo (opencodeGoProvider) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.GoogleGenerativeAI (googleGenerativeAIApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import Baize.Providers.OpenCodeHeaders (withOpenCodeSessionHeader)
import Baize.Types (ClassifierApi (TypesafeSystemOne), classifierApiText)
import qualified Data.Map.Strict as Map

-- | OpenCode Go 提供商：环境变量 OPENCODE_API_KEY 或存储的密钥。分类模型的 System One 协议在 /inference/go/systemone/v1/systemone。
opencodeGoProvider :: IO Provider
opencodeGoProvider =
  createProvider
    ( builtinProviderOptions
        "opencode-go"
        "OpenCode Go"
        Nothing
        (ApiKeyOnly (envApiKeyAuth "OpenCode API key" ["OPENCODE_API_KEY"]))
        ( chatByApi
            [ someChatApi (withOpenCodeSessionHeader anthropicMessagesApi)
            , someChatApi (withOpenCodeSessionHeader googleGenerativeAIApi)
            , someChatApi (withOpenCodeSessionHeader openAICompletionsApi)
            , someChatApi (withOpenCodeSessionHeader openAIResponsesApi)
            ]
        )
    )
      { cpClassifiers = Map.fromList [(classifierApiText TypesafeSystemOne, typesafeSystemOneApi)]
      }
