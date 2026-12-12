{-# LANGUAGE DataKinds #-}

-- | 接入自建的 OpenAI Chat Completions 兼容服务。
module Baize.Providers.OpenAICompatible
  ( OpenAICompatibleAuth (..)
  , openAICompatibleProviderOptions
  ) where

import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Api.OpenAICompletions (openAICompletionsApi, openAICompletionsKeylessApi)
import Baize.Auth (ApiKeyAuth, ProviderAuth (ApiKeyOnly), keylessAuth)
import Baize.Provider (ChatImpl (ChatByApi), CreateProviderOptions (..), createProviderOptions, someChatApi)
import Baize.Types (AnyModel (AnyChat), Model, ModelFields (..), mapModelFields, someModelOf)
import Data.Text (Text)

-- | 兼容服务是否需要密钥。选择无需认证时才允许在没有密钥或认证头的情况下发送请求。
data OpenAICompatibleAuth
  = CompatibleApiKey ApiKeyAuth
  | CompatibleKeyless

-- | 由提供方编号、基础地址、认证和聊天模型列表生成 'createProviderOptions' 同类的配置。
-- 基础地址通常以 @/v1@ 结尾，不含 @/chat/completions@。提供方编号和基础地址会写入每个模型，
-- 不改模型编号、思考等级映射或 API 兼容设置。需要额外能力时可更新返回的配置，再交给 @createProvider@。
openAICompatibleProviderOptions :: Text -> Text -> OpenAICompatibleAuth -> [Model 'OpenAICompletions] -> CreateProviderOptions
openAICompatibleProviderOptions provider baseUrl authentication models =
  (createProviderOptions provider (ApiKeyOnly auth) (ChatByApi [someChatApi api] mempty))
    { cpBaseUrl = Just baseUrl
    , cpModels = map (AnyChat . someModelOf . mapModelFields setEndpoint) models
    }
  where
    (auth, api) = case authentication of
      CompatibleApiKey apiKey -> (apiKey, openAICompletionsApi)
      CompatibleKeyless -> (keylessAuth provider, openAICompletionsKeylessApi)
    setEndpoint fields = fields {mfProvider = provider, mfBaseUrl = baseUrl}
