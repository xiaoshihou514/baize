-- OpenAI 提供商，对应上游 providers/openai.ts：Responses API 的聊天模型与 Decisions API 的分类模型。
module Baize.Providers.OpenAI
  ( openaiProvider
  , openaiAvailableModels
  ) where

import Baize.Api.OpenAIDecisions (openAIDecisionsApi)
import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (Credential (..), ProviderAuth (..))
import Baize.OAuth.OpenAIChatGPT (openaiChatGPTOAuth)
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)
import Baize.Types (AnyModel (..), ClassifierApi (OpenAIDecisions), classifierApiText)
import qualified Data.Map.Strict as Map

-- | OpenAI 提供商：OPENAI_API_KEY、存储的密钥或 ChatGPT 订阅登录。
openaiProvider :: IO Provider
openaiProvider =
  createProvider
    ( builtinProviderOptions
        "openai"
        "OpenAI"
        (Just "https://api.openai.com/v1")
        ( ApiKeyAndOAuth
            (envApiKeyAuth "OpenAI API key" ["OPENAI_API_KEY"])
            (oauthLabels "OpenAI (ChatGPT subscription)" True (Just "Sign in with ChatGPT") Nothing openaiChatGPTOAuth)
        )
        (chatByApi [someChatApi openAIResponsesApi])
    )
      { cpFilterAllModels = Just openaiAvailableModels
      , cpClassifiers = Map.fromList [(classifierApiText OpenAIDecisions, openAIDecisionsApi)]
      }

-- | 按凭据可用的模型：ChatGPT 登录的令牌只能访问 Responses API，Decisions API 拒绝它们，
-- 所以 OAuth 凭据下隐藏分类模型。
openaiAvailableModels :: [AnyModel] -> Maybe Credential -> [AnyModel]
openaiAvailableModels models = \case
  Just OAuthCredentialOf {} -> [model | model <- models, not (isClassifier model)]
  _ -> models
  where
    isClassifier AnyClassifier {} = True
    isClassifier _ = False
