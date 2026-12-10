-- GitHub Copilot 提供商，对应上游 providers/github-copilot.ts。
module Baize.Providers.GithubCopilot
  ( githubCopilotProvider
  , copilotV1
  , accountModelIds
  , copilotAvailableModels
  , copilotAvailableAllModels
  ) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Api.OpenAIDecisions (openAIDecisionsApi)
import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types
import Baize.OAuth.GithubCopilot (githubCopilotOAuth)
import Baize.Provider
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)
import Baize.Types
import qualified Data.Aeson as A
import Data.Foldable (toList)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Key (Key)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | GitHub Copilot 提供商：COPILOT_GITHUB_TOKEN、存储的令牌或 GitHub 登录。
--
-- 登录时从账户的 /models 目录记下可用的模型 id；有记录时只列出这些模型。决策模型不在账户的
-- 选择器目录里，所以分类模型另记一份。
githubCopilotProvider :: IO Provider
githubCopilotProvider =
  createProvider
    ( builtinProviderOptions
        "github-copilot"
        "GitHub Copilot"
        (Just "https://api.individual.githubcopilot.com")
        ( ApiKeyAndOAuth
            (envApiKeyAuth "GitHub Copilot token" ["COPILOT_GITHUB_TOKEN"])
            (oauthLabels "GitHub Copilot" True Nothing Nothing githubCopilotOAuth)
        )
        (chatByApi [someChatApi anthropicMessagesApi, someChatApi openAICompletionsApi, someChatApi openAIResponsesApi])
    )
      { cpFilterModels = Just copilotAvailableModels
      , cpFilterAllModels = Just copilotAvailableAllModels
      , cpClassifiers =
          Map.fromList
            [ (classifierApiText OpenAIDecisions, copilotV1 openAIDecisionsApi)
            , (classifierApiText TypesafeSystemOne, copilotV1 typesafeSystemOneApi)
            ]
      }

-- | Copilot 的分类 API 在 /v1 之下（/v1/systemone、/v1/decisions），聊天 API 没有版本前缀。
-- 登录把目录的 baseUrl 换成账户的端点，所以前缀在每次请求时加上。
copilotV1 :: ClassifierApi' -> ClassifierApi'
copilotV1 classifier = ClassifierApi' $ \model context options ->
  classifyWith classifier model {clfBaseUrl = T.dropWhileEnd (== '/') (clfBaseUrl model) <> "/v1"} context options

-- | OAuth 登录从账户的 /models 目录记在某个字段下的模型 id；API 密钥认证、或者记录之前的
-- 登录没有这份列表时为 Nothing。存储的凭据读自 auth.json，所以要检查形状。
accountModelIds :: Key -> Maybe Credential -> Maybe (Set.Set Text)
accountModelIds key = \case
  Just (OAuthCredentialOf credential) -> case KeyMap.lookup key (oaExtra credential) of
    Just (A.Array values) -> Set.fromList <$> traverse asText (toList values)
    _ -> Nothing
  _ -> Nothing
  where
    asText (A.String text) = Just text
    asText _ = Nothing

-- | 按账户记录的模型 id 过滤聊天模型。
copilotAvailableModels :: [SomeModel] -> Maybe Credential -> [SomeModel]
copilotAvailableModels models credential = case accountModelIds "availableModelIds" credential of
  Nothing -> models
  Just available -> [model | model <- models, Set.member (modelInfoId model) available]

-- | 按账户记录过滤各类型的模型：分类模型看 availableClassifierModelIds，其余看 availableModelIds。
copilotAvailableAllModels :: [AnyModel] -> Maybe Credential -> [AnyModel]
copilotAvailableAllModels models credential = filter keep models
  where
    chat = accountModelIds "availableModelIds" credential
    classifiers = accountModelIds "availableClassifierModelIds" credential
    keep model =
      let available = case model of
            AnyClassifier _ -> classifiers
            _ -> chat
       in maybe True (Set.member (modelInfoId model)) available
