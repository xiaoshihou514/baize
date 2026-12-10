{-# LANGUAGE DataKinds #-}

-- AzureOpenAIResponses API，对应上游 api/azure-openai-responses.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.AzureOpenAIResponses (azureOpenAIResponsesApi) where

import Baize.Api (ApiKind (AzureOpenAIResponses))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | AzureOpenAIResponses 的实现。
azureOpenAIResponsesApi :: ChatApi 'AzureOpenAIResponses
azureOpenAIResponsesApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The AzureOpenAIResponses API is not migrated yet")
