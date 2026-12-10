{-# LANGUAGE DataKinds #-}

-- OpenAIResponses API，对应上游 api/openai-responses.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenAIResponses (openAIResponsesApi) where

import Baize.Api (ApiKind (OpenAIResponses))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | OpenAIResponses 的实现。
openAIResponsesApi :: ChatApi 'OpenAIResponses
openAIResponsesApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The OpenAIResponses API is not migrated yet")
