{-# LANGUAGE DataKinds #-}

-- OpenAICodexResponses API，对应上游 api/openai-codex-responses.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenAICodexResponses (openAICodexResponsesApi) where

import Baize.Api (ApiKind (OpenAICodexResponses))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | OpenAICodexResponses 的实现。
openAICodexResponsesApi :: ChatApi 'OpenAICodexResponses
openAICodexResponsesApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The OpenAICodexResponses API is not migrated yet")
