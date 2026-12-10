{-# LANGUAGE DataKinds #-}

-- OpenAICompletions API，对应上游 api/openai-completions.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenAICompletions (openAICompletionsApi) where

import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | OpenAICompletions 的实现。
openAICompletionsApi :: ChatApi 'OpenAICompletions
openAICompletionsApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The OpenAICompletions API is not migrated yet")
