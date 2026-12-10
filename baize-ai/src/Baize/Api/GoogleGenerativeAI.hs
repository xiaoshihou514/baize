{-# LANGUAGE DataKinds #-}

-- GoogleGenerativeAI API，对应上游 api/google-generative-ai.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.GoogleGenerativeAI (googleGenerativeAIApi) where

import Baize.Api (ApiKind (GoogleGenerativeAI))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | GoogleGenerativeAI 的实现。
googleGenerativeAIApi :: ChatApi 'GoogleGenerativeAI
googleGenerativeAIApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The GoogleGenerativeAI API is not migrated yet")
