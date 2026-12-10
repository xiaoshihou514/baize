{-# LANGUAGE DataKinds #-}

-- GoogleInteractions API，对应上游 api/google-interactions.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.GoogleInteractions (googleInteractionsApi) where

import Baize.Api (ApiKind (GoogleInteractions))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | GoogleInteractions 的实现。
googleInteractionsApi :: ChatApi 'GoogleInteractions
googleInteractionsApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The GoogleInteractions API is not migrated yet")
