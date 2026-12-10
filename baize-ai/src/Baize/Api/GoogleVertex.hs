{-# LANGUAGE DataKinds #-}

-- GoogleVertex API，对应上游 api/google-vertex.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.GoogleVertex (googleVertexApi) where

import Baize.Api (ApiKind (GoogleVertex))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | GoogleVertex 的实现。
googleVertexApi :: ChatApi 'GoogleVertex
googleVertexApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The GoogleVertex API is not migrated yet")
