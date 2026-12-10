{-# LANGUAGE DataKinds #-}

-- BedrockConverseStream API，对应上游 api/bedrock-converse-stream.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.BedrockConverseStream (bedrockConverseStreamApi) where

import Baize.Api (ApiKind (BedrockConverseStream))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | BedrockConverseStream 的实现。
bedrockConverseStreamApi :: ChatApi 'BedrockConverseStream
bedrockConverseStreamApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The BedrockConverseStream API is not migrated yet")
