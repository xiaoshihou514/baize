{-# LANGUAGE DataKinds #-}

-- MistralConversations API，对应上游 api/mistral-conversations.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.MistralConversations (mistralConversationsApi) where

import Baize.Api (ApiKind (MistralConversations))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | MistralConversations 的实现。
mistralConversationsApi :: ChatApi 'MistralConversations
mistralConversationsApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The MistralConversations API is not migrated yet")
