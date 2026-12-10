{-# LANGUAGE DataKinds #-}

-- AnthropicMessages API，对应上游 api/anthropic-messages.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.AnthropicMessages (anthropicMessagesApi) where

import Baize.Api (ApiKind (AnthropicMessages))
import Baize.Errors (failWith)
import Baize.EventStream (streamWith)
import Baize.Provider (ChatApi (..))
import Baize.Types

-- | AnthropicMessages 的实现。
anthropicMessagesApi :: ChatApi 'AnthropicMessages
anthropicMessagesApi =
  ChatApi
    { chatStream = \model _ _ -> notMigrated model
    , chatStreamSimple = \model _ _ -> notMigrated model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    notMigrated model = streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> failWith "The AnthropicMessages API is not migrated yet")
