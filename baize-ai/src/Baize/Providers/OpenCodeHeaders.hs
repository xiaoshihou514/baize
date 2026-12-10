-- OpenCode 的会话路由头，对应上游 providers/opencode-headers.ts。
module Baize.Providers.OpenCodeHeaders
  ( openCodeSessionHeader
  , withOpenCodeSessionHeader
  , addOpenCodeSessionHeader
  ) where

import Baize.Options
import Baize.Provider (ChatApi)
import Baize.Providers.Common (mapChatRequest)
import qualified Data.Text as T
import Data.Text (Text)

-- | OpenCode 要求的每个会话的路由头。
openCodeSessionHeader :: Text
openCodeSessionHeader = "x-opencode-session"

-- | 在分派给 API 实现之前加上 OpenCode 的会话头。
withOpenCodeSessionHeader :: ChatApi api -> ChatApi api
withOpenCodeSessionHeader = mapChatRequest (\model options -> (model, addOpenCodeSessionHeader options))

-- | 有会话 id、且调用方没有给出同名头（不区分大小写，包括值为 null 的抑制项）时，加上会话头。
addOpenCodeSessionHeader :: StreamOptions ext -> StreamOptions ext
addOpenCodeSessionHeader options = case streamSessionId options of
  Just sessionId
    | not (T.null sessionId) && not (any ((== openCodeSessionHeader) . T.toLower . fst) existing) ->
        options {streamBase = base {prHeaders = Just (ProviderHeaders (existing ++ [(openCodeSessionHeader, Just sessionId)]))}}
  _ -> options
  where
    base = streamBase options
    existing = maybe [] providerHeaderEntries (prHeaders base)
