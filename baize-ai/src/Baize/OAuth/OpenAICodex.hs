-- ChatGPT Plus/Pro (Codex) 的 OAuth 登录，对应上游 auth/oauth/openai-codex.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.OpenAICodex (openaiCodexOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | ChatGPT Plus/Pro (Codex) 的 OAuth 认证。
openaiCodexOAuth :: OAuthAuth
openaiCodexOAuth =
  OAuthAuth
    { oauthName = "ChatGPT Plus/Pro (Codex)"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The openai-codex.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The openai-codex.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The openai-codex.ts OAuth flow is not migrated yet"
    }
