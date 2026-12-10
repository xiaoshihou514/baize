-- Anthropic (Claude Pro/Max) 的 OAuth 登录，对应上游 auth/oauth/anthropic.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.Anthropic (anthropicOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | Anthropic (Claude Pro/Max) 的 OAuth 认证。
anthropicOAuth :: OAuthAuth
anthropicOAuth =
  OAuthAuth
    { oauthName = "Anthropic (Claude Pro/Max)"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The anthropic.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The anthropic.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The anthropic.ts OAuth flow is not migrated yet"
    }
