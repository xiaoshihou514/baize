-- Meta 的 OAuth 登录，对应上游 auth/oauth/meta.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.Meta (metaOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | Meta 的 OAuth 认证。
metaOAuth :: OAuthAuth
metaOAuth =
  OAuthAuth
    { oauthName = "Meta"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The meta.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The meta.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The meta.ts OAuth flow is not migrated yet"
    }
