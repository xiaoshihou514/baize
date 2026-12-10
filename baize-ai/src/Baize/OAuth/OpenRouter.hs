-- OpenRouter 的 OAuth 登录，对应上游 auth/oauth/openrouter.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.OpenRouter (openRouterOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | OpenRouter 的 OAuth 认证。
openRouterOAuth :: OAuthAuth
openRouterOAuth =
  OAuthAuth
    { oauthName = "OpenRouter"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The openrouter.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The openrouter.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The openrouter.ts OAuth flow is not migrated yet"
    }
