-- xAI 的 OAuth 登录，对应上游 auth/oauth/xai.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.XAI (xaiOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | xAI 的 OAuth 认证。
xaiOAuth :: OAuthAuth
xaiOAuth =
  OAuthAuth
    { oauthName = "xAI"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The xai.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The xai.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The xai.ts OAuth flow is not migrated yet"
    }
