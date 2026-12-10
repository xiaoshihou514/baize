-- Kimi For Coding 的 OAuth 登录，对应上游 auth/oauth/kimi-coding.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.KimiCoding (kimiCodingOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | Kimi For Coding 的 OAuth 认证。
kimiCodingOAuth :: OAuthAuth
kimiCodingOAuth =
  OAuthAuth
    { oauthName = "Kimi For Coding"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The kimi-coding.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The kimi-coding.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The kimi-coding.ts OAuth flow is not migrated yet"
    }
