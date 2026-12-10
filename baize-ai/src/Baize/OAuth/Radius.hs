-- Radius 网关的 OAuth 登录，对应上游 auth/oauth/radius.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.Radius
  ( RadiusOAuthOptions (..)
  , createRadiusOAuth
  ) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)
import Data.Text (Text)

-- | 网关的显示名与地址。
data RadiusOAuthOptions = RadiusOAuthOptions
  { radiusName :: !Text
  , radiusGateway :: !Text
  }

-- | 一个 Radius 网关的 OAuth 认证。
createRadiusOAuth :: RadiusOAuthOptions -> OAuthAuth
createRadiusOAuth options =
  OAuthAuth
    { oauthName = radiusName options
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The radius.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The radius.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The radius.ts OAuth flow is not migrated yet"
    }
