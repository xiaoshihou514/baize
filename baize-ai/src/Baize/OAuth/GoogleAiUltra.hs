-- Google AI Ultra 的 OAuth 登录，对应上游 auth/oauth/google-ai-ultra.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.GoogleAiUltra
  ( GoogleAiUltraClient (..)
  , createGoogleAiUltraOAuth
  ) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)
import Data.Text (Text)

-- | OAuth 客户端的凭据。
data GoogleAiUltraClient = GoogleAiUltraClient
  { clientId :: !Text
  , clientSecret :: !Text
  }

-- | 用给定客户端的 Google AI Ultra OAuth 认证。
createGoogleAiUltraOAuth :: GoogleAiUltraClient -> OAuthAuth
createGoogleAiUltraOAuth _ =
  OAuthAuth
    { oauthName = "Google AI Ultra"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The google-ai-ultra.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The google-ai-ultra.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The google-ai-ultra.ts OAuth flow is not migrated yet"
    }
