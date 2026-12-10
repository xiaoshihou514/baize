-- GitHub Copilot 的 OAuth 登录，对应上游 auth/oauth/github-copilot.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.GithubCopilot (githubCopilotOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | GitHub Copilot 的 OAuth 认证。
githubCopilotOAuth :: OAuthAuth
githubCopilotOAuth =
  OAuthAuth
    { oauthName = "GitHub Copilot"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The github-copilot.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The github-copilot.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The github-copilot.ts OAuth flow is not migrated yet"
    }
