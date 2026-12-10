-- ChatGPT 的 OAuth 登录，对应上游 auth/oauth/openai-chatgpt.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.OAuth.OpenAIChatGPT (openaiChatGPTOAuth) where

import Baize.Auth.Types (OAuthAuth (..))
import Baize.Errors (failWith)

-- | ChatGPT 的 OAuth 认证。
openaiChatGPTOAuth :: OAuthAuth
openaiChatGPTOAuth =
  OAuthAuth
    { oauthName = "ChatGPT"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> failWith "The openai-chatgpt.ts OAuth flow is not migrated yet"
    , oauthRefresh = \_ _ -> failWith "The openai-chatgpt.ts OAuth flow is not migrated yet"
    , oauthToAuth = \_ -> failWith "The openai-chatgpt.ts OAuth flow is not migrated yet"
    }
