-- Google AI Ultra 套餐提供商，对应上游 providers/google-ai-ultra.ts。
module Baize.Providers.GoogleAiUltra
  ( googleAiUltraProvider
  , GoogleAiUltraClient (..)
  ) where

import Baize.Api.GoogleInteractions (googleInteractionsApi)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.OAuth.GoogleAiUltra (GoogleAiUltraClient (..), createGoogleAiUltraOAuth)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, oauthLabels)

-- | 用应用自己的 Google 客户端登录的 Google AI Ultra 套餐提供商。不在『builtinProviders』里：
-- Google 逐个批准应用的客户端，所以应用必须登记自己的客户端并自行加上这个提供商。
googleAiUltraProvider :: GoogleAiUltraClient -> IO Provider
googleAiUltraProvider client =
  createProvider $
    builtinProviderOptions
      "google-ai-ultra"
      "Google AI Ultra plan"
      (Just "https://generativelanguage.googleapis.com/v1beta")
      ( OAuthOnly
          ( oauthLabels
              "Google AI Ultra plan"
              True
              (Just "Sign in with Google (AI Ultra)")
              (Just "Google AI Ultra plan connected")
              (createGoogleAiUltraOAuth client)
          )
      )
      (chatByApi [someChatApi googleInteractionsApi])
