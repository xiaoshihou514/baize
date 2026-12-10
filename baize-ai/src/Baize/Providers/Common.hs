{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}

-- 内置提供商工厂共用的构造：目录里的模型、按 API 分派的表，以及在分派之前改写请求的包装。
module Baize.Providers.Common
  ( builtinProviderOptions
  , chatByApi
  , mapChatRequest
  , prepareChatRequest
  , withoutDeferred
  , oauthLabels
  , bearer
  ) where

import Baize.Auth.Types (OAuthAuth (..), ProviderAuth)
import Baize.Catalog (getAllBuiltinModels)
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.LazyStream (lazyStream, noObserver)
import Baize.Options
import Baize.Provider
import Baize.Types
import qualified Data.Map.Strict as Map
import Data.Text (Text)

-- | 一个内置提供商的参数：id、显示名、可选的 baseUrl、认证与聊天实现，模型取自内置目录中这个提供商的全部条目。
builtinProviderOptions :: Text -> Text -> Maybe Text -> ProviderAuth -> ChatImpl -> CreateProviderOptions
builtinProviderOptions providerId name baseUrl auth chat =
  (createProviderOptions providerId auth chat)
    { cpName = Just name
    , cpBaseUrl = baseUrl
    , cpModels = getAllBuiltinModels providerId
    }

-- | 只含已知 API 的分派表。
chatByApi :: [SomeChatApi] -> ChatImpl
chatByApi table = ChatByApi table Map.empty

-- | 在分派给实现之前同步改写模型与选项，对应上游包装 ProviderStreams 的 stream/streamSimple。
-- 延迟响应的取回与取消原样保留。
mapChatRequest :: (forall ext. Model api -> StreamOptions ext -> (Model api, StreamOptions ext)) -> ChatApi api -> ChatApi api
mapChatRequest rewrite api =
  api
    { chatStream = \model context options -> let (model', options') = rewrite model options in chatStream api model' context options'
    , chatStreamSimple = \model context options -> let (model', options') = rewrite model options in chatStreamSimple api model' context options'
    }

-- | 在流的准备阶段改写模型与选项，对应上游的 lazyStream 包装：改写失败时流以 error 结束，
-- 而不是从 stream 抛出。包装后的实现没有延迟响应，与上游一致。
prepareChatRequest :: (forall ext. Model api -> StreamOptions ext -> IO (Model api, StreamOptions ext)) -> ChatApi api -> ChatApi api
prepareChatRequest prepare api =
  ChatApi
    { chatStream = \model context options -> preparing model options $ do
        (model', options') <- prepare model options
        chatStream api model' context options'
    , chatStreamSimple = \model context options -> preparing model options $ do
        (model', options') <- prepare model options
        chatStreamSimple api model' context options'
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 先交出流，在后台完成准备。
preparing :: Model api -> StreamOptions ext -> IO (EventStream 'Pending) -> IO (EventStream 'Pending)
preparing model options = lazyStream (modelApiText model) (modelProviderOf model) (modelIdOf model) noObserver (prSignal (streamBase options))

-- | 去掉延迟响应的取回与取消：上游只包装 stream/streamSimple 的提供商没有这两项。
withoutDeferred :: ChatApi api -> ChatApi api
withoutDeferred api = api {chatFetchDeferred = Nothing, chatCancelDeferred = Nothing}

-- | 按提供商文件设置 OAuth 的显示信息，对应上游 lazyOAuth 的 name、isSubscription、loginLabel、signedInLabel。
oauthLabels :: Text -> Bool -> Maybe Text -> Maybe Text -> OAuthAuth -> OAuthAuth
oauthLabels name isSubscription loginLabel signedInLabel oauth =
  oauth
    { oauthName = name
    , oauthIsSubscription = isSubscription
    , oauthLoginLabel = loginLabel
    , oauthSignedInLabel = signedInLabel
    }

-- | Authorization 头的 Bearer 值。
bearer :: Text -> Text
bearer token = "Bearer " <> token
