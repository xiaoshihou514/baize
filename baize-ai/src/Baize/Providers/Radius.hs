-- Radius 网关提供商，对应上游 providers/radius.ts：持久化、动态刷新的目录。
--
-- Radius 组织的所有者可以停用模型，所以一旦知道了这个账户的网关目录，它就替换随包发布的
-- 基线目录，而不是叠加在上面；基线只覆盖还没有任何目录的那段时间。
--
-- 与上游的差异：上游用全局的 fetch 取网关配置；这里由选项『rpoFetch』注入传输，默认是进程共用的传输。
module Baize.Providers.Radius
  ( RadiusProviderOptions (..)
  , defaultRadiusProviderOptions
  , radiusProvider
  ) where

import Baize.Abort (isAborted)
import Baize.Api.PiDecision (piDecisionApi)
import Baize.Api.PiImage (piImageApi)
import Baize.Api.PiMessages (piMessagesApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types
import Baize.Catalog (getBuiltinClassifierModels, getBuiltinImageModels, getBuiltinModels)
import Baize.Fetch (Fetch)
import Baize.Http (defaultFetch)
import Baize.OAuth.Radius (RadiusOAuthOptions (..), createRadiusOAuth)
import Baize.Provider
import Baize.Providers.Common (chatByApi, oauthLabels)
import Baize.Providers.RadiusConfig
import Baize.Time (nowMillis)
import Baize.Types
import Control.Monad (unless, when)
import Data.IORef
import Data.Text (Text)

-- | Radius 提供商的选项。
data RadiusProviderOptions = RadiusProviderOptions
  { rpoId :: Maybe Text
  -- ^ 提供商 id，默认 "radius"。
  , rpoName :: Maybe Text
  -- ^ 显示名，默认 "Radius"。
  , rpoGateway :: Maybe Text
  -- ^ 网关地址，默认『defaultRadiusGateway』。
  , rpoFetch :: Maybe Fetch
  -- ^ 取网关配置用的传输。
  }

-- | 全部取默认值的选项。
defaultRadiusProviderOptions :: RadiusProviderOptions
defaultRadiusProviderOptions = RadiusProviderOptions Nothing Nothing Nothing Nothing

-- | 一个 Radius 网关提供商。默认网关带着内置目录作为基线；自定义网关在刷新之前没有模型。
radiusProvider :: RadiusProviderOptions -> IO Provider
radiusProvider options = do
  let providerId = maybe "radius" id (rpoId options)
      name = maybe "Radius" id (rpoName options)
      gateway = normalizeRadiusGatewayUrl (maybe defaultRadiusGateway id (rpoGateway options))
      fetch = maybe defaultFetch id (rpoFetch options)
      baseline
        | gateway == normalizeRadiusGatewayUrl defaultRadiusGateway =
            map (withProvider providerId) $
              map AnyChat (getBuiltinModels "radius")
                ++ map AnyClassifier (getBuiltinClassifierModels "radius")
                ++ map AnyImage (getBuiltinImageModels "radius")
        | otherwise = []
  dynamic <- newIORef Nothing
  let publishModels context persist models =
        refreshPublish context ModelsPublication {publishPersist = persist, publishUpdate = Just (writeIORef dynamic (Just models))}
      entryOf models = do
        now <- nowMillis
        pure ModelsStoreEntry {entryModels = models, entryLastModified = Nothing, entryCheckedAt = Just now, entryEtag = Nothing}
      refresh context = do
        restoredOk <- case refreshStored context of
          Just stored -> publishModels context Nothing [model | model <- entryModels stored, modelInfoProvider model == providerId]
          Nothing -> pure True
        -- 导入 ModelsStore 之前的 Radius 实现缓存在 OAuth 凭据里的目录。
        legacyOk <- case (refreshStored context, refreshCredential context) of
          (Nothing, Just (OAuthCredentialOf credential))
            | restoredOk
            , legacy@(_ : _) <- getRadiusModels providerId (Just credential) -> do
                let models = map (AnyChat . SomeModel) legacy
                entry <- entryOf models
                publishModels context (Just (Just entry)) models
          _ -> pure restoredOk
        aborted <- isAborted (refreshSignal context)
        when (legacyOk && refreshAllowNetwork context && not aborted) $ do
          let apiKey = case refreshCredential context of
                Just (OAuthCredentialOf credential) -> Just (oaAccess credential)
                Just (ApiKeyCredentialOf credential) -> akKey credential
                Nothing -> Nothing
          config <- loadRadiusGatewayConfig fetch gateway apiKey (refreshSignal context)
          abortedAfter <- isAborted (refreshSignal context)
          unless abortedAfter $ do
            let refreshed = getRadiusAllModelsFromConfig providerId config
            entry <- entryOf refreshed
            _ <- publishModels context (Just (Just entry)) refreshed
            pure ()
  pure
    Provider
      { providerId = providerId
      , providerName = name
      , providerBaseUrl = Nothing
      , providerHeaders = Nothing
      , providerAuth =
          ApiKeyAndOAuth
            (envApiKeyAuth "Radius API key" ["RADIUS_API_KEY"])
            (oauthLabels name False Nothing Nothing (createRadiusOAuth RadiusOAuthOptions {radiusName = name, radiusGateway = gateway}))
      , providerAllModels = maybe baseline id <$> readIORef dynamic
      , providerRefreshModels = Just refresh
      , providerRefreshModelsAuth = RefreshWithCredential
      , providerFilterModels = Nothing
      , providerFilterAllModels = Nothing
      , providerChat = chatByApi [someChatApi piMessagesApi]
      , providerFetchDeferred = Nothing
      , providerCancelDeferred = Nothing
      , providerGenerateImages = Just piImageApi
      , providerClassify = Just piDecisionApi
      }

-- 换上提供商 id。
withProvider :: Text -> AnyModel -> AnyModel
withProvider providerId = \case
  AnyChat (SomeModel model) -> AnyChat (SomeModel (mapModelFields (\fields -> fields {mfProvider = providerId}) model))
  AnyImage model -> AnyImage model {imgProvider = providerId}
  AnyClassifier model -> AnyClassifier model {clfProvider = providerId}
