{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- 提供商集合：认证的应用与请求的分派，对应上游 models.ts 的 Models、createModels 与
-- utils/identity.ts 的 withClientIdentity。
--
-- 提供商拥有请求行为；集合负责解析认证，再把每个请求交给拥有该模型的提供商。
--
-- 与上游的类型差异：
--   * 只属于集合的 transformHeaders 放在『ModelsRequest』包装里，解开之后才交给提供商，
--     所以提供商的实现在类型上就拿不到它；
--   * 按类型读取模型用『ModelKind』这个 GADT 选择返回的模型类型，对应上游的 ModelTypeMap。
module Baize.Models
  ( -- * 集合
    Models
  , CreateModelsOptions (..)
  , defaultCreateModelsOptions
  , createModels
  , withClientIdentity
  , setProvider
  , deleteProvider
  , clearProviders
    -- * 读取
  , getProviders
  , getProvider
  , getModels
  , getModel
  , ModelKind (..)
  , getModelsOfType
  , getModelOfType
  , getAllModels
    -- * 刷新
  , ModelsRefreshOptions (..)
  , defaultRefreshOptions
  , ModelsRefreshResult (..)
  , refresh
    -- * 认证
  , checkAuth
  , getAvailable
  , getAvailableOfType
  , getAllAvailable
  , getAuth
  , getAuthForModel
  , login
  , logout
    -- * 请求
  , ModelsRequest (..)
  , plainRequest
  , stream
  , complete
  , streamSimple
  , completeSimple
  , streamDeferred
  , fetchDeferred
  , cancelDeferred
  , generateImages
  , classify
  ) where

import Baize.Abort
import Baize.Api
import Baize.Auth
import Baize.Errors
import Baize.EventStream
import Baize.Headers (mergeHeaders)
import Baize.Identity
import Baize.LazyStream
import Baize.ModelSchema (Modality (..), thinkingLevelText)
import Baize.Options
import Baize.Provider
import Baize.RequestTelemetry (observeModelRequest)
import Baize.Results (classifierErrorResult, imageErrorResult)
import Baize.Types
import Control.Concurrent.Async (mapConcurrently_, race)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (forM, unless, when)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import Baize.Time (nowMillis)

-- 集合

-- | 提供商集合。值可以自由复制：副本共享提供商、凭据与刷新状态。
data Models = Models
  { mProviders :: IORef [(Text, Provider)]
  -- ^ 按登记顺序；同 id 的提供商原位替换。
  , mCredentials :: CredentialStore
  , mModelsStore :: ModelsStore
  , mAuthContext :: AuthContext
  , mIdentity :: Maybe ClientIdentity
  -- ^ 每个请求的默认身份；请求自己的身份逐字段覆盖它。
  , mRefresh :: RefreshState
  }

-- 刷新的代次与取消控制器，以及每个提供商的发布锁。
data RefreshState = RefreshState
  { rsGenerations :: IORef (Map.Map Text Int)
  , rsControllers :: IORef (Map.Map Text AbortController)
  , rsPublishLocks :: MVar (Map.Map Text (MVar ()))
  }

-- | 『createModels』的参数。
data CreateModelsOptions = CreateModelsOptions
  { cmCredentials :: Maybe CredentialStore
  -- ^ 默认是内存存储。
  , cmModelsStore :: Maybe ModelsStore
  -- ^ 默认是内存存储。
  , cmAuthContext :: Maybe AuthContext
  -- ^ 默认读进程环境与本地文件系统。
  , cmIdentity :: Maybe ClientIdentity
  }

defaultCreateModelsOptions :: CreateModelsOptions
defaultCreateModelsOptions = CreateModelsOptions Nothing Nothing Nothing Nothing

-- | 新建一个空的集合。
createModels :: CreateModelsOptions -> IO Models
createModels options = do
  providers <- newIORef []
  credentials <- maybe newInMemoryCredentialStore pure (cmCredentials options)
  modelsStore <- maybe newInMemoryModelsStore pure (cmModelsStore options)
  generations <- newIORef Map.empty
  controllers <- newIORef Map.empty
  locks <- newMVar Map.empty
  pure
    Models
      { mProviders = providers
      , mCredentials = credentials
      , mModelsStore = modelsStore
      , mAuthContext = maybe defaultAuthContext id (cmAuthContext options)
      , mIdentity = cmIdentity options
      , mRefresh = RefreshState generations controllers locks
      }

-- | 以给定的身份作为请求默认身份的集合视图：请求自己的身份逐字段覆盖它，它覆盖集合创建时的身份。
-- 其余一切与原集合共享。
withClientIdentity :: ClientIdentity -> Models -> Models
withClientIdentity identity models = models {mIdentity = mergeClientIdentity (catMaybes [mIdentity models, Just identity])}

-- | 按 id 登记或替换一个提供商。替换会取代它正在进行的刷新。
setProvider :: Models -> Provider -> IO ()
setProvider models provider = do
  _ <- supersedeProviderRefresh models (providerId provider)
  modifyIORef' (mProviders models) $ \entries ->
    case lookup (providerId provider) entries of
      Just _ -> [(key, if key == providerId provider then provider else value) | (key, value) <- entries]
      Nothing -> entries ++ [(providerId provider, provider)]

-- | 移除一个提供商。
deleteProvider :: Models -> Text -> IO ()
deleteProvider models providerId' = do
  _ <- supersedeProviderRefresh models providerId'
  modifyIORef' (mProviders models) (filter ((/= providerId') . fst))

-- | 移除全部提供商。
clearProviders :: Models -> IO ()
clearProviders models = do
  ids <- map fst <$> readIORef (mProviders models)
  running <- Map.keys <$> readIORef (rsControllers (mRefresh models))
  mapM_ (supersedeProviderRefresh models) (ids ++ running)
  writeIORef (mProviders models) []

-- 读取

getProviders :: Models -> IO [Provider]
getProviders models = map snd <$> readIORef (mProviders models)

getProvider :: Models -> Text -> IO (Maybe Provider)
getProvider models providerId' = lookup providerId' <$> readIORef (mProviders models)

-- 尽力而为地读一个提供商的模型：抛异常的提供商被当作没有模型。
safeModels :: Provider -> IO [AnyModel]
safeModels provider = providerAllModels provider `catch` \(_ :: SomeException) -> pure []

-- | 一个或全部提供商上一次已知的各类型模型。
getAllModels :: Models -> Maybe Text -> IO [AnyModel]
getAllModels models selected = do
  providers <- case selected of
    Just providerId' -> maybe [] pure <$> getProvider models providerId'
    Nothing -> getProviders models
  concat <$> mapM safeModels providers

-- | 一个或全部提供商的聊天模型。
getModels :: Models -> Maybe Text -> IO [SomeModel]
getModels models selected = do
  all' <- getAllModels models selected
  pure [model | AnyChat model <- all']

-- | 按提供商与 id 查一个聊天模型。动态列出的模型类型参数未知，用『narrowApi』收窄。
getModel :: Models -> Text -> Text -> IO (Maybe SomeModel)
getModel models providerId' modelId' = do
  chats <- getModels models (Just providerId')
  pure (headMaybe [model | model <- chats, modelInfoId model == modelId'])

-- | 选择一种模型类型，并决定读取的结果类型。
data ModelKind m where
  ChatKind :: ModelKind SomeModel
  ImageKind :: ModelKind ImageModel
  ClassifierKind :: ModelKind ClassifierModel

-- 从任意模型里取出某一种。
ofKind :: ModelKind m -> AnyModel -> Maybe m
ofKind ChatKind (AnyChat model) = Just model
ofKind ImageKind (AnyImage model) = Just model
ofKind ClassifierKind (AnyClassifier model) = Just model
ofKind _ _ = Nothing

-- | 一个或全部提供商的某一类型的模型。
getModelsOfType :: ModelKind m -> Models -> Maybe Text -> IO [m]
getModelsOfType kind models selected = catMaybes . map (ofKind kind) <$> getAllModels models selected

-- | 按提供商与 id 查某一类型的模型。
getModelOfType :: IsModel m => ModelKind m -> Models -> Text -> Text -> IO (Maybe m)
getModelOfType kind models providerId' modelId' = do
  found <- getModelsOfType kind models (Just providerId')
  pure (headMaybe [model | model <- found, modelInfoId model == modelId'])

headMaybe :: [a] -> Maybe a
headMaybe [] = Nothing
headMaybe (x : _) = Just x

-- 刷新

-- | 刷新的参数。
data ModelsRefreshOptions = ModelsRefreshOptions
  { refreshAllowNetworkOption :: !Bool
  -- ^ False 时只从存储恢复目录，不访问网络。
  , refreshProviders :: Maybe [Text]
  -- ^ 只刷新这些提供商；未知的与静态的被忽略。
  , refreshForceOption :: !Bool
  -- ^ 跳过提供商的新鲜度检查。
  , refreshSignalOption :: Maybe AbortSignal
  }

defaultRefreshOptions :: ModelsRefreshOptions
defaultRefreshOptions = ModelsRefreshOptions True Nothing False Nothing

-- | 刷新的结果：是否被取消，以及各提供商的错误。
data ModelsRefreshResult = ModelsRefreshResult
  { refreshAborted :: !Bool
  , refreshErrors :: Map.Map Text SomeException
  }

-- 让一个提供商正在进行的刷新失效：代次加一并取消它的控制器。
supersedeProviderRefresh :: Models -> Text -> IO Int
supersedeProviderRefresh models providerId' = do
  let state = mRefresh models
  generation <- atomicModifyIORef' (rsGenerations state) $ \table ->
    let next = Map.findWithDefault 0 providerId' table + 1 in (Map.insert providerId' next table, next)
  previous <- atomicModifyIORef' (rsControllers state) $ \table -> (Map.delete providerId' table, Map.lookup providerId' table)
  mapM_ (\controller -> abort (controllerSignal controller)) previous
  pure generation

-- 一个提供商的发布锁。
publishLockFor :: Models -> Text -> IO (MVar ())
publishLockFor models providerId' = modifyMVar (rsPublishLocks (mRefresh models)) $ \table ->
  case Map.lookup providerId' table of
    Just lock -> pure (table, lock)
    Nothing -> do
      lock <- newMVar ()
      pure (Map.insert providerId' lock table, lock)

-- 带代次检查的发布：同一提供商的发布串行进行；被取代或已取消时什么都不做并返回 False。
publishProviderModels :: Models -> Text -> Int -> AbortSignal -> ModelsPublication -> IO Bool
publishProviderModels models providerId' generation signal publication = do
  lock <- publishLockFor models providerId'
  withMVar lock $ \() -> do
    current <- stillCurrent
    if not current
      then pure False
      else do
        case publishPersist publication of
          Nothing -> pure ()
          Just Nothing -> modelsStoreDelete (mModelsStore models) providerId' signal
          Just (Just entry) -> modelsStoreWrite (mModelsStore models) providerId' entry signal
        currentAfter <- stillCurrent
        if not currentAfter
          then pure False
          else do
            maybe (pure ()) id (publishUpdate publication)
            pure True
  where
    stillCurrent = do
      aborted <- isAborted signal
      generations <- readIORef (rsGenerations (mRefresh models))
      pure (not aborted && Map.lookup providerId' generations == Just generation)

-- | 并发刷新选中的、已配置的动态提供商（未选择时刷新全部）。
--
-- 提供商的错误与取消作为结果返回，不抛出；静态的、未知的与未配置的提供商被跳过。
-- 调用方给了信号时，信号触发后立刻返回 aborted 为 True 的结果。
refresh :: Models -> ModelsRefreshOptions -> IO ModelsRefreshResult
refresh models options = do
  let callerSignal = maybe neverAborts id (refreshSignalOption options)
  errors <- newIORef Map.empty
  alreadyAborted <- isAborted callerSignal
  if alreadyAborted
    then pure (ModelsRefreshResult True Map.empty)
    else do
      providers <- getProviders models
      let selected = case refreshProviders options of
            Nothing -> const True
            Just ids -> (`elem` ids)
          refreshable = [(provider, refreshModels) | provider <- providers, selected (providerId provider), Just refreshModels <- [providerRefreshModels provider]]
      -- 调用方取消时立刻返回；仍在运行的刷新随之被取消。
      _ <- race (waitAborted callerSignal `catch` \(_ :: SomeException) -> pure ()) $
        mapConcurrently_ (refreshOne callerSignal errors) refreshable
      aborted <- isAborted callerSignal
      collected <- readIORef errors
      pure (ModelsRefreshResult aborted collected)
  where
    refreshOne callerSignal errors (provider, refreshModels) = do
      generation <- supersedeProviderRefresh models (providerId provider)
      controller <- newAbortController
      modifyIORef' (rsControllers (mRefresh models)) (Map.insert (providerId provider) controller)
      withAnyOfSignals [callerSignal, controllerSignal controller] $ \signal -> do
        let phase credential allowNetwork = do
              stored <- modelsStoreRead (mModelsStore models) (providerId provider) signal
              refreshModels
                RefreshModelsContext
                  { refreshCredential = credential
                  , refreshStored = stored
                  , refreshPublish = publishProviderModels models (providerId provider) generation signal
                  , refreshAllowNetwork = allowNetwork
                  , refreshForce = allowNetwork && refreshForceOption options
                  , refreshSignal = signal
                  , refreshBaseUrl = providerBaseUrl provider
                  }
            operation = do
              stored <- try (readStoredCredential (mCredentials models) (providerId provider) signal)
              -- 先从缓存恢复提供商的状态，再解析认证或访问网络。
              phase (either (const Nothing) id stored) False
              either (throwIO :: SomeException -> IO ()) (const (pure ())) stored
              aborted <- isAborted signal
              unless (not (refreshAllowNetworkOption options) || aborted) $ do
                network <- resolveNetworkRefresh models provider (either (const Nothing) id stored) signal
                case network of
                  Nothing -> pure ()
                  Just credential -> phase credential True
        result <- try (watchAbort signal operation)
        case result of
          Right () -> pure ()
          Left (e :: SomeException) -> do
            aborted <- isAborted signal
            unless aborted $ modifyIORef' errors (Map.insert (providerId provider) e)
        modifyIORef' (rsControllers (mRefresh models)) $ \table ->
          case Map.lookup (providerId provider) table of
            -- 只删除自己的控制器：被新刷新取代之后，表里已经是新刷新的控制器。
            Just current | controllerSignal current == controllerSignal controller -> Map.delete (providerId provider) table
            _ -> table

-- 网络阶段的凭据；提供商未配置时为 Nothing。外层的 Maybe 表示"是否进行网络阶段"。
resolveNetworkRefresh :: Models -> Provider -> Maybe Credential -> AbortSignal -> IO (Maybe (Maybe Credential))
resolveNetworkRefresh models provider stored signal = case providerRefreshModelsAuth provider of
  RefreshWhenConfigured -> do
    check <- checkProviderAuth models provider stored signal
    pure (if isJust check then Just Nothing else Nothing)
  RefreshWithCredential -> do
    credential <- resolveRefreshCredential models provider stored signal
    pure (Just <$> credential)

-- 刷新用的有效凭据：过期的 OAuth 先刷新；API 密钥经解析得到。
resolveRefreshCredential :: Models -> Provider -> Maybe Credential -> AbortSignal -> IO (Maybe Credential)
resolveRefreshCredential models provider stored signal = case stored of
  Just (OAuthCredentialOf credential) -> case providerOAuth (providerAuth provider) of
    Nothing -> pure Nothing
    Just oauth -> do
      now <- nowMillis
      if now < oaExpires credential
        then pure (Just (OAuthCredentialOf credential))
        else do
          aborted <- isAborted signal
          if aborted
            then pure Nothing
            else do
              -- 已经开始的刷新不受取消与新刷新的影响，所以轮换后的刷新令牌一定会被保存。
              refreshed <-
                refreshStoredOAuthCredential
                  (mCredentials models)
                  (providerId provider)
                  oauth
                  (\current -> (>= oaExpires current) <$> nowMillis)
                  signal
              pure (OAuthCredentialOf <$> refreshed)
  _ -> case providerApiKeyAuth (providerAuth provider) of
    Nothing -> pure Nothing
    Just apiKey -> do
      let credential = case stored of
            Just (ApiKeyCredentialOf value) -> Just value
            _ -> Nothing
      result <- apiKeyResolve apiKey (AuthInput (mAuthContext models) credential signal)
      pure $ case result of
        Nothing -> Nothing
        Just resolved -> Just (ApiKeyCredentialOf (ApiKeyCredential (authApiKey (resultAuth resolved)) (resultEnv resolved)))

-- 认证

-- 检查提供商的认证是否已配置，不刷新 OAuth。
checkProviderAuth :: Models -> Provider -> Maybe Credential -> AbortSignal -> IO (Maybe AuthCheck)
checkProviderAuth models provider credential signal = case credential of
  Just (OAuthCredentialOf _) ->
    pure (if isJust (providerOAuth (providerAuth provider)) then Just (AuthCheck (Just "OAuth") OAuthType) else Nothing)
  _ -> case providerApiKeyAuth (providerAuth provider) of
    Nothing -> pure Nothing
    Just apiKey -> case apiKeyCheck apiKey of
      Just check ->
        check (AuthInput (mAuthContext models) (apiKeyCredentialOf credential) signal) `catch` \(e :: SomeException) ->
          rethrowUnlessAborted e (modelsErrorWith ErrAuth ("API key auth check failed for provider " <> providerId provider) e)
      Nothing -> do
        resolution <- resolveProviderAuth (providerId provider) (providerAuth provider) (mCredentials models) (mAuthContext models) noOverrides {overrideSignal = Just signal}
        pure ((\result -> AuthCheck (resultSource result) ApiKeyType) <$> resolution)
  where
    apiKeyCredentialOf (Just (ApiKeyCredentialOf value)) = Just value
    apiKeyCredentialOf _ = Nothing

rethrowUnlessAborted :: SomeException -> ModelsError -> IO a
rethrowUnlessAborted e wrapped = case fromException e of
  Just Aborted {} -> throwIO e
  Nothing -> throwIO wrapped

-- | 提供商的认证是否已完整配置；不刷新 OAuth。未知的提供商返回 Nothing。
checkAuth :: Models -> Text -> Maybe AbortSignal -> IO (Maybe AuthCheck)
checkAuth models providerId' signalOption = do
  let signal = maybe neverAborts id signalOption
  watchAbort signal $ do
    provider <- getProvider models providerId'
    case provider of
      Nothing -> pure Nothing
      Just found -> do
        credential <- readStoredCredential (mCredentials models) providerId' signal
        checkProviderAuth models found credential signal

-- 认证已配置的提供商，及其存储的凭据。
authenticatedProviders :: Models -> Maybe Text -> AbortSignal -> IO [(Provider, Maybe Credential)]
authenticatedProviders models selected signal = do
  throwIfAborted signal
  providers <- case selected of
    Just providerId' -> maybe [] pure <$> getProvider models providerId'
    Nothing -> getProviders models
  checked <- forM providers $ \provider -> do
    credential <- readStoredCredential (mCredentials models) (providerId provider) signal
    check <- checkProviderAuth models provider credential signal
    pure (provider, credential, check)
  pure [(provider, credential) | (provider, credential, Just _) <- checked]

-- | 认证已配置的提供商的聊天模型，经提供商的可用性策略过滤。
getAvailable :: Models -> Maybe Text -> Maybe AbortSignal -> IO [SomeModel]
getAvailable models selected signalOption = do
  let signal = maybe neverAborts id signalOption
  watchAbort signal $ do
    providers <- authenticatedProviders models selected signal
    concat <$> forM providers (\(provider, credential) -> do
      chats <- providerChatModels provider
      pure (maybe chats (\policy -> policy chats credential) (providerFilterModels provider)))

-- | 认证已配置的提供商的各类型模型。
--
-- 提供商有『providerFilterAllModels』时用它；否则只用聊天模型的策略过滤聊天模型，其他模型保留。
getAllAvailable :: Models -> Maybe Text -> Maybe AbortSignal -> IO [AnyModel]
getAllAvailable models selected signalOption = do
  let signal = maybe neverAborts id signalOption
  watchAbort signal $ do
    providers <- authenticatedProviders models selected signal
    concat <$> forM providers (\(provider, credential) -> do
      all' <- safeModels provider
      case (providerFilterAllModels provider, providerFilterModels provider) of
        (Just policy, _) -> pure (policy all' credential)
        (Nothing, Nothing) -> pure all'
        (Nothing, Just chatPolicy) -> do
          chats <- providerChatModels provider
          let availableIds = map modelInfoId (chatPolicy chats credential)
          pure [model | model <- all', modelInfoType model /= Chat || modelInfoId model `elem` availableIds])

-- | 认证已配置的提供商的某一类型的模型。
getAvailableOfType :: ModelKind m -> Models -> Maybe Text -> Maybe AbortSignal -> IO [m]
getAvailableOfType kind models selected signal = catMaybes . map (ofKind kind) <$> getAllAvailable models selected signal

-- | 解析提供商作用域的认证，附带供状态界面显示的来源。
--
-- 提供商未知或未配置时返回 Nothing。令牌刷新失败时抛出 ModelsError oauth（存储的凭据保留，
-- 重新登录可以修复）；API 密钥解析或凭据存储失败时抛出 ModelsError auth。
getAuth :: Models -> Text -> AuthResolutionOverrides -> IO (Maybe AuthResult)
getAuth models providerId' overrides = do
  provider <- getProvider models providerId'
  case provider of
    Nothing -> pure Nothing
    Just found -> resolveProviderAuth providerId' (providerAuth found) (mCredentials models) (mAuthContext models) overrides

-- | 同『getAuth』，并合并模型的静态请求头。
getAuthForModel :: IsModel m => Models -> m -> AuthResolutionOverrides -> IO (Maybe AuthResult)
getAuthForModel models model overrides = do
  result <- getAuth models (modelInfoProvider model) overrides
  pure $ case result of
    Just resolved
      | not (null (modelInfoHeaders model)) ->
          let modelHeaders = ProviderHeaders [(name, Just value) | (name, value) <- modelInfoHeaders model]
              auth = resultAuth resolved
           in Just resolved {resultAuth = auth {authHeaders = mergeHeaders (authHeaders auth) (Just modelHeaders)}}
    other -> other

-- | 运行提供商自有的登录流程，并保存它返回的凭据。
--
-- 拿到凭据之后，写入一旦开始就不再响应取消，确保凭据不会在半途丢失。
login :: Models -> Text -> CredentialType -> AuthInteraction -> LoginOptions -> IO Credential
login models providerId' kind interaction options = do
  let signal = maybe neverAborts id (interactionSignal interaction)
  throwIfAborted signal
  provider <- getProvider models providerId' >>= maybe (throwIO (modelsError ErrProvider ("Unknown provider: " <> providerId'))) pure
  let providerInteraction = ProviderAuthInteraction signal (interactionPrompt interaction) (interactionNotify interaction)
      unsupported = throwIO (modelsError ErrAuth (providerName provider <> " does not support " <> credentialTypeText kind <> " login"))
  credential <- case kind of
    OAuthType -> case providerOAuth (providerAuth provider) of
      Just oauth -> OAuthCredentialOf <$> raceAbort signal (oauthLogin oauth providerInteraction options)
      Nothing -> unsupported
    ApiKeyType -> case providerApiKeyAuth (providerAuth provider) >>= apiKeyLogin of
      Just loginApiKey -> ApiKeyCredentialOf <$> raceAbort signal (loginApiKey providerInteraction)
      Nothing -> unsupported
  _ <-
    watchAbort signal (csModify (mCredentials models) providerId' (\_ -> pure (Just credential)) neverAborts)
      `catch` \(e :: SomeException) ->
        rethrowUnlessAborted e (modelsErrorWith ErrAuth ("Credential store modify failed for " <> providerId') e)
  pure credential

-- | 删除一个提供商存储的凭据。
logout :: Models -> Text -> Maybe AbortSignal -> IO ()
logout models providerId' signalOption = do
  let signal = maybe neverAborts id signalOption
  throwIfAborted signal
  csDelete (mCredentials models) providerId' signal `catch` \(e :: SomeException) ->
    rethrowUnlessAborted e (modelsErrorWith ErrAuth ("Credential store delete failed for " <> providerId') e)

-- 请求

-- | 集合的请求：提供商的请求选项，加上只属于集合的请求头变换。
data ModelsRequest o = ModelsRequest
  { transformHeaders :: Maybe (ProviderHeaders -> IO ProviderHeaders)
  -- ^ 在提供商认证、模型请求头与显式请求头合并之后、分派之前，对请求头的最后一次变换。
  , providerRequest :: o
  }

-- | 没有请求头变换的请求。
plainRequest :: o -> ModelsRequest o
plainRequest = ModelsRequest Nothing

requireProvider :: IsModel m => Models -> m -> IO Provider
requireProvider models model =
  getProvider models (modelInfoProvider model)
    >>= maybe (throwIO (modelsError ErrProvider ("Unknown provider: " <> modelInfoProvider model))) pure

-- 解析认证并把它并入请求选项。显式的请求选项逐字段优先；只属于集合的变换最后运行。
-- 返回认证给出的 baseUrl 覆盖（如果有）与新的公共选项。
applyAuth :: IsModel m => Models -> m -> Maybe Text -> Maybe (ProviderHeaders -> IO ProviderHeaders) -> ProviderRequestOptions -> IO (Maybe Text, ProviderRequestOptions)
applyAuth models model sessionId transform options = do
  _ <- requireProvider models model
  resolution <-
    getAuthForModel models model noOverrides {overrideApiKey = prApiKey options, overrideEnv = prEnv options, overrideSignal = prSignal options}
      >>= maybe (throwIO (modelsError ErrAuth ("Provider is not configured: " <> modelInfoProvider model))) pure
  let auth = resultAuth resolution
      baseUrl = maybe (modelInfoBaseUrl model) id (authBaseUrl auth)
      target = ClientIdentityTarget (modelInfoProvider model) baseUrl
      sessionHeaders = (\entries -> ProviderHeaders [(name, Just value) | (name, value) <- entries]) <$> getOpenCodeSessionHeaders target sessionId
      merged = mergeHeaders (mergeHeaders sessionHeaders (authHeaders auth)) (prHeaders options)
  headers <- case transform of
    Nothing -> pure merged
    Just f -> Just <$> f (maybe (ProviderHeaders []) id merged)
  let env = case (resultEnv resolution, prEnv options) of
        (Nothing, Nothing) -> Nothing
        (resolved, explicit) -> Just (Map.union (maybe Map.empty id explicit) (maybe Map.empty id resolved))
  pure
    ( authBaseUrl auth
    , options
        { prApiKey = maybe (authApiKey auth) Just (prApiKey options)
        , prHeaders = headers
        , prEnv = env
        , prIdentity = mergeClientIdentity (catMaybes [mIdentity models, prIdentity options])
        }
    )

-- 把认证给出的 baseUrl 写进聊天模型。
withBaseUrl :: Maybe Text -> Model api -> Model api
withBaseUrl Nothing model = model
withBaseUrl (Just baseUrl) model = mapModelFields (\fields -> fields {mfBaseUrl = baseUrl}) model

-- 找到模型所属提供商的聊天实现；没有时抛出流错误。
requireChatApi :: KnownApi api => Provider -> Model api -> IO (ChatApi api)
requireChatApi provider model =
  maybe
    (throwIO (modelsError ErrStream ("Provider " <> providerId provider <> " has no API implementation for \"" <> modelApiText model <> "\"")))
    pure
    (lookupChatApi (providerChat provider) model)

-- | 以模型所属 API 的完整选项流式请求。集合先归一化上下文，再解析认证。
stream :: KnownApi api => Models -> Model api -> Context -> ModelsRequest (ApiStreamOptions api) -> IO (EventStream 'Pending)
stream models model context request = do
  let options = providerRequest request
      transcript = normalizeContext context
  observer <- observeModelRequest model (prTelemetry (streamBase options)) Nothing False
  lazyStream (modelApiText model) (modelProviderOf model) (modelIdOf model) observer (prSignal (streamBase options)) $ do
    provider <- requireProvider models model
    implementation <- requireChatApi provider model
    (baseUrl, base) <- applyAuth models model (streamSessionId options) (transformHeaders request) (streamBase options)
    chatStream implementation (withBaseUrl baseUrl model) transcript options {streamBase = base}

-- | 同『stream』，等到结束并返回最终消息。
complete :: KnownApi api => Models -> Model api -> Context -> ModelsRequest (ApiStreamOptions api) -> IO AssistantMessage
complete models model context request = stream models model context request >>= streamResult

-- | 统一接口的流式请求：推理等级等由各 API 换算成自己的参数。
streamSimple :: KnownApi api => Models -> Model api -> Context -> ModelsRequest SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimple models model context request = do
  let options = providerRequest request
      transcript = normalizeContext context
  observer <- observeModelRequest model (prTelemetry (streamBase options)) (thinkingLevelText <$> seReasoning (streamExtra options)) False
  lazyStream (modelApiText model) (modelProviderOf model) (modelIdOf model) observer (prSignal (streamBase options)) $ do
    provider <- requireProvider models model
    implementation <- requireChatApi provider model
    (baseUrl, base) <- applyAuth models model (streamSessionId options) (transformHeaders request) (streamBase options)
    chatStreamSimple implementation (withBaseUrl baseUrl model) transcript options {streamBase = base}

-- | 同『streamSimple』，等到结束并返回最终消息。
completeSimple :: KnownApi api => Models -> Model api -> Context -> ModelsRequest SimpleStreamOptions -> IO AssistantMessage
completeSimple models model context request = streamSimple models model context request >>= streamResult

-- | 轮询一个延迟响应。每次轮询是一个 pi.ai.poll 跨度。
streamDeferred :: KnownApi api => Models -> Model api -> DeferredHandle -> ModelsRequest DeferredFetchOptions -> IO (EventStream 'Pending)
streamDeferred models model deferredHandle request = do
  let options = providerRequest request
  observer <- observeModelRequest model (prTelemetry (deferredBase options)) Nothing True
  lazyStream (modelApiText model) (modelProviderOf model) (modelIdOf model) observer (prSignal (deferredBase options)) $ do
    provider <- requireProvider models model
    fetcher <- maybe (throwIO (modelsError ErrProvider ("Provider " <> modelProviderOf model <> " does not support deferred responses"))) pure (providerFetchDeferred provider)
    (baseUrl, base) <- applyAuth models model Nothing (transformHeaders request) (deferredBase options)
    runDeferredFetcher fetcher (withBaseUrl baseUrl model) deferredHandle options {deferredBase = base}

-- | 同『streamDeferred』，等到结束并返回最终消息。
fetchDeferred :: KnownApi api => Models -> Model api -> DeferredHandle -> ModelsRequest DeferredFetchOptions -> IO AssistantMessage
fetchDeferred models model deferredHandle request = streamDeferred models model deferredHandle request >>= streamResult

-- | 尽力取消一个延迟响应。
cancelDeferred :: KnownApi api => Models -> Model api -> DeferredHandle -> ModelsRequest DeferredFetchOptions -> IO ()
cancelDeferred models model deferredHandle request = do
  provider <- requireProvider models model
  canceller <- maybe (throwIO (modelsError ErrProvider ("Provider " <> modelProviderOf model <> " does not support deferred responses"))) pure (providerCancelDeferred provider)
  let options = providerRequest request
  (baseUrl, base) <- applyAuth models model Nothing (transformHeaders request) (deferredBase options)
  runDeferredCanceller canceller (withBaseUrl baseUrl model) deferredHandle options {deferredBase = base}

-- | 经拥有该模型的提供商生成图像，认证的解析与 stream 相同。
--
-- 从不抛异常：未知的提供商、未配置的认证、没有图像实现的提供商都返回一个出错的结果。
generateImages :: Models -> ImageModel -> ImagesContext -> ModelsRequest ImagesOptions -> IO AssistantImages
generateImages models model context request =
  attempt `catch` \(e :: SomeException) -> do
    aborted <- maybe (pure False) isAborted (prSignal (imagesBase (providerRequest request)))
    imageErrorResult model (if aborted then ResultAborted else ResultError) (errorMessageOf e)
  where
    attempt = do
      provider <- requireProvider models model
      implementation <- maybe (throwIO (modelsError ErrProvider ("Provider " <> imgProvider model <> " does not support image generation"))) pure (providerGenerateImages provider)
      let options = providerRequest request
      (baseUrl, base) <- applyAuth models model (imagesSessionId options) (transformHeaders request) (imagesBase options)
      generateImagesWith implementation model {imgBaseUrl = maybe (imgBaseUrl model) id baseUrl} context options {imagesBase = base}

-- | 经拥有该模型的提供商对结构化状态分类。从不抛异常。
classify :: Models -> ClassifierModel -> ClassifierContext -> ModelsRequest ClassifierOptions -> IO ClassifierResult
classify models model context request =
  attempt `catch` \(e :: SomeException) -> do
    aborted <- maybe (pure False) isAborted (prSignal (classifierBase (providerRequest request)))
    classifierErrorResult model (if aborted then ResultAborted else ResultError) (errorMessageOf e)
  where
    attempt = do
      when (not (null (ccImages context)) && ImageModality `notElem` clfInput model) $
        throwIO (modelsError ErrProvider ("Model " <> clfProvider model <> "/" <> clfId model <> " does not accept image input"))
      provider <- requireProvider models model
      implementation <- maybe (throwIO (modelsError ErrProvider ("Provider " <> clfProvider model <> " does not support classification"))) pure (providerClassify provider)
      let options = providerRequest request
      (baseUrl, base) <- applyAuth models model (classifierSessionId options) (transformHeaders request) (classifierBase options)
      classifyWith implementation model {clfBaseUrl = maybe (clfBaseUrl model) id baseUrl} context options {classifierBase = base}
