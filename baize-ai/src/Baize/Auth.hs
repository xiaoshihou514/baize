-- 认证的解析、凭据存储与常用的认证构造，对应上游 auth/resolve.ts、auth/helpers.ts、
-- auth/credential-store.ts 与 auth/context.ts。
module Baize.Auth
  ( module Baize.Auth.Types
    -- * 环境
  , defaultAuthContext
  , overlayEnvAuthContext
    -- * 凭据存储
  , newInMemoryCredentialStore
    -- * 认证构造
  , envApiKeyAuth
  , keylessAuth
    -- * 解析
  , AuthResolutionOverrides (..)
  , noOverrides
  , resolveProviderAuth
  , refreshStoredOAuthCredential
  , readStoredCredential
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors
import Baize.Options (ProviderEnv)
import Baize.Time (nowMillis)
import Control.Concurrent.STM
import Control.Exception
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesPathExist, getHomeDirectory)
import System.Environment (lookupEnv)

-- 环境

-- | 默认的认证环境：进程环境变量（空白值视为未设置）与本地文件系统。
defaultAuthContext :: AuthContext
defaultAuthContext =
  AuthContext
    { ctxEnv = \name -> do
        value <- lookupEnv (T.unpack name)
        pure $ case value of
          Just v | not (T.null (T.strip (T.pack v))) -> Just (T.pack v)
          _ -> Nothing
    , ctxFileExists = \path -> do
        resolved <- case path of
          ('~' : rest) -> (<> rest) <$> getHomeDirectory
          _ -> pure path
        doesPathExist resolved `catch` \(_ :: IOException) -> pure False
    }

-- | 在一个认证环境之上叠加请求的 env 覆盖。
overlayEnvAuthContext :: ProviderEnv -> AuthContext -> AuthContext
overlayEnvAuthContext env base =
  base
    { ctxEnv = \name -> case Map.lookup name env of
        Just value | not (T.null value) -> pure (Just value)
        _ -> ctxEnv base name
    }

-- 凭据存储

-- | 默认的内存凭据存储。每个提供商的修改与删除经由各自的锁串行进行。
newInMemoryCredentialStore :: IO CredentialStore
newInMemoryCredentialStore = do
  credentials <- newIORef Map.empty
  locks <- newProviderLocks
  pure
    CredentialStore
      { csRead = \providerId signal -> do
          throwIfAborted signal
          Map.lookup providerId <$> readIORef credentials
      , csList = \signal -> do
          throwIfAborted signal
          entries <- Map.toList <$> readIORef credentials
          pure [CredentialInfo providerId (credentialType credential) | (providerId, credential) <- entries]
      , csModify = \providerId update signal ->
          withProviderLock locks providerId signal $ do
            current <- Map.lookup providerId <$> readIORef credentials
            next <- update current
            throwIfAborted signal
            case next of
              Just credential -> do
                modifyIORef' credentials (Map.insert providerId credential)
                pure (Just credential)
              Nothing -> pure current
      , csDelete = \providerId signal ->
          withProviderLock locks providerId signal (modifyIORef' credentials (Map.delete providerId))
      }

-- | 每个提供商一把锁。
newtype ProviderLocks = ProviderLocks (TVar (Map.Map Text (TMVar ())))

newProviderLocks :: IO ProviderLocks
newProviderLocks = ProviderLocks <$> newTVarIO Map.empty

-- | 持有某个提供商的锁运行一个动作。等锁可以被取消；拿锁与观察取消在同一个事务里，
-- 所以取消不会让锁丢失。拿到锁之后动作不被信号打断，由动作自己决定。
withProviderLock :: ProviderLocks -> Text -> AbortSignal -> IO a -> IO a
withProviderLock (ProviderLocks table) providerId signal action = do
  lock <- atomically $ do
    locks <- readTVar table
    case Map.lookup providerId locks of
      Just lock -> pure lock
      Nothing -> do
        lock <- newTMVar ()
        writeTVar table (Map.insert providerId lock locks)
        pure lock
  mask $ \restore -> do
    acquired <- atomically $
      (Right <$> takeTMVar lock)
        `orElse` (abortedReasonSTM signal >>= maybe retry (pure . Left))
    case acquired of
      Left reason -> throwIO reason
      Right () -> restore action `finally` atomically (putTMVar lock ())

-- 认证构造

-- | 标准的 API 密钥认证：存储的密钥优先，否则取第一个已设置的环境变量。带一个提示输入密钥的登录。
envApiKeyAuth :: Text -> [Text] -> ApiKeyAuth
envApiKeyAuth name envVars =
  ApiKeyAuth
    { apiKeyName = name
    , apiKeyLogin = Just $ \interaction -> do
        throwIfAborted (providerSignal interaction)
        key <- providerPrompt interaction (AuthPrompt (PromptSecret ("Enter " <> name) Nothing) Nothing)
        throwIfAborted (providerSignal interaction)
        pure ApiKeyCredential {akKey = Just key, akEnv = Nothing}
    , apiKeyCheck = Nothing
    , apiKeyResolve = \input -> do
        throwIfAborted (inputSignal input)
        case inputCredential input >>= akKey of
          Just key
            | not (T.null key) ->
                pure (Just (AuthResult (emptyModelAuth {authApiKey = Just key}) (inputCredential input >>= akEnv) (Just "stored credential")))
          _ -> firstEnv input envVars
    }
  where
    firstEnv _ [] = pure Nothing
    firstEnv input (envVar : rest) = do
      value <- ctxEnv (inputContext input) envVar
      throwIfAborted (inputSignal input)
      case value of
        Just key -> pure (Just (AuthResult (emptyModelAuth {authApiKey = Just key}) Nothing (Just envVar)))
        Nothing -> firstEnv input rest

-- | 无需密钥的提供商：总是已配置，不提供认证材料。
-- 不改变各适配器的认证要求。使用无需认证的 OpenAI 兼容服务时，另选用
-- @Baize.Api.OpenAICompletions.openAICompletionsKeylessApi@。
keylessAuth :: Text -> ApiKeyAuth
keylessAuth name =
  ApiKeyAuth
    { apiKeyName = name
    , apiKeyLogin = Nothing
    , apiKeyCheck = Nothing
    , apiKeyResolve = \_ -> pure (Just (AuthResult emptyModelAuth Nothing Nothing))
    }

-- 解析

-- | 一次请求对认证解析的覆盖。
data AuthResolutionOverrides = AuthResolutionOverrides
  { overrideApiKey :: Maybe Text
  , overrideEnv :: Maybe ProviderEnv
  , overrideMinOAuthValidityMs :: Maybe Int
  -- ^ 要求 OAuth 令牌至少还有这么长的有效期；默认五分钟。
  , overrideSignal :: Maybe AbortSignal
  }

noOverrides :: AuthResolutionOverrides
noOverrides = AuthResolutionOverrides Nothing Nothing Nothing Nothing

defaultOAuthMinimumValidityMs :: Int
defaultOAuthMinimumValidityMs = 5 * 60 * 1000

defaultOAuthRefreshTimeoutMs :: Int
defaultOAuthRefreshTimeoutMs = 15000

-- | 读取存储的凭据；存储失败时抛出 ModelsError auth。
readStoredCredential :: CredentialStore -> Text -> AbortSignal -> IO (Maybe Credential)
readStoredCredential store providerId signal =
  csRead store providerId signal `catch` \(e :: SomeException) ->
    rethrowAbort e $ throwIO (modelsErrorWith ErrAuth ("Credential store read failed for " <> providerId) e)

-- 取消照原样抛出，其他异常交给处理器。
rethrowAbort :: SomeException -> IO a -> IO a
rethrowAbort e handler = case fromException e of
  Just Aborted {} -> throwIO e
  Nothing -> handler

-- | 解析一个提供商的认证，供一个 Models 集合的全部操作共用。
--
-- 存储的凭据拥有这个提供商：只有什么都没存时才查环境。刷新失败之后、或者凭据类型没有对应的
-- 处理器时，都不会悄悄退回到环境变量。
resolveProviderAuth :: Text -> ProviderAuth -> CredentialStore -> AuthContext -> AuthResolutionOverrides -> IO (Maybe AuthResult)
resolveProviderAuth providerId auth store context overrides = do
  let signal = maybe neverAborts id (overrideSignal overrides)
  -- 取消只停止等待：已经开始的刷新必须完成并写回，见『refreshStoredOAuthCredential』。
  watchAbort signal $ do
    throwIfAborted signal
    let requestContext = maybe context (`overlayEnvAuthContext` context) (overrideEnv overrides)
    case (overrideApiKey overrides, providerApiKeyAuth auth) of
      (Just key, Just apiKey) ->
        resolveApiKey requestContext apiKey (Just (ApiKeyCredential (Just key) (overrideEnv overrides))) signal
      _ -> do
        stored <- readStoredCredential store providerId signal
        case stored of
          Just (OAuthCredentialOf credential)
            | Just oauth <- providerOAuth auth ->
                resolveStoredOAuth store providerId oauth credential signal (overrideMinOAuthValidityMs overrides)
          Just (ApiKeyCredentialOf credential)
            | Just apiKey <- providerApiKeyAuth auth ->
                let merged = case overrideEnv overrides of
                      Nothing -> credential
                      Just env -> credential {akEnv = Just (Map.union env (maybe Map.empty id (akEnv credential)))}
                 in resolveApiKey requestContext apiKey (Just merged) signal
          Just _ -> pure Nothing
          -- 环境中的来源：环境变量、AWS 配置、ADC 文件。
          Nothing -> case providerApiKeyAuth auth of
            Just apiKey -> resolveApiKey requestContext apiKey Nothing signal
            Nothing -> pure Nothing
  where
    resolveApiKey requestContext apiKey credential signal =
      apiKeyResolve apiKey (AuthInput requestContext credential signal) `catch` \(e :: SomeException) ->
        rethrowAbort e $ throwIO (modelsErrorWith ErrAuth ("API key auth failed for provider " <> providerId) e)

-- | 在凭据存储的锁之下刷新存储的 OAuth 凭据，并在释放锁之前写回。『needsRefresh』在锁内重新检查，
-- 所以并发的调用方与进程只刷新一次。
--
-- 信号只取消对锁的等待。刷新一旦开始，提供商可能已经轮换了刷新令牌，所以刷新与写回忽略信号，
-- 只受超时约束；否则一个被取消的调用方可能丢掉唯一有效的刷新令牌。
--
-- 返回操作之后存储的 OAuth 凭据；提供商已经没有 OAuth 凭据（期间登出）时返回 Nothing。
refreshStoredOAuthCredential ::
  CredentialStore -> Text -> OAuthAuth -> (OAuthCredential -> IO Bool) -> AbortSignal -> IO (Maybe OAuthCredential)
refreshStoredOAuthCredential store providerId oauth needsRefresh signal = do
  -- 锁等待用一个独立的信号。"回调开始"与"取消锁等待"是同一个状态上的原子转换，只有一个能成功：
  -- 回调一旦开始，锁等待信号就再也不会触发，存储也就不会在写回之前因它放弃已经轮换的令牌。
  lockWait <- newAbortController
  phase <- newTVarIO LockWaiting
  unregister <- onAbort signal $ \reason -> do
    cancelled <- atomically $
      readTVar phase >>= \case
        LockWaiting -> writeTVar phase LockCancelled >> pure True
        _ -> pure False
    if cancelled then controllerAbortWith lockWait reason else pure ()
  let update current = do
        proceed <- atomically $
          readTVar phase >>= \case
            LockWaiting -> writeTVar phase LockStarted >> pure True
            _ -> pure False
        if not proceed then throwIfAborted signal >> throwIO (Aborted Nothing) else pure ()
        case current of
          Just (OAuthCredentialOf credential) -> do
            refresh <- needsRefresh credential
            if not refresh
              then pure Nothing -- 别的请求或进程已经刷新过。
              else do
                refreshed <-
                  withTimeoutSignal defaultOAuthRefreshTimeoutMs (\timeout -> raceAbort timeout (oauthRefresh oauth credential timeout))
                    `catch` \(e :: SomeException) ->
                      throwIO (modelsErrorWith ErrOAuth ("OAuth refresh failed for " <> providerId) e)
                pure (Just (OAuthCredentialOf refreshed))
          -- 期间登出了：什么都不改。
          _ -> pure Nothing
  post <-
    ( csModify store providerId update (controllerSignal lockWait) `catch` \(e :: SomeException) ->
        case fromException e of
          Just (modelsErr :: ModelsError) -> throwIO modelsErr
          Nothing -> do
            throwIfAborted signal
            throwIO (modelsErrorWith ErrAuth ("Credential store modify failed for " <> providerId) e)
    )
      `finally` unregister
  pure $ case post of
    Just (OAuthCredentialOf credential) -> Just credential
    _ -> Nothing

-- 刷新与锁等待的竞争状态。
data LockPhase = LockWaiting | LockStarted | LockCancelled

-- 双重检查加锁的 OAuth 解析：剩余有效期不足的令牌经『refreshStoredOAuthCredential』刷新。
resolveStoredOAuth ::
  CredentialStore -> Text -> OAuthAuth -> OAuthCredential -> AbortSignal -> Maybe Int -> IO (Maybe AuthResult)
resolveStoredOAuth store providerId oauth stored signal minValidity = do
  let minimumValidityMs = max defaultOAuthMinimumValidityMs (maybe 0 id minValidity)
      expiresSoon credential = do
        now <- nowMillis
        pure (now + minimumValidityMs >= oaExpires credential)
  soon <- expiresSoon stored
  credential <-
    if not soon
      then pure (Just stored)
      else do
        -- 乐观检查说已过期；权威的检查在锁内进行。
        post <- refreshStoredOAuthCredential store providerId oauth expiresSoon signal
        case post of
          Nothing -> pure Nothing
          Just refreshed -> do
            -- 默认的五分钟窗口只触发刷新，不是对提供商的约定；显式要求有效期的调用方才要求刷新之后满足它。
            stillSoon <- expiresSoon refreshed
            case minValidity of
              Just _ | stillSoon -> throwIO (modelsError ErrOAuth ("OAuth refresh returned a token that expires too soon for " <> providerId))
              _ -> pure (Just refreshed)
  case credential of
    Nothing -> pure Nothing
    Just valid -> do
      auth <-
        oauthToAuth oauth valid `catch` \(e :: SomeException) ->
          throwIO (modelsErrorWith ErrOAuth ("OAuth auth derivation failed for " <> providerId) e)
      pure (Just (AuthResult auth Nothing (Just "OAuth")))
