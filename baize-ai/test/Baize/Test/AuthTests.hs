-- 认证解析的测试，移植上游 test/oauth-auth.test.ts、env-api-keys 与 models-runtime 中关于认证的主要用例。
module Baize.Test.AuthTests (tests) where

import Baize.Abort
import Baize.Auth
import Baize.Errors
import Baize.Time (nowMillis)
import Control.Concurrent (forkIO, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

-- 只看给定变量的认证环境。
contextWith :: [(Text, Text)] -> AuthContext
contextWith variables = AuthContext {ctxEnv = \name -> pure (lookup name variables), ctxFileExists = \_ -> pure False}

-- 一个计数的 OAuth 认证：每次刷新把访问令牌换成 "access-<次数>"，有效期一小时。
countingOAuth :: IORef Int -> OAuthAuth
countingOAuth counter =
  OAuthAuth
    { oauthName = "Test OAuth"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \_ _ -> throwIO (ProviderFailure "no login in tests")
    , oauthRefresh = \credential _ -> do
        threadDelay 20000
        count <- atomicModifyIORef' counter (\n -> (n + 1, n + 1))
        now <- nowMillis
        pure credential {oaAccess = "access-" <> T.pack (show count), oaExpires = now + 3_600_000}
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

expiredCredential :: IO Credential
expiredCredential = do
  now <- nowMillis
  pure (OAuthCredentialOf (OAuthCredential "refresh-0" "access-0" (now - 1000) mempty))

resolve :: Text -> ProviderAuth -> CredentialStore -> AuthContext -> AuthResolutionOverrides -> IO (Maybe AuthResult)
resolve = resolveProviderAuth

tests :: TestTree
tests =
  testGroup
    "认证"
    [ testCase "环境变量按顺序取第一个已设置的" do
        store <- newInMemoryCredentialStore
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY", "B_KEY"])) store (contextWith [("B_KEY", "from-b")]) noOverrides
        fmap (authApiKey . resultAuth) result @?= Just (Just "from-b")
        (result >>= resultSource) @?= Just "B_KEY"
    , testCase "存储的凭据优先于环境变量" do
        store <- newInMemoryCredentialStore
        _ <- csModify store "p" (\_ -> pure (Just (ApiKeyCredentialOf (ApiKeyCredential (Just "stored") Nothing)))) neverAborts
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY"])) store (contextWith [("A_KEY", "env")]) noOverrides
        fmap (authApiKey . resultAuth) result @?= Just (Just "stored")
        (result >>= resultSource) @?= Just "stored credential"
    , testCase "显式的密钥优先于一切" do
        store <- newInMemoryCredentialStore
        _ <- csModify store "p" (\_ -> pure (Just (ApiKeyCredentialOf (ApiKeyCredential (Just "stored") Nothing)))) neverAborts
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY"])) store (contextWith []) noOverrides {overrideApiKey = Just "explicit"}
        fmap (authApiKey . resultAuth) result @?= Just (Just "explicit")
    , testCase "未配置时返回 Nothing" do
        store <- newInMemoryCredentialStore
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY"])) store (contextWith []) noOverrides
        fmap resultSource result @?= Nothing
    , testCase "请求的 env 覆盖叠加在环境之上" do
        store <- newInMemoryCredentialStore
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY"])) store (contextWith []) noOverrides {overrideEnv = Just (Map.fromList [("A_KEY", "overlay")])}
        fmap (authApiKey . resultAuth) result @?= Just (Just "overlay")
    , testCase "存储的 OAuth 凭据拥有提供商：没有 OAuth 处理器时不退回环境变量" do
        store <- newInMemoryCredentialStore
        credential <- expiredCredential
        _ <- csModify store "p" (\_ -> pure (Just credential)) neverAborts
        result <- resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" ["A_KEY"])) store (contextWith [("A_KEY", "env")]) noOverrides
        fmap resultSource result @?= Nothing
    , testCase "过期的 OAuth 令牌被刷新并写回存储" do
        store <- newInMemoryCredentialStore
        counter <- newIORef 0
        credential <- expiredCredential
        _ <- csModify store "p" (\_ -> pure (Just credential)) neverAborts
        result <- resolve "p" (OAuthOnly (countingOAuth counter)) store (contextWith []) noOverrides
        fmap (authApiKey . resultAuth) result @?= Just (Just "access-1")
        stored <- csRead store "p" neverAborts
        case stored of
          Just (OAuthCredentialOf saved) -> oaAccess saved @?= "access-1"
          _ -> assertFailure "存储里应当是刷新后的 OAuth 凭据"
    , testCase "并发的解析只刷新一次" do
        store <- newInMemoryCredentialStore
        counter <- newIORef 0
        credential <- expiredCredential
        _ <- csModify store "p" (\_ -> pure (Just credential)) neverAborts
        results <- mapConcurrently (\_ -> resolve "p" (OAuthOnly (countingOAuth counter)) store (contextWith []) noOverrides) [1 :: Int .. 8]
        readIORef counter >>= (@?= 1)
        mapM_ (\result -> fmap (authApiKey . resultAuth) result @?= Just (Just "access-1")) results
    , testCase "刷新失败抛出 ModelsError oauth，凭据保留" do
        store <- newInMemoryCredentialStore
        credential <- expiredCredential
        _ <- csModify store "p" (\_ -> pure (Just credential)) neverAborts
        counter <- newIORef 0
        let failing = (countingOAuth counter) {oauthRefresh = \_ _ -> throwIO (ProviderFailure "invalid_grant")}
        outcome <- try (resolve "p" (OAuthOnly failing) store (contextWith []) noOverrides)
        case outcome of
          Left (e :: ModelsError) -> do
            modelsErrorCode e @?= ErrOAuth
            modelsErrorMessage e @?= "OAuth refresh failed for p: invalid_grant"
          Right _ -> assertFailure "期望刷新失败"
        csRead store "p" neverAborts >>= (@?= Just credential)
    , testCase "调用方取消只取消等待，已经开始的刷新照常写回" do
        store <- newInMemoryCredentialStore
        counter <- newIORef 0
        credential <- expiredCredential
        _ <- csModify store "p" (\_ -> pure (Just credential)) neverAborts
        controller <- newAbortController
        started <- newEmptyMVar
        let base = countingOAuth counter
            slow = base {oauthRefresh = \c s -> tryPutMVar started () >> threadDelay 100000 >> oauthRefresh base c s}
        -- 刷新开始之后才取消：之前取消只会放弃锁等待，不会刷新。
        _ <- forkIO (takeMVar started >> abort (controllerSignal controller))
        outcome <- try (resolve "p" (OAuthOnly slow) store (contextWith []) noOverrides {overrideSignal = Just (controllerSignal controller)})
        case outcome of
          Left (Aborted _) -> pure ()
          Right _ -> assertFailure "调用方应当以取消返回"
        -- 刷新在后台继续，完成后写回。
        let awaitAccess :: Int -> IO (Maybe Text)
            awaitAccess remaining = do
              stored <- csRead store "p" neverAborts
              case stored of
                Just (OAuthCredentialOf saved) | oaAccess saved /= "access-0" || remaining <= 0 -> pure (Just (oaAccess saved))
                Just (OAuthCredentialOf _) -> threadDelay 10000 >> awaitAccess (remaining - 1)
                _ -> pure Nothing
        awaitAccess 500 >>= (@?= Just "access-1")
    , testCase "凭据存储读取失败包装成 ModelsError auth" do
        broken <- newInMemoryCredentialStore
        let store = broken {csRead = \_ _ -> throwIO (ProviderFailure "disk on fire")}
        outcome <- try (resolve "p" (ApiKeyOnly (envApiKeyAuth "Key" [])) store (contextWith []) noOverrides)
        case outcome of
          Left (e :: ModelsError) -> do
            modelsErrorCode e @?= ErrAuth
            modelsErrorMessage e @?= "Credential store read failed for p: disk on fire"
          Right _ -> assertFailure "期望存储错误"
    ]
