-- 浏览器登录共用的回环回调处理，对应上游 auth/oauth/callback-server.ts。
module Baize.OAuth.CallbackServer
  ( CallbackServerOptions (..)
  , callbackServerOptions
  , CallbackServer (..)
  , startCallbackServer
  , CallbackOrManual (..)
  , waitForCallbackOrManualInput
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors (ProviderFailure (..))
import Baize.OAuth.Loopback
import Baize.OAuth.Page (oauthErrorHtml, oauthSuccessHtml)
import Baize.OAuth.Runtime (loginCancelled, presentText)
import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async (poll, wait, withAsync)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (join, when)
import Data.IORef
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | 回调服务器的设置。
data CallbackServerOptions a = CallbackServerOptions
  { cbProviderName :: !Text
  -- ^ 浏览器页面上的提供商名，例如 "OpenAI"。
  , cbHost :: !Text
  -- ^ 监听的地址。
  , cbPort :: !Int
  -- ^ 监听的端口；0 表示由系统挑选空闲端口。
  , cbPath :: !Text
  , cbRedirectHost :: Maybe Text
  -- ^ 与监听地址不同时，redirectUri 里的主机，例如 "localhost"。
  , cbState :: Maybe Text
  -- ^ 期望的 state 参数；提供商不发 state 时为 Nothing。
  , cbComplete :: Text -> IO a
  -- ^ 在发出浏览器页面之前用收到的授权码完成登录，页面因此能显示交换失败。
  -- 想稍后再交换时传 `pure`。
  , cbSignal :: Maybe AbortSignal
  , cbTimeoutMs :: Maybe Int
  }

-- | 只有必填项的设置：不校验 state、没有取消信号与超时。
callbackServerOptions :: Text -> Text -> Int -> Text -> (Text -> IO a) -> CallbackServerOptions a
callbackServerOptions providerName host port path complete =
  CallbackServerOptions
    { cbProviderName = providerName
    , cbHost = host
    , cbPort = port
    , cbPath = path
    , cbRedirectHost = Nothing
    , cbState = Nothing
    , cbComplete = complete
    , cbSignal = Nothing
    , cbTimeoutMs = Nothing
    }

-- | 正在等待回调的服务器。
data CallbackServer a = CallbackServer
  { callbackRedirectUri :: !Text
  , callbackWait :: IO (Maybe a)
  -- ^ 返回『cbComplete』的结果，或在『callbackCancel』之后返回 Nothing。提供商以错误重定向、
  -- 完成失败、信号触发或超时时抛出异常。可以多次调用。
  , callbackCancel :: IO ()
  -- ^ 不再等待浏览器，除非已经有一个回调正在完成。
  , callbackClose :: IO ()
  }

-- | 在给定地址上启动回调服务器。端口被占用时抛出底层的 IOException（不会改用别的端口）。
startCallbackServer :: CallbackServerOptions a -> IO (CallbackServer a)
startCallbackServer options = do
  let providerName = cbProviderName options
      signal = maybe neverAborts id (cbSignal options)
  alreadyAborted <- isAborted signal
  when alreadyAborted loginCancelled
  outcome <- newEmptyTMVarIO
  claimed <- newTVarIO False
  cleanup <- newIORef (pure ())
  let finish result = do
        first <- atomically (tryPutTMVar outcome result)
        when first (join (readIORef cleanup))
      respondTo request respond
        | loopbackMethod request /= "GET" || loopbackPath request /= cbPath options =
            respond (htmlPage 404 (oauthErrorHtml "Callback route not found." Nothing))
        | isJust (cbState options) && lookup "state" (loopbackQuery request) /= cbState options =
            respond (htmlPage 400 (oauthErrorHtml "State mismatch." Nothing))
        | otherwise = do
            let query = loopbackQuery request
            available <- atomically $ do
              settled <- not <$> isEmptyTMVar outcome
              isClaimed <- readTVar claimed
              pure (not settled && not isClaimed)
            if not available
              then respond (htmlPage 409 (oauthErrorHtml "This sign-in has already been handled." Nothing))
              else case presentText (lookup "error" query) of
                Just err -> do
                  let description = maybe err id (lookup "error_description" query)
                  respond (htmlPage 400 (oauthErrorHtml (providerName <> " authorization failed.") (Just description)))
                  finish (Left (toException (ProviderFailure (providerName <> " authorization failed: " <> description))))
                Nothing -> case presentText (lookup "code" query) of
                  Nothing -> respond (htmlPage 400 (oauthErrorHtml "Missing authorization code." Nothing))
                  Just code -> do
                    won <- atomically $ do
                      settled <- not <$> isEmptyTMVar outcome
                      isClaimed <- readTVar claimed
                      if settled || isClaimed then pure False else True <$ writeTVar claimed True
                    if not won
                      then respond (htmlPage 409 (oauthErrorHtml "This sign-in has already been handled." Nothing))
                      else
                        try (cbComplete options code) >>= \case
                          Right value -> do
                            respond (htmlPage 200 (oauthSuccessHtml ("Signed in to " <> providerName <> ". You may now close this page.")))
                            finish (Right (Just value))
                          Left (failure :: SomeException) -> do
                            respond (htmlPage 502 (oauthErrorHtml (providerName <> " sign-in failed.") (Just (T.pack (displayException failure)))))
                            finish (Left failure)
  server <- listenLoopback (cbHost options) (cbPort options) respondTo
  unregister <- onAbort signal (\_ -> finish (Left (toException (ProviderFailure "Login cancelled"))))
  timer <- case cbTimeoutMs options of
    Nothing -> pure Nothing
    Just ms -> Just <$> forkIO (threadDelay (ms * 1000) >> finish (Left (toException (ProviderFailure (providerName <> " sign-in timed out")))))
  writeIORef cleanup (unregister >> maybe (pure ()) killThread timer)
  -- 信号可能在登记之前已经触发并完成了 finish；此时清理动作还没登记，这里补做。
  settledEarly <- atomically (not <$> isEmptyTMVar outcome)
  when settledEarly (unregister >> maybe (pure ()) killThread timer)
  let redirectHost = maybe (cbHost options) id (cbRedirectHost options)
      hostPart = if T.any (== ':') redirectHost then "[" <> redirectHost <> "]" else redirectHost
  pure
    CallbackServer
      { callbackRedirectUri = "http://" <> hostPart <> ":" <> T.pack (show (loopbackPort server)) <> cbPath options
      , callbackWait = atomically (readTMVar outcome) >>= either throwIO pure
      , callbackCancel = do
          cancelled <- atomically $ do
            isClaimed <- readTVar claimed
            if isClaimed then pure False else tryPutTMVar outcome (Right Nothing)
          when cancelled (join (readIORef cleanup))
      , callbackClose = do
          finish (Left (toException (ProviderFailure "OAuth callback server closed")))
          loopbackClose server
      }

htmlPage :: Int -> Text -> LoopbackPage
htmlPage status body =
  LoopbackPage
    { pageStatus = status
    , pageHeaders = [("content-type", "text/html; charset=utf-8"), ("cache-control", "no-store")]
    , pageBody = body
    }

-- | 等待的结果：浏览器回调的值，或用户粘贴的文本。
data CallbackOrManual a = FromCallback a | FromManual Text

-- | 等浏览器回调，或等用户粘贴授权码或重定向 URL（浏览器连不到回环服务器时，例如通过 SSH）。
-- 没有回调服务器时只用手工输入。手工输入的提示带一个信号，结束时触发，界面据此收起提示。
waitForCallbackOrManualInput :: ProviderAuthInteraction -> Maybe (CallbackServer a) -> Text -> Text -> IO (CallbackOrManual a)
waitForCallbackOrManualInput interaction callback message placeholder = do
  manualAbort <- newAbortController
  let prompt = AuthPrompt (PromptManualCode message (Just placeholder)) (Just (controllerSignal manualAbort))
      -- 手工输入无论成败都让回调服务器停止等待（已有回调正在完成时除外）。
      manual = do
        result <- try (providerPrompt interaction prompt)
        mapM_ callbackCancel callback
        pure (result :: Either SomeException Text)
      manualFailure task =
        poll task >>= \case
          Just (Right (Left e)) -> pure (Just e)
          Just (Left e) -> pure (Just e)
          _ -> pure Nothing
  withAsync manual $ \task ->
    ( do
        value <- maybe (pure Nothing) callbackWait callback
        manualFailure task >>= mapM_ throwIO
        case value of
          Just v -> pure (FromCallback v)
          Nothing -> wait task >>= either throwIO (pure . FromManual)
    )
      `finally` abort (controllerSignal manualAbort)
