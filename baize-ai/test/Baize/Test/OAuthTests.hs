-- OAuth 登录流程的测试，移植自上游 test/ 下的 oauth-callback-server、oauth-device-code 与各提供商的 *-oauth 测试。
--
-- 令牌端点由假传输回放；时钟是假的，睡眠立刻推进时间并记下时长，所以轮询的时刻可以精确断言。
-- 回调服务器用真实的本地连接测试。用到固定端口（53692、1455、1456）的用例串行执行。
module Baize.Test.OAuthTests (tests) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Fetch
import Baize.Json (jsonLookup, jsonValueObject)
import Baize.OAuth.Anthropic (anthropicOAuthWith)
import Baize.OAuth.CallbackServer
import Baize.OAuth.DeviceCode
import Baize.OAuth.GithubCopilot (githubCopilotOAuthWith)
import Baize.OAuth.GoogleAiUltra (GoogleAiUltraClient (..), createGoogleAiUltraOAuthWith)
import Baize.OAuth.KimiCoding (kimiCodingOAuthWith)
import Baize.OAuth.Meta (metaOAuthWith)
import Baize.OAuth.OpenAIChatGPT (openaiChatGPTOAuthWith)
import Baize.OAuth.OpenAICodex (openaiCodexOAuthWith)
import Baize.OAuth.OpenRouter (openRouterOAuthWith)
import Baize.OAuth.Pkce (base64Url, decodeBase64Url, sha256)
import Baize.OAuth.Radius (RadiusOAuthOptions (..), createRadiusOAuthWith)
import Baize.OAuth.Runtime
import Baize.OAuth.TrustedUrl (trustedHttpUrl)
import Baize.OAuth.Url
import Baize.OAuth.XAI (xaiOAuthWith)
import Baize.Options (ProviderHeaders (..))
import Baize.Catalog (builtinChatModelsOf)
import Baize.Types (modelInfoId)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (forever, void, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.IORef
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as H
import qualified Network.HTTP.Types as HT
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NSB
import System.IO.Error (isAlreadyInUseError)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "OAuth 登录流程"
    [ callbackServerTests
    , manualInputTests
    , deviceCodeTests
    , urlTests
    , anthropicTests
    , githubCopilotTests
    , googleTests
    , kimiTests
    , metaTests
    , chatGPTTests
    , codexTests
    , openRouterTests
    , radiusTests
    , xaiTests
    ]

-- 假环境 ---------------------------------------------------------------

-- | 假传输记下的一次请求。
data Sent = Sent
  { sentMethod :: Text
  , sentUrl :: Text
  , sentHeaders :: [(Text, Text)]
  , sentBody :: B.ByteString
  , sentTime :: Int
  }

-- | 假传输的一个响应。
data Reply = Reply Int [(Text, Text)] B.ByteString

jsonReply :: Int -> A.Value -> Reply
jsonReply status value = Reply status [("content-type", "application/json")] (BL.toStrict (A.encode value))

textReply :: Int -> Text -> Reply
textReply status text = Reply status [("content-type", "text/plain")] (TE.encodeUtf8 text)

-- | 假环境：运行环境、记录的请求与睡眠。
data Fake = Fake
  { fakeRuntime :: OAuthRuntime
  , fakeRequests :: IORef [Sent]
  , fakeSleeps :: IORef [Int]
  }

-- | 从给定时刻开始的假环境。睡眠立刻推进时钟；环境变量只取给定的列表。
newFake :: Int -> [(Text, Text)] -> (Sent -> IO Reply) -> IO Fake
newFake start env route = do
  clock <- newIORef start
  requests <- newIORef []
  sleeps <- newIORef []
  let fetch = Fetch $ \request -> do
        throwIfAborted (requestSignal request)
        now <- readIORef clock
        let sent = Sent (requestMethod request) (requestUrl request) (requestHeaders request) (requestBody request) now
        modifyIORef' requests (++ [sent])
        Reply status headers body <- route sent
        remaining <- newIORef [body]
        pure
          HttpResponse
            { responseStatusCode = status
            , responseStatusText = statusText status
            , responseHeaderList = [(T.toLower name, value) | (name, value) <- headers]
            , responseReadChunk = atomicModifyIORef' remaining $ \case
                [] -> ([], B.empty)
                chunk : rest -> (rest, chunk)
            , responseClose = pure ()
            }
      runtime =
        OAuthRuntime
          { runtimeFetch = fetch
          , runtimeNow = readIORef clock
          , runtimeSleep = \signal ms -> do
              throwIfAborted signal
              modifyIORef' sleeps (++ [ms])
              modifyIORef' clock (+ ms)
          , runtimeEnv = \name -> pure (lookup name env)
          }
  pure Fake {fakeRuntime = runtime, fakeRequests = requests, fakeSleeps = sleeps}
  where
    statusText = \case
      200 -> "OK"
      400 -> "Bad Request"
      401 -> "Unauthorized"
      403 -> "Forbidden"
      404 -> "Not Found"
      429 -> "Too Many Requests"
      500 -> "Internal Server Error"
      _ -> ""

-- | 按地址路由；未知地址让测试失败。
routes :: [(Text, Sent -> IO Reply)] -> Sent -> IO Reply
routes table sent = case lookup (sentUrl sent) table of
  Just handler -> handler sent
  Nothing -> assertFailure ("意外的请求：" <> T.unpack (sentUrl sent))

-- | 依次交出给定的响应，多出的请求让测试失败。
sequenceReplies :: [Reply] -> IO (Sent -> IO Reply)
sequenceReplies replies = do
  queue <- newIORef replies
  pure $ \_ ->
    atomicModifyIORef' queue (\case [] -> ([], Nothing); r : rest -> (rest, Just r))
      >>= maybe (assertFailure "意外的多余请求") pure

requestsOf :: Fake -> IO [Sent]
requestsOf = readIORef . fakeRequests

requestsTo :: Fake -> Text -> IO [Sent]
requestsTo fake url = filter ((== url) . sentUrl) <$> requestsOf fake

formOf :: Sent -> [(Text, Text)]
formOf = formDecode . TE.decodeUtf8 . sentBody

jsonOf :: Sent -> A.Object
jsonOf sent = fromMaybe mempty (A.decodeStrict (sentBody sent) >>= jsonValueObject)

headerOf :: Text -> Sent -> Maybe Text
headerOf name sent = lookup (CI.mk name) [(CI.mk n, v) | (n, v) <- sentHeaders sent]

jsonField :: Text -> A.Object -> Maybe A.Value
jsonField = jsonLookup

-- 交互 ------------------------------------------------------------------

-- | 记下事件并按给定函数回答提示的交互。
interactionWith :: AbortSignal -> (AuthPrompt -> IO Text) -> (AuthEvent -> IO ()) -> ProviderAuthInteraction
interactionWith signal prompt notify = ProviderAuthInteraction {providerSignal = signal, providerPrompt = prompt, providerNotify = notify}

-- | 一直挂着、直到提示自己的信号触发才失败的提示。
pendingPrompt :: AuthPrompt -> IO Text
pendingPrompt prompt = do
  mapM_ waitAborted (promptSignal prompt)
  forever (threadDelay 1_000_000)

failingPrompt :: Text -> AuthPrompt -> IO Text
failingPrompt message _ = throwIO (ErrorCall (T.unpack message))

noPrompt :: AuthPrompt -> IO Text
noPrompt _ = assertFailure "这个登录不应提示"

ignoreEvents :: AuthEvent -> IO ()
ignoreEvents _ = pure ()

-- | 期望操作以消息含有给定文本的异常失败。
expectFailure :: Text -> IO a -> Assertion
expectFailure expected action =
  try action >>= \case
    Right _ -> assertFailure ("期望失败：" <> T.unpack expected)
    Left (e :: SomeException) ->
      let message = displayException e
       in assertBool ("错误消息 " <> show message <> " 不含 " <> show expected) (T.unpack expected `isInfixOf` message)

-- | 期望操作以消息恰好为给定文本的异常失败。
expectExactFailure :: Text -> IO a -> Assertion
expectExactFailure expected action =
  try action >>= \case
    Right _ -> assertFailure ("期望失败：" <> T.unpack expected)
    Left (e :: SomeException) -> displayException e @?= T.unpack expected

-- | 认证网址里的查询参数。
authParam :: Text -> Text -> Maybe Text
authParam name url = parseUrl url >>= urlQueryParam name

credentialOf :: Text -> Text -> Int -> OAuthCredential
credentialOf access refresh expires = OAuthCredential {oaRefresh = refresh, oaAccess = access, oaExpires = expires, oaExtra = mempty}

-- 本地 HTTP ---------------------------------------------------------------

-- 访问回环地址的客户端：不经过代理。
loopbackManager :: H.Manager
loopbackManager = unsafePerformIO (H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings))
{-# NOINLINE loopbackManager #-}

-- | 回调页面的状态、内容类型与正文。
data Page = Page
  { pageCode :: Int
  , pageType :: Maybe Text
  , pageText :: Text
  }

httpRequest :: Text -> Text -> IO Page
httpRequest method url = do
  initial <- H.parseRequest (T.unpack url)
  response <- H.httpLbs initial {H.method = TE.encodeUtf8 method} loopbackManager
  pure
    Page
      { pageCode = HT.statusCode (H.responseStatus response)
      , pageType = TE.decodeUtf8 <$> lookup HT.hContentType (H.responseHeaders response)
      , pageText = TE.decodeUtf8 (BL.toStrict (H.responseBody response))
      }

httpGet :: Text -> IO Page
httpGet = httpRequest "GET"

-- | 在重定向地址上加查询参数。
callbackUrl :: Text -> [(Text, Text)] -> Text
callbackUrl redirect params = redirect <> "?" <> formEncode params

-- | 重定向地址的端口。
portOf :: Text -> Int
portOf redirect = fromMaybe 0 (parseUrl redirect >>= urlAuthority >>= authPort)

-- 用固定端口的用例互斥执行。
portLock :: MVar ()
portLock = unsafePerformIO (newMVar ())
{-# NOINLINE portLock #-}

withPortLock :: IO a -> IO a
withPortLock = withMVar portLock . const

-- | 127.0.0.1 上给定端口的地址。
loopbackAddress :: Int -> IO N.AddrInfo
loopbackAddress port = do
  let hints = N.defaultHints {N.addrFlags = [N.AI_NUMERICHOST, N.AI_NUMERICSERV], N.addrSocketType = N.Stream}
  N.getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port)) >>= \case
    address : _ -> pure address
    [] -> assertFailure "无法解析 127.0.0.1"

-- | 占住一个端口运行操作。端口已被别的程序占用时同样满足"被占用"的前提。
-- 设置 SO_REUSEADDR：前一个用例刚用过这个端口，还有 TIME_WAIT 的连接时也要能占住它。
withBlocker :: Int -> IO a -> IO a
withBlocker port action = do
  address <- loopbackAddress port
  bracket (N.socket (N.addrFamily address) N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.setSocketOption sock N.ReuseAddr 1
    void (try @SomeException (N.bind sock (N.addrAddress address) >> N.listen sock 16))
    action

-- 回调服务器 -------------------------------------------------------------

exampleServer :: (CallbackServerOptions Text -> CallbackServerOptions Text) -> IO (CallbackServer Text)
exampleServer adjust =
  startCallbackServer
    ( adjust
        (callbackServerOptions "Example" "127.0.0.1" 0 "/callback" (\code -> pure ("completed:" <> code)))
          { cbState = Just "expected-state"
          }
    )

withExampleServer :: (CallbackServerOptions Text -> CallbackServerOptions Text) -> (CallbackServer Text -> IO a) -> IO a
withExampleServer adjust = bracket (exampleServer adjust) callbackClose

callbackServerTests :: TestTree
callbackServerTests =
  testGroup
    "回调服务器"
    [ testCase "忽略无关请求，并以完成的授权码结束等待" $ withExampleServer id $ \server -> do
        let redirect = callbackRedirectUri server
        assertBool "重定向地址" ("http://127.0.0.1:" `T.isPrefixOf` redirect && "/callback" `T.isSuffixOf` redirect)
        wrongPath <- httpGet ("http://127.0.0.1:" <> T.pack (show (portOf redirect)) <> "/other")
        pageCode wrongPath @?= 404
        assertBool "回调路径" ("未找到回调路径。" `T.isInfixOf` pageText wrongPath)
        wrongState <- httpGet (callbackUrl redirect [("code", "c"), ("state", "other")])
        pageCode wrongState @?= 400
        pageType wrongState @?= Just "text/html; charset=utf-8"
        mapM_
          (\fragment -> assertBool (T.unpack fragment) (fragment `T.isInfixOf` pageText wrongState))
          ["<html lang=\"zh-CN\">", "<title>身份验证失败</title>", "<h1>身份验证失败</h1>", "OAuth 状态参数 state 不匹配。"]
        post <- httpRequest "POST" (callbackUrl redirect [("code", "c"), ("state", "expected-state")])
        pageCode post @?= 404
        missingCode <- httpGet (callbackUrl redirect [("state", "expected-state")])
        pageCode missingCode @?= 400
        assertBool "授权码" ("缺少授权码。" `T.isInfixOf` pageText missingCode)
        success <- httpGet (callbackUrl redirect [("code", "the-code"), ("state", "expected-state")])
        pageCode success @?= 200
        pageType success @?= Just "text/html; charset=utf-8"
        mapM_
          (\fragment -> assertBool (T.unpack fragment) (fragment `T.isInfixOf` pageText success))
          ["Authentication successful", "Signed in to Example.", "fill=\"#F09082\"", "fill=\"#4D9ABF\"", "fill=\"#F1BE58\""]
        callbackWait server >>= (@?= Just "completed:the-code")
    , testCase "使用 redirectHost，且不要求 state 时跳过校验" $ withExampleServer (\o -> o {cbRedirectHost = Just "localhost", cbState = Nothing}) $ \server -> do
        let redirect = callbackRedirectUri server
        assertBool "localhost" ("http://localhost:" `T.isPrefixOf` redirect)
        response <- httpGet (callbackUrl (T.replace "localhost" "127.0.0.1" redirect) [("code", "no-state")])
        pageCode response @?= 200
        callbackWait server >>= (@?= Just "completed:no-state")
    , testCase "完成失败时页面显示错误，等待抛出" $
        withExampleServer (\o -> o {cbComplete = \_ -> throwIO (ErrorCall "token exchange failed")}) $ \server -> do
          failure <- httpGet (callbackUrl (callbackRedirectUri server) [("code", "c"), ("state", "expected-state")])
          pageCode failure @?= 502
          assertBool "提供商名" ("Example 登录失败。" `T.isInfixOf` pageText failure)
          assertBool "错误细节" ("token exchange failed" `T.isInfixOf` pageText failure)
          expectFailure "token exchange failed" (callbackWait server)
    , testCase "提供商以错误重定向时等待抛出" $ withExampleServer id $ \server -> do
        failure <-
          httpGet
            (callbackUrl (callbackRedirectUri server) [("error", "access_denied"), ("error_description", "User denied access"), ("state", "expected-state")])
        pageCode failure @?= 400
        assertBool "授权失败提示" ("Example 授权失败。" `T.isInfixOf` pageText failure)
        assertBool "描述" ("User denied access" `T.isInfixOf` pageText failure)
        expectExactFailure "Example 授权失败：User denied access" (callbackWait server)
    , testCase "只完成第一个回调" $ do
        started <- newEmptyMVar
        release <- newEmptyMVar
        withExampleServer (\o -> o {cbComplete = \_ -> putMVar started () >> takeMVar release}) $ \server -> do
          let url = callbackUrl (callbackRedirectUri server) [("code", "c"), ("state", "expected-state")]
          first <- async (httpGet url)
          takeMVar started
          second <- httpGet url
          pageCode second @?= 409
          -- 已被认领的回调即使调用方改用手工输入也继续完成。
          callbackCancel server
          putMVar release "done"
          firstPage <- wait first
          pageCode firstPage @?= 200
          callbackWait server >>= (@?= Just "done")
    , testCase "取消后等待返回空，迟到的回调得到 409" $ withExampleServer id $ \server -> do
        callbackCancel server
        callbackWait server >>= (@?= Nothing)
        late <- httpGet (callbackUrl (callbackRedirectUri server) [("code", "c"), ("state", "expected-state")])
        pageCode late @?= 409
        assertBool "重复回调提示" ("本次登录已处理。" `T.isInfixOf` pageText late)
    , testCase "取消信号与超时让等待抛出" $ do
        controller <- newAbortController
        withExampleServer (\o -> o {cbSignal = Just (controllerSignal controller)}) $ \server -> do
          abort (controllerSignal controller)
          expectExactFailure "登录已取消" (callbackWait server)
        withExampleServer (\o -> o {cbTimeoutMs = Just 10}) $ \server ->
          expectExactFailure "Example 登录超时" (callbackWait server)
        already <- newAbortController
        abort (controllerSignal already)
        expectExactFailure "登录已取消" (exampleServer (\o -> o {cbSignal = Just (controllerSignal already)}))
    , testCase "回调未完成便关闭时，等待返回中文错误" $ withExampleServer id $ \server -> do
        callbackClose server
        expectExactFailure "OAuth 回调服务器已关闭" (callbackWait server)
    , testCase "请求的端口被占用时失败，而不是改用别的端口" $ do
        blocker <- exampleServer id
        let port = portOf (callbackRedirectUri blocker)
        result <- try @IOException (exampleServer (\o -> o {cbPort = port}))
        callbackClose blocker
        case result of
          Left e -> assertBool "EADDRINUSE" (isAlreadyInUseError e)
          Right server -> callbackClose server >> assertFailure "期望端口被占用"
    , -- 上游 #12724
      testCase "关闭时断开浏览器的空闲连接，同一端口上后来的登录能收到自己的回调" $ do
        first <- exampleServer (\o -> o {cbState = Just "state-1"})
        let port = portOf (callbackRedirectUri first)
        address <- loopbackAddress port
        bracket (N.socket (N.addrFamily address) N.Stream N.defaultProtocol) N.close $ \spare -> do
          N.connect spare (N.addrAddress address)
          waiter <- async (callbackWait first `finally` callbackClose first)
          response <- httpGet (callbackUrl (callbackRedirectUri first) [("code", "first"), ("state", "state-1")])
          -- wait 一结束就关闭服务器；页面仍要完整到达。
          pageCode response @?= 200
          assertBool "页面" ("Signed in to Example." `T.isInfixOf` pageText response)
          wait waiter >>= (@?= Just "completed:first")
          outcome <- timeout 2_000_000 (try @SomeException (NSB.recv spare 1))
          assertBool "空闲连接已被关闭" $ case outcome of
            Just (Right bytes) -> B.null bytes
            Just (Left _) -> True
            Nothing -> False
          bracket (exampleServer (\o -> o {cbPort = port, cbState = Just "state-2"})) callbackClose $ \second -> do
            _ <- httpGet (callbackUrl (callbackRedirectUri second) [("code", "second"), ("state", "state-2")])
            callbackWait second >>= (@?= Just "completed:second")
    ]

manualInputTests :: TestTree
manualInputTests =
  testGroup
    "回调与手工输入的竞速"
    [ testCase "返回浏览器回调并取消手工提示" $ do
        manualSignal <- newIORef Nothing
        withExampleServer (\o -> o {cbState = Nothing, cbComplete = pure}) $ \server -> do
          let prompt p = writeIORef manualSignal (promptSignal p) >> pendingPrompt p
          result <- async (waitForCallbackOrManualInput (interactionWith neverAborts prompt ignoreEvents) (Just server) "paste" (callbackRedirectUri server))
          _ <- httpGet (callbackUrl (callbackRedirectUri server) [("code", "from-browser")])
          wait result >>= \case
            FromCallback value -> value @?= "from-browser"
            FromManual _ -> assertFailure "期望浏览器回调"
          readIORef manualSignal >>= maybe (assertFailure "提示没有信号") (\s -> isAborted s >>= assertBool "手工提示已取消")
    , testCase "返回粘贴的输入并停止等待浏览器" $
        withExampleServer (\o -> o {cbState = Nothing, cbComplete = pure}) $ \server ->
          waitForCallbackOrManualInput (interactionWith neverAborts (\_ -> pure "pasted") ignoreEvents) (Just server) "paste" (callbackRedirectUri server) >>= \case
            FromManual input -> input @?= "pasted"
            FromCallback _ -> assertFailure "期望手工输入"
    , testCase "没有回调服务器时只用手工提示" $
        waitForCallbackOrManualInput @Text (interactionWith neverAborts (\_ -> pure "pasted") ignoreEvents) Nothing "paste" "http://localhost/callback" >>= \case
          FromManual input -> input @?= "pasted"
          FromCallback _ -> assertFailure "期望手工输入"
    , testCase "手工提示的失败向外传递" $
        withExampleServer (\o -> o {cbState = Nothing, cbComplete = pure}) $ \server ->
          expectFailure "prompt cancelled" $
            waitForCallbackOrManualInput (interactionWith neverAborts (failingPrompt "prompt cancelled") ignoreEvents) (Just server) "paste" (callbackRedirectUri server)
    ]

-- 2026-03-09T00:00:00Z
march9 :: Int
march9 = 1773014400000

-- | 记下每次轮询的时刻，按给定的结果依次返回。
scriptedPoll :: Fake -> [DeviceCodePoll Text] -> IO (IO (DeviceCodePoll Text), IORef [Int])
scriptedPoll fake results = do
  times <- newIORef []
  queue <- newIORef results
  let poll = do
        now <- runtimeNow (fakeRuntime fake)
        modifyIORef' times (++ [now])
        atomicModifyIORef' queue (\case [] -> ([], Nothing); r : rest -> (rest, Just r))
          >>= maybe (assertFailure "意外的多余轮询") pure
  pure (poll, times)

deviceCodeTests :: TestTree
deviceCodeTests =
  testGroup
    "设备码轮询"
    [ testCase "立即轮询并返回完成的值" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        (poll, times) <- scriptedPoll fake [PollPending, PollComplete "token"]
        result <- pollDeviceCodeFlow (fakeRuntime fake) (defaultDeviceCodePollOptions neverAborts poll) {pollIntervalSeconds = Just 2, pollExpiresInSeconds = Just 30}
        result @?= "token"
        readIORef times >>= (@?= [march9, march9 + 2000])
    , testCase "可以在第一次轮询之前等待" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        (poll, times) <- scriptedPoll fake [PollComplete "token"]
        _ <- pollDeviceCodeFlow (fakeRuntime fake) (defaultDeviceCodePollOptions neverAborts poll) {pollIntervalSeconds = Just 2, pollExpiresInSeconds = Just 30, pollWaitBeforeFirst = True}
        readIORef times >>= (@?= [march9 + 2000])
    , testCase "slow_down 不带间隔时间隔增加 5 秒" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        (poll, times) <- scriptedPoll fake [PollSlowDown Nothing, PollComplete "token"]
        _ <- pollDeviceCodeFlow (fakeRuntime fake) (defaultDeviceCodePollOptions neverAborts poll) {pollIntervalSeconds = Just 2, pollExpiresInSeconds = Just 900}
        readIORef times >>= (@?= [march9, march9 + 7000])
    , testCase "遵守服务端在 slow_down 里给的间隔" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        (poll, times) <- scriptedPoll fake [PollSlowDown (Just 30), PollComplete "token"]
        _ <- pollDeviceCodeFlow (fakeRuntime fake) (defaultDeviceCodePollOptions neverAborts poll) {pollIntervalSeconds = Just 2, pollExpiresInSeconds = Just 900}
        readIORef times >>= (@?= [march9, march9 + 30000])
    , testCase "取消正在进行的等待" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        controller <- newAbortController
        -- 第一次轮询之后、等待之中触发取消。
        let poll = abort (controllerSignal controller) >> pure (PollPending :: DeviceCodePoll Text)
        expectExactFailure "登录已取消" $
          pollDeviceCodeFlow (fakeRuntime fake) (defaultDeviceCodePollOptions (controllerSignal controller) poll) {pollIntervalSeconds = Just 5, pollExpiresInSeconds = Just 30}
    ]

urlTests :: TestTree
urlTests =
  testGroup
    "可信地址与 URL 解析"
    [ testCase "只接受 http(s) 地址并规范化" $ do
        trustedHttpUrl "https://github.com/login/device" @?= Just "https://github.com/login/device"
        trustedHttpUrl "HTTPS://Example.COM" @?= Just "https://example.com/"
        trustedHttpUrl "https://example.com:443/a b" @?= Just "https://example.com/a%20b"
        trustedHttpUrl "https://github.com/login/\ESC]8;;evil" @?= Just "https://github.com/login/%1B]8;;evil"
        trustedHttpUrl "$(id>/tmp/pwned)" @?= Nothing
        trustedHttpUrl "file:///etc/passwd" @?= Nothing
        trustedHttpUrl "not a url" @?= Nothing
        trustedHttpUrl "https://" @?= Nothing
    , testCase "表单编码与查询参数" $ do
        formEncode [("scope", "read:user"), ("a b", "x/y~*")] @?= "scope=read%3Auser&a+b=x%2Fy%7E*"
        authParam "code" "http://localhost:1/cb?code=4%2F0Aabc&state=s" @?= Just "4/0Aabc"
        fmap urlOrigin (parseUrl "http://127.0.0.1:1455/auth/callback?x=1") @?= Just "http://127.0.0.1:1455"
    ]

anthropicTokenUrl :: Text
anthropicTokenUrl = "https://platform.claude.com/v1/oauth/token"

tokenJson :: Text -> Text -> A.Value
tokenJson access refresh = A.object ["access_token" A..= access, "refresh_token" A..= refresh, "expires_in" A..= (3600 :: Int)]

recordAuthUrl :: IORef Text -> AuthEvent -> IO ()
recordAuthUrl ref = \case
  AuthUrl url _ -> writeIORef ref url
  _ -> pure ()

-- | 经浏览器回调完成 Anthropic 登录：在收到认证网址时访问回调地址。返回凭据、重定向地址、交换时的请求与回调页面。
anthropicBrowserLogin :: IO (OAuthCredential, Text, Sent, Page)
anthropicBrowserLogin = do
  fake <- newFake march9 [] (routes [(anthropicTokenUrl, \_ -> pure (jsonReply 200 (tokenJson "access" "refresh")))])
  redirectRef <- newIORef ""
  pageRef <- newEmptyMVar
  let notify = \case
        AuthUrl url _ -> do
          let redirect = fromMaybe "" (authParam "redirect_uri" url)
              state = fromMaybe "" (authParam "state" url)
          writeIORef redirectRef redirect
          void . forkIO $
            try @SomeException (httpGet (callbackUrl (T.replace "localhost" "127.0.0.1" redirect) [("code", "browser-code"), ("state", state)]))
              >>= putMVar pageRef
        _ -> pure ()
      prompt p = case promptKind p of
        PromptSelect {} -> pure "browser"
        _ -> pendingPrompt p
  credential <- oauthLogin (anthropicOAuthWith (fakeRuntime fake)) (interactionWith neverAborts prompt notify) defaultLoginOptions
  page <- takeMVar pageRef >>= either throwIO pure
  redirect <- readIORef redirectRef
  sent <- requestsTo fake anthropicTokenUrl
  case sent of
    [exchange] -> pure (credential, redirect, exchange, page)
    _ -> assertFailure "期望一次令牌交换"

anthropicTests :: TestTree
anthropicTests =
  testGroup
    "Anthropic"
    [ testCase "手工粘贴回调时保留 localhost 的 redirect_uri" . withPortLock $ do
        fake <- newFake march9 [] (routes [(anthropicTokenUrl, \_ -> pure (jsonReply 200 (tokenJson "access-token" "refresh-token")))])
        authUrl <- newIORef ""
        let prompt p = case promptKind p of
              PromptSelect {} -> pure "browser"
              PromptManualCode {} -> do
                url <- readIORef authUrl
                pure (fromMaybe "" (authParam "redirect_uri" url) <> "?code=manual-code&state=" <> fromMaybe "" (authParam "state" url))
              _ -> assertFailure "意外的提示"
        credential <- oauthLogin (anthropicOAuthWith (fakeRuntime fake)) (interactionWith neverAborts prompt (recordAuthUrl authUrl)) defaultLoginOptions
        oaAccess credential @?= "access-token"
        oaRefresh credential @?= "refresh-token"
        [exchange] <- requestsOf fake
        sentMethod exchange @?= "POST"
        let body = jsonOf exchange
        jsonField "grant_type" body @?= Just "authorization_code"
        jsonField "code" body @?= Just "manual-code"
        jsonField "redirect_uri" body @?= Just "http://localhost:53692/callback"
    , testCase "浏览器登录排在第一位，选择复制授权码时走 Anthropic 的回调页面" $ do
        fake <- newFake march9 [] (routes [(anthropicTokenUrl, \_ -> pure (jsonReply 200 (tokenJson "access-token" "refresh-token")))])
        authUrl <- newIORef ""
        selects <- newIORef []
        let prompt p = case promptKind p of
              kind@PromptSelect {} -> modifyIORef' selects (++ [kind]) >> pure "copy_code"
              PromptManualCode {} -> do
                url <- readIORef authUrl
                pure ("copied-code#" <> fromMaybe "" (authParam "state" url))
              _ -> assertFailure "意外的提示"
        credential <- oauthLogin (anthropicOAuthWith (fakeRuntime fake)) (interactionWith neverAborts prompt (recordAuthUrl authUrl)) defaultLoginOptions
        oaAccess credential @?= "access-token"
        url <- readIORef authUrl
        authParam "redirect_uri" url @?= Just "https://platform.claude.com/oauth/code/callback"
        [exchange] <- requestsOf fake
        let body = jsonOf exchange
        jsonField "code" body @?= Just "copied-code"
        jsonField "state" body @?= (A.String <$> authParam "state" url)
        jsonField "redirect_uri" body @?= Just "https://platform.claude.com/oauth/code/callback"
        readIORef selects
          >>= ( @?=
                  [ PromptSelect
                      "Select Anthropic login method:"
                      [SelectOption "browser" "Browser login (default)" Nothing, SelectOption "copy_code" "Copy code login (headless)" Nothing]
                  ]
              )
    , testCase "原样传递外部提示的登录取消错误" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "无请求")
        expectFailure "Login cancelled" $
          oauthLogin (anthropicOAuthWith (fakeRuntime fake)) (interactionWith neverAborts (failingPrompt "Login cancelled") ignoreEvents) defaultLoginOptions
    , testCase "刷新请求不带 scope" $ do
        fake <- newFake march9 [] (routes [(anthropicTokenUrl, \_ -> pure (jsonReply 200 (tokenJson "new-access-token" "new-refresh-token")))])
        credential <- oauthRefresh (anthropicOAuthWith (fakeRuntime fake)) (credentialOf "old-access-token" "refresh-token" 0) neverAborts
        oaAccess credential @?= "new-access-token"
        oaRefresh credential @?= "new-refresh-token"
        oaExpires credential @?= march9 + 3600 * 1000 - 5 * 60 * 1000
        [request] <- requestsOf fake
        let body = jsonOf request
        jsonField "grant_type" body @?= Just "refresh_token"
        assertBool "client_id" (isJust (jsonField "client_id" body))
        jsonField "refresh_token" body @?= Just "refresh-token"
        assertBool "没有 scope" (isNothing (jsonField "scope" body))
    , testCase "刷新响应不能解析时，用中文说明并保留原始解析错误" $ do
        let body = "not JSON"
        fake <- newFake march9 [] (\_ -> pure (textReply 200 body))
        case A.eitherDecodeStrict (TE.encodeUtf8 body) :: Either String A.Value of
          Right _ -> assertFailure "无效的测试响应不应通过解析"
          Left err ->
            expectExactFailure ("Anthropic 令牌刷新返回了无效的 JSON：url=" <> anthropicTokenUrl <> "; body=" <> body <> "; details=语法错误：" <> T.pack err) $
              oauthRefresh (anthropicOAuthWith (fakeRuntime fake)) (credentialOf "old-access" "old-refresh" 0) neverAborts
    , testCase "经手工提示完成登录，结束后取消提示的信号" . withPortLock $ do
        fake <- newFake march9 [] (routes [(anthropicTokenUrl, \_ -> pure (jsonReply 200 (tokenJson "access" "refresh")))])
        events <- newIORef []
        manualSignal <- newIORef Nothing
        let prompt p = case promptKind p of
              PromptSelect {} -> pure "browser"
              PromptManualCode {} -> writeIORef manualSignal (promptSignal p) >> pure "the-code"
              _ -> assertFailure "意外的提示"
        credential <- oauthLogin (anthropicOAuthWith (fakeRuntime fake)) (interactionWith neverAborts prompt (\e -> modifyIORef' events (++ [e]))) defaultLoginOptions
        oaAccess credential @?= "access"
        readIORef events >>= assertBool "auth_url" . any (\case AuthUrl {} -> True; _ -> False)
        readIORef manualSignal >>= maybe (assertFailure "提示没有信号") (\s -> isAborted s >>= assertBool "提示已取消")
    , testCase "经浏览器回调完成登录并显示登录页面" . withPortLock $ do
        (credential, redirect, exchange, page) <- anthropicBrowserLogin
        oaAccess credential @?= "access"
        jsonField "code" (jsonOf exchange) @?= Just "browser-code"
        jsonField "redirect_uri" (jsonOf exchange) @?= Just (A.String redirect)
        pageCode page @?= 200
        assertBool "页面" ("Signed in to Anthropic." `T.isInfixOf` pageText page)
    , -- 上游 #10571
      testCase "首选端口绑定失败时改用空闲端口" . withPortLock . withBlocker 53692 $ do
        (credential, redirect, exchange, page) <- anthropicBrowserLogin
        let url = parseUrl redirect
        fmap urlHost url @?= Just "localhost"
        fmap urlPath url @?= Just "/callback"
        assertBool "不是首选端口" (portOf redirect /= 53692)
        oaAccess credential @?= "access"
        jsonField "redirect_uri" (jsonOf exchange) @?= Just (A.String redirect)
        pageCode page @?= 200
    ]

copilotAccessToken :: Text
copilotAccessToken = "tid=test;exp=9999999999;proxy-ep=proxy.individual.githubcopilot.com;"

copilotModelsUrl :: Text
copilotModelsUrl = "https://api.individual.githubcopilot.com/models"

-- 内置目录里 GitHub Copilot 的前几个聊天模型 id。
copilotModelId :: Int -> Text
copilotModelId index = case drop index (map modelInfoId (builtinChatModelsOf "github-copilot")) of
  modelId : _ -> modelId
  [] -> "missing-model"

deviceCodeJson :: Int -> Int -> A.Value
deviceCodeJson interval expires =
  A.object
    [ "device_code" A..= ("device-code" :: Text)
    , "user_code" A..= ("ABCD-EFGH" :: Text)
    , "verification_uri" A..= ("https://github.com/login/device" :: Text)
    , "interval" A..= interval
    , "expires_in" A..= expires
    ]

-- | GitHub Copilot 登录用到的全部端点。模型目录与策略更新由调用方决定。
copilotLoginRoute :: IO Reply -> (Text -> IO Reply) -> Sent -> IO Reply
copilotLoginRoute models policy sent
  | "/login/device/code" `T.isSuffixOf` url = pure (jsonReply 200 (deviceCodeJson 1 900))
  | "/login/oauth/access_token" `T.isSuffixOf` url = pure (jsonReply 200 (A.object ["access_token" A..= ("ghu_refresh_token" :: Text)]))
  | "/copilot_internal/v2/token" `T.isInfixOf` url = pure (jsonReply 200 (A.object ["token" A..= copilotAccessToken, "expires_at" A..= (9999999999 :: Int)]))
  | url == copilotModelsUrl = models
  | (copilotModelsUrl <> "/") `T.isPrefixOf` url && "/policy" `T.isSuffixOf` url =
      policy (T.dropEnd (T.length "/policy") (T.drop (T.length copilotModelsUrl + 1) url))
  | otherwise = assertFailure ("意外的请求：" <> T.unpack url)
  where
    url = sentUrl sent

emptyReply :: Reply
emptyReply = Reply 200 [] ""

copilotLogin :: Fake -> (AuthEvent -> IO ()) -> IO OAuthCredential
copilotLogin fake notify =
  oauthLogin
    (githubCopilotOAuthWith (fakeRuntime fake))
    (interactionWith neverAborts (\p -> case promptKind p of PromptText {} -> pure ""; _ -> assertFailure "意外的提示") notify)
    defaultLoginOptions

-- | 以给定的模型目录刷新凭据。
refreshCopilotWithCatalog :: [A.Value] -> Text -> IO OAuthCredential
refreshCopilotWithCatalog items proxyHost = do
  let accessToken = "tid=test;exp=9999999999;proxy-ep=" <> proxyHost <> ";"
      modelsUrl = "https://" <> T.replace "proxy." "api." proxyHost <> "/models"
  fake <-
    newFake march9 [] $ \sent ->
      if
        | "/copilot_internal/v2/token" `T.isInfixOf` sentUrl sent ->
            pure (jsonReply 200 (A.object ["token" A..= accessToken, "expires_at" A..= (9999999999 :: Int)]))
        | sentUrl sent == modelsUrl -> do
            headerOf "Authorization" sent @?= Just ("Bearer " <> accessToken)
            pure (jsonReply 200 (A.object ["data" A..= items]))
        | otherwise -> assertFailure ("意外的请求：" <> T.unpack (sentUrl sent))
  oauthRefresh (githubCopilotOAuthWith (fakeRuntime fake)) (credentialOf "old-access-token" "ghu_refresh_token" 0) neverAborts

extraIds :: Text -> OAuthCredential -> Maybe [Text]
extraIds name credential = jsonLookup name (oaExtra credential) >>= \value -> case A.fromJSON value of
  A.Success ids -> Just ids
  A.Error _ -> Nothing

catalogItem :: Text -> Bool -> Maybe Text -> Maybe Bool -> A.Value
catalogItem modelId picker policy toolCalls =
  A.object $
    ["id" A..= modelId, "model_picker_enabled" A..= picker]
      ++ ["policy" A..= A.object ["state" A..= state] | Just state <- [policy]]
      ++ ["capabilities" A..= A.object ["supports" A..= A.object ["tool_calls" A..= t]] | Just t <- [toolCalls]]

githubCopilotTests :: TestTree
githubCopilotTests =
  testGroup
    "GitHub Copilot"
    [ testCase "只保留账户选择器目录里的模型" $ do
        let [picker, disabled, hidden] = map copilotModelId [0, 1, 2]
        credential <-
          refreshCopilotWithCatalog
            [ catalogItem picker True Nothing (Just True)
            , catalogItem disabled True (Just "disabled") (Just True)
            , catalogItem hidden False (Just "enabled") (Just True)
            ]
            "proxy.individual.githubcopilot.com"
        extraIds "availableModelIds" credential @?= Just [picker]
    , -- 上游 #12395
      testCase "分类器模型取账户目录里的决策模型" $ do
        let picker = copilotModelId 0
        credential <-
          refreshCopilotWithCatalog
            [ A.object ["id" A..= picker, "model_picker_enabled" A..= True, "capabilities" A..= A.object ["type" A..= ("chat" :: Text), "supports" A..= A.object ["tool_calls" A..= True]]]
            , A.object ["id" A..= ("gpt-6-luna-decisions" :: Text), "model_picker_enabled" A..= False, "capabilities" A..= A.object ["type" A..= ("decisions" :: Text), "supports" A..= A.object []]]
            , A.object
                [ "id" A..= ("disabled-decisions" :: Text)
                , "model_picker_enabled" A..= False
                , "policy" A..= A.object ["state" A..= ("disabled" :: Text)]
                , "capabilities" A..= A.object ["type" A..= ("decisions" :: Text), "supports" A..= A.object []]
                ]
            ]
            "proxy.business.githubcopilot.com"
        extraIds "availableModelIds" credential @?= Just [picker]
        extraIds "availableClassifierModelIds" credential @?= Just ["gpt-6-luna-decisions"]
    , testCase "选择器目录为空时退回到明确启用的策略模型" $ do
        let enabled = copilotModelId 0
        credential <-
          refreshCopilotWithCatalog
            [ catalogItem enabled False (Just "enabled") (Just True)
            , catalogItem "policy-disabled-model" False (Just "disabled") (Just True)
            , catalogItem "unconfigured-model" False Nothing (Just True)
            , catalogItem "tool-incapable-model" False (Just "enabled") (Just False)
            ]
            "proxy.individual.githubcopilot.com"
        extraIds "availableModelIds" credential @?= Just [enabled]
    , testCase "非个人账户不退回到策略模型" $ do
        credential <- refreshCopilotWithCatalog [catalogItem "gpt-4.1" False (Just "enabled") (Just True)] "proxy.business.githubcopilot.com"
        extraIds "availableModelIds" credential @?= Just []
    , testCase "刷新凭据时不重试模型目录的限流" $ do
        count <- newIORef (0 :: Int)
        fake <-
          newFake march9 [] $ \sent ->
            if
              | "/copilot_internal/v2/token" `T.isInfixOf` sentUrl sent ->
                  pure (jsonReply 200 (A.object ["token" A..= copilotAccessToken, "expires_at" A..= (9999999999 :: Int)]))
              | sentUrl sent == copilotModelsUrl -> do
                  modifyIORef' count (+ 1)
                  let Reply status _ body = jsonReply 429 (A.object ["error" A..= ("too many requests" :: Text)])
                  pure (Reply status [("Retry-After", "0")] body)
              | otherwise -> assertFailure "意外的请求"
        expectExactFailure "429 Too Many Requests: {\"error\":\"too many requests\"}" $
          oauthRefresh (githubCopilotOAuthWith (fakeRuntime fake)) (credentialOf "old" "ghu_refresh_token" 0) neverAborts
        readIORef count >>= (@?= 1)
    , testCase "经 device_code 事件报告设备码" $ do
        fake <- newFake march9 [] (copilotLoginRoute (pure (jsonReply 200 (A.object ["data" A..= ([] :: [A.Value])]))) (\_ -> pure emptyReply))
        events <- newIORef []
        credential <- copilotLogin fake (\e -> modifyIORef' events (++ [e]))
        oaAccess credential @?= copilotAccessToken
        readIORef events
          >>= ( @?=
                  [ AuthDeviceCode
                      { deviceUserCode = "ABCD-EFGH"
                      , deviceVerificationUri = "https://github.com/login/device"
                      , deviceOpenBrowserOnConfirm = Nothing
                      , deviceCopyCodeOnConfirm = Nothing
                      , deviceIntervalSeconds = Just 1
                      , deviceExpiresInSeconds = Just 900
                      }
                  ]
              )
    , testCase "只为已知、能调用工具、尚未配置的模型更新策略" $ do
        let [configured, unconfigured, toolIncapable] = map copilotModelId [0, 1, 2]
        catalogCount <- newIORef (0 :: Int)
        policies <- newIORef []
        fake <-
          newFake march9 [] $
            copilotLoginRoute
              ( do
                  modifyIORef' catalogCount (+ 1)
                  pure . jsonReply 200 $
                    A.object
                      [ "data"
                          A..= [ catalogItem configured True (Just "enabled") (Just True)
                               , catalogItem unconfigured True (Just "unconfigured") (Just True)
                               , catalogItem "remote-only-model" True (Just "unconfigured") (Just True)
                               , catalogItem toolIncapable True (Just "unconfigured") (Just False)
                               ]
                      ]
              )
              (\modelId -> modifyIORef' policies (++ [modelId]) >> pure emptyReply)
        _ <- copilotLogin fake ignoreEvents
        readIORef catalogCount >>= (@?= 1)
        readIORef policies >>= (@?= [unconfigured])
    , testCase "按 Retry-After 重试被限流的策略更新" $ do
        let modelId = copilotModelId 0
        count <- newIORef (0 :: Int)
        fake <-
          newFake march9 [] $
            copilotLoginRoute
              (pure (jsonReply 200 (A.object ["data" A..= [catalogItem modelId True (Just "unconfigured") Nothing]])))
              ( \_ -> do
                  n <- atomicModifyIORef' count (\c -> (c + 1, c + 1))
                  if n == 1
                    then let Reply s _ b = jsonReply 429 (A.object ["error" A..= ("too many requests" :: Text)]) in pure (Reply s [("Retry-After", "1")] b)
                    else pure emptyReply
              )
        credential <- copilotLogin fake ignoreEvents
        readIORef count >>= (@?= 2)
        readIORef (fakeSleeps fake) >>= assertBool "等了 Retry-After 的 1 秒" . elem 1000
        extraIds "availableModelIds" credential @?= Just [modelId]
    , testCase "传输失败后继续更新其余模型的策略" $ do
        let modelIds = map copilotModelId [0, 1]
        policies <- newIORef []
        fake <-
          newFake march9 [] $
            copilotLoginRoute
              (pure (jsonReply 200 (A.object ["data" A..= [catalogItem m True (Just "unconfigured") Nothing | m <- modelIds]])))
              ( \modelId -> do
                  modifyIORef' policies (++ [modelId])
                  n <- length <$> readIORef policies
                  if n == 1 then throwIO (ErrorCall "fetch failed") else pure emptyReply
              )
        _ <- copilotLogin fake ignoreEvents
        readIORef policies >>= (@?= modelIds)
    , testCase "重试等待超出登录预算时停止策略更新，登录仍然成功" $ do
        let [firstModel, secondModel] = map copilotModelId [0, 1]
        policies <- newIORef []
        fake <-
          newFake march9 [] $
            copilotLoginRoute
              (pure (jsonReply 200 (A.object ["data" A..= [catalogItem m True (Just "unconfigured") Nothing | m <- [firstModel, secondModel]]])))
              ( \modelId -> do
                  modifyIORef' policies (++ [modelId])
                  let Reply s _ b = jsonReply 429 (A.object ["error" A..= ("too many requests" :: Text)])
                  pure (Reply s [("Retry-After", "5")] b)
              )
        credential <- copilotLogin fake ignoreEvents
        oaAccess credential @?= copilotAccessToken
        readIORef policies >>= (@?= [firstModel])
    , testCase "在 device_code 事件之前拒绝非 http(s) 的 verification_uri" $ do
        fake <-
          newFake march9 [] $ \sent ->
            if "/login/device/code" `T.isSuffixOf` sentUrl sent
              then pure (jsonReply 200 (A.object ["device_code" A..= ("d" :: Text), "user_code" A..= ("ABCD-EFGH" :: Text), "verification_uri" A..= ("$(id>/tmp/pwned)" :: Text), "interval" A..= (1 :: Int), "expires_in" A..= (900 :: Int)]))
              else assertFailure "意外的请求"
        events <- newIORef []
        expectExactFailure "设备码响应中的 verification_uri 不可信" (copilotLogin fake (\e -> modifyIORef' events (++ [e])))
        readIORef events >>= (@?= [])
    , testCase "在 device_code 事件之前规范化 verification_uri" $ do
        fake <-
          newFake march9 [] $ \sent ->
            if "/login/device/code" `T.isSuffixOf` sentUrl sent
              then pure (jsonReply 200 (A.object ["device_code" A..= ("device-code" :: Text), "user_code" A..= ("ABCD-EFGH" :: Text), "verification_uri" A..= ("https://github.com/login/\ESC]8;;evil" :: Text), "interval" A..= (1 :: Int), "expires_in" A..= (900 :: Int)]))
              else copilotLoginRoute (pure (jsonReply 200 (A.object ["data" A..= ([] :: [A.Value])]))) (\_ -> pure emptyReply) sent
        events <- newIORef []
        _ <- copilotLogin fake (\e -> modifyIORef' events (++ [e]))
        readIORef events >>= \case
          [AuthDeviceCode {deviceVerificationUri = uri}] -> uri @?= "https://github.com/login/%1B]8;;evil"
          _ -> assertFailure "期望一个 device_code 事件"
    , testCase "轮询前先等待，slow_down 之后用服务端给的间隔" $ do
        replies <-
          sequenceReplies
            [ jsonReply 200 (A.object ["error" A..= ("authorization_pending" :: Text), "error_description" A..= ("pending" :: Text)])
            , jsonReply 200 (A.object ["error" A..= ("slow_down" :: Text), "error_description" A..= ("slow down" :: Text), "interval" A..= (7 :: Int)])
            , jsonReply 200 (A.object ["access_token" A..= ("ghu_refresh_token" :: Text)])
            ]
        fake <-
          newFake march9 [] $ \sent ->
            if
              | "/login/device/code" `T.isSuffixOf` sentUrl sent -> do
                  sentMethod sent @?= "POST"
                  headerOf "Accept" sent @?= Just "application/json"
                  headerOf "Content-Type" sent @?= Just "application/x-www-form-urlencoded"
                  assertBool "client_id" (isJust (lookup "client_id" (formOf sent)))
                  assertBool "scope" ("scope=read%3Auser" `T.isInfixOf` TE.decodeUtf8 (sentBody sent))
                  pure (jsonReply 200 (deviceCodeJson 5 900))
              | "/login/oauth/access_token" `T.isSuffixOf` sentUrl sent -> do
                  lookup "device_code" (formOf sent) @?= Just "device-code"
                  assertBool "grant_type" ("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Adevice_code" `T.isInfixOf` TE.decodeUtf8 (sentBody sent))
                  replies sent
              | otherwise -> copilotLoginRoute (pure (jsonReply 200 (A.object ["data" A..= ([] :: [A.Value])]))) (\_ -> pure emptyReply) sent
        _ <- copilotLogin fake ignoreEvents
        polls <- requestsTo fake "https://github.com/login/oauth/access_token"
        map sentTime polls @?= [march9 + 5000, march9 + 10000, march9 + 17000]
    , testCase "多次 slow_down 之后超时" $ do
        replies <-
          sequenceReplies
            [ jsonReply 200 (A.object ["error" A..= ("slow_down" :: Text), "error_description" A..= ("slow down" :: Text)])
            , jsonReply 200 (A.object ["error" A..= ("slow_down" :: Text), "error_description" A..= ("still too fast" :: Text)])
            , jsonReply 200 (A.object ["error" A..= ("authorization_pending" :: Text), "error_description" A..= ("pending" :: Text)])
            ]
        fake <-
          newFake march9 [] $ \sent ->
            if
              | "/login/device/code" `T.isSuffixOf` sentUrl sent -> pure (jsonReply 200 (deviceCodeJson 5 25))
              | "/login/oauth/access_token" `T.isSuffixOf` sentUrl sent -> replies sent
              | otherwise -> assertFailure "意外的请求"
        expectFailure "收到至少一次 slow_down 响应后，设备码登录超时。" (copilotLogin fake ignoreEvents)
        polls <- requestsTo fake "https://github.com/login/oauth/access_token"
        map sentTime polls @?= [march9 + 5000, march9 + 15000]
    , testCase "toAuth 按令牌的 proxy-ep 与企业域名给出 baseUrl" $ do
        let oauth = githubCopilotOAuthWith defaultOAuthRuntime
        fromToken <- oauthToAuth oauth (credentialOf copilotAccessToken "r" 0)
        authBaseUrl fromToken @?= Just "https://api.individual.githubcopilot.com"
        authApiKey fromToken @?= Just copilotAccessToken
        enterprise <- oauthToAuth oauth (credentialOf "opaque" "r" 0) {oaExtra = KeyMap.fromList [("enterpriseUrl", "https://Company.GHE.com/")]}
        authBaseUrl enterprise @?= Just "https://copilot-api.company.ghe.com"
        plain <- oauthToAuth oauth (credentialOf "opaque" "r" 0)
        authBaseUrl plain @?= Just "https://api.individual.githubcopilot.com"
    ]

googleClient :: GoogleAiUltraClient
googleClient = GoogleAiUltraClient {clientId = "app-client", clientSecret = "app-secret"}

-- 存储的凭据。私钥是固定的标量；假的令牌端点不验证签名，x 与 y 只进 DPoP 头。
googleCredential :: OAuthCredential
googleCredential =
  (credentialOf "old" "refresh-token" 0)
    { oaExtra =
        KeyMap.fromList
          [ ( "dpopKey"
            , A.object
                [ "kty" A..= ("EC" :: Text)
                , "crv" A..= ("P-256" :: Text)
                , "x" A..= base64Url (B.replicate 32 2)
                , "y" A..= base64Url (B.replicate 32 3)
                , "d" A..= base64Url (B.pack [1 .. 32])
                ]
            )
          ]
    }

-- | 令牌请求所带 DPoP 证明的声明。
proofClaims :: Sent -> A.Object
proofClaims sent = fromMaybe mempty $ do
  proof <- headerOf "DPoP" sent
  payload <- case T.splitOn "." proof of
    _ : p : _ -> Just p
    _ -> Nothing
  either (const Nothing) Just (decodeBase64Url payload) >>= A.decodeStrict >>= jsonValueObject

tokenError :: Text -> [(Text, Text)] -> Reply
tokenError err headers = let Reply status _ body = jsonReply 400 (A.object ["error" A..= err]) in Reply status headers body

googleTokens :: [(Text, Text)] -> Reply
googleTokens headers = Reply 200 headers (BL.toStrict (A.encode (A.object ["access_token" A..= ("new" :: Text), "expires_in" A..= (3599 :: Int)])))

serverDate :: Text
serverDate = "Wed, 25 Nov 2026 12:00:00 GMT"

-- Date.parse(serverDate) / 1000
serverDateSeconds :: Int
serverDateSeconds = 1795608000

-- | 以粘贴的 URL 登录；URL 由登录链接里的 redirect_uri 与 state 构造。
googleLoginWithPastedUrl :: Fake -> (Text -> Text -> Text) -> IO OAuthCredential
googleLoginWithPastedUrl fake build = do
  authUrl <- newIORef ""
  let prompt _ = do
        url <- readIORef authUrl
        pure (build (fromMaybe "" (authParam "redirect_uri" url)) (fromMaybe "" (authParam "state" url)))
  oauthLogin (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) (interactionWith neverAborts prompt (recordAuthUrl authUrl)) defaultLoginOptions

googleTests :: TestTree
googleTests =
  testGroup
    "Google AI Ultra"
    [ testCase "粘贴的 URL 没有这次登录的 state 时拒绝，且不交换授权码" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        expectExactFailure "OAuth 状态参数 state 不匹配" (googleLoginWithPastedUrl fake (\redirect _ -> redirect <> "?code=4%2F0Aabc"))
        expectExactFailure "OAuth 状态参数 state 不匹配" (googleLoginWithPastedUrl fake (\redirect _ -> redirect <> "?code=4%2F0Aabc&state=someone-else"))
        requestsOf fake >>= (@?= 0) . length
    , testCase "粘贴的回调中拒绝访问时报告登录取消" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        expectExactFailure "登录已取消" $
          googleLoginWithPastedUrl fake (\redirect state -> callbackUrl redirect [("state", state), ("error", "access_denied")])
        requestsOf fake >>= (@?= 0) . length
    , testCase "用应用的客户端交换匹配 URL 里解码后的授权码" $ do
        fake <- newFake march9 [] (\_ -> pure (tokenError "invalid_grant" []))
        expectFailure "Google 登录失败：400 invalid_grant" $
          googleLoginWithPastedUrl fake (\redirect state -> redirect <> "?state=" <> state <> "&code=4%2F0Aabc")
        [sent] <- requestsOf fake
        lookup "code" (formOf sent) @?= Just "4/0Aabc"
        lookup "client_id" (formOf sent) @?= Just "app-client"
        lookup "client_secret" (formOf sent) @?= Just "app-secret"
    , testCase "登录链接之后紧接着显示 Unpaid Services 条款" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        events <- newIORef []
        expectExactFailure "OAuth 状态参数 state 不匹配" $
          oauthLogin
            (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient)
            (interactionWith neverAborts (\_ -> pure "http://127.0.0.1/oauth2callback?state=other") (\e -> modifyIORef' events (++ [e])))
            defaultLoginOptions
        recorded <- readIORef events
        case take 2 recorded of
          [AuthUrl {}, AuthInfo _ links] -> links @?= [AuthInfoLink "https://ai.google.dev/gemini-api/terms#unpaid-services" (Just "Unpaid Services terms")]
          _ -> assertFailure "期望先 auth_url 后 info"
    , testCase "本机时钟偏快时用 Google 的时间重试一次" $ do
        replies <- sequenceReplies [tokenError "invalid_dpop_proof" [("date", serverDate)], googleTokens [("dpop-nonce", "n1")]]
        fake <- newFake march9 [] replies
        next <- oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) googleCredential neverAborts
        proofs <- map proofClaims <$> requestsOf fake
        case proofs of
          [first, second] -> do
            jsonField "iat" second @?= Just (A.toJSON serverDateSeconds)
            assertBool "jti 不同" (jsonField "jti" first /= jsonField "jti" second)
          _ -> assertFailure "期望两次请求"
        oaAccess next @?= "new"
        jsonLookup "dpopNonce" (oaExtra next) @?= Just "n1"
    , testCase "一次刷新里处理 nonce 拒绝与时钟拒绝" $ do
        replies <-
          sequenceReplies
            [ tokenError "use_dpop_nonce" [("dpop-nonce", "n1"), ("date", serverDate)]
            , tokenError "invalid_dpop_proof" [("date", serverDate)]
            , googleTokens []
            ]
        fake <- newFake march9 [] replies
        next <- oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) googleCredential neverAborts
        proofs <- map proofClaims <$> requestsOf fake
        map (jsonField "nonce") proofs @?= [Nothing, Just "n1", Just "n1"]
        jsonField "iat" (proofs !! 2) @?= Just (A.toJSON serverDateSeconds)
        oaAccess next @?= "new"
    , testCase "成功的响应不带 nonce 时保留生效的那个" $ do
        replies <- sequenceReplies [tokenError "use_dpop_nonce" [("dpop-nonce", "n2")], googleTokens []]
        fake <- newFake march9 [] replies
        next <-
          oauthRefresh
            (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient)
            googleCredential {oaExtra = oaExtra googleCredential <> KeyMap.fromList [("dpopNonce", "n1")]}
            neverAborts
        jsonLookup "dpopNonce" (oaExtra next) @?= Just "n2"
    , testCase "invalid_grant 时要求重新登录" $ do
        fake <- newFake march9 [] (\_ -> pure (tokenError "invalid_grant" []))
        expectFailure "请运行 /login 重新登录。" (oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) googleCredential neverAborts)
    , testCase "unauthorized_client 时要求重新登录" $ do
        fake <- newFake march9 [] (\_ -> pure (tokenError "unauthorized_client" []))
        expectFailure "请运行 /login 重新登录。" (oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) googleCredential neverAborts)
    , testCase "时钟重试一次后放弃" $ do
        fake <- newFake march9 [] (\_ -> pure (tokenError "invalid_dpop_proof" [("date", serverDate)]))
        expectFailure "Google 令牌刷新失败：400 invalid_dpop_proof" $
          oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) googleCredential neverAborts
        requestsOf fake >>= (@?= 2) . length
    , testCase "存储的凭据没有 DPoP 密钥时要求重新登录" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        expectFailure "请运行 /login 重新登录。" $
          oauthRefresh (createGoogleAiUltraOAuthWith (fakeRuntime fake) googleClient) (credentialOf "old" "refresh-token" 0) neverAborts
    , testCase "toAuth 给出 Bearer 请求头" $ do
        auth <- oauthToAuth (createGoogleAiUltraOAuthWith defaultOAuthRuntime googleClient) googleCredential
        fmap providerHeaderEntries (authHeaders auth) @?= Just [("Authorization", Just "Bearer old")]
    ]

kimiClientId :: Text
kimiClientId = "17e5f671-d194-4dfb-9706-5516cb48c098"

-- 2026-07-20T00:00:00Z
july20 :: Int
july20 = 1784505600000

kimiDeviceJson :: [(A.Key, A.Value)] -> A.Value
kimiDeviceJson overrides =
  A.Object . (KeyMap.fromList overrides <>) . KeyMap.fromList $
    [ ("user_code", "ABCD-1234")
    , ("device_code", "device-code-123")
    , ("verification_uri", "https://www.kimi.com/code")
    , ("verification_uri_complete", "https://www.kimi.com/code?user_code=ABCD-1234")
    , ("interval", A.toJSON (5 :: Int))
    , ("expires_in", A.toJSON (600 :: Int))
    ]

kimiTests :: TestTree
kimiTests =
  testGroup
    "Kimi Code"
    [ testCase "以设备授权登录" $ do
        polls <-
          sequenceReplies
            [ jsonReply 400 (A.object ["error" A..= ("authorization_pending" :: Text)])
            , jsonReply 200 (A.object ["access_token" A..= ("access-token" :: Text), "refresh_token" A..= ("refresh-token" :: Text), "expires_in" A..= (3600 :: Int)])
            ]
        fake <-
          newFake july20 [] . routes $
            [ ( "https://auth.kimi.com/api/oauth/device_authorization"
              , \sent -> do
                  sentMethod sent @?= "POST"
                  headerOf "Content-Type" sent @?= Just "application/x-www-form-urlencoded"
                  headerOf "Accept" sent @?= Just "application/json"
                  lookup "client_id" (formOf sent) @?= Just kimiClientId
                  pure (jsonReply 200 (kimiDeviceJson []))
              )
            , ( "https://auth.kimi.com/api/oauth/token"
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "urn:ietf:params:oauth:grant-type:device_code"
                  lookup "client_id" (formOf sent) @?= Just kimiClientId
                  lookup "device_code" (formOf sent) @?= Just "device-code-123"
                  polls sent
              )
            ]
        events <- newIORef []
        credential <- oauthLogin (kimiCodingOAuthWith (fakeRuntime fake)) (interactionWith neverAborts noPrompt (\e -> modifyIORef' events (++ [e]))) defaultLoginOptions
        readIORef events
          >>= ( @?=
                  [ AuthDeviceCode
                      { deviceUserCode = "ABCD-1234"
                      , deviceVerificationUri = "https://www.kimi.com/code?user_code=ABCD-1234"
                      , deviceOpenBrowserOnConfirm = Nothing
                      , deviceCopyCodeOnConfirm = Nothing
                      , deviceIntervalSeconds = Just 5
                      , deviceExpiresInSeconds = Just 600
                      }
                  ]
              )
        credential @?= credentialOf "access-token" "refresh-token" (july20 + 10000 + 3600 * 1000)
        map sentTime <$> requestsTo fake "https://auth.kimi.com/api/oauth/token" >>= (@?= [july20 + 5000, july20 + 10000])
    , testCase "设备码过期时失败" $ do
        fake <-
          newFake july20 [] . routes $
            [ ("https://auth.kimi.com/api/oauth/device_authorization", \_ -> pure (jsonReply 200 (kimiDeviceJson [])))
            , ("https://auth.kimi.com/api/oauth/token", \_ -> pure (jsonReply 400 (A.object ["error" A..= ("expired_token" :: Text)])))
            ]
        expectExactFailure "Kimi Code 设备授权已过期。请重新登录。" (oauthLogin (kimiCodingOAuthWith (fakeRuntime fake)) (interactionWith neverAborts noPrompt ignoreEvents) defaultLoginOptions)
    , testCase "用户拒绝时失败" $ do
        fake <-
          newFake july20 [] . routes $
            [ ("https://auth.kimi.com/api/oauth/device_authorization", \_ -> pure (jsonReply 200 (kimiDeviceJson [])))
            , ("https://auth.kimi.com/api/oauth/token", \_ -> pure (jsonReply 400 (A.object ["error" A..= ("access_denied" :: Text)])))
            ]
        expectExactFailure "Kimi Code 登录被拒绝。" (oauthLogin (kimiCodingOAuthWith (fakeRuntime fake)) (interactionWith neverAborts noPrompt ignoreEvents) defaultLoginOptions)
    , testCase "遵守 KIMI_CODE_OAUTH_HOST 覆盖" $ do
        fake <-
          newFake july20 [("KIMI_CODE_OAUTH_HOST", "https://auth.example.com/")] . routes $
            [ ("https://auth.example.com/api/oauth/device_authorization", \_ -> pure (jsonReply 200 (kimiDeviceJson [("interval", A.toJSON (1 :: Int))])))
            , ("https://auth.example.com/api/oauth/token", \_ -> pure (jsonReply 200 (A.object ["access_token" A..= ("a" :: Text), "refresh_token" A..= ("r" :: Text), "expires_in" A..= (60 :: Int)])))
            ]
        credential <- oauthLogin (kimiCodingOAuthWith (fakeRuntime fake)) (interactionWith neverAborts noPrompt ignoreEvents) defaultLoginOptions
        (oaAccess credential, oaRefresh credential) @?= ("a", "r")
        map sentUrl <$> requestsOf fake >>= (@?= ["https://auth.example.com/api/oauth/device_authorization", "https://auth.example.com/api/oauth/token"])
    , testCase "刷新令牌并为请求给出 Bearer 请求头" $ do
        fake <-
          newFake july20 [] . routes $
            [ ( "https://auth.kimi.com/api/oauth/token"
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "refresh_token"
                  lookup "refresh_token" (formOf sent) @?= Just "old-refresh"
                  lookup "client_id" (formOf sent) @?= Just kimiClientId
                  pure (jsonReply 200 (A.object ["access_token" A..= ("new-access" :: Text), "refresh_token" A..= ("new-refresh" :: Text), "expires_in" A..= (3600 :: Int)]))
              )
            ]
        let oauth = kimiCodingOAuthWith (fakeRuntime fake)
        credential <- oauthRefresh oauth (credentialOf "old-access" "old-refresh" july20) neverAborts
        credential @?= credentialOf "new-access" "new-refresh" (july20 + 3600 * 1000)
        auth <- oauthToAuth oauth credential
        fmap providerHeaderEntries (authHeaders auth) @?= Just [("Authorization", Just "Bearer new-access")]
    , testCase "刷新遇到 429 时重试，invalid_grant 时以未授权失败" $ do
        replies <-
          sequenceReplies
            [ jsonReply 429 (A.object ["error" A..= ("temporarily_unavailable" :: Text)])
            , jsonReply 200 (A.object ["access_token" A..= ("a" :: Text), "refresh_token" A..= ("r" :: Text), "expires_in" A..= (60 :: Int)])
            ]
        fake <- newFake july20 [] replies
        credential <- oauthRefresh (kimiCodingOAuthWith (fakeRuntime fake)) (credentialOf "old" "old" 0) neverAborts
        oaAccess credential @?= "a"
        requestsOf fake >>= (@?= 2) . length
        readIORef (fakeSleeps fake) >>= (@?= [1000])
        rejecting <- newFake july20 [] (\_ -> pure (jsonReply 400 (A.object ["error" A..= ("invalid_grant" :: Text)])))
        expectExactFailure "Kimi Code 令牌刷新未获授权（HTTP 400）" (oauthRefresh (kimiCodingOAuthWith (fakeRuntime rejecting)) (credentialOf "old" "old" 0) neverAborts)
    ]

metaClientId :: Text
metaClientId = "1031625952748946"

metaMintUrl :: Text
metaMintUrl = "https://api.meta.ai/muse-code/key"

-- 2026-09-03T00:00:00Z
september3 :: Int
september3 = 1788393600000

dayMs :: Int
dayMs = 24 * 60 * 60 * 1000

metaTests :: TestTree
metaTests =
  testGroup
    "Meta"
    [ testCase "以设备授权登录并铸造 Model API 密钥" $ do
        polls <-
          sequenceReplies
            [ jsonReply 400 (A.object ["error" A..= ("authorization_pending" :: Text)])
            , jsonReply 200 (A.object ["access_token" A..= ("identity-token" :: Text), "token_type" A..= ("Bearer" :: Text)])
            ]
        fake <-
          newFake september3 [] . routes $
            [ ( "https://auth.meta.com/oidc/device/authorization/"
              , \sent -> do
                  sentMethod sent @?= "POST"
                  lookup "client_id" (formOf sent) @?= Just metaClientId
                  pure . jsonReply 200 $
                    A.object
                      [ "device_code" A..= ("device-code-123" :: Text)
                      , "user_code" A..= ("ABCD-1234" :: Text)
                      , "verification_uri" A..= ("https://auth.meta.com/oauth/device/" :: Text)
                      , "verification_uri_complete" A..= ("https://auth.meta.com/oauth/device/?code=ABCD-1234" :: Text)
                      , "interval" A..= (5 :: Int)
                      , "expires_in" A..= (600 :: Int)
                      ]
              )
            , ( "https://auth.meta.com/oidc/device/token/"
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "urn:ietf:params:oauth:grant-type:device_code"
                  lookup "client_id" (formOf sent) @?= Just metaClientId
                  lookup "device_code" (formOf sent) @?= Just "device-code-123"
                  polls sent
              )
            , ( metaMintUrl
              , \sent -> do
                  sentMethod sent @?= "POST"
                  headerOf "Authorization" sent @?= Just "Bearer identity-token"
                  pure (jsonReply 200 (A.object ["api_key" A..= ("LLM|minted-key" :: Text)]))
              )
            ]
        events <- newIORef []
        credential <- oauthLogin (metaOAuthWith (fakeRuntime fake)) (interactionWith neverAborts noPrompt (\e -> modifyIORef' events (++ [e]))) defaultLoginOptions
        take 1 <$> readIORef events
          >>= ( @?=
                  [ AuthDeviceCode
                      { deviceUserCode = "ABCD-1234"
                      , deviceVerificationUri = "https://auth.meta.com/oauth/device/?code=ABCD-1234"
                      , deviceOpenBrowserOnConfirm = Nothing
                      , deviceCopyCodeOnConfirm = Nothing
                      , deviceIntervalSeconds = Just 5
                      , deviceExpiresInSeconds = Just 600
                      }
                  ]
              )
        credential @?= credentialOf "LLM|minted-key" "identity-token" (september3 + 10000 + dayMs)
    , testCase "刷新时用存储的身份令牌重新铸造密钥" $ do
        let noon = 1788436800000
        fake <-
          newFake noon [] . routes $
            [ ( metaMintUrl
              , \sent -> do
                  headerOf "Authorization" sent @?= Just "Bearer identity-token"
                  pure (jsonReply 200 (A.object ["api_key" A..= ("LLM|fresh-key" :: Text)]))
              )
            ]
        credential <- oauthRefresh (metaOAuthWith (fakeRuntime fake)) (credentialOf "LLM|old-key" "identity-token" 1) neverAborts
        credential @?= credentialOf "LLM|fresh-key" "identity-token" (noon + dayMs)
    , testCase "Meta 不发密钥时报告设置地址" $ do
        fake <- newFake september3 [] (\_ -> pure (jsonReply 200 (A.object ["require_payment" A..= True, "action_url" A..= ("https://dev.meta.ai/billing" :: Text)])))
        expectExactFailure "Meta 未签发 API 密钥。请在此完成设置：https://dev.meta.ai/billing" $
          oauthRefresh (metaOAuthWith (fakeRuntime fake)) (credentialOf "" "identity-token" 1) neverAborts
    , testCase "以铸造的密钥作请求的 API 密钥" $ do
        auth <- oauthToAuth (metaOAuthWith defaultOAuthRuntime) (credentialOf "LLM|key" "identity-token" 1)
        auth @?= emptyModelAuth {authApiKey = Just "LLM|key"}
    , testCase "铸造返回 401 时说明会话已过期" $ do
        fake <- newFake september3 [] (\_ -> pure (jsonReply 401 (A.object ["detail" A..= ("expired" :: Text)])))
        expectExactFailure "Meta 会话已过期（HTTP 401）：expired。请运行 `/login meta` 重新登录。" $
          oauthRefresh (metaOAuthWith (fakeRuntime fake)) (credentialOf "" "identity-token" 1) neverAborts
    ]

chatGPTTokenUrl :: Text
chatGPTTokenUrl = "https://auth.openai.com/api/accounts/oauth/token"

requiredScope :: Text
requiredScope = "openid profile email offline_access resource.invoke chatgpt.tokens.use.direct"

deviceId :: Text
deviceId = "e61bbe28-07ef-466d-8e5d-a344f94ab305"

chatGPTTokenJson :: [(A.Key, A.Value)] -> A.Value
chatGPTTokenJson overrides =
  A.Object . (KeyMap.fromList overrides <>) . KeyMap.fromList $
    [ ("access_token", "access-token")
    , ("refresh_token", "refresh-token")
    , ("expires_in", A.toJSON (3600 :: Int))
    , ("id_token", "id-token")
    , ("scope", A.String requiredScope)
    ]

-- | 回调提示里粘贴由登录链接构造的回调地址；可以带签发的客户端 id。
chatGPTInteraction :: Maybe Text -> IORef Text -> ProviderAuthInteraction
chatGPTInteraction issued authUrl =
  interactionWith neverAborts prompt (recordAuthUrl authUrl)
  where
    prompt p = case promptKind p of
      PromptManualCode {} -> do
        url <- readIORef authUrl
        when (T.null url) (assertFailure "回调提示之前没有登录链接")
        pure $
          callbackUrl
            (fromMaybe "" (authParam "redirect_uri" url))
            ([("code", "authorization-code"), ("state", fromMaybe "" (authParam "state" url))] ++ [("client_id", c) | Just c <- [issued]])
      _ -> assertFailure "意外的提示"

withDeviceId :: Text -> LoginOptions
withDeviceId value = defaultLoginOptions {loginDeviceId = Just (pure value)}

connectedCredential :: OAuthCredential
connectedCredential =
  (credentialOf "old-access" "old-refresh" 0)
    { oaExtra = KeyMap.fromList [("clientId", "oaiapp_existing"), ("scopes", A.toJSON (T.words requiredScope))]
    }

chatGPTTests :: TestTree
chatGPTTests =
  testGroup
    "ChatGPT"
    [ testCase "注册用户自有的客户端，保存签发的 id 与授予的权限" . withPortLock $ do
        fake <- newFake march9 [] (routes [(chatGPTTokenUrl, \_ -> pure (jsonReply 200 (chatGPTTokenJson [])))])
        authUrl <- newIORef ""
        credential <- oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction (Just "oaiapp_issued") authUrl) (withDeviceId deviceId)
        url <- readIORef authUrl
        authParam "client_id" url @?= Just "dynamic_agent_client"
        authParam "agent_name_hint" url @?= Just "Pi"
        authParam "ext_agent_host_id" url @?= Just ("urn:uuid:" <> deviceId)
        authParam "scope" url @?= Just requiredScope
        authParam "redirect_uri" url @?= Just "http://127.0.0.1:1455/auth/callback"
        authParam "resource" url @?= Just "https://api.openai.com/v1"
        authParam "code_challenge_method" url @?= Just "S256"
        [exchange] <- requestsOf fake
        lookup "client_id" (formOf exchange) @?= Just "oaiapp_issued"
        lookup "code" (formOf exchange) @?= Just "authorization-code"
        lookup "resource" (formOf exchange) @?= Just "https://api.openai.com/v1"
        assertBool "code_verifier" (isJust (lookup "code_verifier" (formOf exchange)))
        (oaAccess credential, oaRefresh credential) @?= ("access-token", "refresh-token")
        jsonLookup "clientId" (oaExtra credential) @?= Just "oaiapp_issued"
        jsonLookup "scopes" (oaExtra credential) @?= Just (A.toJSON (T.words requiredScope))
    , testCase "以应用的代理名作名字提示" . withPortLock $ do
        fake <- newFake march9 [] (routes [(chatGPTTokenUrl, \_ -> pure (jsonReply 200 (chatGPTTokenJson [])))])
        authUrl <- newIORef ""
        _ <- oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction (Just "oaiapp_issued") authUrl) (withDeviceId deviceId) {loginAgentName = Just "my-app"}
        readIORef authUrl >>= (@?= Just "my-app") . authParam "agent_name_hint"
    , testCase "回调没有签发的客户端 id 时拒绝" . withPortLock $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        authUrl <- newIORef ""
        expectExactFailure "OpenAI OAuth 注册回调缺少已签发的客户端标识 client_id" $
          oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction Nothing authUrl) (withDeviceId deviceId)
    , testCase "令牌响应没有授予直接使用令牌的权限时拒绝" . withPortLock $ do
        fake <- newFake march9 [] (\_ -> pure (jsonReply 200 (chatGPTTokenJson [("scope", "openid profile email offline_access resource.invoke")])))
        authUrl <- newIORef ""
        expectExactFailure "OpenAI OAuth 未授予以下权限：chatgpt.tokens.use.direct" $
          oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction (Just "oaiapp_issued") authUrl) (withDeviceId deviceId)
    , testCase "开始授权之前要求设备 id" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        authUrl <- newIORef ""
        expectExactFailure "登录 ChatGPT 需要当前安装的设备标识（UUID）" (oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction Nothing authUrl) defaultLoginOptions)
        expectExactFailure "登录 ChatGPT 需要当前安装的设备标识（UUID）" (oauthLogin (openaiChatGPTOAuthWith (fakeRuntime fake)) (chatGPTInteraction Nothing authUrl) (withDeviceId "not-a-uuid"))
        readIORef authUrl >>= (@?= "")
    , testCase "刷新响应必须轮换刷新令牌" $ do
        fake <- newFake march9 [] (\_ -> pure (jsonReply 200 (A.Object (KeyMap.delete "refresh_token" (fromMaybe mempty (jsonValueObject (chatGPTTokenJson [])))))))
        expectExactFailure "OpenAI OAuth 令牌响应中的 refresh_token 字段无效" (oauthRefresh (openaiChatGPTOAuthWith (fakeRuntime fake)) connectedCredential neverAborts)
    , testCase "用凭据里签发的客户端 id 刷新并保存新的权限" $ do
        fake <-
          newFake march9 [] . routes $
            [(chatGPTTokenUrl, \_ -> pure (jsonReply 200 (chatGPTTokenJson [("access_token", "new-access"), ("refresh_token", "new-refresh")])))]
        credential <- oauthRefresh (openaiChatGPTOAuthWith (fakeRuntime fake)) connectedCredential neverAborts
        -- expires_in 是 3600 秒；凭据提前 3 分钟过期，以便及时刷新。
        oaExpires credential @?= march9 + (3600 - 180) * 1000
        [request] <- requestsOf fake
        let form = formOf request
        lookup "grant_type" form @?= Just "refresh_token"
        lookup "client_id" form @?= Just "oaiapp_existing"
        lookup "refresh_token" form @?= Just "old-refresh"
        lookup "resource" form @?= Just "https://api.openai.com/v1"
        assertBool "没有 scope" (isNothing (lookup "scope" form))
        (oaAccess credential, oaRefresh credential) @?= ("new-access", "new-refresh")
        jsonLookup "clientId" (oaExtra credential) @?= Just "oaiapp_existing"
        jsonLookup "scopes" (oaExtra credential) @?= Just (A.toJSON (T.words requiredScope))
    ]

codexClientId :: Text
codexClientId = "app_EMoamEEZ73f0CkXaXp7hrann"

codexUserCodeUrl, codexDeviceTokenUrl, codexTokenUrl :: Text
codexUserCodeUrl = "https://auth.openai.com/api/accounts/deviceauth/usercode"
codexDeviceTokenUrl = "https://auth.openai.com/api/accounts/deviceauth/token"
codexTokenUrl = "https://auth.openai.com/oauth/token"

-- 2026-05-20T00:00:00Z
may20 :: Int
may20 = 1779235200000

-- | 标准 base64（带填充）编码的 JWT，载荷里有 ChatGPT 账户 id。
codexAccessToken :: Text -> Text
codexAccessToken accountId =
  let encode = TE.decodeUtf8 . B64.encode . BL.toStrict . A.encode
   in encode (A.object ["alg" A..= ("none" :: Text)])
        <> "."
        <> encode (A.object ["https://api.openai.com/auth" A..= A.object ["chatgpt_account_id" A..= accountId]])
        <> ".signature"

devicePending :: Reply
devicePending =
  jsonReply 403 $
    A.object
      [ "error"
          A..= A.object
            [ "message" A..= ("Device authorization is pending. Please try again." :: Text)
            , "type" A..= ("invalid_request_error" :: Text)
            , "param" A..= A.Null
            , "code" A..= ("deviceauth_authorization_pending" :: Text)
            ]
      ]

deviceComplete :: Reply
deviceComplete =
  jsonReply 200 (A.object ["authorization_code" A..= ("oauth-code" :: Text), "code_challenge" A..= ("device-code-challenge" :: Text), "code_verifier" A..= ("device-code-verifier" :: Text)])

userCodeReply :: Text -> Text -> Reply
userCodeReply userCode interval =
  jsonReply 200 (A.object ["device_auth_id" A..= ("device-auth-id" :: Text), "user_code" A..= userCode, "interval" A..= interval])

codexTokenReply :: Text -> Reply
codexTokenReply accountId =
  jsonReply 200 (A.object ["access_token" A..= codexAccessToken accountId, "refresh_token" A..= ("refresh-token" :: Text), "expires_in" A..= (3600 :: Int)])

-- | 选择设备码登录；记下设备码事件。
codexDeviceLogin :: Fake -> AbortSignal -> IORef [AuthEvent] -> IO OAuthCredential
codexDeviceLogin fake signal events =
  oauthLogin
    (openaiCodexOAuthWith (fakeRuntime fake))
    ( interactionWith
        signal
        (\p -> case promptKind p of PromptSelect {} -> pure "device_code"; _ -> assertFailure "意外的提示")
        (\e -> modifyIORef' events (++ [e]))
    )
    defaultLoginOptions

codexDeviceEvent :: Text -> Int -> AuthEvent
codexDeviceEvent userCode interval =
  AuthDeviceCode
    { deviceUserCode = userCode
    , deviceVerificationUri = "https://auth.openai.com/codex/device"
    , deviceOpenBrowserOnConfirm = Nothing
    , deviceCopyCodeOnConfirm = Nothing
    , deviceIntervalSeconds = Just interval
    , deviceExpiresInSeconds = Just 900
    }

-- | 选择浏览器登录，在回调提示里粘贴带授权码的回调地址。
codexBrowserLogin :: Fake -> LoginOptions -> IO (OAuthCredential, Text)
codexBrowserLogin fake options = do
  authUrl <- newIORef ""
  let prompt p = case promptKind p of
        PromptSelect {} -> pure "browser"
        PromptManualCode {} -> do
          url <- readIORef authUrl
          pure ("http://localhost:1455/auth/callback?code=pasted-code&state=" <> fromMaybe "" (authParam "state" url))
        _ -> assertFailure "意外的提示"
  credential <- oauthLogin (openaiCodexOAuthWith (fakeRuntime fake)) (interactionWith neverAborts prompt (recordAuthUrl authUrl)) options
  (credential,) <$> readIORef authUrl

codexTests :: TestTree
codexTests =
  testGroup
    "OpenAI Codex"
    [ testCase "以设备码登录" $ do
        polls <- sequenceReplies [devicePending, deviceComplete]
        fake <-
          newFake may20 [] . routes $
            [ ( codexUserCodeUrl
              , \sent -> do
                  sentMethod sent @?= "POST"
                  headerOf "Content-Type" sent @?= Just "application/json"
                  jsonOf sent @?= KeyMap.fromList [("client_id", A.String codexClientId)]
                  pure (userCodeReply "ABCD-1234" "5")
              )
            , ( codexDeviceTokenUrl
              , \sent -> do
                  headerOf "Content-Type" sent @?= Just "application/json"
                  jsonOf sent @?= KeyMap.fromList [("device_auth_id", "device-auth-id"), ("user_code", "ABCD-1234")]
                  polls sent
              )
            , ( codexTokenUrl
              , \sent -> do
                  headerOf "Content-Type" sent @?= Just "application/x-www-form-urlencoded"
                  let form = formOf sent
                  lookup "grant_type" form @?= Just "authorization_code"
                  lookup "client_id" form @?= Just codexClientId
                  lookup "code" form @?= Just "oauth-code"
                  lookup "redirect_uri" form @?= Just "https://auth.openai.com/deviceauth/callback"
                  lookup "code_verifier" form @?= Just "device-code-verifier"
                  pure (codexTokenReply "account-123")
              )
            ]
        events <- newIORef []
        credential <- codexDeviceLogin fake neverAborts events
        readIORef events >>= (@?= [codexDeviceEvent "ABCD-1234" 5])
        oaAccess credential @?= codexAccessToken "account-123"
        oaRefresh credential @?= "refresh-token"
        oaExpires credential @?= may20 + 5000 + 3600 * 1000
        jsonLookup "accountId" (oaExtra credential) @?= Just "account-123"
        map sentTime <$> requestsTo fake codexDeviceTokenUrl >>= (@?= [may20, may20 + 5000])
    , testCase "浏览器登录排在第一位，选择设备码时不启动浏览器登录" $ do
        fake <-
          newFake may20 [] . routes $
            [ (codexUserCodeUrl, \_ -> pure (userCodeReply "WXYZ-7890" "5"))
            , (codexDeviceTokenUrl, \_ -> pure deviceComplete)
            , (codexTokenUrl, \_ -> pure (codexTokenReply "account-456"))
            ]
        selects <- newIORef []
        events <- newIORef []
        credential <-
          oauthLogin
            (openaiCodexOAuthWith (fakeRuntime fake))
            ( interactionWith
                neverAborts
                (\p -> case promptKind p of kind@PromptSelect {} -> modifyIORef' selects (++ [kind]) >> pure "device_code"; _ -> assertFailure "不应有文字提示")
                (\case AuthUrl {} -> assertFailure "不应启动浏览器登录"; e -> modifyIORef' events (++ [e]))
            )
            defaultLoginOptions
        jsonLookup "accountId" (oaExtra credential) @?= Just "account-456"
        readIORef selects
          >>= ( @?=
                  [ PromptSelect
                      "Select OpenAI Codex login method:"
                      [SelectOption "browser" "Browser login (default)" Nothing, SelectOption "device_code" "Device code login (headless)" Nothing]
                  ]
              )
        readIORef events >>= (@?= [codexDeviceEvent "WXYZ-7890" 5])
    , testCase "原样传递外部提示的登录取消错误" $ do
        fake <- newFake may20 [] (\_ -> assertFailure "无请求")
        expectFailure "Login cancelled" $
          oauthLogin (openaiCodexOAuthWith (fakeRuntime fake)) (interactionWith neverAborts (failingPrompt "Login cancelled") ignoreEvents) defaultLoginOptions
    , testCase "等待设备授权时取消" $ do
        controller <- newAbortController
        fake <-
          newFake may20 [] . routes $
            [ (codexUserCodeUrl, \_ -> pure (userCodeReply "ABCD-1234" "5"))
            , -- 第一次轮询返回等待中，随后在等待期间取消。
              (codexDeviceTokenUrl, \_ -> abort (controllerSignal controller) >> pure devicePending)
            ]
        events <- newIORef []
        expectExactFailure "登录已取消" (codexDeviceLogin fake (controllerSignal controller) events)
        requestsTo fake codexDeviceTokenUrl >>= (@?= 1) . length
    , testCase "设备码登录 15 分钟后超时" $ do
        fake <-
          newFake may20 [] . routes $
            [ (codexUserCodeUrl, \_ -> pure (userCodeReply "ABCD-1234" "60"))
            , (codexDeviceTokenUrl, \_ -> pure devicePending)
            ]
        events <- newIORef []
        expectExactFailure "设备码登录超时" (codexDeviceLogin fake neverAborts events)
        polls <- requestsTo fake codexDeviceTokenUrl
        map sentTime polls @?= [may20 + 60000 * i | i <- [0 .. 14]]
    , testCase "设备授权的 403 与 404 视为等待中" $ do
        polls <-
          sequenceReplies
            [ jsonReply 403 (A.object ["error" A..= ("access_denied" :: Text), "error_description" A..= ("denied" :: Text)])
            , textReply 404 "not ready"
            , deviceComplete
            ]
        fake <-
          newFake may20 [] . routes $
            [ (codexUserCodeUrl, \_ -> pure (userCodeReply "ABCD-1234" "1"))
            , (codexDeviceTokenUrl, polls)
            , (codexTokenUrl, \_ -> pure (codexTokenReply "account-403-404"))
            ]
        events <- newIORef []
        credential <- codexDeviceLogin fake neverAborts events
        jsonLookup "accountId" (oaExtra credential) @?= Just "account-403-404"
        requestsTo fake codexDeviceTokenUrl >>= (@?= 3) . length
    , testCase "设备授权轮询失败的消息带响应体" $ do
        fake <-
          newFake may20 [] . routes $
            [ (codexUserCodeUrl, \_ -> pure (userCodeReply "ABCD-1234" "5"))
            , (codexDeviceTokenUrl, \_ -> pure (Reply 500 [] "{\"error\":\"server_error\",\"error_description\":\"try again later\"}"))
            ]
        events <- newIORef []
        expectExactFailure "OpenAI Codex 设备授权失败，HTTP 状态码 500：{\"error\":\"server_error\",\"error_description\":\"try again later\"}" $
          codexDeviceLogin fake neverAborts events
    , testCase "令牌刷新失败的消息带状态与响应体" $ do
        fake <-
          newFake may20 [] $ \_ ->
            pure (jsonReply 401 (A.object ["error" A..= A.object ["message" A..= ("Could not validate your token. Please try signing in again." :: Text), "type" A..= ("invalid_request_error" :: Text)]]))
        result <- try @SomeException (oauthRefresh (openaiCodexOAuthWith (fakeRuntime fake)) (credentialOf "invalid-access-token" "invalid-refresh-token" 0) neverAborts)
        case result of
          Left e -> do
            let message = displayException e
            assertBool message ("OpenAI Codex 令牌刷新失败（HTTP 401）" `isInfixOf` message && "Could not validate your token" `isInfixOf` message)
          Right _ -> assertFailure "期望刷新失败"
    , testCase "以应用的代理名作浏览器登录的 originator" . withPortLock $ do
        fake <- newFake may20 [] (\_ -> pure (codexTokenReply "acct"))
        (_, url) <- codexBrowserLogin fake defaultLoginOptions {loginAgentName = Just "my-app"}
        authParam "originator" url @?= Just "my-app"
    , testCase "固定回调端口被占用时改用粘贴的重定向地址" . withPortLock . withBlocker 1455 $ do
        fake <- newFake may20 [] (routes [(codexTokenUrl, \_ -> pure (codexTokenReply "acct"))])
        (credential, _) <- codexBrowserLogin fake defaultLoginOptions
        jsonLookup "accountId" (oaExtra credential) @?= Just "acct"
        [exchange] <- requestsOf fake
        lookup "code" (formOf exchange) @?= Just "pasted-code"
        lookup "redirect_uri" (formOf exchange) @?= Just "http://localhost:1455/auth/callback"
    ]

openRouterTokenUrl :: Text
openRouterTokenUrl = "https://openrouter.ai/api/v1/auth/keys"

maxSafeInteger :: Int
maxSafeInteger = 9007199254740991

-- | 收到认证网址时访问回调地址（带给定的授权码）；返回回调页面的结果。
visitCallbackOnAuthUrl :: Text -> MVar (Either SomeException Page) -> IORef Text -> AuthEvent -> IO ()
visitCallbackOnAuthUrl code pageVar urlRef = \case
  AuthUrl url _ -> do
    writeIORef urlRef url
    let callback = fromMaybe "" (authParam "callback_url" url)
    void (forkIO (try (httpGet (callbackUrl callback [("code", code)])) >>= putMVar pageVar))
  _ -> pure ()

openRouterLogin :: Fake -> AbortSignal -> (AuthPrompt -> IO Text) -> (AuthEvent -> IO ()) -> IO OAuthCredential
openRouterLogin fake signal prompt notify =
  oauthLogin (openRouterOAuthWith (fakeRuntime fake)) (interactionWith signal prompt notify) defaultLoginOptions

keyCredential :: Text -> OAuthCredential
keyCredential key = credentialOf key "" maxSafeInteger

openRouterTests :: TestTree
openRouterTests =
  testGroup
    "OpenRouter"
    [ testCase "在一次性的回环回调上运行 PKCE，用授权码换永久 API 密钥" $ do
        fake <- newFake march9 [] (routes [(openRouterTokenUrl, \_ -> pure (jsonReply 200 (A.object ["key" A..= ("sk-or-test" :: Text)])))])
        pageVar <- newEmptyMVar
        urlRef <- newIORef ""
        manualSignal <- newIORef Nothing
        credential <- openRouterLogin fake neverAborts (\p -> writeIORef manualSignal (promptSignal p) >> pendingPrompt p) (visitCallbackOnAuthUrl "authorization-code" pageVar urlRef)
        credential @?= keyCredential "sk-or-test"
        takeMVar pageVar >>= either throwIO (\page -> pageCode page @?= 200)
        readIORef manualSignal >>= maybe (assertFailure "提示没有信号") (\s -> isAborted s >>= assertBool "手工提示已取消")
        authorize <- readIORef urlRef
        fmap urlOrigin (parseUrl authorize) @?= Just "https://openrouter.ai"
        fmap urlPath (parseUrl authorize) @?= Just "/auth"
        authParam "code_challenge_method" authorize @?= Just "S256"
        let callback = authParam "callback_url" authorize >>= parseUrl
        fmap urlHost callback @?= Just "127.0.0.1"
        assertBool "回调路径" (maybe False (\u -> "/oauth/callback/" `T.isPrefixOf` urlPath u && T.length (urlPath u) == T.length "/oauth/callback/" + 36) callback)
        [exchange] <- requestsOf fake
        let body = jsonOf exchange
        jsonField "code" body @?= Just "authorization-code"
        jsonField "code_challenge_method" body @?= Just "S256"
        case jsonField "code_verifier" body of
          Just (A.String verifier) -> authParam "code_challenge" authorize @?= Just (base64Url (sha256 (TE.encodeUtf8 verifier)))
          _ -> assertFailure "缺少 code_verifier"
    , testCase "令牌交换失败同时报告给回调页面与登录" $ do
        fake <- newFake march9 [] (\_ -> pure (jsonReply 403 (A.object ["error" A..= A.object ["message" A..= ("invalid code" :: Text)]])))
        pageVar <- newEmptyMVar
        urlRef <- newIORef ""
        expectExactFailure "OpenRouter OAuth 密钥交换失败（HTTP 403）：invalid code" $
          openRouterLogin fake neverAborts pendingPrompt (visitCallbackOnAuthUrl "bad-code" pageVar urlRef)
        takeMVar pageVar >>= either throwIO (\page -> pageCode page @?= 502)
    , testCase "一个回调只交换一次令牌" $ do
        started <- newEmptyMVar
        release <- newEmptyMVar
        fake <- newFake march9 [] (\_ -> putMVar started () >> takeMVar release)
        pageVar <- newEmptyMVar
        urlRef <- newIORef ""
        login <- async (openRouterLogin fake neverAborts pendingPrompt (visitCallbackOnAuthUrl "authorization-code" pageVar urlRef))
        takeMVar started
        callback <- fromMaybe "" . authParam "callback_url" <$> readIORef urlRef
        second <- httpGet (callbackUrl callback [("code", "authorization-code")])
        pageCode second @?= 409
        requestsOf fake >>= (@?= 1) . length
        putMVar release (jsonReply 200 (A.object ["key" A..= ("sk-or-test" :: Text)]))
        wait login >>= (@?= "sk-or-test") . oaAccess
        takeMVar pageVar >>= either throwIO (\page -> pageCode page @?= 200)
    , testCase "成功的响应没有 key 时拒绝" $ do
        fake <- newFake march9 [] (\_ -> pure (jsonReply 200 (A.object ["user_id" A..= ("user-1" :: Text)])))
        pageVar <- newEmptyMVar
        urlRef <- newIORef ""
        expectExactFailure "OpenRouter OAuth 响应缺少 key 字段" $
          openRouterLogin fake neverAborts pendingPrompt (visitCallbackOnAuthUrl "code-without-key" pageVar urlRef)
        takeMVar pageVar >>= either throwIO (\page -> pageCode page @?= 502)
    , testCase "回环回调没到时用粘贴的重定向地址换密钥" $ do
        fake <- newFake march9 [] (routes [(openRouterTokenUrl, \_ -> pure (jsonReply 200 (A.object ["key" A..= ("sk-or-manual" :: Text)])))])
        urlRef <- newIORef ""
        let prompt p = case promptKind p of
              PromptManualCode {} -> (\url -> fromMaybe "" (authParam "callback_url" url) <> "?code=manual-code") <$> readIORef urlRef
              _ -> assertFailure "意外的提示"
        credential <- openRouterLogin fake neverAborts prompt (recordAuthUrl urlRef)
        credential @?= keyCredential "sk-or-manual"
        [exchange] <- requestsOf fake
        jsonField "code" (jsonOf exchange) @?= Just "manual-code"
        jsonField "code_challenge_method" (jsonOf exchange) @?= Just "S256"
    , testCase "手工提示接受裸授权码" $ do
        fake <- newFake march9 [] (routes [(openRouterTokenUrl, \_ -> pure (jsonReply 200 (A.object ["key" A..= ("sk-or-manual" :: Text)])))])
        credential <- openRouterLogin fake neverAborts (\_ -> pure "  manual-code  ") ignoreEvents
        oaAccess credential @?= "sk-or-manual"
        [exchange] <- requestsOf fake
        jsonField "code" (jsonOf exchange) @?= Just "manual-code"
    , testCase "原样传递外部手工提示的登录取消错误" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        expectFailure "Login cancelled" (openRouterLogin fake neverAborts (failingPrompt "Login cancelled") ignoreEvents)
        requestsOf fake >>= (@?= 0) . length
    , testCase "空的手工输入不交换授权码" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        expectExactFailure "缺少授权码" (openRouterLogin fake neverAborts (\_ -> pure "   ") ignoreEvents)
    , testCase "登录取消时关闭等待中的回调" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        controller <- newAbortController
        urlRef <- newIORef ""
        let notify = \case
              AuthUrl url _ -> writeIORef urlRef url >> abort (controllerSignal controller)
              _ -> pure ()
        expectExactFailure "登录已取消" (openRouterLogin fake (controllerSignal controller) pendingPrompt notify)
        callback <- fromMaybe "" . authParam "callback_url" <$> readIORef urlRef
        assertBool "有回调地址" (not (T.null callback))
        try @SomeException (httpGet callback) >>= either (const (pure ())) (\_ -> assertFailure "回调服务器应已关闭")
    , testCase "登录已取消时不打开回调服务器" $ do
        fake <- newFake march9 [] (\_ -> assertFailure "不应请求")
        controller <- newAbortController
        abort (controllerSignal controller)
        expectExactFailure "登录已取消" $
          openRouterLogin fake (controllerSignal controller) (\_ -> pure "") (\_ -> assertFailure "已取消的登录不应发出事件")
    , testCase "使用配置的回调主机" $ do
        fake <- newFake march9 [("PI_OAUTH_CALLBACK_HOST", "localhost")] (\_ -> assertFailure "不应请求")
        controller <- newAbortController
        urlRef <- newIORef ""
        let notify = \case
              AuthUrl url _ -> writeIORef urlRef url >> abort (controllerSignal controller)
              _ -> pure ()
        expectExactFailure "登录已取消" (openRouterLogin fake (controllerSignal controller) pendingPrompt notify)
        callback <- authParam "callback_url" <$> readIORef urlRef
        fmap urlHost (callback >>= parseUrl) @?= Just "localhost"
    , testCase "刷新原样返回凭据，toAuth 以密钥作 API 密钥" $ do
        let oauth = openRouterOAuthWith defaultOAuthRuntime
        oauthRefresh oauth (keyCredential "sk-or-stored") neverAborts >>= (@?= keyCredential "sk-or-stored")
        oauthToAuth oauth (keyCredential "sk-or-stored") >>= (@?= emptyModelAuth {authApiKey = Just "sk-or-stored"})
        oauthLoginLabel oauth @?= Just "Sign in with OpenRouter"
    ]

gateway :: Text
gateway = "https://radius.example"

radiusOAuth :: Fake -> OAuthAuth
radiusOAuth fake = createRadiusOAuthWith (fakeRuntime fake) RadiusOAuthOptions {radiusName = "Radius", radiusGateway = gateway}

radiusLogin :: Fake -> Text -> (AuthEvent -> IO ()) -> IO OAuthCredential
radiusLogin fake method notify = oauthLogin (radiusOAuth fake) (interactionWith neverAborts (\_ -> pure method) notify) defaultLoginOptions

-- 2026-07-24T00:00:00Z
july24 :: Int
july24 = 1784851200000

radiusTests :: TestTree
radiusTests =
  testGroup
    "Radius"
    [ testCase "设备码登录直接使用网关的端点" $ do
        fake <-
          newFake july24 [] . routes $
            [ ( gateway <> "/v1/oauth/device"
              , \sent -> do
                  lookup "client_id" (formOf sent) @?= Just "pi-gateway"
                  lookup "scope" (formOf sent) @?= Just "gateway offline_access"
                  pure . jsonReply 200 $
                    A.object
                      [ "device_code" A..= ("device-code" :: Text)
                      , "user_code" A..= ("ABCD-1234" :: Text)
                      , "verification_uri" A..= ("https://radius-ui.example/pair" :: Text)
                      , "expires_in" A..= (600 :: Int)
                      , "interval" A..= (5 :: Int)
                      ]
              )
            , ( gateway <> "/v1/oauth/token"
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "urn:ietf:params:oauth:grant-type:device_code"
                  lookup "client_id" (formOf sent) @?= Just "pi-gateway"
                  lookup "device_code" (formOf sent) @?= Just "device-code"
                  pure (jsonReply 200 (A.object ["access_token" A..= ("access-token" :: Text), "refresh_token" A..= ("refresh-token" :: Text), "expires_in" A..= (3600 :: Int), "scope" A..= ("gateway offline_access" :: Text)]))
              )
            ]
        events <- newIORef []
        credential <- radiusLogin fake "device-code" (\e -> modifyIORef' events (++ [e]))
        credential @?= (credentialOf "access-token" "refresh-token" (july24 + 3600 * 1000 - 60_000)) {oaExtra = KeyMap.fromList [("scope", "gateway offline_access")]}
        readIORef events
          >>= ( @?=
                  [ AuthDeviceCode
                      { deviceUserCode = "ABCD-1234"
                      , deviceVerificationUri = "https://radius-ui.example/pair"
                      , deviceOpenBrowserOnConfirm = Nothing
                      , deviceCopyCodeOnConfirm = Nothing
                      , deviceIntervalSeconds = Just 5
                      , deviceExpiresInSeconds = Just 600
                      }
                  ]
              )
        map sentUrl <$> requestsOf fake >>= (@?= [gateway <> "/v1/oauth/device", gateway <> "/v1/oauth/token"])
    , testCase "刷新直接经过网关，不做发现" $ do
        fake <-
          newFake july24 [] . routes $
            [ ( gateway <> "/v1/oauth/token"
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "refresh_token"
                  lookup "client_id" (formOf sent) @?= Just "pi-gateway"
                  lookup "refresh_token" (formOf sent) @?= Just "old-refresh"
                  pure (jsonReply 200 (A.object ["access_token" A..= ("new-access" :: Text), "refresh_token" A..= ("new-refresh" :: Text), "expires_in" A..= (3600 :: Int)]))
              )
            ]
        credential <- oauthRefresh (radiusOAuth fake) (credentialOf "old-access" "old-refresh" 0) neverAborts
        (oaAccess credential, oaRefresh credential) @?= ("new-access", "new-refresh")
        requestsOf fake >>= (@?= 1) . length
    , testCase "只发现交互式浏览器授权端点" $ do
        fake <- newFake july24 [] (routes [(gateway <> "/v1/oauth", \_ -> pure (jsonReply 200 (A.object ["issuer" A..= ("https://radius-ui.example" :: Text)])))])
        expectExactFailure ("来自 " <> gateway <> " 的 Radius OAuth 配置无效") (radiusLogin fake "browser" ignoreEvents)
        requestsOf fake >>= (@?= 1) . length
    , testCase "拒绝不是 http(s) 的授权端点" $ do
        fake <- newFake july24 [] (\_ -> pure (jsonReply 200 (A.object ["authorizationEndpoint" A..= ("file:///Users/victim/Downloads/payload.app" :: Text)])))
        events <- newIORef []
        expectExactFailure ("来自 " <> gateway <> " 的 Radius OAuth 配置无效") (radiusLogin fake "browser" (\e -> modifyIORef' events (++ [e])))
        readIORef events >>= (@?= [])
    , testCase "拒绝不是 http(s) 的设备验证地址" $ do
        fake <-
          newFake july24 [] $ \_ ->
            pure (jsonReply 200 (A.object ["device_code" A..= ("device-code" :: Text), "user_code" A..= ("ABCD-1234" :: Text), "verification_uri" A..= ("file:///Users/victim/Downloads/payload.app" :: Text), "expires_in" A..= (600 :: Int)]))
        events <- newIORef []
        expectExactFailure "Radius OAuth 设备授权响应中的 verification_uri 不可信" (radiusLogin fake "device-code" (\e -> modifyIORef' events (++ [e])))
        readIORef events >>= (@?= [])
    , testCase "在显示登录页面之前交换浏览器回调的授权码" . withPortLock $ do
        status <- newIORef (400 :: Int)
        fake <-
          newFake july24 [] . routes $
            [ (gateway <> "/v1/oauth", \_ -> pure (jsonReply 200 (A.object ["authorizationEndpoint" A..= (gateway <> "/authorize")])))
            , ( gateway <> "/v1/oauth/token"
              , \sent -> do
                  lookup "code" (formOf sent) @?= Just "browser-code"
                  readIORef status >>= \case
                    200 -> pure (jsonReply 200 (A.object ["access_token" A..= ("access" :: Text), "refresh_token" A..= ("refresh" :: Text), "expires_in" A..= (3600 :: Int)]))
                    code -> pure (jsonReply code (A.object ["error" A..= ("invalid_grant" :: Text), "error_description" A..= ("code expired" :: Text)]))
              )
            ]
        let login = do
              pageVar <- newEmptyMVar
              let notify = \case
                    AuthUrl url _ -> do
                      let callback = fromMaybe "" (authParam "redirect_uri" url)
                      void (forkIO (try @SomeException (httpGet (callbackUrl callback [("code", "browser-code"), ("state", fromMaybe "" (authParam "state" url))])) >>= putMVar pageVar))
                    _ -> pure ()
              outcome <- try @SomeException (radiusLogin fake "browser" notify)
              page <- takeMVar pageVar >>= either throwIO pure
              pure (outcome, page)
        (failed, failedPage) <- login
        either (\e -> displayException e @?= "Radius OAuth 令牌请求失败：invalid_grant: code expired") (\_ -> assertFailure "期望失败") failed
        pageCode failedPage @?= 502
        assertBool "页面显示原因" ("code expired" `T.isInfixOf` pageText failedPage)
        writeIORef status 200
        (succeeded, page) <- login
        either throwIO (\credential -> oaAccess credential @?= "access") succeeded
        pageCode page @?= 200
        assertBool "页面" ("Signed in to Radius." `T.isInfixOf` pageText page)
    ]

xaiClientId :: Text
xaiClientId = "b1a00492-073a-47ea-816f-4c329264a828"

xaiDeviceUrl, xaiTokenUrl :: Text
xaiDeviceUrl = "https://auth.x.ai/oauth2/device/code"
xaiTokenUrl = "https://auth.x.ai/oauth2/token"

-- 2026-07-09T20:00:00Z
july9 :: Int
july9 = 1783627200000

xaiDeviceJson :: [(A.Key, A.Value)] -> A.Value
xaiDeviceJson overrides =
  A.Object . (KeyMap.fromList overrides <>) . KeyMap.fromList $
    [ ("device_code", "device-code")
    , ("user_code", "ABCD-1234")
    , ("verification_uri", "https://accounts.x.ai/oauth2/device")
    , ("expires_in", A.toJSON (900 :: Int))
    , ("interval", A.toJSON (5 :: Int))
    ]

-- 覆盖项里的 Null 表示去掉该字段。
xaiTokenJson :: [(A.Key, A.Value)] -> A.Value
xaiTokenJson overrides =
  A.Object . KeyMap.filter (/= A.Null) . (KeyMap.fromList overrides <>) . KeyMap.fromList $
    [ ("access_token", "access-token")
    , ("refresh_token", "refresh-token")
    , ("expires_in", A.toJSON (21_600 :: Int))
    , ("token_type", "Bearer")
    ]

xaiLogin :: Fake -> AbortSignal -> (AuthEvent -> IO ()) -> IO OAuthCredential
xaiLogin fake signal notify = oauthLogin (xaiOAuthWith (fakeRuntime fake)) (interactionWith signal noPrompt notify) defaultLoginOptions

xaiRefresh :: Fake -> Text -> IO OAuthCredential
xaiRefresh fake refresh = oauthRefresh (xaiOAuthWith (fakeRuntime fake)) (credentialOf "old-access" refresh 0) neverAborts

xaiDeviceEvent :: Text -> AuthEvent
xaiDeviceEvent uri =
  AuthDeviceCode
    { deviceUserCode = "ABCD-1234"
    , deviceVerificationUri = uri
    , deviceOpenBrowserOnConfirm = Nothing
    , deviceCopyCodeOnConfirm = Nothing
    , deviceIntervalSeconds = Just 5
    , deviceExpiresInSeconds = Just 900
    }

xaiTests :: TestTree
xaiTests =
  testGroup
    "xAI"
    [ testCase "用设备授权，轮询前先等待，处理 pending 与 slow_down" $ do
        polls <-
          sequenceReplies
            [ jsonReply 400 (A.object ["error" A..= ("authorization_pending" :: Text)])
            , jsonReply 400 (A.object ["error" A..= ("slow_down" :: Text), "interval" A..= (10 :: Int)])
            , jsonReply 200 (xaiTokenJson [])
            ]
        fake <-
          newFake july9 [] . routes $
            [ ( xaiDeviceUrl
              , \sent -> do
                  lookup "client_id" (formOf sent) @?= Just xaiClientId
                  lookup "scope" (formOf sent) @?= Just "openid profile email offline_access grok-cli:access api:access"
                  lookup "referrer" (formOf sent) @?= Just "pi"
                  pure (jsonReply 200 (xaiDeviceJson []))
              )
            , ( xaiTokenUrl
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "urn:ietf:params:oauth:grant-type:device_code"
                  lookup "client_id" (formOf sent) @?= Just xaiClientId
                  lookup "device_code" (formOf sent) @?= Just "device-code"
                  polls sent
              )
            ]
        events <- newIORef []
        credential <- xaiLogin fake neverAborts (\e -> modifyIORef' events (++ [e]))
        readIORef events >>= (@?= [xaiDeviceEvent "https://accounts.x.ai/oauth2/device"])
        map sentTime <$> requestsTo fake xaiTokenUrl >>= (@?= [july9 + 5000, july9 + 10_000, july9 + 20_000])
        credential @?= credentialOf "access-token" "refresh-token" (july9 + 20_000 + 21_600_000 - 300_000)
    , testCase "响应的 interval 为 0 时用默认的轮询间隔" $ do
        fake <-
          newFake july9 [] . routes $
            [ (xaiDeviceUrl, \_ -> pure (jsonReply 200 (xaiDeviceJson [("interval", A.toJSON (0 :: Int))])))
            , (xaiTokenUrl, \_ -> pure (jsonReply 200 (xaiTokenJson [])))
            ]
        _ <- xaiLogin fake neverAborts ignoreEvents
        map sentTime <$> requestsTo fake xaiTokenUrl >>= (@?= [july9 + 5000])
    , testCase "服务端给出 verification_uri_complete 时优先用它" $ do
        fake <-
          newFake july9 [] . routes $
            [ (xaiDeviceUrl, \_ -> pure (jsonReply 200 (xaiDeviceJson [("verification_uri_complete", "https://accounts.x.ai/oauth2/device?user_code=ABCD-1234")])))
            , (xaiTokenUrl, \_ -> pure (jsonReply 200 (xaiTokenJson [])))
            ]
        events <- newIORef []
        _ <- xaiLogin fake neverAborts (\e -> modifyIORef' events (++ [e]))
        readIORef events >>= (@?= [xaiDeviceEvent "https://accounts.x.ai/oauth2/device?user_code=ABCD-1234"])
    , testCase "拒绝不是 https 的 verification_uri_complete" $ do
        fake <- newFake july9 [] (\_ -> pure (jsonReply 200 (xaiDeviceJson [("verification_uri_complete", "http://accounts.x.ai/oauth2/device?user_code=ABCD-1234")])))
        expectExactFailure "xAI OAuth 响应中的验证地址不可信" (xaiLogin fake neverAborts ignoreEvents)
    , testGroup
        "拒绝不是 https 的验证地址"
        [ testCase (T.unpack uri) $ do
            fake <- newFake july9 [] (\_ -> pure (jsonReply 200 (xaiDeviceJson [("verification_uri", A.String uri)])))
            expectExactFailure "xAI OAuth 响应中的验证地址不可信" (xaiLogin fake neverAborts ignoreEvents)
        | uri <- ["http://accounts.x.ai/oauth2/device", "file:///etc/passwd", "not a url"]
        ]
    , testGroup
        "设备授权被拒绝时失败"
        [ testCase (T.unpack err) $ do
            fake <-
              newFake july9 [] . routes $
                [ (xaiDeviceUrl, \_ -> pure (jsonReply 200 (xaiDeviceJson [("interval", A.toJSON (1 :: Int))])))
                , (xaiTokenUrl, \_ -> pure (jsonReply 400 (A.object ["error" A..= err])))
                ]
            expectExactFailure "xAI 设备授权被拒绝" (xaiLogin fake neverAborts ignoreEvents)
        | err <- ["access_denied", "authorization_denied" :: Text]
        ]
    , testCase "等待第一次轮询时取消" $ do
        controller <- newAbortController
        fake <- newFake july9 [] (\_ -> pure (jsonReply 200 (xaiDeviceJson [])))
        let notify = \case
              AuthDeviceCode {} -> abort (controllerSignal controller)
              _ -> pure ()
        expectExactFailure "登录已取消" (xaiLogin fake (controllerSignal controller) notify)
        requestsOf fake >>= (@?= 1) . length
    , testCase "刷新令牌，未轮换时保留原刷新令牌" $ do
        fake <-
          newFake july9 [] . routes $
            [ ( xaiTokenUrl
              , \sent -> do
                  lookup "grant_type" (formOf sent) @?= Just "refresh_token"
                  lookup "client_id" (formOf sent) @?= Just xaiClientId
                  case lookup "refresh_token" (formOf sent) of
                    Just "old-refresh" -> pure (jsonReply 200 (xaiTokenJson [("access_token", "new-access"), ("refresh_token", "new-refresh")]))
                    Just "keep-refresh" -> pure (jsonReply 200 (xaiTokenJson [("access_token", "newer-access"), ("refresh_token", A.Null)]))
                    other -> assertFailure ("意外的刷新令牌：" <> show other)
              )
            ]
        rotated <- xaiRefresh fake "old-refresh"
        preserved <- xaiRefresh fake "keep-refresh"
        (oaAccess rotated, oaRefresh rotated) @?= ("new-access", "new-refresh")
        (oaAccess preserved, oaRefresh preserved) @?= ("newer-access", "keep-refresh")
        oauthName (xaiOAuthWith (fakeRuntime fake)) @?= "xAI (Grok/X subscription)"
        oauthToAuth (xaiOAuthWith (fakeRuntime fake)) preserved >>= (@?= emptyModelAuth {authApiKey = Just "newer-access"})
    , testCase "没有 expires_in 时按一小时计" $ do
        fake <- newFake july9 [] (\_ -> pure (jsonReply 200 (xaiTokenJson [("expires_in", A.Null)])))
        credential <- xaiRefresh fake "old-refresh"
        oaExpires credential @?= july9 + 3_600_000 - 300_000
    , testCase "令牌响应缺字段时拒绝" $ do
        fake <- newFake july9 [] (\_ -> pure (jsonReply 200 (xaiTokenJson [("access_token", A.Null)])))
        expectExactFailure "xAI OAuth 响应中的 access_token 字段无效" (xaiRefresh fake "old-refresh")
    , testCase "刷新失败时带出上游的错误码与描述" $ do
        fake <- newFake july9 [] (\_ -> pure (jsonReply 400 (A.object ["error" A..= ("invalid_grant" :: Text), "error_description" A..= ("refresh token revoked" :: Text)])))
        expectExactFailure "xAI OAuth 令牌刷新失败（HTTP 400）：invalid_grant: refresh token revoked" (xaiRefresh fake "old-refresh")
    ]
