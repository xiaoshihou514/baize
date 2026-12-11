-- HTTP 传输：默认的『Fetch』实现与提供商请求共用的辅助。
--
-- 对应上游里 globalThis.fetch 的用法与 api/json-request.ts。取消信号贯穿连接、等待响应头与
-- 读取响应体三个阶段：信号触发时正在进行的那一步被中断，连接被释放，调用方得到信号的原因。
module Baize.Http
  ( defaultFetch
  , fetchWithManager
  , fetchFor
  , HttpStatusError (..)
  , readBody
  , readBodyText
  , responseHeader
  , requestJson
  , openStreaming
  , postJsonRequest
  , PostJsonOptions (..)
  , withRequestSignal
  ) where

import Baize.Abort
import Baize.Fetch
import Baize.Headers (providerHeadersToRecord)
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json (JsonValue)
import Baize.Options
import Baize.Http.Status (HttpStatusError (..))
import Baize.ProviderRetry (RetryConfig (..), retryProviderRequest)
import Baize.Errors (failWith)
import Baize.Types (IsModel (..))
import Control.Exception
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Network.HTTP.Client as H
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types as HT
import System.IO.Unsafe (unsafePerformIO)

-- 进程共用的连接管理器，对应浏览器与 Node 里全局的 fetch。代理取自 HTTP_PROXY/HTTPS_PROXY 环境变量。
globalManager :: H.Manager
globalManager =
  unsafePerformIO $
    H.newManager
      (H.managerSetProxy (H.proxyEnvironment Nothing) TLS.tlsManagerSettings)
        { H.managerResponseTimeout = H.responseTimeoutNone
        }
{-# NOINLINE globalManager #-}

-- | 默认的传输：进程共用的连接管理器。
defaultFetch :: Fetch
defaultFetch = fetchWithManager globalManager

-- | 用调用方的连接管理器构造传输；请求、取消和响应体仍按默认传输的方式处理。
fetchWithManager :: H.Manager -> Fetch
fetchWithManager manager = Fetch (fetchWith manager)

-- | 选项里给了传输就用它，否则用默认传输。
fetchFor :: ProviderRequestOptions -> Fetch
fetchFor options = maybe defaultFetch id (prFetch options)

fetchWith :: H.Manager -> HttpRequest -> IO HttpResponse
fetchWith manager request = do
  initial <- H.parseRequest (T.unpack (requestUrl request))
  let httpRequest =
        initial
          { H.method = TE.encodeUtf8 (requestMethod request)
          , H.requestHeaders = [(CI.mk (TE.encodeUtf8 name), TE.encodeUtf8 value) | (name, value) <- requestHeaders request]
          , H.requestBody = H.RequestBodyBS (requestBody request)
          , -- 状态码由调用方判断，不让 http-client 把非 2xx 变成异常。
            H.checkResponse = \_ _ -> pure ()
          , H.redirectCount = 10
          }
      signal = requestSignal request
  response <- raceAbort signal (H.responseOpen httpRequest manager)
  closed <- newIORef False
  let close = do
        already <- atomicModifyIORef' closed (True,)
        if already then pure () else H.responseClose response
  -- 信号在读取响应体期间触发时，关闭连接，让阻塞的读取立刻结束。
  unregister <- onAbort signal (const close)
  let status = H.responseStatus response
  pure
    HttpResponse
      { responseStatusCode = HT.statusCode status
      , responseStatusText = TE.decodeUtf8With lenientDecode (HT.statusMessage status)
      , responseHeaderList =
          [ (T.toLower (TE.decodeUtf8With lenientDecode (CI.original name)), TE.decodeUtf8With lenientDecode value)
          | (name, value) <- H.responseHeaders response
          ]
      , responseReadChunk = do
          throwIfAborted signal
          chunk <- H.brRead (H.responseBody response) `catch` \(e :: SomeException) -> do
            -- 连接因取消被关闭时，报告取消而不是底层的连接错误。
            throwIfAborted signal
            throwIO e
          throwIfAborted signal
          pure chunk
      , responseClose = unregister >> close
      }

-- | 读完响应体并释放连接。
readBody :: HttpResponse -> IO B.ByteString
readBody response = go [] `finally` responseClose response
  where
    go acc = do
      chunk <- responseReadChunk response
      if B.null chunk then pure (B.concat (reverse acc)) else go (chunk : acc)

-- | 读完响应体并按 UTF-8 宽松解码。
readBodyText :: HttpResponse -> IO Text
readBodyText response = TE.decodeUtf8With lenientDecode <$> readBody response

-- | 响应头（名字不区分大小写）。
responseHeader :: Text -> HttpResponse -> Maybe Text
responseHeader name response = lookup (T.toLower name) (responseHeaderList response)

-- | 在选项的取消信号与超时之下运行。超时触发时调用方得到 TimedOut。
withRequestSignal :: ProviderRequestOptions -> (AbortSignal -> IO a) -> IO a
withRequestSignal options action = do
  let callerSignal = maybe neverAborts id (prSignal options)
  case prTimeoutMs options of
    Nothing -> action callerSignal
    Just timeoutMs ->
      withTimeoutSignal timeoutMs $ \timeoutSig ->
        withAnyOfSignals [callerSignal, timeoutSig] action

-- | 发出一个请求，返回状态与响应头已到达的响应。非 2xx 时读完响应体并抛出『HttpStatusError』。
-- 『onResponse』在读响应体之前调用，所以响应体到不了的失败也能报告状态。
openStreaming ::
  IsModel m =>
  Text ->
  m ->
  ProviderRequestOptions ->
  AbortSignal ->
  Text ->
  Text ->
  [(Text, Text)] ->
  B.ByteString ->
  IO HttpResponse
openStreaming label model options signal method url headers body = do
  response <-
    runFetch
      (fetchFor options)
      HttpRequest {requestMethod = method, requestUrl = url, requestHeaders = headers, requestBody = body, requestSignal = signal}
  reportResponse model options response
  if responseStatusCode response >= 200 && responseStatusCode response < 300
    then pure response
    else do
      bodyText <- readBodyText response
      throwIO
        HttpStatusError
          { httpErrorLabel = label
          , httpErrorStatus = responseStatusCode response
          , httpErrorStatusText = responseStatusText response
          , httpErrorHeaders = responseHeaderList response
          , httpErrorBody = bodyText
          }

-- 把响应的状态与响应头交给调用方的 onResponse。
reportResponse :: IsModel m => m -> ProviderRequestOptions -> HttpResponse -> IO ()
reportResponse model options response = case prOnResponse options of
  Nothing -> pure ()
  Just callback ->
    callback
      ProviderResponse {responseStatus = responseStatusCode response, responseHeaders = responseHeaderList response}
      (toAnyModel model)

-- | 发出一个请求并把响应体解析成 JSON。
requestJson ::
  IsModel m =>
  Text ->
  m ->
  ProviderRequestOptions ->
  AbortSignal ->
  Text ->
  Text ->
  [(Text, Text)] ->
  B.ByteString ->
  IO JsonValue
requestJson label model options signal method url headers body = do
  response <- openStreaming label model options signal method url headers body
  bytes <- readBody response
  case A.eitherDecodeStrict bytes of
    Right value -> pure value
    Left err -> failWith (label <> " returned invalid JSON: " <> T.pack err)

-- | 『postJsonRequest』的附加设置。
data PostJsonOptions = PostJsonOptions
  { noRetryStatuses :: [Int]
  -- ^ 通常会重试、但这里要立即失败的状态码。
  , extraHeaders :: [(Text, Text)]
  -- ^ 认证与内容类型之外、请求头合并之前的默认请求头。
  }

-- | 以 Bearer 认证发出一个 JSON 请求：经过 onPayload/onResponse 钩子，每次尝试有独立的超时，
-- 失败按提供商重试规则重试。返回解析后的响应体；失败时抛出异常。
postJsonRequest ::
  IsModel m =>
  Text ->
  Text ->
  m ->
  JsonValue ->
  ProviderRequestOptions ->
  PostJsonOptions ->
  IO JsonValue
postJsonRequest label url model payload0 options extra = do
  apiKey <- case prApiKey options of
    Just key | not (T.null key) -> pure key
    _ -> failWith ("No API key for provider: " <> modelInfoProvider model)
  payload <- case prOnPayload options of
    Nothing -> pure payload0
    Just hook -> maybe payload0 id <$> hook payload0 (toAnyModel model)
  let headers =
        maybe [] id $
          providerHeadersToRecord
            [ Just (ProviderHeaders [(name, Just value) | (name, value) <- getIdentityHeaders (ClientIdentityTarget (modelInfoProvider model) (modelInfoBaseUrl model)) (prIdentity options)])
            , Just (ProviderHeaders ([(name, Just value) | (name, value) <- extraHeaders extra] ++ [("authorization", Just ("Bearer " <> apiKey)), ("content-type", Just "application/json")]))
            , Just (ProviderHeaders [(name, Just value) | (name, value) <- modelInfoHeaders model])
            , prHeaders options
            ]
      body = BL.toStrict (A.encode payload)
      callerSignal = maybe neverAborts id (prSignal options)
  retryProviderRequest
    RetryConfig
      { retryMaxRetries = maybe 2 id (prMaxRetries options)
      , retryMaxDelayMs = prMaxRetryDelayMs options
      , retrySignal = callerSignal
      , retryNoRetryStatuses = noRetryStatuses extra
      , retryOnErrorResponse = \_ -> pure ()
      }
    (withRequestSignal options (\signal -> requestJson label model options signal "POST" url headers body))
