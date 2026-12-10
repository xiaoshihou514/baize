-- OpenAI 与 Azure 的 Responses 适配器共用的请求层：代替上游用的 openai SDK 直接发 HTTP。
--
-- 这里复刻 SDK 对外可见的行为：请求的网址拼接、只覆盖等待响应头阶段的超时、流里带 error
-- 字段的事件变成错误、以及错误消息的写法（适配器的错误消息由 SDK 的消息与上游的
-- formatProviderError 拼成，溢出与重试判定的正则依赖它们）。
module Baize.Api.OpenAIResponses.Client
  ( -- * 请求
    sdkUrl
  , sdkHeaders
  , openSdkStream
  , withHeaderTimeout
    -- * 响应
  , SdkStreamError (..)
  , sdkEventSource
    -- * 错误
  , formatSdkError
  , rethrowWithMessage
  ) where

import Baize.Abort
import Baize.Errors (ProviderFailure (..), failWith)
import Baize.EventStream (errorMessageOf)
import Baize.ErrorBody (maxProviderErrorBodyChars, truncateErrorText)
import Baize.Fetch (HttpResponse (..))
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (openStreaming)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json (JsonValue, jsonLookup, jsonValueObject)
import Baize.Options
import Baize.ProviderRetry (RetryConfig (..), retryProviderRequest)
import Baize.Sse (ServerSentEvent (..), sseEventsOf)
import Baize.Types (IsModel)
import Baize.Validation.JsText (jsonStringify)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Exception
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.HTTP.Client as H

-- 请求

-- | SDK 的网址拼接：基础网址与路径之间恰好一个斜杠。给出查询参数时它们替换网址原有的查询部分
-- （SDK 用 url.search 赋值，所以基础网址里的查询连同被接在它后面的路径一起被替换掉）。
sdkUrl :: Text -> Text -> [(Text, Text)] -> Text
sdkUrl baseUrl path query =
  case query of
    [] -> joined
    _ -> T.takeWhile (/= '?') joined <> "?" <> T.intercalate "&" [key <> "=" <> value | (key, value) <- query]
  where
    joined
      | "/" `T.isSuffixOf` baseUrl && "/" `T.isPrefixOf` path = baseUrl <> T.drop 1 path
      | otherwise = baseUrl <> path

-- | 合并请求头：后面的来源优先，值为 Nothing 的项删除同名项。SDK 把名字规范成小写。
sdkHeaders :: [Maybe ProviderHeaders] -> [(Text, Text)]
sdkHeaders sources = [(T.toLower name, value) | (name, value) <- fromMaybe [] (providerHeadersToRecord sources)]

-- | 发出流式请求：超时只覆盖等待响应头的阶段，失败按 SDK 的规则重试（默认不重试）。
-- 每次 HTTP 响应（包括失败的尝试）都交给 onResponse。
openSdkStream :: IsModel m => m -> ProviderRequestOptions -> Text -> [(Text, Text)] -> JsonValue -> IO HttpResponse
openSdkStream model options url headers payload =
  retryProviderRequest
    RetryConfig
      { retryMaxRetries = fromMaybe 0 (prMaxRetries options)
      , retryMaxDelayMs = prMaxRetryDelayMs options
      , retrySignal = signal
      , retryNoRetryStatuses = []
      , -- openStreaming 已经把每次响应交给了 onResponse。
        retryOnErrorResponse = \_ -> pure ()
      }
    ( withHeaderTimeout signal (prTimeoutMs options) $ \requestSignal ->
        openStreaming "openai-responses" model options requestSignal "POST" url headers body
    )
  where
    signal = fromMaybe neverAborts (prSignal options)
    body = BL.toStrict (A.encode payload)

-- | 在给定的毫秒内等到响应头，超时时请求以『TimedOut』失败。调用方的取消信号在读取响应体时
-- 仍然有效。没有超时或超时不是正数时直接用调用方的信号。
withHeaderTimeout :: AbortSignal -> Maybe Int -> (AbortSignal -> IO HttpResponse) -> IO HttpResponse
withHeaderTimeout caller timeoutMs action = case timeoutMs of
  Just milliseconds | milliseconds > 0 -> do
    controller <- newAbortController
    unlink <- onAbort caller (controllerAbortWith controller)
    timer <- async $ do
      threadDelay (milliseconds * 1000)
      controllerAbortWith controller (toException (TimedOut milliseconds))
    response <- action (controllerSignal controller) `onException` (cancel timer >> unlink)
    cancel timer
    pure response {responseClose = responseClose response >> unlink}
  _ -> action caller

-- 响应

-- | 流里的事件带着 error 字段：SDK 把它变成没有状态码的 API 错误。
newtype SdkStreamError = SdkStreamError Text
  deriving (Show)

instance Exception SdkStreamError where
  displayException (SdkStreamError message) = T.unpack message

-- | 按 SDK 的规则读取 SSE 事件：[DONE] 之后的事件被忽略，thread.* 事件被跳过，带 error 字段的
-- 事件变成『SdkStreamError』。返回的动作每次给出下一个事件，响应体结束后给出 Nothing。
sdkEventSource :: HttpResponse -> IO (IO (Maybe JsonValue))
sdkEventSource response = do
  next <- sseEventsOf response
  done <- newIORef False
  let loop =
        next >>= \case
          Nothing -> pure Nothing
          Just event -> do
            finished <- readIORef done
            let payload = sseData event
            if
              | finished -> loop
              | "[DONE]" `T.isPrefixOf` payload -> writeIORef done True >> loop
              | maybe False ("thread." `T.isPrefixOf`) (sseEvent event) -> loop
              | T.null (T.strip payload) -> loop
              | otherwise -> case A.eitherDecodeStrict (TE.encodeUtf8 payload) of
                  Left err -> failWith ("Could not parse SSE event data: " <> T.pack err)
                  Right value
                    | Just err <- jsonValueObject value >>= jsonLookup "error"
                    , truthy err ->
                        throwIO (SdkStreamError (sdkMessage Nothing (Just err) Nothing))
                    | otherwise -> pure (Just value)
  pure loop

-- 错误

-- JavaScript 的真值。
truthy :: JsonValue -> Bool
truthy = \case
  A.Null -> False
  A.Bool b -> b
  A.String s -> not (T.null s)
  A.Number n -> n /= 0
  _ -> True

-- SDK 的 APIError.makeMessage：状态、错误体里的 message（或整个错误体）、或响应体原文。
sdkMessage :: Maybe Int -> Maybe JsonValue -> Maybe Text -> Text
sdkMessage status err fallback =
  case (status, msg) of
    (Just code, Just text) -> T.pack (show code) <> " " <> text
    (Just code, Nothing) -> T.pack (show code) <> " status code (no body)"
    (Nothing, Just text) -> text
    (Nothing, Nothing) -> "(no status code or body)"
  where
    msg = nonEmpty $ case err of
      Just value
        | Just message <- jsonValueObject value >>= jsonLookup "message"
        , truthy message ->
            case message of
              A.String text -> text
              other -> jsonStringify other
        | truthy value -> jsonStringify value
      _ -> fromMaybe "" fallback
    nonEmpty text = if T.null text then Nothing else Just text

-- | 把异常格式化成适配器的错误消息：SDK 的错误消息经过上游的 normalizeProviderError 与
-- formatProviderError。带前缀且有状态码时形如 "<前缀> (<状态>): <错误体或消息>"。
formatSdkError :: Maybe Text -> SomeException -> Text
formatSdkError prefix e
  | Just statusError <- fromException e = formatStatusError statusError
  | Just (SdkStreamError message) <- fromException e = message
  | Just TimedOut {} <- fromException e = "Request timed out."
  | Just (connectionError :: H.HttpException) <- fromException e =
      "Connection error.: " <> T.strip (T.pack (displayException connectionError))
  | otherwise = errorMessageOf e
  where
    formatStatusError statusError =
      let status = httpErrorStatus statusError
          statusText = T.pack (show status)
          rawBody = httpErrorBody statusError
          parsed = either (const Nothing) Just (A.eitherDecodeStrict (TE.encodeUtf8 rawBody)) :: Maybe JsonValue
          inner = parsed >>= jsonValueObject >>= jsonLookup "error"
          -- 能解析成 JSON 时 SDK 不保留原文。
          fallback = maybe (Just rawBody) (const Nothing) parsed
          message = sdkMessage (Just status) inner fallback
          body = case inner of
            Just (A.Object object)
              | not (KeyMap.null object) ->
                  let text = T.strip (jsonStringify (A.Object object))
                   in if T.null text then Nothing else Just (truncateErrorText text maxProviderErrorBodyChars)
            _ -> Nothing
          carriesBody = maybe True (`T.isInfixOf` message) body
       in case (prefix, body) of
            (Just label, Just shown) | not carriesBody -> label <> " (" <> statusText <> "): " <> shown
            (Just label, _) -> label <> " (" <> statusText <> "): " <> message
            (Nothing, Just shown) | not carriesBody -> statusText <> ": " <> shown
            (Nothing, _) -> message

-- | 运行一个动作，把它抛出的异常换成消息由『format』给出的『ProviderFailure』。取消原样抛出。
rethrowWithMessage :: (SomeException -> Text) -> IO a -> IO a
rethrowWithMessage format action =
  action `catch` \e -> case fromException e of
    Just (aborted :: Aborted) -> throwIO aborted
    Nothing -> throwIO (ProviderFailure (format e))
