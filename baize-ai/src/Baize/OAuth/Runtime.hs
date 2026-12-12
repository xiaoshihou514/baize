-- OAuth 流程的运行环境与 HTTP 辅助。
--
-- 上游的流程直接调用全局的 fetch、Date.now、setTimeout 与 process.env，测试再替换这些全局量。
-- 这里把它们收进『OAuthRuntime』：各提供商模块导出用默认环境的认证，同时导出接受环境的构造函数，
-- 测试用假的传输、可控的时钟与环境变量。
module Baize.OAuth.Runtime
  ( OAuthRuntime (..)
  , defaultOAuthRuntime
  , runtimeEnvValue
  , OAuthResponse (..)
  , responseOk
  , responseText
  , responseJsonObject
  , responseHeaderValue
  , presentText
  , stringField
  , nonEmptyStringField
  , numberField
  , positiveNumberField
  , oauthRequest
  , oauthGet
  , oauthPostForm
  , oauthPostJson
  , withRequestTimeout
  , orderedJson
  , loginCancelledMessage
  , loginCancelled
  , cancelledOnAbort
  ) where

import Baize.Abort
import Baize.Errors (failWith)
import Baize.Fetch
import Baize.Http (defaultFetch, readBody)
import Baize.Json (JsonObject, JsonValue, jsonDouble, jsonLookup, jsonText, jsonValueObject)
import Baize.OAuth.Url (formEncode)
import Baize.ProviderEnv (lookupProcessEnv)
import Control.Exception (SomeAsyncException, SomeException, catch, fromException, throwIO)
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock.POSIX (getPOSIXTime)

-- | 流程依赖的外部环境。
data OAuthRuntime = OAuthRuntime
  { runtimeFetch :: Fetch
  -- ^ HTTP 传输。
  , runtimeNow :: IO Int
  -- ^ 当前时间，Unix 毫秒。
  , runtimeSleep :: AbortSignal -> Int -> IO ()
  -- ^ 睡给定的毫秒；信号触发时提前结束并抛出信号的原因。
  , runtimeEnv :: Text -> IO (Maybe Text)
  -- ^ 环境变量；空串视为未设置。
  }

-- | 真实的环境：默认传输、系统时钟、进程环境变量。
defaultOAuthRuntime :: OAuthRuntime
defaultOAuthRuntime =
  OAuthRuntime
    { runtimeFetch = defaultFetch
    , runtimeNow = floor . (* 1000) <$> getPOSIXTime
    , runtimeSleep = sleepAbort
    , runtimeEnv = lookupProcessEnv
    }

-- | 环境变量，空串视为未设置。对应上游的 getProviderEnvValue(name)。
runtimeEnvValue :: OAuthRuntime -> Text -> IO (Maybe Text)
runtimeEnvValue runtime name =
  runtimeEnv runtime name >>= \case
    Just value | not (T.null value) -> pure (Just value)
    _ -> pure Nothing

-- | 读完响应体的一次响应。
data OAuthResponse = OAuthResponse
  { oauthStatus :: !Int
  , oauthStatusText :: !Text
  , oauthHeaders :: ![(Text, Text)]
  -- ^ 响应头，名字为小写。
  , oauthBody :: !B.ByteString
  }

-- | 状态码是否为 2xx，对应 `response.ok`。
responseOk :: OAuthResponse -> Bool
responseOk response = oauthStatus response >= 200 && oauthStatus response < 300

-- | 响应体按 UTF-8 宽松解码，对应 `response.text()`。
responseText :: OAuthResponse -> Text
responseText = TE.decodeUtf8With lenientDecode . oauthBody

-- | 响应体是 JSON 对象时返回它；不是 JSON 或不是对象时为 Nothing。
responseJsonObject :: OAuthResponse -> Maybe JsonObject
responseJsonObject response = A.decodeStrict (oauthBody response) >>= jsonValueObject

-- | 响应头（名字不区分大小写）。
responseHeaderValue :: Text -> OAuthResponse -> Maybe Text
responseHeaderValue name = lookup (T.toLower name) . oauthHeaders

-- | 非空的文本，对应 JavaScript 里字符串的真值判断。
presentText :: Maybe Text -> Maybe Text
presentText = \case
  Just text | not (T.null text) -> Just text
  _ -> Nothing

-- | 字符串字段。
stringField :: Text -> JsonObject -> Maybe Text
stringField name object = jsonLookup name object >>= jsonText

-- | 非空的字符串字段。
nonEmptyStringField :: Text -> JsonObject -> Maybe Text
nonEmptyStringField name = presentText . stringField name

-- | 数字字段。
numberField :: Text -> JsonObject -> Maybe Double
numberField name object = jsonLookup name object >>= jsonDouble

-- | 有限的正数字段。
positiveNumberField :: Text -> JsonObject -> Maybe Double
positiveNumberField name object = numberField name object >>= \value -> if value > 0 && not (isInfinite value) then Just value else Nothing

-- | 发出一个请求并读完响应体。状态码由调用方判断。
oauthRequest :: OAuthRuntime -> AbortSignal -> Text -> Text -> [(Text, Text)] -> B.ByteString -> IO OAuthResponse
oauthRequest runtime signal method url headers body = do
  response <-
    runFetch
      (runtimeFetch runtime)
      HttpRequest {requestMethod = method, requestUrl = url, requestHeaders = headers, requestBody = body, requestSignal = signal}
  bytes <- readBody response
  pure
    OAuthResponse
      { oauthStatus = responseStatusCode response
      , oauthStatusText = responseStatusText response
      , oauthHeaders = responseHeaderList response
      , oauthBody = bytes
      }

-- | GET 请求。
oauthGet :: OAuthRuntime -> AbortSignal -> Text -> [(Text, Text)] -> IO OAuthResponse
oauthGet runtime signal url headers = oauthRequest runtime signal "GET" url headers B.empty

-- | 以 application/x-www-form-urlencoded 发出的 POST。请求头由调用方给全，包括 Content-Type。
oauthPostForm :: OAuthRuntime -> AbortSignal -> Text -> [(Text, Text)] -> [(Text, Text)] -> IO OAuthResponse
oauthPostForm runtime signal url headers fields =
  oauthRequest runtime signal "POST" url headers (TE.encodeUtf8 (formEncode fields))

-- | 以 JSON 发出的 POST，字段按给定的顺序序列化。请求头由调用方给全。
oauthPostJson :: OAuthRuntime -> AbortSignal -> Text -> [(Text, Text)] -> [(Text, JsonValue)] -> IO OAuthResponse
oauthPostJson runtime signal url headers fields =
  oauthRequest runtime signal "POST" url headers (orderedJson fields)

-- | 按给定顺序序列化的 JSON 对象，对应 `JSON.stringify` 对字面量对象的输出。
orderedJson :: [(Text, JsonValue)] -> B.ByteString
orderedJson fields =
  B.concat
    [ "{"
    , B.intercalate "," [BL.toStrict (A.encode name) <> ":" <> BL.toStrict (A.encode value) | (name, value) <- fields]
    , "}"
    ]

-- | 在调用方的信号与给定毫秒的超时之下运行，对应 `AbortSignal.any([signal, AbortSignal.timeout(ms)])`。
withRequestTimeout :: Int -> AbortSignal -> (AbortSignal -> IO a) -> IO a
withRequestTimeout milliseconds signal action =
  withTimeoutSignal milliseconds $ \timeout -> withAnyOfSignals [signal, timeout] action

-- | 各登录流程共用的取消消息。
loginCancelledMessage :: Text
loginCancelledMessage = "登录已取消"

-- | 登录被取消时抛出的失败。
loginCancelled :: IO a
loginCancelled = failWith loginCancelledMessage

-- | 运行一个操作；它失败时信号已经触发，则改报登录已取消。
cancelledOnAbort :: AbortSignal -> IO a -> IO a
cancelledOnAbort signal action =
  action `catch` \(e :: SomeException) -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> do
      aborted <- isAborted signal
      if aborted then loginCancelled else throwIO e
