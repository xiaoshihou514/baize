{-# LANGUAGE DataKinds #-}

-- 各 API 适配器共用的骨架。
--
-- 每个上游适配器都重复同一段流程：建流、组装请求头、经过 onPayload 钩子、发请求并报告
-- onResponse、逐个读取提供商事件并交给 onProviderStreamEvent、把它们归一化成白泽的事件；
-- 出错时根据取消信号决定 aborted 或 error，把消息写进回复。这里把这段流程写一次。
module Baize.Adapter
  ( -- * 运行
    AdapterContext (..)
  , runAdapter
  , requireApiKey
    -- * 请求
  , buildHeaders
  , applyPayloadHook
  , postStreaming
  , observeProviderEvent
    -- * SSE
  , forEachSse
  , forEachSseJson
    -- * 公共
  , resolveCacheRetention
  , trimTrailingSlashes
  , appendPath
  ) where

import Baize.Abort
import Baize.ErrorBody (formatProviderError)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Fetch (HttpResponse)
import Baize.Headers (providerHeadersToRecord)
import Baize.Http (openStreaming)
import Baize.Identity (ClientIdentityTarget (..), getIdentityHeaders)
import Baize.Json (JsonValue, parseJsonWithRepair)
import Baize.ModelSchema (CacheRetention (..))
import Baize.Options
import Baize.ProviderEnv (getProviderEnvValue)
import Baize.Sse
import Baize.Types
import Control.Exception
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T

-- | 一次适配器调用的上下文。
data AdapterContext = AdapterContext
  { adapterModel :: AnyModel
  -- ^ 交给回调的模型。
  , adapterProvider :: !Text
  , adapterBaseUrl :: !Text
  , adapterModelHeaders :: [(Text, Text)]
  , adapterOptions :: ProviderRequestOptions
  , adapterSignal :: !AbortSignal
  -- ^ 调用方的取消信号；没有时永不触发。
  , adapterErrorPrefix :: Maybe Text
  -- ^ HTTP 错误消息的前缀，例如 "Mistral API error"。没有时消息形如 "<状态> <响应体>"。
  }

-- | 在后台运行一个适配器的生产者，返回它的流。
--
-- 生产者抛出的异常结束流：信号已触发时停止原因为 aborted，否则为 error，异常的展示文本
-- （HTTP 错误按『adapterErrorPrefix』格式化）写进回复的 errorMessage。
runAdapter :: IsModel m => m -> ProviderRequestOptions -> Maybe Text -> (AdapterContext -> Sink 'Pending -> IO ()) -> IO (EventStream 'Pending)
runAdapter model options errorPrefix produce = do
  let context =
        AdapterContext
          { adapterModel = toAnyModel model
          , adapterProvider = modelInfoProvider model
          , adapterBaseUrl = modelInfoBaseUrl model
          , adapterModelHeaders = modelInfoHeaders model
          , adapterOptions = options
          , adapterSignal = maybe neverAborts id (prSignal options)
          , adapterErrorPrefix = errorPrefix
          }
  streamWith (modelInfoApi model) (modelInfoProvider model) (modelInfoId model) $ \sink ->
    produce context sink `catch` \(e :: SomeException) -> do
      aborted <- isAborted (adapterSignal context)
      let reason = if aborted then ErrorAborted else ErrorError
          message = case fromException e of
            Just Aborted {} -> "Request was aborted"
            _ -> formatProviderError errorPrefix e
      adjustSinkMessage sink (\m -> m {amErrorMessage = Just message})
      emitError sink reason

-- | 选项里的 API 密钥；没有时抛出与上游相同的错误。
requireApiKey :: AdapterContext -> IO Text
requireApiKey context = case prApiKey (adapterOptions context) of
  Just key | not (T.null key) -> pure key
  _ -> failWith ("No API key for provider: " <> adapterProvider context)

-- | 组装请求头，优先级从低到高：身份请求头、适配器的默认请求头、模型的请求头、请求选项的请求头。
-- 名字不区分大小写；请求选项里值为 Nothing 的项删除下层的同名请求头。
buildHeaders :: AdapterContext -> [(Text, Text)] -> [(Text, Text)]
buildHeaders context defaults =
  maybe [] id $
    providerHeadersToRecord
      [ Just (fromPairs (getIdentityHeaders (ClientIdentityTarget (adapterProvider context) (adapterBaseUrl context)) (prIdentity (adapterOptions context))))
      , Just (fromPairs defaults)
      , Just (fromPairs (adapterModelHeaders context))
      , prHeaders (adapterOptions context)
      ]
  where
    fromPairs pairs = ProviderHeaders [(name, Just value) | (name, value) <- pairs]

-- | 让调用方检查或替换请求体。
applyPayloadHook :: AdapterContext -> JsonValue -> IO JsonValue
applyPayloadHook context payload = case prOnPayload (adapterOptions context) of
  Nothing -> pure payload
  Just hook -> maybe payload id <$> hook payload (adapterModel context)

-- | 以 POST 发出 JSON 请求体，返回响应头已到达的响应；非 2xx 时抛出『HttpStatusError』。
postStreaming :: AdapterContext -> Text -> Text -> [(Text, Text)] -> JsonValue -> IO HttpResponse
postStreaming context label url headers payload =
  openStreaming label (adapterModel context) (adapterOptions context) (adapterSignal context) "POST" url headers (BL.toStrict (A.encode payload))

-- | 把一个解析出的提供商事件交给调用方的观察者（如果有）。
observeProviderEvent :: StreamOptions ext -> AnyModel -> JsonValue -> IO ()
observeProviderEvent options model event = case streamOnProviderStreamEvent options of
  Nothing -> pure ()
  Just observer -> observer event model

-- | 逐个处理响应体里的 SSE 事件，直到响应体结束或回调返回 False。
forEachSse :: HttpResponse -> (ServerSentEvent -> IO Bool) -> IO ()
forEachSse response handler = do
  next <- sseEventsOf response
  let loop =
        next >>= \case
          Nothing -> pure ()
          Just event -> do
            continue <- handler event
            if continue then loop else pure ()
  loop

-- | 逐个处理 data 为 JSON 的 SSE 事件。空 data 与 "[DONE]" 被跳过；不合法的 JSON 抛出带原文的错误。
-- 回调收到事件名与解析后的值，返回 False 时停止。
forEachSseJson :: HttpResponse -> (Maybe Text -> JsonValue -> IO Bool) -> IO ()
forEachSseJson response handler = forEachSse response $ \event -> do
  let payload = T.strip (sseData event)
  if T.null payload || payload == "[DONE]"
    then pure True
    else case parseJsonWithRepair payload of
      Right value -> handler (sseEvent event) value
      Left err ->
        failWith ("Could not parse SSE event " <> maybe "message" id (sseEvent event) <> ": " <> T.pack err <> "; data=" <> sseData event)

-- | 缓存保留偏好：请求的设置优先；否则 PI_CACHE_RETENTION=long 表示 long；否则用给定的默认值。
resolveCacheRetention :: Maybe CacheRetention -> Maybe ProviderEnv -> Maybe CacheRetention -> IO (Maybe CacheRetention)
resolveCacheRetention requested env fallback = case requested of
  Just retention -> pure (Just retention)
  Nothing -> do
    value <- getProviderEnvValue "PI_CACHE_RETENTION" env
    pure (if value == Just "long" then Just CacheLong else fallback)

-- | 去掉末尾的斜杠。
trimTrailingSlashes :: Text -> Text
trimTrailingSlashes = T.dropWhileEnd (== '/')

-- | 在基础网址后接一段路径，中间恰好一个斜杠。
appendPath :: Text -> Text -> Text
appendPath base path = trimTrailingSlashes base <> "/" <> T.dropWhile (== '/') path
