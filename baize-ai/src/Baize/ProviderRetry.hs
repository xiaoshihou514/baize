-- 提供商请求的客户端重试，对应上游 utils/provider-retry.ts。
--
-- 上游复刻了 OpenAI 与 Anthropic SDK 的重试策略，只是让退避的睡眠能被取消。这里的规则相同：
-- 408、409、429 与 5xx 重试，x-should-retry 响应头优先；服务端要求的延迟（retry-after-ms、
-- retry-after）超过上限时立即失败，并在消息里说明要求的延迟，让上层的重试逻辑处理。
module Baize.ProviderRetry
  ( RetryConfig (..)
  , defaultRetryConfig
  , retryProviderRequest
  , isRetryableStatus
  , RetryDelayTooLong (..)
  ) where

import Baize.Abort
import Baize.Http.Status (HttpStatusError (..))
import Baize.Types (ProviderResponse (..))
import Control.Exception
import qualified Data.Text as T
import Data.Text (Text)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Network.HTTP.Client as H
import System.Random (randomRIO)
import Text.Read (readMaybe)

-- | 重试设置。
data RetryConfig = RetryConfig
  { retryMaxRetries :: !Int
  -- ^ 最多重试几次；初次请求不算。
  , retryMaxDelayMs :: Maybe Int
  -- ^ 服务端要求的延迟的上限，默认 60000；0 表示不设限。
  , retrySignal :: !AbortSignal
  , retryNoRetryStatuses :: [Int]
  -- ^ 默认策略会重试、但这里要立即失败的状态码。
  , retryOnErrorResponse :: ProviderResponse -> IO ()
  -- ^ 每次以 HTTP 状态失败的尝试在重试决定之前调用。
  }

-- | 不重试的设置。
defaultRetryConfig :: RetryConfig
defaultRetryConfig =
  RetryConfig
    { retryMaxRetries = 0
    , retryMaxDelayMs = Nothing
    , retrySignal = neverAborts
    , retryNoRetryStatuses = []
    , retryOnErrorResponse = \_ -> pure ()
    }

defaultMaxRetryDelayMs :: Int
defaultMaxRetryDelayMs = 60000

-- | 服务端要求的重试延迟超过了上限。
data RetryDelayTooLong = RetryDelayTooLong
  { requestedDelayMs :: !Int
  , allowedDelayMs :: !Int
  , providerMessage :: !Text
  }
  deriving (Show)

instance Exception RetryDelayTooLong where
  displayException e =
    "Server requested "
      <> show (ceilingSeconds (requestedDelayMs e))
      <> "s retry delay (max: "
      <> show (ceilingSeconds (allowedDelayMs e))
      <> "s). "
      <> T.unpack (providerMessage e)
    where
      ceilingSeconds :: Int -> Int
      ceilingSeconds ms = (ms + 999) `div` 1000

-- | 一个状态码按默认策略是否该重试。
isRetryableStatus :: Int -> Bool
isRetryableStatus status = status `elem` [408, 409, 429] || status >= 500

-- 一次失败是否该重试；该重试时给出可选的服务端延迟来源（响应头）。
-- 返回 Nothing 表示不重试。
classify :: SomeException -> Maybe [(Text, Text)]
classify e
  | Just Aborted {} <- fromException e = Nothing
  | Just statusError <- fromException e =
      let headers = httpErrorHeaders statusError
       in case lookup "x-should-retry" headers of
            Just "true" -> Just headers
            Just "false" -> Nothing
            _ | isRetryableStatus (httpErrorStatus statusError) -> Just headers
            _ -> Nothing
  -- 超时与连接失败没有状态码，SDK 把它们当作可重试的连接错误。
  | Just TimedOut {} <- fromException e = Just []
  | Just (_ :: H.HttpException) <- fromException e = Just []
  | otherwise = Nothing

-- | 运行一个请求，失败时按规则重试。退避的睡眠能被取消；取消时抛出取消，而不是最后一次的错误。
retryProviderRequest :: RetryConfig -> IO a -> IO a
retryProviderRequest config request = go (retryMaxRetries config)
  where
    go retriesRemaining = do
      result <- try request
      case result of
        Right value -> pure value
        Left e -> do
          aborted <- isAborted (retrySignal config)
          if aborted then throwIO (Aborted Nothing) else pure ()
          case fromException e of
            Just statusError ->
              retryOnErrorResponse
                config
                ProviderResponse {responseStatus = httpErrorStatus statusError, responseHeaders = httpErrorHeaders statusError}
            Nothing -> pure ()
          let noRetry = case fromException e of
                Just statusError -> httpErrorStatus statusError `elem` retryNoRetryStatuses config
                Nothing -> False
          case classify e of
            Just headers | retriesRemaining > 0, not noRetry -> do
              let retryIndex = retryMaxRetries config - retriesRemaining
              delay <- retryDelay headers retryIndex (T.pack (displayException e))
              sleepAbort (retrySignal config) delay
              go (retriesRemaining - 1)
            _ -> throwIO e
    retryDelay headers retryIndex message = do
      serverDelay <- serverRequestedDelay headers
      case serverDelay of
        Just delay -> validate delay message
        Nothing -> do
          -- 指数退避，上限 8 秒，带至多 25% 的随机抖动。
          let base = min (0.5 * 2 ^^ retryIndex) 8 * 1000 :: Double
          jitter <- randomRIO (0, 0.25)
          pure (round (base * (1 - jitter)))
    validate delay message =
      let allowed = maybe defaultMaxRetryDelayMs id (retryMaxDelayMs config)
       in if allowed > 0 && delay > allowed
            then throwIO RetryDelayTooLong {requestedDelayMs = delay, allowedDelayMs = allowed, providerMessage = message}
            else pure delay

-- 服务端要求的延迟（毫秒）：retry-after-ms 优先，其次 retry-after（秒数或 HTTP 日期）。
serverRequestedDelay :: [(Text, Text)] -> IO (Maybe Int)
serverRequestedDelay headers
  | Just value <- lookup "retry-after-ms" headers
  , Just (ms :: Double) <- readNumber value =
      pure (Just (round ms))
  | Just value <- lookup "retry-after" headers =
      case readNumber value of
        Just (seconds :: Double) -> pure (Just (round (seconds * 1000)))
        Nothing -> case parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S %Z" (T.unpack value) of
          Just date -> do
            now <- getPOSIXTime
            pure (Just (round ((utcTimeToPOSIXSeconds date - now) * 1000)))
          Nothing -> pure Nothing
  | otherwise = pure Nothing
  where
    readNumber value = readMaybe (T.unpack (T.strip value)) <|> readMaybe ("0" <> T.unpack (T.strip value))
    a <|> b = case a of
      Just x -> Just x
      Nothing -> b
