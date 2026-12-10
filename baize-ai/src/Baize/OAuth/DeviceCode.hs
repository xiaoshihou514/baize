-- 设备码登录（RFC 8628）的轮询，对应上游 auth/oauth/device-code.ts。
module Baize.OAuth.DeviceCode
  ( DeviceCodePoll (..)
  , DeviceCodePollOptions (..)
  , defaultDeviceCodePollOptions
  , pollDeviceCodeFlow
  , abortableSleep
  ) where

import Baize.Abort (AbortSignal, isAborted)
import Baize.Errors (failWith)
import Baize.OAuth.Runtime (OAuthRuntime (..))
import Control.Exception (SomeException, catch, throwIO)
import Control.Monad (when)
import Data.Text (Text)

-- | 一次轮询的结果。
data DeviceCodePoll a
  = PollPending
  -- ^ 用户还没有完成授权。
  | PollSlowDown (Maybe Double)
  -- ^ 服务端要求放慢；可以带新的最小间隔（秒）。
  | PollFailed Text
  -- ^ 不可恢复的失败，消息原样抛出。
  | PollComplete a

-- | 轮询的设置。
data DeviceCodePollOptions a = DeviceCodePollOptions
  { pollIntervalSeconds :: Maybe Double
  -- ^ 服务端给的间隔；没有时按 RFC 8628 第 3.2 节用 5 秒。
  , pollExpiresInSeconds :: Maybe Double
  -- ^ 设备码的有效期；没有时不限。
  , pollWaitBeforeFirst :: Bool
  -- ^ 第一次轮询之前先等一个间隔。
  , pollOnce :: IO (DeviceCodePoll a)
  , pollSignal :: AbortSignal
  }

-- | 不等待、没有间隔与有效期的设置。
defaultDeviceCodePollOptions :: AbortSignal -> IO (DeviceCodePoll a) -> DeviceCodePollOptions a
defaultDeviceCodePollOptions signal poll =
  DeviceCodePollOptions
    { pollIntervalSeconds = Nothing
    , pollExpiresInSeconds = Nothing
    , pollWaitBeforeFirst = False
    , pollOnce = poll
    , pollSignal = signal
    }

cancelMessage :: Text
cancelMessage = "Login cancelled"

timeoutMessage :: Text
timeoutMessage = "Device flow timed out"

slowDownTimeoutMessage :: Text
slowDownTimeoutMessage =
  "Device flow timed out after one or more slow_down responses. This is often caused by clock drift in WSL or VM environments. Please sync or restart the VM clock and try again."

minimumIntervalMs :: Int
minimumIntervalMs = 1000

-- RFC 8628 第 3.2 节：服务端没给 interval 时客户端必须用 5 秒。
defaultPollIntervalSeconds :: Double
defaultPollIntervalSeconds = 5

-- RFC 8628 第 3.5 节：slow_down 表示间隔必须增加 5 秒。
slowDownIntervalIncrementMs :: Int
slowDownIntervalIncrementMs = 5000

-- | 睡给定的毫秒；信号触发时以给定的消息失败。
abortableSleep :: OAuthRuntime -> AbortSignal -> Int -> Text -> IO ()
abortableSleep runtime signal milliseconds message = do
  aborted <- isAborted signal
  when aborted (failWith message)
  runtimeSleep runtime signal milliseconds `catch` \(e :: SomeException) -> do
    abortedNow <- isAborted signal
    if abortedNow then failWith message else throwIO e

-- | 按间隔轮询，直到完成、失败、取消或设备码过期。
pollDeviceCodeFlow :: OAuthRuntime -> DeviceCodePollOptions a -> IO a
pollDeviceCodeFlow runtime options = do
  start <- runtimeNow runtime
  let deadline = (\seconds -> start + floor (seconds * 1000)) <$> pollExpiresInSeconds options
      initialInterval = max minimumIntervalMs (floor (maybe defaultPollIntervalSeconds id (pollIntervalSeconds options) * 1000))
      signal = pollSignal options
      remainingMs = do
        now <- runtimeNow runtime
        pure (subtract now <$> deadline)
      sleepWithin intervalMs = do
        remaining <- remainingMs
        let duration = maybe intervalMs (min intervalMs) remaining
        abortableSleep runtime signal duration cancelMessage
      loop intervalMs slowDowns = do
        remaining <- remainingMs
        if maybe False (<= 0) remaining
          then timedOut slowDowns
          else do
            aborted <- isAborted signal
            when aborted (failWith cancelMessage)
            pollOnce options >>= \case
              PollComplete value -> pure value
              PollFailed message -> failWith message
              PollPending -> next intervalMs slowDowns
              PollSlowDown serverInterval ->
                -- 服务端给了新间隔就用它（GitHub 在 interval 里报告新的最小值）；只信客户端
                -- 自己累加的值，在 WSL 或虚拟机的时钟漂移下可能一直轮询过早。否则按 RFC 8628 加 5 秒。
                let interval = case serverInterval of
                      Just seconds
                        | seconds > 0 && not (isInfinite seconds) && not (isNaN seconds) ->
                            max minimumIntervalMs (floor (seconds * 1000))
                      _ -> max minimumIntervalMs (intervalMs + slowDownIntervalIncrementMs)
                 in next interval (slowDowns + 1)
      next intervalMs slowDowns = do
        remaining <- remainingMs
        if maybe False (<= 0) remaining
          then timedOut slowDowns
          else do
            sleepWithin intervalMs
            loop intervalMs slowDowns
      timedOut :: Int -> IO b
      timedOut slowDowns = failWith (if slowDowns > 0 then slowDownTimeoutMessage else timeoutMessage)
  when (pollWaitBeforeFirst options) $ do
    remaining <- remainingMs
    case remaining of
      Just r | r <= 0 -> pure ()
      _ -> sleepWithin initialInterval
  loop initialInterval (0 :: Int)
