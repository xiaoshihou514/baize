-- 取消信号，对应上游的 AbortSignal / AbortController。
--
-- 一个信号一旦触发，原因就固定下来，之后的触发调用都被忽略。等待不用轮询：
-- 『waitAborted』阻塞在 STM 的 TVar 上，信号触发时被唤醒。
module Baize.Abort
  ( AbortSignal
  , AbortController (..)
  , Aborted (..)
  , newAbortController
  , neverAborts
  , abort
  , abortWith
  , throwIfAborted
  , isAborted
  , abortedReason
  , abortedReasonSTM
  , waitAborted
  , onAbort
  , anyOfSignals
  , withAnyOfSignals
  , timeoutSignal
  , withTimeoutSignal
  , TimedOut (..)
  , raceAbort
  , watchAbort
  , sleepAbort
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (async, race, waitCatch, waitEitherCatch, withAsync)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (void)
import System.IO.Unsafe (unsafePerformIO)

-- | 一次取消。原因可选：调用方主动取消时没有原因。
data Aborted = Aborted
  { abortedCause :: Maybe SomeException
  -- ^ 触发信号时给出的原因。
  }

instance Show Aborted where
  show (Aborted Nothing) = "Aborted"
  show (Aborted (Just e)) = "Aborted (" ++ displayException e ++ ")"

instance Exception Aborted where
  displayException (Aborted Nothing) = "The operation was aborted"
  displayException (Aborted (Just e)) = displayException e

-- | 超时信号的原因。
data TimedOut = TimedOut !Int
  -- ^ 超时的毫秒数。
  deriving (Show)

instance Exception TimedOut where
  displayException (TimedOut milliseconds) = "Timed out after " ++ show milliseconds ++ " ms"

-- 内部状态：是否已触发、下一个处理器编号，以及尚未通知的处理器。
data AbortState = AbortState
  { asReason :: Maybe SomeException
  , asNextId :: Int
  , asHandlers :: [AbortHandler]
  }

-- 处理器带编号，注销时按编号移除。
data AbortHandler = AbortHandler
  { ahId :: Int
  , ahAction :: SomeException -> IO ()
  }

-- | 取消信号。由『newAbortController』、『anyOfSignals』或『timeoutSignal』产生。
newtype AbortSignal = AbortSignal (TVar AbortState)
  deriving (Eq)

-- | 信号加上触发它的能力，对应 AbortController。
data AbortController = AbortController
  { controllerSignal :: AbortSignal
  -- ^ 供被取消的操作观察的信号。
  , controllerAbortWith :: SomeException -> IO ()
  -- ^ 以给定的原因触发。
  }

instance Show AbortSignal where
  show _ = "<abort signal>"

instance Show AbortController where
  show _ = "<abort controller>"

-- | 建一个信号和它的控制器。
newAbortController :: IO AbortController
newAbortController = do
  tv <- newTVarIO (AbortState Nothing 0 [])
  pure
    AbortController
      { controllerSignal = AbortSignal tv
      , controllerAbortWith = abortWith (AbortSignal tv)
      }

-- | 一个永不触发的信号。用于把可选的取消变成具体的信号。
neverAborts :: AbortSignal
neverAborts = unsafePerformIO (controllerSignal <$> newAbortController)
{-# NOINLINE neverAborts #-}

-- | 以默认原因触发。
abort :: AbortSignal -> IO ()
abort signal = abortWith signal (toException (Aborted Nothing))

-- | 以给定的原因触发。已经触发过的信号保留第一次的原因。
abortWith :: AbortSignal -> SomeException -> IO ()
abortWith (AbortSignal tv) reason = do
  handlers <- atomically $ do
    state <- readTVar tv
    case asReason state of
      Just _ -> pure []
      Nothing -> do
        writeTVar tv state {asReason = Just reason, asHandlers = []}
        pure (asHandlers state)
  mapM_ (`ahAction` reason) handlers

-- | 信号是否已经触发。
isAborted :: AbortSignal -> IO Bool
isAborted (AbortSignal tv) = maybe False (const True) . asReason <$> readTVarIO tv

-- | 信号的原因，未触发时为 Nothing。
abortedReason :: AbortSignal -> IO (Maybe SomeException)
abortedReason (AbortSignal tv) = asReason <$> readTVarIO tv

-- | 在事务里读取信号的原因，未触发时为 Nothing。用于把"等资源"与"等取消"合成一个原子的等待。
abortedReasonSTM :: AbortSignal -> STM (Maybe SomeException)
abortedReasonSTM (AbortSignal tv) = asReason <$> readTVar tv

-- | 信号已触发时抛出它的原因。
throwIfAborted :: AbortSignal -> IO ()
throwIfAborted signal = abortedReason signal >>= mapM_ throwIO

-- | 阻塞到信号触发，然后抛出它的原因。
waitAborted :: AbortSignal -> IO ()
waitAborted (AbortSignal tv) = do
  reason <- atomically $ do
    state <- readTVar tv
    case asReason state of
      Nothing -> retry
      Just e -> pure e
  throwIO reason

-- | 登记一个信号触发时运行的处理器，返回注销动作。
-- 信号已经触发时立刻运行处理器，此时注销动作什么也不做。
onAbort :: AbortSignal -> (SomeException -> IO ()) -> IO (IO ())
onAbort (AbortSignal tv) action = do
  registered <- atomically $ do
    state <- readTVar tv
    case asReason state of
      Just reason -> pure (Left reason)
      Nothing -> do
        let handler = AbortHandler {ahId = asNextId state, ahAction = action}
        writeTVar tv state {asNextId = asNextId state + 1, asHandlers = asHandlers state ++ [handler]}
        pure (Right (ahId handler))
  case registered of
    Left reason -> do
      action reason
      pure (pure ())
    Right handlerId ->
      pure . atomically $
        modifyTVar' tv $ \state ->
          state {asHandlers = filter ((/= handlerId) . ahId) (asHandlers state)}

-- | 任一输入信号触发即触发的信号。没有输入时永不触发。
-- 登记在输入信号上的处理器不会注销；需要清理时用『withAnyOfSignals』。
anyOfSignals :: [AbortSignal] -> IO AbortSignal
anyOfSignals signals = do
  controller <- newAbortController
  mapM_ (link (controllerAbortWith controller)) signals
  pure (controllerSignal controller)
  where
    link trigger source = void (onAbort source trigger)

-- | 在作用域内使用一个组合信号；离开作用域时注销登记在输入信号上的处理器。
-- 输入信号长寿（例如调用方跨许多请求复用的信号）时用它，而不是『anyOfSignals』，否则处理器越积越多。
withAnyOfSignals :: [AbortSignal] -> (AbortSignal -> IO a) -> IO a
withAnyOfSignals signals action = do
  controller <- newAbortController
  bracket
    (mapM (`onAbort` controllerAbortWith controller) signals)
    sequence_
    (\_ -> action (controllerSignal controller))

-- | 在作用域内使用一个给定毫秒后触发的信号；离开作用域时计时线程被结束。
withTimeoutSignal :: Int -> (AbortSignal -> IO a) -> IO a
withTimeoutSignal milliseconds action = do
  controller <- newAbortController
  withAsync
    ( do
        threadDelay (max 0 milliseconds * 1000)
        controllerAbortWith controller (toException (TimedOut (max 0 milliseconds)))
    )
    (\_ -> action (controllerSignal controller))

-- | 给定毫秒后触发的信号。计时线程在触发之前不会结束；需要提前清理时用『withTimeoutSignal』。
timeoutSignal :: Int -> IO AbortSignal
timeoutSignal milliseconds = do
  controller <- newAbortController
  _ <- forkIO $ do
    threadDelay (max 0 milliseconds * 1000)
    controllerAbortWith controller (toException (TimedOut (max 0 milliseconds)))
  pure (controllerSignal controller)

-- | 运行一个操作，信号触发时取消它并抛出信号的原因。
-- 信号已经触发时不启动操作。
raceAbort :: AbortSignal -> IO a -> IO a
raceAbort signal action = do
  aborted <- abortedReason signal
  case aborted of
    Just reason -> throwIO reason
    Nothing -> withAsync action $ \worker -> do
      result <- race (waitAborted signal) (waitCatch worker >>= either throwIO pure)
      case result of
        -- waitAborted 只会抛出原因，不会正常返回。
        Left () -> throwIO (Aborted Nothing)
        Right value -> pure value

-- | 运行一个操作并等待它，但只取消等待，不取消操作：
-- 信号触发时调用方立刻以信号的原因返回，操作本身继续运行到结束。
-- 用于一旦开始就必须完成的操作，例如轮换刷新令牌。
watchAbort :: AbortSignal -> IO a -> IO a
watchAbort signal action = do
  aborted <- abortedReason signal
  case aborted of
    Just reason -> throwIO reason
    Nothing -> do
      worker <- async action
      withAsync (waitAborted signal) $ \watcher ->
        waitEitherCatch worker watcher >>= \case
          Right (Left reason) -> throwIO reason
          Right (Right ()) -> throwIO (Aborted Nothing)
          Left (Left e) -> throwIO e
          Left (Right a) -> pure a

-- | 至多睡给定的毫秒；信号触发时提前结束并抛出原因。
sleepAbort :: AbortSignal -> Int -> IO ()
sleepAbort signal milliseconds = raceAbort signal (threadDelay (max 0 milliseconds * 1000))
