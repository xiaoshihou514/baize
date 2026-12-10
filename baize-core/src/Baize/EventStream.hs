{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
-- 助手回复的事件流，对应上游 utils/event-stream.ts 与 api/lazy.ts。
--
-- 上游用文档规定事件协议：成功是 start → 更新* → done；开始后的失败是 start → 更新* → error；
-- 请求准备阶段的失败只有 error；done 与更新事件不能出现在 start 之前。这里把协议编进类型：
--
--   * 流与 sink 都带一个阶段类型：'Pending 是还没发出 start，'Open 是已经发出；
--   * 『emitStart』是唯一从『Sink 'Pending』得到『Sink 'Open』的办法，而更新与『emitDone』
--     只接受『Sink 'Open』，所以"done 早于 start"在生产者一侧写不出来；
--   * 消费者一侧，『awaitStart』把『EventStream 'Pending』变成『EventStream 'Open』，
--     只有后者能读更新。
--
-- 与上游的一处有意差别：上游的 partial 是被提供商原地修改的同一个对象，不能留作历史；
-- 这里的消息是不可变值，每个事件带的 partial 是发出那一刻的快照，可以放心保留。
module Baize.EventStream
  ( -- * 阶段
    StreamPhase (..)
  , EventStream
  , Sink
    -- * 生产者
  , newEventStream
  , streamWith
  , sinkMessage
  , adjustSinkMessage
  , emitStart
  , emitBlock
  , emitDone
  , emitError
  , failSink
  , errorMessageOf
    -- * 消费者
  , PendingStep (..)
  , OpenStep (..)
  , StreamOutcome (..)
  , awaitStart
  , awaitStartWith
  , awaitNext
  , streamResult
  , drainEvents
  , collectEvents
  ) where

import Baize.Abort (Aborted (..))
import Baize.Time (monotonicNanos, nanosToMillis, nowMillis)
import Baize.Types
import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (unless, when)
import Data.IORef
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T

-- | 流所处的阶段。
data StreamPhase = Pending | Open

data EventStreamImpl = EventStreamImpl
  { esQueue :: TQueue StreamEvent
  , esResult :: TMVar AssistantMessage
  , esMessage :: IORef AssistantMessage
  , esStartedAt :: !Int
  , esStartedAtNanos :: !Int64
  , esFinished :: TVar Bool
  }

-- | 消费者手里的流。阶段类型由消费的进度决定。
newtype EventStream (phase :: StreamPhase) = EventStream EventStreamImpl

-- | 生产者手里的写入端。
newtype Sink (phase :: StreamPhase) = Sink EventStreamImpl

-- | 建一个流：初始消息是 pending 的空回复。参数是回复的 api、提供商与模型 id。
newEventStream :: Text -> Text -> Text -> IO (Sink 'Pending, EventStream 'Pending)
newEventStream api provider model = do
  now <- nowMillis
  nanos <- monotonicNanos
  queue <- newTQueueIO
  result <- newEmptyTMVarIO
  message <- newIORef (pendingAssistantMessage api provider model now)
  finished <- newTVarIO False
  let impl = EventStreamImpl queue result message now nanos finished
  pure (Sink impl, EventStream impl)

-- | 推入一个事件。流已经结束后的推入被忽略。
push :: EventStreamImpl -> StreamEvent -> IO ()
push impl event = atomically $ do
  finished <- readTVar (esFinished impl)
  unless finished (writeTQueue (esQueue impl) event)

-- | 写入端当前的回复快照。
sinkMessage :: Sink phase -> IO AssistantMessage
sinkMessage (Sink impl) = readIORef (esMessage impl)

-- | 修改写入端的回复。
adjustSinkMessage :: Sink phase -> (AssistantMessage -> AssistantMessage) -> IO ()
adjustSinkMessage (Sink impl) f = modifyIORef' (esMessage impl) f

-- | 发出 start 事件，此后才能发出更新与 done。
emitStart :: Sink 'Pending -> IO (Sink 'Open)
emitStart sink@(Sink impl) = do
  message <- sinkMessage sink
  push impl (EvStart message)
  pure (Sink impl)

-- | 发出一个内容块的更新，附上当前的回复快照。
emitBlock :: Sink 'Open -> Int -> BlockEventKind -> IO ()
emitBlock (Sink impl) index kind = do
  message <- readIORef (esMessage impl)
  push impl (EvBlock (BlockEvent index kind message))

-- | 正常结束流：回复的停止原因设为『DoneReason』对应的值，然后发出 done。
emitDone :: Sink 'Open -> DoneReason -> IO ()
emitDone (Sink impl) reason =
  finish impl (\message -> EvDone reason message) (\message -> message {amStopReason = doneReasonToStop reason})

-- | 失败结束流。请求准备阶段（尚未 start）也可以发出。
emitError :: Sink phase -> ErrorReason -> IO ()
emitError (Sink impl) reason =
  finish impl (\message -> EvError reason message) (\message -> message {amStopReason = errorReasonToStop reason})

-- 第一个终止事件落下时：设置状态、计时、入队、给出最终结果。之后的终止事件被忽略。
finish :: EventStreamImpl -> (AssistantMessage -> StreamEvent) -> (AssistantMessage -> AssistantMessage) -> IO ()
finish impl mkEvent setStatus = do
  first <- atomically $ do
    finished <- readTVar (esFinished impl)
    unless finished (writeTVar (esFinished impl) True)
    pure (not finished)
  when first $ do
    nanos <- monotonicNanos
    let time message
          -- 转发在别处已经开始的回复（例如稍后取回的延迟结果）时不计时。
          | Just _ <- amDurationMs message = message
          | amTimestamp message < esStartedAt impl = message
          | otherwise = message {amDurationMs = Just (max 0 (nanosToMillis (nanos - esStartedAtNanos impl)))}
    modifyIORef' (esMessage impl) (time . setStatus)
    message <- readIORef (esMessage impl)
    atomically $ writeTQueue (esQueue impl) (mkEvent message) >> putTMVar (esResult impl) message

-- | 以异常结束流：取消对应 aborted，其余对应 error；异常的说明写进回复。
failSink :: Sink phase -> SomeException -> IO ()
failSink sink e = do
  let reason = case fromException e of
        Just Aborted {} -> ErrorAborted
        Nothing -> ErrorError
  adjustSinkMessage sink (\message -> message {amErrorMessage = Just (errorMessageOf e)})
  emitError sink reason

-- | 异常对应的消息文本。主动取消没有原因时是上游的固定文字。
errorMessageOf :: SomeException -> Text
errorMessageOf e = case fromException e of
  Just (Aborted Nothing) -> "Request was aborted"
  Just (Aborted (Just cause)) -> T.strip (T.pack (displayException cause))
  Nothing -> T.strip (T.pack (displayException e))

-- | 建一个流并在后台线程里运行生产者。生产者的异常变成 error 事件，生产者没有发出终止事件就
-- 返回也算出错，所以返回的流一定会结束。参数是回复的 api、提供商与模型 id。
streamWith :: Text -> Text -> Text -> (Sink 'Pending -> IO ()) -> IO (EventStream 'Pending)
streamWith api provider model produce = do
  (sink, stream) <- newEventStream api provider model
  let (Sink impl) = sink
  _ <- forkIOWithUnmask $ \unmask ->
    unmask $ do
      outcome <- try (produce sink)
      case outcome of
        Right () -> do
          finished <- readTVarIO (esFinished impl)
          unless finished (failSink sink (toException (ErrorCall "Stream ended without a terminal event")))
        Left e -> failSink sink e
  pure stream

-- 消费者一侧

-- | 从尚未开始的流上读到的事件。
data PendingStep
  = SetupFailed !AssistantMessage
  -- ^ 请求准备阶段失败：流只含 error，这是最终消息。
  | StreamStarted !(EventStream 'Open)
  -- ^ 收到 start，此后读更新。

-- | 从已开始的流上读到的事件。
data OpenStep
  = BlockUpdate !BlockEvent
  -- ^ 一个内容块的更新。
  | StreamEnded !StreamOutcome
  -- ^ 流结束。

-- | 流的结局。
data StreamOutcome
  = StreamDone !DoneReason !AssistantMessage
  -- ^ 正常结束。
  | StreamError !ErrorReason !AssistantMessage
  -- ^ 失败结束，消息里带有已收到的部分内容。

-- | 等待 start，或者准备阶段的 error。
awaitStart :: EventStream 'Pending -> IO PendingStep
awaitStart (EventStream impl) =
  atomically (readTQueue (esQueue impl)) >>= \case
    EvStart _ -> pure (StreamStarted (EventStream impl))
    EvError _ message -> pure (SetupFailed message)
    other -> protocolViolation "before start" other

-- | 同『awaitStart』，并给出 start 事件带的消息快照（或准备阶段失败的最终消息）。
-- 转发一个流时需要这个快照。
awaitStartWith :: EventStream 'Pending -> IO (Either AssistantMessage (AssistantMessage, EventStream 'Open))
awaitStartWith (EventStream impl) =
  atomically (readTQueue (esQueue impl)) >>= \case
    EvStart message -> pure (Right (message, EventStream impl))
    EvError _ message -> pure (Left message)
    other -> protocolViolation "before start" other

-- | 等待下一个更新或结束事件。
awaitNext :: EventStream 'Open -> IO OpenStep
awaitNext (EventStream impl) =
  atomically (readTQueue (esQueue impl)) >>= \case
    EvBlock block -> pure (BlockUpdate block)
    EvDone reason message -> pure (StreamEnded (StreamDone reason message))
    EvError reason message -> pure (StreamEnded (StreamError reason message))
    other -> protocolViolation "after start" other

-- 生产者一侧的类型已经排除了乱序事件；走到这里说明有人绕过了写入端。
protocolViolation :: String -> StreamEvent -> IO a
protocolViolation where_ event =
  throwIO (ErrorCall ("Invalid stream event " <> T.unpack (streamEventName event) <> " " <> where_))

-- | 等待并返回最终消息（done 或 error 的消息）。不需要先消费事件。
streamResult :: EventStream phase -> IO AssistantMessage
streamResult (EventStream impl) = atomically (readTMVar (esResult impl))

-- 读下一个尚未消费的事件。队列已空且流已结束（终止事件已被别处消费）时返回 Nothing，
-- 而不是永远等待。终止事件与最终结果在同一个事务里写入，所以"队列空且结果已在"只会发生在
-- 终止事件被消费之后。
nextEvent :: EventStreamImpl -> IO (Maybe StreamEvent)
nextEvent impl = atomically $
  tryReadTQueue (esQueue impl) >>= \case
    Just event -> pure (Just event)
    Nothing -> tryReadTMVar (esResult impl) >>= maybe retry (const (pure Nothing))

-- | 读到流结束为止，返回其间读到的全部尚未消费的事件。没有被别处消费时以终止事件结尾。
drainEvents :: EventStream phase -> IO [StreamEvent]
drainEvents stream = reverse <$> foldEvents stream [] (\acc event -> pure (event : acc))

-- | 把尚未消费的事件逐个交给回调，直到流结束，返回最终消息。回调在事件到达时就被调用。
collectEvents :: EventStream phase -> (StreamEvent -> IO ()) -> IO AssistantMessage
collectEvents stream handler = do
  foldEvents stream () (\() event -> handler event)
  streamResult stream

-- 依次处理事件直到终止事件，或直到队列已空而流已结束。
foldEvents :: EventStream phase -> acc -> (acc -> StreamEvent -> IO acc) -> IO acc
foldEvents (EventStream impl) initial step = go initial
  where
    go acc =
      nextEvent impl >>= \case
        Nothing -> pure acc
        Just event -> do
          acc' <- step acc event
          case event of
            EvDone _ _ -> pure acc'
            EvError _ _ -> pure acc'
            _ -> go acc'
