-- 事件流的测试，移植上游 test/event-stream.test.ts 并覆盖类型态协议。
module Baize.Test.EventStreamTests (tests) where

import Baize.Abort (Aborted (..))
import Baize.EventStream
import Baize.Time (nowMillis)
import Baize.Types
import Control.Concurrent (forkIO, myThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar
import Control.Exception (ErrorCall (..), throwIO, toException)
import Control.Monad (forM_, void)
import Data.IORef
import Data.List (sort)
import Data.Maybe (isJust)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

-- 一个最小的助手消息。
message :: StopReason -> IO AssistantMessage
message reason = do
  now <- nowMillis
  pure (pendingAssistantMessage "openai-responses" "openai" "m" now) {amStopReason = reason}

-- 取出失败分支里的最终消息。
expectSetupFailed :: PendingStep -> IO AssistantMessage
expectSetupFailed (SetupFailed result) = pure result
expectSetupFailed StreamStarted {} = assertFailure "expected a setup failure, got a started stream"

-- 取出已开始的流。
expectStarted :: PendingStep -> IO (EventStream 'Open)
expectStarted (StreamStarted open) = pure open
expectStarted SetupFailed {} = assertFailure "expected start, got a setup failure"

-- 读到结束，返回块更新与结局。
readToEnd :: EventStream 'Open -> IO ([BlockEvent], StreamOutcome)
readToEnd = go []
  where
    go acc open =
      awaitNext open >>= \case
        BlockUpdate block -> go (block : acc) open
        StreamEnded outcome -> pure (reverse acc, outcome)

tests :: TestTree
tests =
  testGroup
    "EventStream"
    [ testCase "缓冲的事件按顺序排空，流结束后的推入被忽略" $ do
        stream <-
          streamWith "openai-responses" "openai" "m" $ \sink0 -> do
            open <- emitStart sink0
            emitBlock open 0 (TextDelta "a")
            emitBlock open 0 (TextDelta "b")
            emitDone open DoneStop
            emitBlock open 0 (TextDelta "late")
        result <- streamResult stream
        amStopReason result @?= StopStop
        events <- drainEvents stream
        map streamEventName events @?= ["start", "text_delta", "text_delta", "done"]
    , testCase "最终消息不需要先消费事件" $ do
        stream <-
          streamWith "openai-responses" "openai" "m" $ \sink0 -> do
            open <- emitStart sink0
            emitDone open DoneLength
        result <- streamResult stream
        amStopReason result @?= StopLength
    , testCase "准备阶段失败：流只含 error，没有 start" $ do
        stream <- streamWith "a" "p" "m" (\_ -> throwIO (ErrorCall "boom"))
        result <- awaitStart stream >>= expectSetupFailed
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "boom"
        -- error 已经被 awaitStart 消费，再排空不会阻塞，也没有剩余事件。
        events <- drainEvents stream
        map streamEventName events @?= []
    , testCase "开始后出错：start 之后是 error" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            adjustSinkMessage open (\m -> m {amResponseId = Just "resp_1"})
            emitBlock open 0 (ToolcallStart)
            throwIO (ErrorCall "cut off")
        open <- awaitStart stream >>= expectStarted
        (blocks, outcome) <- readToEnd open
        map blockKind blocks @?= [ToolcallStart]
        case outcome of
          StreamError ErrorError message' -> do
            amErrorMessage message' @?= Just "cut off"
            amResponseId message' @?= Just "resp_1"
          _ -> assertFailure "expected an error outcome"
    , testCase "生产者没有发出终止事件就算出错" $ do
        stream <- streamWith "a" "p" "m" (\sink0 -> void (emitStart sink0))
        open <- awaitStart stream >>= expectStarted
        (_, outcome) <- readToEnd open
        case outcome of
          StreamError ErrorError message' ->
            assertBool "the error explains the missing terminal event" (isJust (amErrorMessage message'))
          _ -> assertFailure "expected an error outcome"
    , testCase "取消对应 aborted" $ do
        stream <- streamWith "a" "p" "m" (\_ -> throwIO (Aborted Nothing))
        result <- awaitStart stream >>= expectSetupFailed
        amStopReason result @?= StopAborted
        amErrorMessage result @?= Just "Request was aborted"
    , testCase "给最终消息计时：从流的创建算起" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            threadDelay 20000
            open <- emitStart sink0
            emitDone open DoneStop
        result <- streamResult stream
        case amDurationMs result of
          Just duration -> assertBool ("duration " ++ show duration ++ " >= 15") (duration >= 15)
          Nothing -> assertFailure "expected a duration"
    , testCase "已经有计时的消息不重新计时" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            adjustSinkMessage open (\m -> m {amDurationMs = Just 1234})
            emitDone open DoneStop
        result <- streamResult stream
        amDurationMs result @?= Just 1234
    , testCase "开始时间早于流的消息不计时" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            old <- message StopPending
            adjustSinkMessage open (const old {amTimestamp = amTimestamp old - 60000})
            emitDone open DoneStop
        result <- streamResult stream
        amDurationMs result @?= Nothing
    , testCase "collectEvents 逐个交付事件并返回最终消息" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            forM_ ["x", "y"] (emitBlock open 0 . TextDelta)
            emitDone open DoneStop
        received <- newIORef []
        result <- collectEvents stream (\event -> modifyIORef received (streamEventName event :))
        amStopReason result @?= StopStop
        readIORef received >>= (@?= ["done", "text_delta", "text_delta", "start"])
    , testCase "start 事件带有当时的消息快照" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            adjustSinkMessage sink0 (\m -> m {amResponseId = Just "r"})
            open <- emitStart sink0
            emitDone open DoneStop
        events <- drainEvents stream
        case events of
          (EvStart first : _) -> amResponseId first @?= Just "r"
          _ -> assertFailure "expected the stream to start with a start event"
    , testCase "消费开始之后才到达的事件仍按顺序交付" $ do
        (sink0, stream) <- newEventStream "a" "p" "m"
        open <- emitStart sink0
        emitBlock open 0 (TextDelta "1")
        emitBlock open 0 (TextDelta "2")
        started <- awaitStart stream >>= expectStarted
        first <- awaitNext started
        emitBlock open 0 (TextDelta "3")
        second <- awaitNext started
        third <- awaitNext started
        emitDone open DoneStop
        rest <- awaitNext started
        map stepName [first, second, third, rest] @?= ["text_delta 1", "text_delta 2", "text_delta 3", "done"]
    , testCase "两个等待中的消费者各拿到不同的事件，不重复也不遗漏" $ do
        (sink0, stream) <- newEventStream "a" "p" "m"
        open <- emitStart sink0
        started <- awaitStart stream >>= expectStarted
        firstResult <- newEmptyMVar
        secondResult <- newEmptyMVar
        _ <- forkIO (awaitNext started >>= putMVar firstResult . stepName)
        _ <- forkIO (awaitNext started >>= putMVar secondResult . stepName)
        threadDelay 10_000
        emitBlock open 0 (TextDelta "1")
        emitBlock open 0 (TextDelta "2")
        received <- sequence [takeMVar firstResult, takeMVar secondResult]
        sort received @?= ["text_delta 1", "text_delta 2"]
    , testCase "流结束时唤醒所有正在排空的消费者" $ do
        (sink0, stream) <- newEventStream "a" "p" "m"
        open <- emitStart sink0
        _ <- awaitStart stream >>= expectStarted
        firstDrain <- newEmptyMVar
        secondDrain <- newEmptyMVar
        _ <- forkIO (drainEvents stream >>= putMVar firstDrain)
        _ <- forkIO (drainEvents stream >>= putMVar secondDrain)
        threadDelay 10_000
        emitDone open DoneStop
        drained <- sequence [takeMVar firstDrain, takeMVar secondDrain]
        -- 终止事件只交给其中一个消费者，另一个看到流已结束后返回。
        sort (map (map streamEventName) drained) @?= [[], ["done"]]
    , testCase "重复使用同一个初始写入端只发出一次 start" $ do
        (pending, stream) <- newEventStream "a" "p" "m"
        ready <- newEmptyMVar
        _ <- forkIO (emitStart pending >>= putMVar ready)
        open <- emitStart pending
        _ <- takeMVar ready
        emitDone open DoneStop
        map streamEventName <$> drainEvents stream >>= (@?= ["start", "done"])
    , testCase "终止事件已被消费时仍能读到同一个结局" $ do
        (pending, stream) <- newEventStream "a" "p" "m"
        open <- emitStart pending
        started <- awaitStart stream >>= expectStarted
        emitDone open DoneStop
        stepName <$> awaitNext started >>= (@?= "done")
        timeout 1_000_000 (stepName <$> awaitNext started) >>= (@?= Just "done")
    , testCase "同时成功和失败时只发布获胜方的结局" $ do
        (pending, stream) <- newEventStream "a" "p" "m"
        open <- emitStart pending
        producerDone <- newEmptyMVar
        _ <- forkIO (emitErrorWith open ErrorError "failed" >> putMVar producerDone ())
        emitDone open DoneStop
        takeMVar producerDone
        result <- streamResult stream
        terminal <- drop 1 <$> drainEvents stream
        case terminal of
          [EvDone DoneStop snapshot] -> do
            amStopReason snapshot @?= StopStop
            amErrorMessage snapshot @?= Nothing
            snapshot @?= result
          [EvError ErrorError snapshot] -> do
            amStopReason snapshot @?= StopError
            amErrorMessage snapshot @?= Just "failed"
            snapshot @?= result
          _ -> assertFailure "期望只有一个终止事件"
    , testCase "生产者被异步取消仍会发布最终消息" $ do
        ready <- newEmptyMVar
        blocked <- newEmptyMVar
        stream <- streamWith "a" "p" "m" $ \pending -> do
          _ <- emitStart pending
          myThreadId >>= putMVar ready
          takeMVar blocked
        worker <- takeMVar ready
        throwTo worker (Aborted Nothing)
        result <- timeout 1_000_000 (streamResult stream)
        (amStopReason <$> result) @?= Just StopAborted
        map streamEventName <$> drainEvents stream >>= (@?= ["start", "error"])
    , testCase "出错结束的最终消息也计时" $ do
        stream <- streamWith "a" "p" "m" (\_ -> throwIO (ErrorCall "boom"))
        result <- streamResult stream
        assertBool "带有非负的耗时" (maybe False (>= 0) (amDurationMs result))
    , testCase "第一个终止事件之后的终止事件被忽略" $ do
        (sink0, stream) <- newEventStream "a" "p" "m"
        open <- emitStart sink0
        emitDone open DoneToolUse
        emitErrorWith open ErrorError "too late"
        adjustSinkMessage open (\snapshot -> snapshot {amResponseId = Just "too late"})
        emitDone open DoneStop
        result <- streamResult stream
        amStopReason result @?= StopToolUse
        amErrorMessage result @?= Nothing
        amResponseId <$> sinkMessage open >>= (@?= Nothing)
        events <- drainEvents stream
        map streamEventName events @?= ["start", "done"]
    , testCase "生产者在 done 之后抛出的异常被忽略" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            emitDone open DoneStop
            throwIO (ErrorCall "too late")
        result <- streamResult stream
        amStopReason result @?= StopStop
        amErrorMessage result @?= Nothing
        events <- drainEvents stream
        map streamEventName events @?= ["start", "done"]
    , testCase "更新事件带的快照不随之后的修改而变" $ do
        stream <-
          streamWith "a" "p" "m" $ \sink0 -> do
            open <- emitStart sink0
            adjustSinkMessage open (\m -> m {amContent = [AText (TextContent "a" Nothing)]})
            emitBlock open 0 (TextDelta "a")
            adjustSinkMessage open (\m -> m {amContent = [AText (TextContent "ab" Nothing)]})
            emitBlock open 0 (TextDelta "b")
            emitDone open DoneStop
        events <- drainEvents stream
        [amContent (blockPartial block) | EvBlock block <- events]
          @?= [[AText (TextContent "a" Nothing)], [AText (TextContent "ab" Nothing)]]
        result <- streamResult stream
        amContent result @?= [AText (TextContent "ab" Nothing)]
    , testCase "awaitStartWith 给出 start 的快照或准备阶段失败的最终消息" $ do
        started <-
          streamWith "a" "p" "m" $ \sink0 -> do
            adjustSinkMessage sink0 (\m -> m {amResponseId = Just "r1"})
            open <- emitStart sink0
            emitDone open DoneStop
        awaitStartWith started >>= \case
          Right (snapshot, _) -> amResponseId snapshot @?= Just "r1"
          Left _ -> assertFailure "期望流已开始"
        failed <- streamWith "a" "p" "m" (\_ -> throwIO (ErrorCall "setup"))
        awaitStartWith failed >>= \case
          Left final -> amErrorMessage final @?= Just "setup"
          Right _ -> assertFailure "期望准备阶段失败"
    , testCase "带原因的取消对应 aborted，说明取自原因" $ do
        stream <- streamWith "a" "p" "m" (\_ -> throwIO (Aborted (Just (toException (ErrorCall "  user stop  ")))))
        result <- streamResult stream
        amStopReason result @?= StopAborted
        amErrorMessage result @?= Just "user stop"
    , testCase "errorMessageOf 去掉首尾空白" $
        errorMessageOf (toException (ErrorCall "\n boom \n")) @?= "boom"
    ]

-- 一步读取的名字，带上文本增量，便于比较顺序。
stepName :: OpenStep -> String
stepName = \case
  BlockUpdate block -> case blockKind block of
    TextDelta delta -> "text_delta " <> show' delta
    other -> show other
  StreamEnded StreamDone {} -> "done"
  StreamEnded StreamError {} -> "error"
  where
    show' = filter (/= '"') . show
