-- 事件流的测试，移植上游 test/event-stream.test.ts 并覆盖类型态协议。
module Baize.Test.EventStreamTests (tests) where

import Baize.Abort (Aborted (..))
import Baize.EventStream
import Baize.Time (nowMillis)
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_, void)
import Data.IORef
import Data.Maybe (isJust)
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
    ]
