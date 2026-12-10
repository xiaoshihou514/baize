{-# LANGUAGE DataKinds #-}

-- 先返回流、再在后台完成准备的流，对应上游 api/lazy.ts 的 lazyStream。
--
-- 集合的 stream 要同步地交出一个流，而认证解析、提供商查找这些准备工作在后台进行。
-- 准备失败时流以 error 结束（没有 start）；准备成功时把内层流的事件原样转发到外层。
module Baize.LazyStream
  ( StreamObserver (..)
  , noObserver
  , lazyStream
  , forwardStream
  ) where

import Baize.Abort
import Baize.EventStream
import Baize.Types
import Control.Exception
import Data.Text (Text)

-- | 对转发路径的同步只读观察。
data StreamObserver = StreamObserver
  { observeEvent :: StreamEvent -> IO ()
  -- ^ 每个转发出去的事件。
  , observeResult :: Maybe AssistantMessage -> IO ()
  -- ^ 流结束时调用一次。
  }

-- | 什么都不观察。
noObserver :: StreamObserver
noObserver = StreamObserver (\_ -> pure ()) (\_ -> pure ())

-- | 同步返回一个流，在后台运行准备工作并转发它产生的流。
--
-- 参数依次是回复的 api、提供商、模型 id、观察者、调用方的取消信号与准备动作。
-- 准备动作抛出异常时，流以准备阶段的错误结束：信号已触发时停止原因为 aborted，否则为 error。
lazyStream :: Text -> Text -> Text -> StreamObserver -> Maybe AbortSignal -> IO (EventStream 'Pending) -> IO (EventStream 'Pending)
lazyStream api provider modelId observer signal setup =
  streamWith api provider modelId $ \sink -> do
    prepared <- try setup
    case prepared of
      Right inner -> forwardStream observer inner sink
      Left (e :: SomeException) -> do
        aborted <- maybe (pure False) isAborted signal
        let reason = if aborted then ErrorAborted else ErrorError
        adjustSinkMessage sink (\message -> message {amErrorMessage = Just (errorMessageOf e)})
        emitError sink reason
        final <- sinkMessage sink
        observeEvent observer (EvError reason final)
        observeResult observer (Just final)

-- | 把内层流的事件逐个转发到外层的写入端。外层的回复在每个事件时被替换成内层的快照。
forwardStream :: StreamObserver -> EventStream 'Pending -> Sink 'Pending -> IO ()
forwardStream observer inner sink =
  awaitStartWith inner >>= \case
    Left final -> do
      adjustSinkMessage sink (const final)
      emitError sink (errorReasonOf final)
      result <- sinkMessage sink
      observeEvent observer (EvError (errorReasonOf final) result)
      observeResult observer (Just result)
    Right (started, open) -> do
      adjustSinkMessage sink (const started)
      outer <- emitStart sink
      observeEvent observer (EvStart started)
      loop open outer
  where
    loop open outer =
      awaitNext open >>= \case
        BlockUpdate block -> do
          adjustSinkMessage outer (const (blockPartial block))
          emitBlock outer (blockContentIndex block) (blockKind block)
          observeEvent observer (EvBlock block)
          loop open outer
        StreamEnded (StreamDone reason final) -> do
          adjustSinkMessage outer (const final)
          emitDone outer reason
          result <- sinkMessage outer
          observeEvent observer (EvDone reason result)
          observeResult observer (Just result)
        StreamEnded (StreamError reason final) -> do
          adjustSinkMessage outer (const final)
          emitError outer reason
          result <- sinkMessage outer
          observeEvent observer (EvError reason result)
          observeResult observer (Just result)
    errorReasonOf message = if amStopReason message == StopAborted then ErrorAborted else ErrorError
