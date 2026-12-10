-- 一次模型请求的遥测，对应上游 telemetry.ts 的 observeModelRequest。
--
-- 请求跨度（pi.ai.request，延迟轮询是 pi.ai.poll）从准备开始，到终止结果结束，不要求调用方消费事件。
-- 记录首个事件、每个结束的内容块（只有长度，不记录内容），以及结束时的停止原因、用量与成本；
-- 适配器有指标能力时同时记录耗时、词元与成本指标。
module Baize.RequestTelemetry
  ( observeModelRequest
  ) where

import Baize.LazyStream (StreamObserver (..))
import Baize.Telemetry
import Baize.Text (utf16Length)
import Baize.Time (monotonicNanos)
import Baize.Types
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Monad (when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as T

-- | 为一次请求开始遥测，返回转发路径上的观察者。
--
-- 参数：请求的模型、可选的父跨度（Nothing 用空实现）、可选的推理等级、是否为延迟轮询。
observeModelRequest :: IsModel m => m -> Maybe TelemetrySpan -> Maybe Text -> Bool -> IO StreamObserver
observeModelRequest model parent reasoning poll = do
  started <- monotonicNanos
  let telemetry = maybe noopTelemetrySpan id parent
      metrics = spanMetrics telemetry
      base = [("provider", Just (AttrText (modelInfoProvider model))), ("model", Just (AttrText (modelInfoId model)))]
      startAttributes = base ++ [("api", Just (AttrText (modelInfoApi model))), ("reasoning", AttrText <$> reasoning)]
  requestDuration <- metricHistogram metrics "pi.ai.request.duration"
  firstChunkDuration <- metricHistogram metrics "pi.ai.first_chunk.duration"
  tokens <- metricCounter metrics "pi.ai.tokens"
  cost <- metricCounter metrics "pi.ai.cost"
  spanVar <- newEmptyMVar
  finished <- newEmptyMVar
  -- 跨度在回调期间保持开放：回调等到结果到达才返回。
  _ <- forkIO $
    startSpan telemetry (SpanOptions (if poll then aiPollSpan else aiRequestSpan) startAttributes []) $ \activeSpan -> do
      putMVar spanVar activeSpan
      takeMVar finished
  first <- newIORef True
  toolChars <- newIORef IntMap.empty
  observed <- newIORef False
  let elapsedMs = do
        now <- monotonicNanos
        pure (fromIntegral (now - started) / 1_000_000 :: Double)
      onEvent event = do
        activeSpan <- readMVar spanVar
        isFirst <- atomicModifyIORef' first (False,)
        when isFirst $ do
          addEvent activeSpan aiFirstChunkEvent []
          elapsed <- elapsedMs
          histogramRecord firstChunkDuration elapsed base activeSpan
        case event of
          EvBlock block -> case blockKind block of
            ToolcallDelta delta ->
              modifyIORef' toolChars (IntMap.insertWith (+) (blockContentIndex block) (utf16Length delta))
            TextEnd content -> blockEvent activeSpan "text" (blockContentIndex block) (utf16Length content) Nothing
            ThinkingEnd content -> blockEvent activeSpan "thinking" (blockContentIndex block) (utf16Length content) Nothing
            ToolcallEnd call -> do
              chars <- IntMap.findWithDefault 0 (blockContentIndex block) <$> readIORef toolChars
              modifyIORef' toolChars (IntMap.delete (blockContentIndex block))
              blockEvent activeSpan "tool_call" (blockContentIndex block) chars (Just (tcName call))
            _ -> pure ()
          _ -> pure ()
      blockEvent activeSpan kind index chars tool =
        addEvent
          activeSpan
          aiBlockEvent
          [ ("type", Just (AttrText kind))
          , ("index", Just (AttrNumber (fromIntegral index)))
          , ("chars", Just (AttrNumber (fromIntegral chars)))
          , ("tool", AttrText <$> tool)
          ]
      onResult result = do
        already <- atomicModifyIORef' observed (True,)
        when (not already) $ do
          activeSpan <- readMVar spanVar
          case result of
            Nothing -> pure ()
            Just message -> do
              let usage = amUsage message
                  stop = stopReasonText (amStopReason message)
              setAttributes
                activeSpan
                [ ("stop", Just (AttrText stop))
                , ("usage.input", Just (AttrNumber (fromIntegral (usageInput usage))))
                , ("usage.output", Just (AttrNumber (fromIntegral (usageOutput usage))))
                , ("usage.cache_read", Just (AttrNumber (fromIntegral (usageCacheRead usage))))
                , ("usage.cache_write", Just (AttrNumber (fromIntegral (usageCacheWrite usage))))
                , ("cost.total", Just (AttrNumber (costTotal (usageCost usage))))
                , ("response.id", AttrText <$> amResponseId message)
                ]
              when (amStopReason message == StopError) $
                setStatus activeSpan (SpanError (Just (SpanErrorInfo "provider_error" (T.take 500 (maybe "" id (amErrorMessage message))))))
              elapsed <- elapsedMs
              histogramRecord requestDuration elapsed (base ++ [("stop", Just (AttrText stop))]) activeSpan
              -- 延迟轮询的 pending 与 deferred 结果不计入词元与成本。
              when (not poll || amStopReason message `notElem` [StopPending, StopDeferred]) $ do
                let add kind value = counterAdd tokens (fromIntegral value) (base ++ [("kind", Just (AttrText kind))])
                add "input" (usageInput usage)
                add "output" (usageOutput usage)
                add "cache_read" (usageCacheRead usage)
                add "cache_write" (usageCacheWrite usage)
                counterAdd cost (costTotal (usageCost usage)) base
          putMVar finished ()
  pure StreamObserver {observeEvent = onEvent, observeResult = onResult}
