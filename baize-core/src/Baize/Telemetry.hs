{-# LANGUAGE RankNTypes #-}
-- 遥测接口与一个内存实现，对应上游依赖 @earendil-works/pi-telemetry 中 pi-ai 用到的部分。
--
-- 上游的 TelemetrySpan / TelemetryMetrics 是接口，这里是函数记录：应用的适配器提供记录方式，
-- 白泽只调用。调用方没有提供时用『noopTelemetrySpan』。
module Baize.Telemetry
  ( -- * 属性
    AttributeValue (..)
  , SpanAttributes
  , omitAbsent
  , mergeAttributes
    -- * 传播
  , TelemetryCarrier
  , TelemetryPropagation (..)
    -- * 跨度
  , SpanLink (..)
  , SpanOptions (..)
  , defaultSpanOptions
  , SpanErrorInfo (..)
  , SpanStatus (..)
  , TelemetrySpan (..)
  , noopTelemetrySpan
    -- * 指标
  , TelemetryCounter (..)
  , TelemetryHistogram (..)
  , TelemetryMetrics (..)
  , noopTelemetryMetrics
    -- * pi-ai 的跨度与事件名
  , aiRequestSpan
  , aiPollSpan
  , aiFirstChunkEvent
  , aiBlockEvent
    -- * 内存实现
  , RecordedEvent (..)
  , RecordedSpan (..)
  , RecordedMeasurement (..)
  , InMemoryTelemetry
  , newInMemoryTelemetry
  , inMemoryRoot
  , recordedSpans
  , recordedMeasurements
  ) where

import Baize.Time (nowMillis)
import Control.Exception (onException)
import Data.IORef
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 属性

-- | 跨度属性的值。
data AttributeValue
  = AttrText !Text
  | AttrNumber !Double
  | AttrBool !Bool
  | AttrTexts ![Text]
  | AttrNumbers ![Double]
  | AttrBools ![Bool]

-- | 跨度属性。值为 Nothing 的条目表示未设置，记录时被省略。
type SpanAttributes = [(Text, Maybe AttributeValue)]

-- | 省略未设置的属性。
omitAbsent :: SpanAttributes -> [(Text, AttributeValue)]
omitAbsent = catMaybes . map (\(name, value) -> (,) name <$> value)

-- | 合并属性：后面的来源覆盖前面的同名属性，其余保持首次出现的顺序。
mergeAttributes :: [SpanAttributes] -> SpanAttributes
mergeAttributes sources = reverse (foldl' step [] (concat sources))
  where
    step attributes entry@(name, _) = entry : filter ((/= name) . fst) attributes

-- 传播

-- | 适配器自有的、可序列化的传播数据。
type TelemetryCarrier = [(Text, Text)]

-- | 可选的传输能力。
data TelemetryPropagation = TelemetryPropagation
  { inject :: IO (Maybe TelemetryCarrier)
  -- ^ 为一个上下文生成传播数据。
  , extract :: Maybe TelemetryCarrier -> IO TelemetrySpan
  -- ^ 载体缺席或不被识别时返回根上下文。
  }

-- 跨度

-- | 指向另一个跨度的链接。
data SpanLink = SpanLink
  { linkContext :: TelemetrySpan
  , linkAttributes :: SpanAttributes
  }

-- | 开始一个跨度的参数。
data SpanOptions = SpanOptions
  { spanName :: !Text
  , spanStartAttributes :: SpanAttributes
  , spanLinks :: [SpanLink]
  }

-- | 只有名字的开始参数。
defaultSpanOptions :: Text -> SpanOptions
defaultSpanOptions name = SpanOptions {spanName = name, spanStartAttributes = [], spanLinks = []}

-- | 跨度错误状态里携带的错误。
data SpanErrorInfo = SpanErrorInfo
  { errorName :: !Text
  , errorMessage :: !Text
  }

-- | 跨度状态。
data SpanStatus = SpanOk | SpanError (Maybe SpanErrorInfo)

-- | 一个跨度。它同时是上下文：能在它下面开始子跨度。
data TelemetrySpan = TelemetrySpan
  { spanMetrics :: TelemetryMetrics
  , spanPropagation :: TelemetryPropagation
  , startSpan :: forall a. SpanOptions -> (TelemetrySpan -> IO a) -> IO a
  -- ^ 在这个跨度下运行回调，回调拿到新跨度的句柄。
  , addLink :: SpanLink -> IO ()
  , addEvent :: Text -> SpanAttributes -> IO ()
  , setAttributes :: SpanAttributes -> IO ()
  , setStatus :: SpanStatus -> IO ()
  }

-- 指标

-- | 只增计数器。
newtype TelemetryCounter = TelemetryCounter
  { counterAdd :: Double -> SpanAttributes -> IO ()
  }

-- | 直方图。可选的上下文是测量所属的跨度。
newtype TelemetryHistogram = TelemetryHistogram
  { histogramRecord :: Double -> SpanAttributes -> TelemetrySpan -> IO ()
  }

-- | 适配器的指标能力。
data TelemetryMetrics = TelemetryMetrics
  { metricCounter :: Text -> IO TelemetryCounter
  , metricUpDownCounter :: Text -> IO TelemetryCounter
  , metricHistogram :: Text -> IO TelemetryHistogram
  }

-- | 什么都不记录的指标。
noopTelemetryMetrics :: TelemetryMetrics
noopTelemetryMetrics =
  TelemetryMetrics
    { metricCounter = \_ -> pure (TelemetryCounter (\_ _ -> pure ()))
    , metricUpDownCounter = \_ -> pure (TelemetryCounter (\_ _ -> pure ()))
    , metricHistogram = \_ -> pure (TelemetryHistogram (\_ _ _ -> pure ()))
    }

-- | 什么都不记录的跨度。调用方没有提供遥测时使用它。
noopTelemetrySpan :: TelemetrySpan
noopTelemetrySpan =
  TelemetrySpan
    { spanMetrics = noopTelemetryMetrics
    , spanPropagation = TelemetryPropagation {inject = pure Nothing, extract = \_ -> pure noopTelemetrySpan}
    , startSpan = \_ callback -> callback noopTelemetrySpan
    , addLink = \_ -> pure ()
    , addEvent = \_ _ -> pure ()
    , setAttributes = \_ -> pure ()
    , setStatus = \_ -> pure ()
    }

-- pi-ai 的跨度与事件名

-- | 一次逻辑模型请求的跨度名，含认证与提供商的准备。
aiRequestSpan :: Text
aiRequestSpan = "pi.ai.request"

-- | 一次延迟响应轮询的跨度名。
aiPollSpan :: Text
aiPollSpan = "pi.ai.poll"

-- | 第一个归一化事件的事件名。
aiFirstChunkEvent :: Text
aiFirstChunkEvent = "pi.ai.first_chunk"

-- | 一个内容块结束的事件名。
aiBlockEvent :: Text
aiBlockEvent = "pi.ai.block"

-- 内存实现

-- | 记录下来的一个跨度事件。
data RecordedEvent = RecordedEvent
  { reName :: !Text
  , reTimeMs :: !Int
  -- ^ 相对跨度开始的毫秒。
  , reAttributes :: [(Text, AttributeValue)]
  }

-- | 已结束的跨度。
data RecordedSpan = RecordedSpan
  { rsId :: !Int
  , rsParentId :: Maybe Int
  -- ^ 本地父跨度的编号；根跨度没有。
  , rsName :: !Text
  , rsStartedMs :: !Int
  -- ^ Unix 时间戳，毫秒。
  , rsEndedMs :: !Int
  , rsAttributes :: [(Text, AttributeValue)]
  , rsEvents :: [RecordedEvent]
  , rsLinks :: [(TelemetryCarrier, [(Text, AttributeValue)])]
  , rsStatus :: SpanStatus
  }

-- | 一次指标测量。
data RecordedMeasurement = RecordedMeasurement
  { rmName :: !Text
  , rmKind :: !Text
  -- ^ "counter"、"upDownCounter" 或 "histogram"。
  , rmValue :: !Double
  , rmAttributes :: [(Text, AttributeValue)]
  , rmContext :: Maybe Int
  -- ^ 测量所属跨度的编号；不属于任何已记录的跨度时为 Nothing。
  }

-- 一个正在记录的跨度。记录时新的条目放在前面，结束时再翻转。
data MutableSpan = MutableSpan
  { msId :: !Int
  , msParentId :: Maybe Int
  , msName :: !Text
  , msStartedMs :: !Int
  , msAttributes :: SpanAttributes
  , msEvents :: [RecordedEvent]
  , msLinks :: [(TelemetryCarrier, [(Text, AttributeValue)])]
  , msStatus :: SpanStatus
  }

data InMemoryState = InMemoryState
  { imsNextId :: !Int
  , imsSpans :: [RecordedSpan]
  , imsMeasurements :: [RecordedMeasurement]
  }

-- | 内存遥测：作为根上下文的跨度，加上它记录的跨度与测量。
data InMemoryTelemetry = InMemoryTelemetry
  { imRoot :: TelemetrySpan
  , imState :: IORef InMemoryState
  }

-- | 新建一个内存遥测上下文。
newInMemoryTelemetry :: IO InMemoryTelemetry
newInMemoryTelemetry = do
  state <- newIORef (InMemoryState {imsNextId = 1, imsSpans = [], imsMeasurements = []})
  pure (InMemoryTelemetry (recordingSpan Nothing state) state)

-- 记录指标，并带上所属跨度的编号。
inMemoryMetrics :: Maybe Int -> IORef InMemoryState -> TelemetryMetrics
inMemoryMetrics context state =
  TelemetryMetrics
    { metricCounter = \name -> pure (TelemetryCounter (record name "counter"))
    , metricUpDownCounter = \name -> pure (TelemetryCounter (record name "upDownCounter"))
    , metricHistogram = \name -> pure (TelemetryHistogram (\value attributes _ -> record name "histogram" value attributes))
    }
  where
    record name kind value attributes = modifyIORef' state $ \s ->
      s {imsMeasurements = RecordedMeasurement name kind value (omitAbsent attributes) context : imsMeasurements s}

-- 跨度的传播载体：内存实现用跨度编号标识上下文。
carrierOf :: Int -> TelemetryCarrier
carrierOf spanId = [("pi-memory-scope", "baize"), ("pi-memory-span", T.pack (show spanId))]

-- | 内存遥测的根上下文：把它作为请求的 telemetry 传入，请求的跨度就记录在这里。
inMemoryRoot :: InMemoryTelemetry -> TelemetrySpan
inMemoryRoot = imRoot

-- | 按开始顺序返回已结束的跨度。
recordedSpans :: InMemoryTelemetry -> IO [RecordedSpan]
recordedSpans telemetry = reverse . imsSpans <$> readIORef (imState telemetry)

-- | 按记录顺序返回全部测量。
recordedMeasurements :: InMemoryTelemetry -> IO [RecordedMeasurement]
recordedMeasurements telemetry = reverse . imsMeasurements <$> readIORef (imState telemetry)

-- 一个正在记录的跨度。在它下面开始的子跨度成为它的子节点。
-- 根上下文没有正在记录的跨度：它上面的事件与属性没有落点，被丢弃；在它下面开始的跨度成为根跨度。
recordingSpan :: Maybe (Int, IORef MutableSpan) -> IORef InMemoryState -> TelemetrySpan
recordingSpan current state = TelemetrySpan
  { spanMetrics = inMemoryMetrics (fst <$> current) state
  , spanPropagation =
      TelemetryPropagation
        { inject = pure (carrierOf . fst <$> current)
        , extract = const (pure (recordingSpan current state))
        }
  , startSpan = \options callback -> do
      now <- nowMillis
      links <- mapM linkCarrier (spanLinks options)
      (spanId, child) <- allocate now options links
      ref <- newIORef child
      result <- callback (recordingSpan (Just (spanId, ref)) state) `onException` settle ref
      _ <- settle ref
      pure result
  , addLink = \link -> do
      recorded <- linkCarrier link
      modifyCurrent (\s -> s {msLinks = recorded : msLinks s})
  , addEvent = \name attributes -> do
      now <- nowMillis
      modifyCurrent (\s -> s {msEvents = RecordedEvent name (now - msStartedMs s) (omitAbsent attributes) : msEvents s})
  , setAttributes = \attributes -> modifyCurrent (\s -> s {msAttributes = mergeAttributes [msAttributes s, attributes]})
  , setStatus = \status -> modifyCurrent (\s -> s {msStatus = status})
  }
  where
    -- 分配一个新的跨度。
    allocate now options links = atomicModifyIORef' state $ \s ->
      let spanId = imsNextId s
          child =
            MutableSpan
              { msId = spanId
              , msParentId = fst <$> current
              , msName = spanName options
              , msStartedMs = now
              , msAttributes = spanStartAttributes options
              , msEvents = []
              , msLinks = links
              , msStatus = SpanOk
              }
       in (s {imsNextId = spanId + 1}, (spanId, child))
    modifyCurrent f = case current of
      Nothing -> pure ()
      Just (_, ref) -> modifyIORef' ref f
    -- 链接的载体取自被链接跨度自己的传播能力。
    linkCarrier link = do
      carrier <- inject (spanPropagation (linkContext link))
      pure (fromMaybe [] carrier, omitAbsent (linkAttributes link))
    -- 结束跨度并把它移入已结束列表。
    settle ref = do
      recording <- readIORef ref
      now <- nowMillis
      modifyIORef' state (\s -> s {imsSpans = settleRecord now recording : imsSpans s})

-- 把一个正在记录的跨度变成已结束的记录。
settleRecord :: Int -> MutableSpan -> RecordedSpan
settleRecord now recording =
  RecordedSpan
    { rsId = msId recording
    , rsParentId = msParentId recording
    , rsName = msName recording
    , rsStartedMs = msStartedMs recording
    , rsEndedMs = now
    , rsAttributes = omitAbsent (msAttributes recording)
    , rsEvents = reverse (msEvents recording)
    , rsLinks = reverse (msLinks recording)
    , rsStatus = msStatus recording
    }
