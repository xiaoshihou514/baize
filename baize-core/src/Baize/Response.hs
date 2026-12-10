{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
-- 适配器生成回复用的辅助：在事件流之上管理内容块。
--
-- 各 API 适配器都按同一个模式工作：先 start，然后逐块发出更新，最后 done 或 error。
-- 这个模块把"修改回复里的某个块并发出对应事件"收在一处，适配器只需维护
-- 提供商的块下标到内容下标的映射。
--
-- 仍在增长的文字按片段缓冲：块的文本是一个惰性的拼接，只有读到它才付出拷贝的代价，
-- 所以流式输出一段很长的回答的总代价与长度成正比，与上游的 rope 字符串相同。
module Baize.Response
  ( Response
  , startResponse
  , responseSink
  , currentMessage
  , adjustResponse
    -- * 文本块
  , openText
  , appendText
  , closeText
    -- * 思考块
  , openThinking
  , appendThinking
  , appendThinkingSignature
  , closeThinking
    -- * 工具调用
  , openToolCall
  , updateToolCall
  , appendToolArguments
  , closeToolCall
    -- * 结束
  , succeed
  , failResponse
  ) where

import Baize.EventStream
import Baize.Json (JsonObject, ToolArguments (..))
import Baize.Types
import Control.Exception (SomeException)
import Control.Monad (when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 正在生成的回复：已经发出 start 的写入端，加上各块仍在增长的文字的缓冲。
data Response = Response
  { responseSink :: Sink 'Open
  , responseBuffers :: IORef (IntMap.IntMap [Text])
  -- ^ 内容下标到反序的文字片段。
  }

-- | 发出 start，开始一个回复。
startResponse :: Sink 'Pending -> IO Response
startResponse sink = do
  open <- emitStart sink
  buffers <- newIORef IntMap.empty
  pure (Response open buffers)

-- | 当前的回复快照。
currentMessage :: Response -> IO AssistantMessage
currentMessage response = sinkMessage (responseSink response)

-- | 修改回复（用量、停止原因、响应标识等）。
adjustResponse :: Response -> (AssistantMessage -> AssistantMessage) -> IO ()
adjustResponse response = adjustSinkMessage (responseSink response)

-- 修改某个内容下标处的块；下标越界时返回 False，什么都不改。
withBlock :: Response -> Int -> (AssistantContent -> AssistantContent) -> IO Bool
withBlock response index f = do
  message <- currentMessage response
  let (before, rest) = splitAt index (amContent message)
  case rest of
    (block : after) -> do
      adjustResponse response (\m -> m {amContent = before ++ f block : after})
      pure True
    [] -> pure False

-- 在回复末尾加一个块，发出它的 start 事件，返回它的内容下标。
pushBlock :: Response -> AssistantContent -> BlockEventKind -> IO Int
pushBlock response block startEvent = do
  message <- currentMessage response
  let index = length (amContent message)
  adjustResponse response (\m -> m {amContent = amContent m ++ [block]})
  emitBlock (responseSink response) index startEvent
  pure index

-- 把一段文字接到下标处的块上，块的文字保持为缓冲的惰性拼接。
grow :: Response -> Int -> (Text -> AssistantContent -> AssistantContent) -> Text -> IO Bool
grow response index setChunk delta = do
  buffers <- readIORef (responseBuffers response)
  case IntMap.lookup index buffers of
    Nothing -> pure False
    Just chunks -> do
      let chunks' = delta : chunks
      writeIORef (responseBuffers response) (IntMap.insert index chunks' buffers)
      withBlock response index (setChunk (T.concat (reverse chunks')))

dropBuffer :: Response -> Int -> IO ()
dropBuffer response index = modifyIORef' (responseBuffers response) (IntMap.delete index)

-- 文本块

-- 新建文本块，可能带有初始文字。
newTextBlock :: Response -> Text -> IO Int
newTextBlock response initial = do
  message <- currentMessage response
  let index = length (amContent message)
  modifyIORef' (responseBuffers response) (IntMap.insert index [initial | not (T.null initial)])
  pushBlock response (AText (TextContent initial Nothing)) TextStart

setTextChunk :: Text -> AssistantContent -> AssistantContent
setTextChunk value (AText block) = AText block {txText = value}
setTextChunk _ other = other

-- | 新建文本块并发出 text_start，返回它的内容下标。
openText :: Response -> Text -> IO Int
openText = newTextBlock

-- | 给文本块追加一段文字并发出 text_delta。下标处不是文本块时返回 False。
appendText :: Response -> Int -> Text -> IO Bool
appendText response index delta = do
  grown <- grow response index setTextChunk delta
  when grown (emitBlock (responseSink response) index (TextDelta delta))
  pure grown

-- | 结束文本块并发出 text_end（带完整文字）。
closeText :: Response -> Int -> IO Bool
closeText response index = do
  message <- currentMessage response
  case drop index (amContent message) of
    (AText block : _) -> do
      emitBlock (responseSink response) index (TextEnd (txText block))
      dropBuffer response index
      pure True
    _ -> pure False

-- 思考块

-- | 新建思考块并发出 thinking_start，返回它的内容下标。被屏蔽的思考可以一开始就带着不透明载荷。
openThinking :: Response -> ThinkingContent -> IO Int
openThinking response block = do
  message <- currentMessage response
  let index = length (amContent message)
  modifyIORef' (responseBuffers response) (IntMap.insert index [thText block | not (T.null (thText block))])
  pushBlock response (AThinking block) ThinkingStart

setThinkingChunk :: Text -> AssistantContent -> AssistantContent
setThinkingChunk value (AThinking block) = AThinking block {thText = value}
setThinkingChunk _ other = other

-- | 给思考块追加一段思考并发出 thinking_delta。
appendThinking :: Response -> Int -> Text -> IO Bool
appendThinking response index delta = do
  grown <- grow response index setThinkingChunk delta
  when grown (emitBlock (responseSink response) index (ThinkingDelta delta))
  pure grown

-- | 给思考块追加签名。没有签名时先补一个空串再追加，对应上游的 `signature || ""`。
appendThinkingSignature :: Response -> Int -> Text -> IO Bool
appendThinkingSignature response index signature =
  withBlock response index $ \case
    AThinking block -> AThinking block {thSignature = Just (fromMaybe "" (thSignature block) <> signature)}
    other -> other

-- | 结束思考块并发出 thinking_end（带完整思考）。
closeThinking :: Response -> Int -> IO Bool
closeThinking response index = do
  message <- currentMessage response
  case drop index (amContent message) of
    (AThinking block : _) -> do
      emitBlock (responseSink response) index (ThinkingEnd (thText block))
      dropBuffer response index
      pure True
    _ -> pure False

-- 工具调用

-- | 新建工具调用块并发出 toolcall_start。
openToolCall :: Response -> ToolCall -> IO Int
openToolCall response call = pushBlock response (AToolCall call) ToolcallStart

-- | 替换下标处的工具调用（不发出事件）。
updateToolCall :: Response -> Int -> (ToolCall -> ToolCall) -> IO Bool
updateToolCall response index f = withBlock response index $ \case
  AToolCall call -> AToolCall (f call)
  other -> other

-- | 追加一段参数原文，把部分解析出的参数写进调用，并发出 toolcall_delta。
appendToolArguments :: Response -> Int -> Text -> JsonObject -> IO Bool
appendToolArguments response index delta partialArguments = do
  updated <- updateToolCall response index (\call -> call {tcArguments = partialArguments})
  when updated (emitBlock (responseSink response) index (ToolcallDelta delta))
  pure updated

-- | 结束工具调用：写入最终解析出的参数（或解析错误），发出 toolcall_end。
closeToolCall :: Response -> Int -> ToolArguments -> IO Bool
closeToolCall response index parsed = do
  updated <- updateToolCall response index (\call -> call {tcArguments = toolArguments parsed, tcArgumentsError = toolArgumentsError parsed})
  case updated of
    False -> pure False
    True -> do
      message <- currentMessage response
      case drop index (amContent message) of
        (AToolCall call : _) -> emitBlock (responseSink response) index (ToolcallEnd call)
        _ -> pure ()
      pure True

-- 结束

-- | 以 done 结束回复。
succeed :: Response -> DoneReason -> IO ()
succeed response reason = emitDone (responseSink response) reason

-- | 以异常结束回复。
failResponse :: Response -> SomeException -> IO ()
failResponse response = failSink (responseSink response)
