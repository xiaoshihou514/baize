{-# LANGUAGE DataKinds #-}

-- 测试共用的辅助：假的 HTTP 传输与测试用的模型。
module Baize.Test.Support
  ( RecordedRequest (..)
  , fakeFetch
  , sseBody
  , testFields
  , piMessagesModel
  , expectStarted
  , readAll
  , blockKinds
  ) where

import Baize.Api
import Baize.EventStream
import Baize.Fetch
import Baize.ModelSchema
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty.HUnit

-- | 假传输记下的一次请求。
data RecordedRequest = RecordedRequest
  { recordedMethod :: Text
  , recordedUrl :: Text
  , recordedHeaders :: [(Text, Text)]
  , recordedBody :: A.Value
  }

-- | 一个假的传输：记录请求，返回给定的状态、响应头，并把响应体按给定的块逐块交出。
fakeFetch :: Int -> [(Text, Text)] -> [B.ByteString] -> IO (Fetch, IORef [RecordedRequest])
fakeFetch status headers chunks = do
  recorded <- newIORef []
  let fetch = Fetch $ \request -> do
        let body = maybe A.Null id (A.decodeStrict (requestBody request))
        modifyIORef' recorded (++ [RecordedRequest (requestMethod request) (requestUrl request) (requestHeaders request) body])
        remaining <- newIORef chunks
        pure
          HttpResponse
            { responseStatusCode = status
            , responseStatusText = if status == 200 then "OK" else "Bad Request"
            , responseHeaderList = headers
            , responseReadChunk = atomicModifyIORef' remaining $ \case
                [] -> ([], B.empty)
                (chunk : rest) -> (rest, chunk)
            , responseClose = pure ()
            }
  pure (fetch, recorded)

-- | 把若干 JSON 值编成 SSE 的 data 事件。
sseBody :: [A.Value] -> B.ByteString
sseBody values = B.concat ["data: " <> BL.toStrict (A.encode value) <> "\n\n" | value <- values]

-- | 测试用的模型字段。
testFields :: Text -> Text -> ModelFields
testFields provider modelId =
  ModelFields
    { mfId = modelId
    , mfName = modelId
    , mfProvider = provider
    , mfBaseUrl = "https://backend.test/v1/"
    , mfInput = [TextModality]
    , mfInputLimits = Nothing
    , mfCost = zeroCost {mcInput = 1, mcOutput = 2}
    , mfHeaders = []
    , mfRank = Nothing
    , mfLabel = Nothing
    , mfReasoning = True
    , mfThinkingLevelMap = Nothing
    , mfPromptCache = Nothing
    , mfContextWindow = 100000
    , mfMaxTokens = 8000
    , mfSamplingParams = Nothing
    , mfSamplingParamsByThinkingLevel = Nothing
    }

-- | 一个 pi-messages 模型。
piMessagesModel :: Text -> Model 'PiMessages
piMessagesModel provider = KnownModel WPiMessages Nothing (testFields provider "m1")

-- | 等待 start；准备阶段失败时测试失败并显示错误消息。
expectStarted :: EventStream 'Pending -> IO (EventStream 'Open)
expectStarted stream =
  awaitStart stream >>= \case
    StreamStarted open -> pure open
    SetupFailed message -> assertFailure ("准备阶段失败：" <> T.unpack (maybe "" id (amErrorMessage message)))

-- | 读到结束，返回块更新与结局。
readAll :: EventStream 'Open -> IO ([BlockEvent], StreamOutcome)
readAll = go []
  where
    go acc open =
      awaitNext open >>= \case
        BlockUpdate block -> go (block : acc) open
        StreamEnded outcome -> pure (reverse acc, outcome)

-- | 块事件的线格式名称。
blockKinds :: [BlockEvent] -> [Text]
blockKinds = map (streamEventName . EvBlock)

