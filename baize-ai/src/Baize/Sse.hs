-- 服务器发送事件（SSE）的解码，对应上游 utils/sse.ts。
--
-- 行以 LF、CRLF 或 CR 结束，空行结束一个事件。只扫描新到的字节，未结束的行在结束时读一次，
-- 所以一个分成许多块到达的大事件的代价与它的大小成线性。
module Baize.Sse
  ( ServerSentEvent (..)
  , SseDecoder
  , newSseDecoder
  , pushSse
  , endSse
  , sseEventsOf
  ) where

import Baize.Fetch (HttpResponse (..))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)

-- | 一个事件：event 字段、以换行连接的 data 行，以及用于诊断的原始行。
data ServerSentEvent = ServerSentEvent
  { sseEvent :: Maybe Text
  , sseData :: !Text
  , sseRaw :: [Text]
  }
  deriving (Eq, Show)

-- | 解码器状态。字节先按行切分再解码，所以跨块的多字节 UTF-8 字符不会被拆坏。
data SseDecoder = SseDecoder
  { pendingLine :: [B.ByteString]
  -- ^ 未结束的最后一行，反序的片段。
  , skipLeadingLf :: !Bool
  -- ^ 上一块以 CR 结束，下一块开头的 LF 与它组成 CRLF。
  , currentEvent :: Maybe Text
  , currentData :: [Text]
  -- ^ 反序。
  , currentRaw :: [Text]
  -- ^ 反序。
  }

-- | 新的解码器。
newSseDecoder :: SseDecoder
newSseDecoder = SseDecoder [] False Nothing [] []

-- | 读入下一块字节，返回这块字节结束的事件。
pushSse :: B.ByteString -> SseDecoder -> ([ServerSentEvent], SseDecoder)
pushSse bytes decoder0 = go bytes' (decoder0 {skipLeadingLf = False}) []
  where
    bytes'
      | skipLeadingLf decoder0 && not (B.null bytes) && BC.head bytes == '\n' = B.drop 1 bytes
      | otherwise = bytes
    go input decoder acc = case BC.findIndex (\c -> c == '\r' || c == '\n') input of
      Nothing
        | B.null input -> (reverse acc, decoder)
        | otherwise -> (reverse acc, decoder {pendingLine = input : pendingLine decoder})
      Just index ->
        let line = B.concat (reverse (B.take index input : pendingLine decoder))
            terminator = BC.index input index
            rest = B.drop (index + 1) input
            (rest', skipLf) = case terminator of
              '\r'
                | B.null rest -> (rest, True)
                | BC.head rest == '\n' -> (B.drop 1 rest, False)
              _ -> (rest, False)
            (event, decoder') = decodeLine (TE.decodeUtf8With lenientDecode line) decoder {pendingLine = []}
            acc' = maybe acc (: acc) event
         in if B.null rest' && skipLf
              then (reverse acc', decoder' {skipLeadingLf = True})
              else go rest' decoder' acc'

-- | 流结束：返回剩下的事件，包括没有以空行结束的最后一个事件。
endSse :: SseDecoder -> [ServerSentEvent]
endSse decoder =
  let pending = B.concat (reverse (pendingLine decoder))
      (fromLine, decoder') =
        if B.null pending then (Nothing, decoder) else decodeLine (TE.decodeUtf8With lenientDecode pending) decoder {pendingLine = []}
   in maybe [] pure fromLine ++ maybe [] pure (fst (flush decoder'))

-- 处理一行：空行结束事件；冒号开头的是注释。
decodeLine :: Text -> SseDecoder -> (Maybe ServerSentEvent, SseDecoder)
decodeLine line decoder
  | T.null line = flush decoder
  | otherwise =
      let decoder' = decoder {currentRaw = line : currentRaw decoder}
       in if T.isPrefixOf ":" line
            then (Nothing, decoder')
            else
              let (field, value0) = T.breakOn ":" line
                  value = case T.stripPrefix ":" value0 of
                    Nothing -> ""
                    Just v -> maybe v id (T.stripPrefix " " v)
               in case field of
                    "event" -> (Nothing, decoder' {currentEvent = Just value})
                    "data" -> (Nothing, decoder' {currentData = value : currentData decoder'})
                    _ -> (Nothing, decoder')

-- 结束当前事件。既没有 event 也没有 data 时不产生事件。
flush :: SseDecoder -> (Maybe ServerSentEvent, SseDecoder)
flush decoder
  | Nothing <- currentEvent decoder
  , null (currentData decoder) =
      (Nothing, decoder {currentRaw = []})
  | otherwise =
      ( Just
          ServerSentEvent
            { sseEvent = currentEvent decoder
            , sseData = T.intercalate "\n" (reverse (currentData decoder))
            , sseRaw = reverse (currentRaw decoder)
            }
      , decoder {currentEvent = Nothing, currentData = [], currentRaw = []}
      )

-- | 从响应体读取事件：返回一个动作，每次调用给出下一个事件，响应体结束后给出 Nothing。
-- 读完时释放连接。
sseEventsOf :: HttpResponse -> IO (IO (Maybe ServerSentEvent))
sseEventsOf response = do
  state <- newIORef (newSseDecoder, [], False)
  let next = do
        (decoder, buffered, finished) <- readIORef state
        case buffered of
          (event : rest) -> writeIORef state (decoder, rest, finished) >> pure (Just event)
          []
            | finished -> pure Nothing
            | otherwise -> do
                chunk <- responseReadChunk response
                if B.null chunk
                  then do
                    responseClose response
                    writeIORef state (newSseDecoder, endSse decoder, True)
                    next
                  else do
                    let (events, decoder') = pushSse chunk decoder
                    writeIORef state (decoder', events, False)
                    next
  pure next
