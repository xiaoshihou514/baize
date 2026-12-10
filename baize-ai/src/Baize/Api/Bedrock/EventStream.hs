-- AWS 二进制事件流（application/vnd.amazon.eventstream）的编解码。
--
-- 上游用 AWS SDK（@smithy/eventstream-codec）解码 ConverseStream 的响应；白泽直接读字节。
-- 一条消息的布局（整数都是大端）：
--
-- > 总长度 (4) | 头长度 (4) | 前导 CRC32 (4) | 头 (头长度) | 负载 | 消息 CRC32 (4)
--
-- 前导 CRC 覆盖前 8 个字节，消息 CRC 覆盖它之前的全部字节。每个头是
-- 名字长度 (1) | 名字 (UTF-8) | 类型 (1) | 值，值的编码取决于类型。
-- 校验失败的消息措辞与 SDK 相同。
module Baize.Api.Bedrock.EventStream
  ( HeaderValue (..)
  , EventMessage (..)
  , crc32
  , encodeMessage
  , decodeMessage
  , takeMessages
  , forEachEventMessage
  , headerText
  ) where

import Baize.Errors (failWith)
import Data.Bits (complement, shiftL, shiftR, testBit, xor, (.&.))
import qualified Data.ByteString as B
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32, Word8)

-- | 一个头的值。
data HeaderValue
  = HeaderBool !Bool
  | HeaderByte !Int8
  | HeaderShort !Int16
  | HeaderInt !Int32
  | HeaderLong !Int64
  | HeaderBytes !B.ByteString
  | HeaderString !Text
  | HeaderTimestamp !Int64
  -- ^ Unix 毫秒。
  | HeaderUuid !B.ByteString
  -- ^ 16 个字节。
  deriving (Eq, Show)

-- | 一条解码后的消息：按出现顺序的头与原始负载。
data EventMessage = EventMessage
  { messageHeaders :: [(Text, HeaderValue)]
  , messagePayload :: !B.ByteString
  }
  deriving (Eq, Show)

-- | 字符串类型的头的值。
headerText :: Text -> EventMessage -> Maybe Text
headerText name message = case lookup name (messageHeaders message) of
  Just (HeaderString value) -> Just value
  _ -> Nothing

-- | IEEE 802.3 的 CRC32（与 zlib 相同）。逐位计算：事件流的消息很小，不值得建查找表。
crc32 :: B.ByteString -> Word32
crc32 = complement . B.foldl' step 0xFFFFFFFF
  where
    step crc byte = shiftBits (8 :: Int) (crc `xor` fromIntegral byte)
    shiftBits 0 crc = crc
    shiftBits n crc
      | testBit crc 0 = shiftBits (n - 1) ((crc `shiftR` 1) `xor` 0xEDB88320)
      | otherwise = shiftBits (n - 1) (crc `shiftR` 1)

-- 前导：总长度、头长度与前导 CRC。
preludeLength :: Int
preludeLength = 12

-- 前导加末尾的消息 CRC。
minimumMessageLength :: Int
minimumMessageLength = preludeLength + 4

-- 大端无符号整数。
readWord :: B.ByteString -> Integer
readWord = B.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0

word32At :: Int -> B.ByteString -> Word32
word32At offset bytes = fromIntegral (readWord (B.take 4 (B.drop offset bytes)))

encodeWord32 :: Word32 -> B.ByteString
encodeWord32 value = B.pack [fromIntegral (value `shiftR` shift) | shift <- [24, 16, 8, 0]]

-- 大端补码整数，宽度为字节数。
encodeSigned :: Int -> Integer -> B.ByteString
encodeSigned width value = B.pack [fromIntegral ((normalized `shiftR` (8 * i)) .&. 0xFF) | i <- [width - 1, width - 2 .. 0]]
  where
    normalized = if value < 0 then value + (1 `shiftL` (8 * width)) else value

decodeSigned :: B.ByteString -> Integer
decodeSigned bytes
  | B.null bytes = 0
  | testBit (B.head bytes) 7 = unsigned - (1 `shiftL` (8 * B.length bytes))
  | otherwise = unsigned
  where
    unsigned = readWord bytes

-- | 把头与负载编成一条完整的消息，带两个 CRC。
encodeMessage :: [(Text, HeaderValue)] -> B.ByteString -> B.ByteString
encodeMessage headers payload = body <> encodeWord32 (crc32 body)
  where
    headerBytes = B.concat (map encodeHeader headers)
    total = minimumMessageLength + B.length headerBytes + B.length payload
    prelude = encodeWord32 (fromIntegral total) <> encodeWord32 (fromIntegral (B.length headerBytes))
    body = prelude <> encodeWord32 (crc32 prelude) <> headerBytes <> payload

encodeHeader :: (Text, HeaderValue) -> B.ByteString
encodeHeader (name, value) = B.singleton (fromIntegral (B.length nameBytes)) <> nameBytes <> encodeValue value
  where
    nameBytes = TE.encodeUtf8 name
    withLength bytes = encodeSigned 2 (fromIntegral (B.length bytes)) <> bytes
    encodeValue = \case
      HeaderBool True -> B.singleton 0
      HeaderBool False -> B.singleton 1
      HeaderByte v -> B.singleton 2 <> encodeSigned 1 (fromIntegral v)
      HeaderShort v -> B.singleton 3 <> encodeSigned 2 (fromIntegral v)
      HeaderInt v -> B.singleton 4 <> encodeSigned 4 (fromIntegral v)
      HeaderLong v -> B.singleton 5 <> encodeSigned 8 (fromIntegral v)
      HeaderBytes v -> B.singleton 6 <> withLength v
      HeaderString v -> B.singleton 7 <> withLength (TE.encodeUtf8 v)
      HeaderTimestamp v -> B.singleton 8 <> encodeSigned 8 (fromIntegral v)
      HeaderUuid v -> B.singleton 9 <> v

-- | 解码一条完整的消息（字节数必须恰好是它的总长度），校验两个 CRC。
decodeMessage :: B.ByteString -> Either Text EventMessage
decodeMessage bytes
  | byteLength < minimumMessageLength = Left "Provided message too short to accommodate event stream message overhead"
  | fromIntegral (word32At 0 bytes) /= byteLength = Left "Reported message length does not match received message length"
  | expectedPrelude /= actualPrelude =
      Left
        ( "The prelude checksum specified in the message ("
            <> showText expectedPrelude
            <> ") does not match the calculated CRC32 checksum ("
            <> showText actualPrelude
            <> ")"
        )
  | expectedMessage /= actualMessage =
      Left ("The message checksum (" <> showText actualMessage <> ") did not match the expected value of " <> showText expectedMessage)
  | headerLength > byteLength - minimumMessageLength = Left "Reported header length exceeds the message length"
  | otherwise = do
      headers <- decodeHeaders (B.take headerLength (B.drop preludeLength bytes))
      pure EventMessage {messageHeaders = headers, messagePayload = B.take (byteLength - minimumMessageLength - headerLength) (B.drop (preludeLength + headerLength) bytes)}
  where
    byteLength = B.length bytes
    headerLength = fromIntegral (word32At 4 bytes)
    expectedPrelude = word32At 8 bytes
    actualPrelude = crc32 (B.take 8 bytes)
    expectedMessage = word32At (byteLength - 4) bytes
    actualMessage = crc32 (B.take (byteLength - 4) bytes)
    showText :: Word32 -> Text
    showText = T.pack . show

-- 逐个解码头。
decodeHeaders :: B.ByteString -> Either Text [(Text, HeaderValue)]
decodeHeaders bytes
  | B.null bytes = Right []
  | otherwise = do
      let nameLength = fromIntegral (B.head bytes)
          name = TE.decodeUtf8With lenientDecode (B.take nameLength (B.drop 1 bytes))
          rest = B.drop (1 + nameLength) bytes
      (tag, valueBytes) <- maybe (Left "Truncated event stream header") Right (B.uncons rest)
      (value, remaining) <- decodeValue tag valueBytes
      ((name, value) :) <$> decodeHeaders remaining

decodeValue :: Word8 -> B.ByteString -> Either Text (HeaderValue, B.ByteString)
decodeValue tag bytes = case tag of
  0 -> Right (HeaderBool True, bytes)
  1 -> Right (HeaderBool False, bytes)
  2 -> fixed 1 (HeaderByte . fromIntegral . decodeSigned)
  3 -> fixed 2 (HeaderShort . fromIntegral . decodeSigned)
  4 -> fixed 4 (HeaderInt . fromIntegral . decodeSigned)
  5 -> fixed 8 (HeaderLong . fromIntegral . decodeSigned)
  6 -> sized HeaderBytes
  7 -> sized (HeaderString . TE.decodeUtf8With lenientDecode)
  8 -> fixed 8 (HeaderTimestamp . fromIntegral . decodeSigned)
  9 -> fixed 16 HeaderUuid
  other -> Left ("Unrecognized header type tag: " <> T.pack (show other))
  where
    fixed width build
      | B.length bytes < width = Left "Truncated event stream header"
      | otherwise = Right (build (B.take width bytes), B.drop width bytes)
    sized build
      | B.length bytes < 2 = Left "Truncated event stream header"
      | otherwise =
          let size = fromIntegral (readWord (B.take 2 bytes))
              rest = B.drop 2 bytes
           in if B.length rest < size then Left "Truncated event stream header" else Right (build (B.take size rest), B.drop size rest)

-- | 从缓冲里取出全部完整的消息，返回它们与剩下的不完整字节。
takeMessages :: B.ByteString -> Either Text ([EventMessage], B.ByteString)
takeMessages buffer
  | B.length buffer < 4 = Right ([], buffer)
  | total < minimumMessageLength = Left "Provided message too short to accommodate event stream message overhead"
  | B.length buffer < total = Right ([], buffer)
  | otherwise = do
      message <- decodeMessage (B.take total buffer)
      (messages, rest) <- takeMessages (B.drop total buffer)
      pure (message : messages, rest)
  where
    total = fromIntegral (word32At 0 buffer)

-- | 从分块读取的响应体里逐条解码消息，交给回调，直到读完或回调返回 False。
-- 第一个参数读取下一块，读完时返回空字节串。结束时还有不完整的字节算出错。
forEachEventMessage :: IO B.ByteString -> (EventMessage -> IO Bool) -> IO ()
forEachEventMessage readChunk handler = loop B.empty
  where
    loop buffer = do
      chunk <- readChunk
      if B.null chunk
        then if B.null buffer then pure () else failWith "Truncated event message received."
        else case takeMessages (buffer <> chunk) of
          Left err -> failWith err
          Right (messages, rest) -> dispatch messages >>= \continue -> if continue then loop rest else pure ()
    dispatch [] = pure True
    dispatch (message : rest) = handler message >>= \continue -> if continue then dispatch rest else pure False
