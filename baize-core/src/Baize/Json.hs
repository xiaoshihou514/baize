-- JSON 工具：上游 types.ts 的 JsonObject/JsonValue 约定、json-parse.ts 的容错解析。
module Baize.Json
  ( JsonObject
  , JsonValue
  , objectFromList
  , jsonMembers
  , jsonLookup
  , jsonText
  , jsonInt
  , jsonDouble
  , jsonBool
  , jsonList
  , jsonValueObject
  , repairJson
  , parseJsonWithRepair
  , parseJsonWithRepairBytes
  , parseJsonObjectWithRepair
  , ToolArguments (..)
  , parseToolCallArguments
  , canonicalEncode
  , canonicalJsonText
  ) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit, ord)
import Data.List (sortOn)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Vector as V

-- | JSON 对象。对应上游的 JsonObject。
type JsonObject = A.Object

-- | 任意 JSON 值。对应上游的 JsonValue。
type JsonValue = A.Value

objectFromList :: [(Text, JsonValue)] -> JsonObject
objectFromList = KeyMap.fromList . map (\(k, v) -> (Key.fromText k, v))

jsonMembers :: JsonObject -> [(Text, JsonValue)]
jsonMembers = map (\(k, v) -> (Key.toText k, v)) . KeyMap.toList

jsonLookup :: Text -> JsonObject -> Maybe JsonValue
jsonLookup name = KeyMap.lookup (Key.fromText name)

jsonText :: JsonValue -> Maybe Text
jsonText (A.String t) = Just t
jsonText _ = Nothing

-- | 整数值。带小数部分的数字不是整数，除非小数部分为零（上游的 number 不区分二者）。
jsonInt :: JsonValue -> Maybe Int
jsonInt (A.Number n) = Scientific.toBoundedInteger n
jsonInt _ = Nothing

jsonDouble :: JsonValue -> Maybe Double
jsonDouble (A.Number n) = Just (Scientific.toRealFloat n)
jsonDouble _ = Nothing

jsonBool :: JsonValue -> Maybe Bool
jsonBool (A.Bool b) = Just b
jsonBool _ = Nothing

jsonList :: JsonValue -> Maybe [JsonValue]
jsonList (A.Array a) = Just (V.toList a)
jsonList _ = Nothing

jsonValueObject :: JsonValue -> Maybe JsonObject
jsonValueObject (A.Object o) = Just o
jsonValueObject _ = Nothing

-- | 修复字符串字面量里的两类畸形 JSON：转义原始控制字符，把无效转义前的反斜杠加倍。
repairJson :: Text -> Text
repairJson input = T.pack (go (T.unpack input) False)
  where
    go [] _ = []
    go (c : rest) inString
      | not inString = c : go rest (c == '"')
      | c == '"' = c : go rest False
      | c == '\\' = case rest of
          [] -> "\\\\"
          (next : rest')
            | next == 'u'
            , Just code <- hexEscape rest' ->
                let after = drop 4 rest'
                 in if
                      -- 成对的代理项原样保留。
                      | isHigh code
                      , ('\\' : 'u' : lowRest) <- after
                      , Just low <- hexEscape lowRest
                      , isLow low ->
                          '\\' : 'u' : take 4 rest' ++ '\\' : 'u' : take 4 lowRest ++ go (drop 4 lowRest) True
                      -- 孤立的代理项：JSON.parse 接受它们，但 Text 存不下、aeson 拒绝它们，
                      -- 所以换成 U+FFFD，与流式解析的显示一致。
                      | isHigh code || isLow code -> "\\ufffd" ++ go after True
                      | otherwise -> '\\' : 'u' : take 4 rest' ++ go after True
            | next == 'u' -> "\\\\" ++ go rest True
            | next `elem` ("\"\\/bfnrt" :: String) -> '\\' : next : go rest' True
            | otherwise -> "\\\\" ++ go rest True
      | c <= '\x1f' = escapeControl c ++ go rest True
      | otherwise = c : go rest True
    hexEscape digits =
      let hex = take 4 digits
       in if length hex == 4 && all isHexDigit hex then Just (foldl (\acc d -> acc * 16 + digitToInt d) 0 hex) else Nothing
    isHigh code = code >= 0xD800 && code <= (0xDBFF :: Int)
    isLow code = code >= 0xDC00 && code <= (0xDFFF :: Int)
    escapeControl c = case c of
      '\b' -> "\\b"
      '\f' -> "\\f"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ -> "\\u" ++ pad (showHex (ord c))
    pad h = replicate (4 - length h) '0' ++ h
    showHex n
      | n < 16 = [hexDigit n]
      | otherwise = showHex (n `div` 16) ++ [hexDigit (n `mod` 16)]
    hexDigit d
      | d < 10 = chr (ord '0' + d)
      | otherwise = chr (ord 'a' + d - 10)

-- | 先按严格 JSON 解析；失败时解析『repairJson』修复过的文本。
parseJsonWithRepairBytes :: B.ByteString -> Either String JsonValue
parseJsonWithRepairBytes bytes = case A.eitherDecodeStrict bytes of
  Right value -> Right value
  Left err ->
    let original = TE.decodeUtf8With lenientDecode bytes
        repaired = repairJson original
     in if repaired /= original then A.eitherDecodeStrict (TE.encodeUtf8 repaired) else Left err

-- | 『parseJsonWithRepairBytes』的 Text 版本。
parseJsonWithRepair :: Text -> Either String JsonValue
parseJsonWithRepair = parseJsonWithRepairBytes . TE.encodeUtf8

-- | 解析一个 JSON 对象；其他值视为失败。
parseJsonObjectWithRepair :: Text -> Either String JsonObject
parseJsonObjectWithRepair text = parseJsonWithRepair text >>= \case
  A.Object o -> Right o
  _ -> Left "JSON 值不是对象"

-- | 一次工具调用参数解析的结果。
data ToolArguments = ToolArguments
  { toolArguments :: !JsonObject
  -- ^ 解析出的参数；失败时是空对象。
  , toolArgumentsError :: Maybe Text
  -- ^ 失败原因；只有语法错误才附带不超过 256 个字符的原文预览。
  }

-- | 解析已结束的工具调用参数原文。
--
-- 与流式解析不同，这里不保留不完整的前缀：调用结束后原文不是合法的 JSON 对象，
-- 就说明模型发来了畸形参数。此时『toolArguments』为空对象，『toolArgumentsError』说明问题。
parseToolCallArguments :: Maybe Text -> ToolArguments
parseToolCallArguments Nothing = ToolArguments mempty Nothing
parseToolCallArguments (Just text)
  | T.null (T.strip text) = ToolArguments mempty Nothing
  | otherwise = case parseJsonWithRepair text of
      Right (A.Object object) -> ToolArguments object Nothing
      Right _ -> failure "工具参数必须是 JSON 对象"
      Left message -> failure ("无法解析工具参数：" <> T.pack message <> "\n\n参数原文预览：\n" <> preview)
  where
    failure message = ToolArguments mempty (Just message)
    preview =
      let (prefix, rest) = T.splitAt 256 text
       in if T.null rest then prefix else prefix <> "…"

-- | 键按字典序排列的确定性编码。用于需要跨进程保持一致的哈希。
canonicalEncode :: JsonValue -> BL.ByteString
canonicalEncode = A.encode . sortKeys
  where
    sortKeys :: JsonValue -> JsonValue
    sortKeys (A.Object o) =
      A.Object (KeyMap.fromList [(Key.fromText k, sortKeys v) | (k, v) <- sortOn fst (jsonMembers o)])
    sortKeys (A.Array a) = A.Array (V.map sortKeys a)
    sortKeys v = v

-- | 『canonicalEncode』的 Text 版本。
canonicalJsonText :: JsonValue -> Text
canonicalJsonText = TE.decodeUtf8With lenientDecode . BL.toStrict . canonicalEncode
