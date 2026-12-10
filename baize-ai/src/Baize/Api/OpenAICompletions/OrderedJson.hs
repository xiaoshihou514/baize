-- 保留对象成员顺序的 JSON 值。
--
-- aeson 的对象按键的字典序保存，而上游把 OpenRouter 的 reasoning_details 原样 JSON.stringify 进
-- 思考块的签名、把错误体原样拼进错误消息，两处的文字都依赖线上的成员顺序。这里用 aeson 的词法
-- 记号读取 JSON，保留成员出现的顺序，再按 JSON.stringify 的规则写回文字。
module Baize.Api.OpenAICompletions.OrderedJson
  ( OrderedJson (..)
  , parseOrderedJson
  , parseOrderedJsonText
  , orderedToValue
  , stringifyOrdered
  , orderedMember
  , orderedText
  , isTruthy
  , jsString
  ) where

import Baize.Json (JsonValue)
import Baize.Validation.JsText (jsNumberText, jsStringLiteral, jsonStringify)
import qualified Data.Aeson as A
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (Lit (..), TkArray (..), TkRecord (..), Tokens (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | 一个 JSON 值。对象的成员按线上出现的顺序保存；标量用 aeson 的值表示。
data OrderedJson
  = OObject [(Text, OrderedJson)]
  | OArray [OrderedJson]
  | OScalar JsonValue
  -- ^ 字符串、数、布尔或 null。
  deriving (Eq, Show)

-- | 严格地读取一段 UTF-8 的 JSON 文本，对应 JSON.parse。不合法时为 Nothing。
-- 重复的键与 JSON.parse 一样取最后的值，位置保持第一次出现的位置。
parseOrderedJson :: B.ByteString -> Maybe OrderedJson
parseOrderedJson bytes = case value (bsToTokens bytes) of
  Just (parsed, rest) | BC.all isJsonSpace rest -> Just parsed
  _ -> Nothing
  where
    isJsonSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

    value :: Tokens k e -> Maybe (OrderedJson, k)
    value = \case
      TkLit LitNull k -> Just (OScalar A.Null, k)
      TkLit LitTrue k -> Just (OScalar (A.Bool True), k)
      TkLit LitFalse k -> Just (OScalar (A.Bool False), k)
      TkText t k -> Just (OScalar (A.String t), k)
      TkNumber n k -> case toEitherValue (TkNumber n ()) :: Either () (JsonValue, ()) of
        Right (number, ()) -> Just (OScalar number, k)
        Left () -> Nothing
      TkArrayOpen array -> items [] array
      TkRecordOpen record -> members [] record
      TkErr _ -> Nothing

    items :: [OrderedJson] -> TkArray k e -> Maybe (OrderedJson, k)
    items acc = \case
      TkItem tokens -> do
        (item, rest) <- value tokens
        items (item : acc) rest
      TkArrayEnd k -> Just (OArray (reverse acc), k)
      TkArrayErr _ -> Nothing

    members :: [(Text, OrderedJson)] -> TkRecord k e -> Maybe (OrderedJson, k)
    members acc = \case
      TkPair key tokens -> do
        (member, rest) <- value tokens
        let name = Key.toText key
            acc'
              | any ((== name) . fst) acc = [(k, if k == name then member else v) | (k, v) <- acc]
              | otherwise = (name, member) : acc
        members acc' rest
      TkRecordEnd k -> Just (OObject (reverse acc), k)
      TkRecordErr _ -> Nothing

-- | 同『parseOrderedJson』，读取文本。
parseOrderedJsonText :: Text -> Maybe OrderedJson
parseOrderedJsonText = parseOrderedJson . TE.encodeUtf8

-- | 换成 aeson 的值（成员顺序丢失）。
orderedToValue :: OrderedJson -> JsonValue
orderedToValue = \case
  OObject fields -> A.Object (KeyMap.fromList [(Key.fromText k, orderedToValue v) | (k, v) <- fields])
  OArray elements -> A.toJSON (map orderedToValue elements)
  OScalar scalar -> scalar

-- | JSON.stringify：没有空白的紧凑形式，对象成员按保存的顺序。
stringifyOrdered :: OrderedJson -> Text
stringifyOrdered = \case
  OObject fields -> "{" <> T.intercalate "," [jsStringLiteral k <> ":" <> stringifyOrdered v | (k, v) <- fields] <> "}"
  OArray elements -> "[" <> T.intercalate "," (map stringifyOrdered elements) <> "]"
  OScalar scalar -> jsonStringify scalar

-- | 对象的一个成员；不是对象或没有这个成员时为 Nothing。
orderedMember :: Text -> OrderedJson -> Maybe OrderedJson
orderedMember name = \case
  OObject fields -> lookup name fields
  _ -> Nothing

-- | 字符串值的文字。
orderedText :: OrderedJson -> Maybe Text
orderedText = \case
  OScalar (A.String t) -> Just t
  _ -> Nothing

-- | JavaScript 的真值判断：null、false、0 与空串为假，其余（包括空对象与空数组）为真。
isTruthy :: OrderedJson -> Bool
isTruthy = \case
  OScalar A.Null -> False
  OScalar (A.Bool b) -> b
  OScalar (A.Number n) -> n /= 0
  OScalar (A.String s) -> not (T.null s)
  _ -> True

-- | String(value)：字符串原样，数按 JavaScript 的写法，对象是 "[object Object]"，数组逐项以逗号连接。
jsString :: OrderedJson -> Text
jsString = \case
  OScalar (A.String s) -> s
  OScalar (A.Number n) -> jsNumberText n
  OScalar (A.Bool True) -> "true"
  OScalar (A.Bool False) -> "false"
  OScalar A.Null -> "null"
  OScalar other -> jsonStringify other
  OObject _ -> "[object Object]"
  OArray elements -> T.intercalate "," (map arrayItem elements)
  where
    -- 数组里的 null 在 String() 下是空串。
    arrayItem = \case
      OScalar A.Null -> ""
      other -> jsString other
