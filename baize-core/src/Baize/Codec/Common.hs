{-# LANGUAGE RankNTypes #-}
-- 编解码模块共用的小工具：字符串枚举、可选字段、按 JavaScript 习惯书写的数值、保序的对象。
--
-- 上游的线格式有几条约定，这里集中实现，各实例只管字段：
--   * 可选字段缺席表示「未设置」，编码时省略而不是写 null；
--   * 字符串枚举的拼写由各类型自己的渲染函数给出，解码时反查；
--   * JavaScript 的 number 不区分整数与浮点数：整数值的浮点数写成整数，
--     整数字段读到带小数的数时四舍五入，而不是拒绝整份文件。
module Baize.Codec.Common
  ( -- * 记录的编码
    objectOf
  , encodingOf
  , optField
  , listField
  , JsNumber (..)
  , OrderedObject (..)
    -- * 字符串枚举
  , enumToJSON
  , enumToEncoding
  , parseEnum
    -- * 字段解码
  , parseInt
  , intField
  , optIntField
  , optRawField
  , objectMembers
  ) where

import Data.Aeson (Encoding, KeyValue, Object, ToJSON (..), Value (..), object, pairs, withScientific, (.=))
import qualified Data.Aeson.Encoding as E
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, explicitParseField, explicitParseFieldMaybe, (<?>), JSONPathElement (Key))
import Data.List (find)
import Data.Scientific (Scientific)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as T

-- | 由字段列表建 JSON 对象。
objectOf :: (forall e kv. KeyValue e kv => [kv]) -> Value
objectOf fields = object fields

-- | 由字段列表直接写出编码。字段按列表顺序输出，与上游的属性顺序一致。
encodingOf :: (forall e kv. KeyValue e kv => [kv]) -> Encoding
encodingOf fields = pairs (mconcat fields)

-- | 可选字段：Nothing 时省略。
optField :: (KeyValue e kv, ToJSON v) => Key -> Maybe v -> [kv]
optField name = maybe [] (\value -> [name .= value])

-- | 可选的列表字段：空列表时省略，对应上游「缺席即空」的数组字段。
listField :: (KeyValue e kv, ToJSON v) => Key -> [v] -> [kv]
listField _ [] = []
listField name values = [name .= values]

-- | 按 JavaScript 的习惯书写的数：整数值写成整数（3 而不是 3.0）。
newtype JsNumber = JsNumber Double

instance ToJSON JsNumber where
  toJSON (JsNumber d) = case integralValue d of
    Just n -> Number (fromInteger n)
    Nothing -> toJSON d
  toEncoding (JsNumber d) = case integralValue d of
    Just n -> E.integer n
    Nothing -> toEncoding d

-- | 在双精度能精确表示的范围内取整数值。
integralValue :: Double -> Maybe Integer
integralValue d
  | isNaN d || isInfinite d = Nothing
  | abs d >= 9.007_199_254_740_992e15 = Nothing
  | fromInteger rounded == d = Just rounded
  | otherwise = Nothing
  where
    rounded = round d

-- | 保持成员顺序的 JSON 对象。直接编码时按列表顺序输出；转成『Value』时顺序由键映射决定。
newtype OrderedObject v = OrderedObject [(Text, v)]

instance ToJSON v => ToJSON (OrderedObject v) where
  toJSON (OrderedObject members) = object [Key.fromText name .= value | (name, value) <- members]
  toEncoding (OrderedObject members) = pairs (mconcat [Key.fromText name .= value | (name, value) <- members])

-- | 字符串枚举编码为它的拼写。
enumToJSON :: (a -> Text) -> a -> Value
enumToJSON render = String . render

enumToEncoding :: (a -> Text) -> a -> Encoding
enumToEncoding render = E.text . render

-- | 按拼写反查字符串枚举。拼写不在枚举里时失败，并列出合法的取值。
parseEnum :: (Bounded a, Enum a) => String -> (a -> Text) -> Value -> Parser a
parseEnum name render = \case
  String t -> case find ((== t) . render) [minBound .. maxBound] of
    Just value -> pure value
    Nothing -> fail (name <> " 不认识的取值 " <> show t <> "，可取 " <> show (map render [minBound .. maxBound]))
  other -> fail (name <> " 应为字符串，实际是 " <> describe other)

-- | 整数。上游的 number 不区分整数与浮点数，读到带小数的数时四舍五入。
parseInt :: Value -> Parser Int
parseInt = withScientific "整数" fromScientific
  where
    fromScientific :: Scientific -> Parser Int
    fromScientific s = case Scientific.toBoundedInteger s of
      Just n -> pure n
      Nothing
        | abs s < 4.0e18 -> pure (round (Scientific.toRealFloat s :: Double))
        | otherwise -> fail ("整数超出范围：" <> show s)

-- | 必需的整数字段。
intField :: Object -> Key -> Parser Int
intField = explicitParseField parseInt

-- | 可选的整数字段。null 视同缺席。
optIntField :: Object -> Key -> Parser (Maybe Int)
optIntField = explicitParseFieldMaybe parseInt

-- | 可选的任意 JSON 值字段。与『.:?』不同，null 是一个合法的值，读作 Just Null。
optRawField :: Object -> Key -> Parser (Maybe Value)
optRawField o name = pure (KeyMap.lookup name o)

-- | 一个对象字段的成员，逐个交给解析函数。字段缺席或为 null 时得到空列表。
-- 键映射按键排序，所以成员的顺序是键的字典序，不是文件里的顺序。
objectMembers :: (Value -> Parser v) -> Object -> Key -> Parser [(Text, v)]
objectMembers parseValue o name = case KeyMap.lookup name o of
  Nothing -> pure []
  Just Null -> pure []
  Just (Object members) ->
    traverse
      (\(k, v) -> (Key.toText k,) <$> (parseValue v <?> Key k))
      (KeyMap.toList members)
      <?> Key name
  Just other -> fail (T.unpack (Key.toText name) <> " 应为对象，实际是 " <> describe other) <?> Key name

-- | 值的种类，用于错误信息。
describe :: Value -> String
describe = \case
  Object _ -> "对象"
  Array _ -> "数组"
  String _ -> "字符串"
  Number _ -> "数"
  Bool _ -> "布尔值"
  Null -> "null"
