-- JavaScript 的文本约定：JSON.stringify 的紧凑与缩进输出、Number 与字符串的互转。
--
-- 上游的错误消息与参数回显都由 JSON.stringify 与 String(number) 生成，这里逐条照搬它们的规则，
-- 让文本一字不差。注意：aeson 的对象（KeyMap）按键的字典序保存，不保留插入顺序，
-- 所以对象的键按字典序输出，而 JSON.stringify 按插入顺序输出。
module Baize.Validation.JsText
  ( jsonStringify
  , jsonStringifyPretty
  , jsStringLiteral
  , jsNumberText
  , jsDoubleText
  , jsStringToNumber
  , jsTrim
  , isJsWhitespace
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (digitToInt, intToDigit, isDigit, isHexDigit, ord)
import Data.List (intersperse)
import qualified Data.Scientific as Sci
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B
import qualified Data.Vector as V
import Numeric (floatToDigits, showHex)

-- | JSON.stringify(value)：没有空白的紧凑形式。
jsonStringify :: Value -> Text
jsonStringify = TL.toStrict . B.toLazyText . compact

-- | JSON.stringify(value, null, 2)：两个空格缩进。
jsonStringifyPretty :: Value -> Text
jsonStringifyPretty = TL.toStrict . B.toLazyText . pretty ""

compact :: Value -> B.Builder
compact value = case value of
  Object o
    | KeyMap.null o -> "{}"
    | otherwise ->
        "{" <> mconcat (intersperse "," [stringBuilder (Key.toText k) <> ":" <> compact v | (k, v) <- KeyMap.toList o]) <> "}"
  Array a
    | V.null a -> "[]"
    | otherwise -> "[" <> mconcat (intersperse "," (map compact (V.toList a))) <> "]"
  other -> scalar other

pretty :: B.Builder -> Value -> B.Builder
pretty indent value = case value of
  Object o
    | KeyMap.null o -> "{}"
    | otherwise ->
        let inner = indent <> "  "
            members = [inner <> stringBuilder (Key.toText k) <> ": " <> pretty inner v | (k, v) <- KeyMap.toList o]
         in "{\n" <> mconcat (intersperse ",\n" members) <> "\n" <> indent <> "}"
  Array a
    | V.null a -> "[]"
    | otherwise ->
        let inner = indent <> "  "
            items = [inner <> pretty inner v | v <- V.toList a]
         in "[\n" <> mconcat (intersperse ",\n" items) <> "\n" <> indent <> "]"
  other -> scalar other

scalar :: Value -> B.Builder
scalar value = case value of
  String s -> stringBuilder s
  Number n ->
    -- JSON 没有 NaN 与无穷，JSON.stringify 把它们写成 null。
    let d = Sci.toRealFloat n :: Double
     in if isInfinite d || isNaN d then "null" else B.fromText (jsDoubleText d)
  Bool True -> "true"
  Bool False -> "false"
  Null -> "null"
  _ -> compact value

-- | 一个字符串的 JSON 字面量，带引号，对应 JSON.stringify(string)。
jsStringLiteral :: Text -> Text
jsStringLiteral = TL.toStrict . B.toLazyText . stringBuilder

stringBuilder :: Text -> B.Builder
stringBuilder s = B.singleton '"' <> T.foldr (\c acc -> escapeChar c <> acc) mempty s <> B.singleton '"'
  where
    escapeChar c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\b' -> "\\b"
      '\f' -> "\\f"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _
        | ord c < 0x20 -> B.fromString ("\\u" ++ pad (showHex (ord c) ""))
        | otherwise -> B.singleton c
    pad h = replicate (4 - length h) '0' ++ h

-- | String(number)：一个 JSON 数按 JavaScript 双精度数的规则写出。
jsNumberText :: Sci.Scientific -> Text
jsNumberText = jsDoubleText . Sci.toRealFloat

-- | Number::toString：最短的能还原同一个双精度数的十进制写法，按 ECMAScript 的规则选择定点或指数形式。
jsDoubleText :: Double -> Text
jsDoubleText d
  | isNaN d = "NaN"
  | isInfinite d = if d > 0 then "Infinity" else "-Infinity"
  | d == 0 = "0"
  | d < 0 = "-" <> jsDoubleText (negate d)
  | otherwise = T.pack (render (floatToDigits 10 d))
  where
    render (digits, n)
      | k <= n && n <= 21 = ds ++ replicate (n - k) '0'
      | 0 < n && n <= 21 = take n ds ++ "." ++ drop n ds
      | -6 < n && n <= 0 = "0." ++ replicate (negate n) '0' ++ ds
      | otherwise =
          let e = n - 1
              sign = if e >= 0 then "+" else "-"
              mantissa = case ds of
                [single] -> [single]
                first : rest -> first : '.' : rest
                [] -> "0"
           in mantissa ++ "e" ++ sign ++ show (abs e)
      where
        ds = map intToDigit digits
        k = length digits

-- | JavaScript 的空白与行终止符，String.prototype.trim 去掉的就是它们。
isJsWhitespace :: Char -> Bool
isJsWhitespace c =
  c `elem` ("\t\n\v\f\r \x00a0\x1680\x2028\x2029\x202f\x205f\x3000\xfeff" :: String)
    || (c >= '\x2000' && c <= '\x200a')

-- | String.prototype.trim。
jsTrim :: Text -> Text
jsTrim = T.dropAround isJsWhitespace

-- | Number(string)，即一元加号：去掉两端空白，空串为 0，接受十六进制、八进制、二进制前缀、
-- Infinity 与十进制写法。不是数时为 Nothing（对应 NaN）。
jsStringToNumber :: Text -> Maybe Double
jsStringToNumber raw = case T.unpack (jsTrim raw) of
  "" -> Just 0
  '0' : x : digits
    | x `elem` ("xX" :: String) -> radix 16 isHexDigit digits
    | x `elem` ("oO" :: String) -> radix 8 (`elem` ("01234567" :: String)) digits
    | x `elem` ("bB" :: String) -> radix 2 (`elem` ("01" :: String)) digits
  '+' : rest -> unsigned rest
  '-' : rest -> negate <$> unsigned rest
  rest -> unsigned rest
  where
    radix :: Integer -> (Char -> Bool) -> String -> Maybe Double
    radix base valid digits
      | not (null digits) && all valid digits =
          Just (fromInteger (foldl (\acc c -> acc * base + toInteger (digitToInt c)) 0 digits))
      | otherwise = Nothing

    unsigned :: String -> Maybe Double
    unsigned "Infinity" = Just (1 / 0)
    unsigned s =
      let (intPart, afterInt) = span isDigit s
          (fracPart, afterFrac) = case afterInt of
            '.' : more -> span isDigit more
            _ -> ("", afterInt)
          mantissaOk = not (null intPart) || not (null fracPart)
       in if not mantissaOk
            then Nothing
            else do
              expPart <- case afterFrac of
                "" -> Just 0
                e : more | e `elem` ("eE" :: String) -> exponentOf more
                _ -> Nothing
              let coefficient = read (if null (intPart ++ fracPart) then "0" else intPart ++ fracPart) :: Integer
                  power = expPart - toInteger (length fracPart)
              Just (scientificToDouble coefficient power)

    exponentOf :: String -> Maybe Integer
    exponentOf s = case s of
      '+' : ds | digitsOnly ds -> Just (read ds)
      '-' : ds | digitsOnly ds -> Just (negate (read ds))
      ds | digitsOnly ds -> Just (read ds)
      _ -> Nothing

    digitsOnly ds = not (null ds) && all isDigit ds

    -- 极大或极小的指数直接得到无穷或零，免得构造巨大的整数。
    scientificToDouble :: Integer -> Integer -> Double
    scientificToDouble c e
      | c == 0 = 0
      | magnitude > 400 = 1 / 0
      | magnitude < -400 = 0
      | otherwise = Sci.toRealFloat (Sci.scientific c (fromInteger e))
      where
        magnitude = toInteger (length (show c)) + e
