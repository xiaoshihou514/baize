-- 以 PCRE 实现的 ECMAScript 风格正则：JSON Schema 的 pattern、格式检查与错误分类都用它。
--
-- 上游的正则是带 u 标志的 ECMAScript 正则。这里把常见的语法差异翻译成 PCRE 的写法：
--   * 『\uXXXX』与『\u{X…}』翻译成『\x{…}』；
--   * 『.』不匹配四种行终止符（\n、\r、U+2028、U+2029）；
--   * 『\s』包含 Unicode 空白；
--   * 『$』只匹配串尾（PCRE 默认还匹配串尾换行之前）；
--   * 『[^]』匹配任意字符，『[]』什么也不匹配。
-- 总以 UTF-8 模式编译，所以码点（包括辅助平面字符）按一个字符处理，与 u 标志一致。
module Baize.Validation.Regex
  ( JsRegex
  , regexSource
  , compileJsRegex
  , compileJsRegexCaseless
  , jsRegex
  , jsRegexCaseless
  , regexTest
  ) where

import Data.Bits ((.|.))
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.IO.Unsafe (unsafePerformIO)
import Text.Regex.Base (matchTest)
import qualified Text.Regex.PCRE.ByteString as P

-- | 编译好的正则，带着它的原文。
data JsRegex = JsRegex
  { regexSource :: !Text
  -- ^ 上游写法的原文，用于错误消息。
  , regexCompiled :: !P.Regex
  }

instance Show JsRegex where
  show r = "/" <> T.unpack (regexSource r) <> "/"

-- | 编译一个 ECMAScript 风格的正则。失败时给出 PCRE 的错误说明。
compileJsRegex :: Text -> Either Text JsRegex
compileJsRegex = compileWith P.compBlank

-- | 大小写不敏感地编译，对应 i 标志。
compileJsRegexCaseless :: Text -> Either Text JsRegex
compileJsRegexCaseless = compileWith P.compCaseless

-- | 编译源码里写死的正则；写错是程序错误，直接报错。
jsRegex :: Text -> JsRegex
jsRegex source = either (error . T.unpack . ("非法的内置正则：" <>)) id (compileJsRegex source)

-- | 『jsRegex』的大小写不敏感版本。
jsRegexCaseless :: Text -> JsRegex
jsRegexCaseless source = either (error . T.unpack . ("非法的内置正则：" <>)) id (compileJsRegexCaseless source)

-- | 正则是否在文本的某处匹配，对应 RegExp.prototype.test。
regexTest :: JsRegex -> Text -> Bool
regexTest r = matchTest (regexCompiled r) . TE.encodeUtf8

compileWith :: P.CompOption -> Text -> Either Text JsRegex
compileWith extra source =
  -- PCRE 的编译没有可观察的副作用，只是接口放在 IO 里。
  case unsafePerformIO (P.compile options P.execBlank (TE.encodeUtf8 (translate source))) of
    Left (_, message) -> Left (T.pack message)
    Right compiled -> Right (JsRegex source compiled)
  where
    options = P.compUTF8 .|. P.compDollarEndOnly .|. extra

-- 把 ECMAScript 的语法改写成 PCRE 的等价写法。
translate :: Text -> Text
translate = T.pack . outside . T.unpack
  where
    outside :: String -> String
    outside [] = []
    outside ('\\' : rest) = escape False rest outside
    outside ('[' : '^' : ']' : rest) = "[\\s\\S]" ++ outside rest
    outside ('[' : ']' : rest) = "(?!)" ++ outside rest
    outside ('[' : '^' : rest) = "[^" ++ inside rest
    outside ('[' : rest) = '[' : inside rest
    outside ('.' : rest) = "[^\\n\\r\\x{2028}\\x{2029}]" ++ outside rest
    outside (c : rest) = c : outside rest

    -- 字符类内部：只翻译转义，遇到未转义的『]』回到外部。
    inside :: String -> String
    inside [] = []
    inside ('\\' : rest) = escape True rest inside
    inside (']' : rest) = ']' : outside rest
    inside (c : rest) = c : inside rest

    escape :: Bool -> String -> (String -> String) -> String
    escape inClass rest continue = case rest of
      'u' : '{' : more
        | (hex, '}' : after) <- span isHexDigit more
        , not (null hex) ->
            "\\x{" ++ hex ++ "}" ++ continue after
      'u' : a : b : c : d : after
        | all isHexDigit [a, b, c, d] -> "\\x{" ++ [a, b, c, d] ++ "}" ++ continue after
      p : '{' : more
        | p == 'p' || p == 'P'
        , (name, '}' : after) <- break (== '}') more ->
            '\\' : p : '{' : propertyName name ++ "}" ++ continue after
      's' : after
        | inClass -> unicodeSpaces ++ continue after
        | otherwise -> "[" ++ unicodeSpaces ++ "]" ++ continue after
      'S' : after
        | not inClass -> "[^" ++ unicodeSpaces ++ "]" ++ continue after
      c : after -> '\\' : c : continue after
      [] -> "\\"

    unicodeSpaces = "\\s\\x{a0}\\x{feff}\\x{2028}\\x{2029}\\p{Zs}"

-- ECMAScript 的 Unicode 属性名（长名、General_Category=、Script=）换成 PCRE 认识的短名。
propertyName :: String -> String
propertyName name = case break (== '=') name of
  (key, '=' : value)
    | key `elem` ["General_Category", "gc"] -> shortCategory value
    | key `elem` ["Script", "sc", "Script_Extensions", "scx"] -> value
  _ -> shortCategory name
  where
    shortCategory n = maybe n id (lookup n categories)
    categories =
      [ ("Letter", "L"), ("Cased_Letter", "L&"), ("Uppercase_Letter", "Lu"), ("Lowercase_Letter", "Ll")
      , ("Titlecase_Letter", "Lt"), ("Modifier_Letter", "Lm"), ("Other_Letter", "Lo")
      , ("Mark", "M"), ("Combining_Mark", "M"), ("Nonspacing_Mark", "Mn"), ("Spacing_Mark", "Mc"), ("Enclosing_Mark", "Me")
      , ("Number", "N"), ("Decimal_Number", "Nd"), ("digit", "Nd"), ("Letter_Number", "Nl"), ("Other_Number", "No")
      , ("Punctuation", "P"), ("punct", "P"), ("Symbol", "S"), ("Math_Symbol", "Sm"), ("Currency_Symbol", "Sc")
      , ("Separator", "Z"), ("Space_Separator", "Zs"), ("Line_Separator", "Zl"), ("Paragraph_Separator", "Zp")
      , ("Other", "C"), ("Control", "Cc"), ("cntrl", "Cc"), ("Format", "Cf"), ("Private_Use", "Co"), ("Unassigned", "Cn")
      ]
