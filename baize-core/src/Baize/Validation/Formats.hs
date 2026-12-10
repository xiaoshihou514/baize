-- 格式检查，对应上游 pi-schema 的 formats（改编自 TypeBox 1.3.27）。
--
-- 收录的格式与上游相同，只缺 idn-hostname（需要 IDNA 的码点表与 NFC 规范化，依赖里没有）。
-- 几处近似：
--   * hostname 的 punycode 标签只检查能否解码、解码后是否含非 ASCII 字符，不查 IDNA 的上下文规则；
--   * idn-email 不先做 NFC 规范化；
--   * url、iri、iri-reference 依赖 WHATWG 的 URL 解析，这里用 "Baize.Validation.Uri" 的近似判定；
--   * regex 以 PCRE 能否编译为准，而上游以 ECMAScript 能否编译为准。
module Baize.Validation.Formats
  ( standardFormats
  , isDate
  , isTime
  , isDateTime
  , isHostname
  , punycodeDecode
  ) where

import Baize.Validation.Regex (JsRegex, compileJsRegex, jsRegex, jsRegexCaseless, regexTest)
import Baize.Validation.Uri (canParseUrl, canParseUrlWithBase)
import Data.Char (GeneralCategory (..), chr, generalCategory, isAscii, isDigit, ord)
import Data.Either (isRight)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | 按名字的格式检查。传给校验器的『optFormats』。
standardFormats :: Map Text (Text -> Bool)
standardFormats =
  Map.fromList
    [ ("date", isDate)
    , ("date-time", isDateTime)
    , ("duration", regexTest durationRe)
    , ("email", regexTest emailRe)
    , ("hostname", isHostname)
    , ("idn-email", regexTest idnEmailRe)
    , ("ipv4", regexTest ipv4Re)
    , ("ipv6", regexTest ipv6Re)
    , ("iri", isIri)
    , ("iri-reference", isIriReference)
    , ("json-pointer", regexTest jsonPointerRe)
    , ("json-pointer-uri-fragment", regexTest jsonPointerUriFragmentRe)
    , ("regex", isRegex)
    , ("relative-json-pointer", regexTest relativeJsonPointerRe)
    , ("time", isTime)
    , ("uri", regexTest uriRe)
    , ("uri-reference", regexTest uriReferenceRe)
    , ("uri-template", regexTest uriTemplateRe)
    , ("url", canParseUrl)
    , ("uuid", regexTest uuidRe)
    ]

-- | 日期：YYYY-MM-DD，月与日在合法范围内（闰年的二月有 29 日）。
isDate :: Text -> Bool
isDate value = case T.unpack value of
  [y1, y2, y3, y4, '-', m1, m2, '-', d1, d2]
    | all isDigit [y1, y2, y3, y4, m1, m2, d1, d2] ->
        let year = digits [y1, y2, y3, y4]
            month = digits [m1, m2]
            day = digits [d1, d2]
         in month >= 1 && month <= 12 && day >= 1 && day <= daysIn year month
  _ -> False
  where
    daysIn year month
      | month == 2 && leap year = 29
      | otherwise = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31] !! (month - 1)
    leap year = year `mod` 4 == 0 && (year `mod` 100 /= 0 || year `mod` 400 == 0)

-- | 时间：HH:MM:SS[.frac] 加时区（Z 或 ±HH:MM，必须有）。闰秒只能出现在 UTC 的 23:59:60。
isTime :: Text -> Bool
isTime value = case T.unpack value of
  h1 : h2 : ':' : n1 : n2 : ':' : s1 : s2 : rest
    | all isDigit [h1, h2, n1, n2, s1, s2] ->
        let hour = digits [h1, h2]
            minute = digits [n1, n2]
            second = digits [s1, s2]
         in case zone (dropFraction rest) of
              Nothing -> False
              Just (sign, zoneHour, zoneMinute)
                | hour > 23 || minute > 59 || second > 60 -> False
                | zoneHour > 23 || zoneMinute > 59 -> False
                | second < 60 -> True
                | otherwise ->
                    let total = hour * 60 + minute - sign * (zoneHour * 60 + zoneMinute)
                     in total `mod` 1440 == 1439
  _ -> False
  where
    dropFraction ('.' : more) = case span isDigit more of
      (fraction, after) | not (null fraction) -> after
      _ -> '.' : more
    dropFraction other = other
    zone :: String -> Maybe (Int, Int, Int)
    zone s = case s of
      [z] | z == 'Z' || z == 'z' -> Just (1, 0, 0)
      [sign, a, b, ':', c, d]
        | sign `elem` ("+-" :: String) && all isDigit [a, b, c, d] ->
            Just (if sign == '-' then -1 else 1, digits [a, b], digits [c, d])
      _ -> Nothing

-- | 日期时间：日期、T（大小写均可）、时间。
isDateTime :: Text -> Bool
isDateTime value = case T.split (\c -> c == 'T' || c == 't') value of
  [date, time] -> isDate date && isTime time
  _ -> False

digits :: String -> Int
digits = foldl (\acc c -> acc * 10 + (ord c - ord '0')) 0

-- | 主机名：总长不超过 253，不以点结尾，每个标签 1 到 63 个字符，
-- 是 LDH 标签（字母、数字、连字符，不以连字符开头或结尾，第 3、4 位不能同为连字符），
-- 或者是能解码的 punycode 标签（xn-- 开头）。
isHostname :: Text -> Bool
isHostname value
  | T.null value || T.length value > 253 = False
  | T.last value == '.' = False
  | otherwise = all label (T.splitOn "." value)
  where
    label l = T.length l > 0 && T.length l <= 63 && (punyLabel l || asciiLabel l)
    asciiLabel l =
      T.head l /= '-'
        && T.last l /= '-'
        && T.take 2 (T.drop 2 l) /= "--"
        && T.all (\c -> isAscii c && (c == '-' || isDigit c || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'])) l
    punyLabel l
      | T.toLower (T.take 4 l) /= "xn--" = False
      | otherwise =
          let body = T.toLower (T.drop 4 l)
           in case T.breakOnEnd "-" body of
                ("-", _) -> False
                _ -> case punycodeDecode body of
                  Just decoded -> T.any (not . isAscii) decoded && isUnicodeLabel decoded
                  Nothing -> False

-- U-label 的规则（RFC 5891、5892）：连字符的位置、不以组合符开头、允许的通用类别、
-- 禁用的例外码点与上下文规则。不含 Bidi 规则与 A-label 的长度上限。
isUnicodeLabel :: Text -> Bool
isUnicodeLabel value = case T.unpack value of
  [] -> False
  cs@(first : _) ->
    first /= '-'
      && last cs /= '-'
      && take 2 (drop 2 cs) /= "--"
      && not (isMark first)
      && all permitted cs
      && not (any (`elem` disallowed) cs)
      && and (zipWith3 contextOk (Nothing : map Just cs) cs (map Just (drop 1 cs) ++ [Nothing]))
      && ('\x30fb' `notElem` cs || any (regexTest japaneseRe . T.singleton) cs)
  where
    isMark c = generalCategory c `elem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark]
    permitted c =
      generalCategory c `elem` [UppercaseLetter, LowercaseLetter, TitlecaseLetter, ModifierLetter, OtherLetter, DecimalNumber, NonSpacingMark, SpacingCombiningMark]
        || c `elem` ("-+.,:/" :: String)
        || c `elem` ("\x00b7\x0375\x05f3\x05f4\x200c\x200d\x30fb\x00df\x03c2\x06fd\x06fe\x0f0b\x3007" :: String)
    disallowed = "\x0640\x07fa\x302e\x302f\x3031\x3032\x3033\x3034\x3035\x303b" :: String
    script re = maybe False (regexTest re . T.singleton)
    contextOk prev c next = case c of
      '\x00b7' -> prev == Just 'l' && next == Just 'l'
      '\x0375' -> script greekRe next
      '\x05f3' -> script hebrewRe prev
      '\x05f4' -> script hebrewRe prev
      '\x200c' -> maybe False (\p -> ord p >= 0x80 || p `elem` viramas) prev
      '\x200d' -> maybe False (`elem` viramas) prev
      _ -> True
    viramas = map chr [0x094d, 0x09cd, 0x0a4d, 0x0acd, 0x0b4d, 0x0bcd, 0x0c4d, 0x0ccd, 0x0d3b, 0x0d3c, 0x0d4d, 0x0dca, 0x1b44, 0x1baa, 0x1bab, 0xa9c0, 0x11046, 0x1107f, 0x110b9, 0x11133, 0x11134, 0x111c0, 0x11235, 0x1134d, 0x11442, 0x114c2, 0x115bf, 0x1163f, 0x116b6, 0x11c3f, 0x11d44, 0x11d45]

greekRe :: JsRegex
greekRe = jsRegex "\\p{Greek}"

hebrewRe :: JsRegex
hebrewRe = jsRegex "\\p{Hebrew}"

japaneseRe :: JsRegex
japaneseRe = jsRegex "[\\p{Hiragana}\\p{Katakana}\\p{Han}]"

-- 正则：PCRE 能编译，且不用 ECMAScript 没有的语法（Python 的 (?P…)、注释组 (?#…)、
-- 全局内联标志 (?i)、控制转义 \a）。
isRegex :: Text -> Bool
isRegex value = isRight (compileJsRegex value) && ecmaSyntax (T.unpack value)
  where
    ecmaSyntax s = case s of
      [] -> True
      '\\' : 'a' : _ -> False
      '\\' : _ : rest -> ecmaSyntax rest
      '(' : '?' : 'P' : _ -> False
      '(' : '?' : '#' : _ -> False
      '(' : '?' : rest
        | (flags, ')' : _) <- span (`elem` ("imsxu-" :: String)) rest, not (null flags) -> False
      _ : rest -> ecmaSyntax rest

-- | RFC 3492 的 punycode 解码（不含 xn-- 前缀的部分）。
punycodeDecode :: Text -> Maybe Text
punycodeDecode input = do
  let s = T.unpack input
      delimiter = lastIndex '-' s
      (basic, encoded) = case delimiter of
        Just i | i > 0 -> (take i s, drop (i + 1) s)
        Just 0 -> ([], drop 1 s)
        _ -> ([], s)
  if any (not . isAscii) basic
    then Nothing
    else T.pack . map chr <$> loop (map ord basic) encoded 128 0 72
  where
    base = 36
    tmin = 1
    tmax = 26
    loop :: [Int] -> String -> Int -> Int -> Int -> Maybe [Int]
    loop output [] _ _ _ = Just output
    loop output rest n i bias = do
      (i', rest') <- readDelta rest i 1 base bias
      let outLen = length output + 1
          bias' = adapt (i' - i) outLen (i == 0)
          n' = n + i' `div` outLen
          position = i' `mod` outLen
      if n' > 0x10FFFF
        then Nothing
        else loop (take position output ++ [n'] ++ drop position output) rest' n' (position + 1) bias'
    readDelta :: String -> Int -> Int -> Int -> Int -> Maybe (Int, String)
    readDelta [] _ _ _ _ = Nothing
    readDelta (c : more) i w k bias = do
      digit <- digitOf c
      let i' = i + digit * w
          t
            | k <= bias = tmin
            | k >= bias + tmax = tmax
            | otherwise = k - bias
      if digit < t then Just (i', more) else readDelta more i' (w * (base - t)) (k + base) bias
    digitOf c
      | c >= 'a' && c <= 'z' = Just (ord c - ord 'a')
      | c >= '0' && c <= '9' = Just (ord c - ord '0' + 26)
      | otherwise = Nothing
    adapt delta numPoints firstTime =
      let d0 = if firstTime then delta `div` 700 else delta `div` 2
          d1 = d0 + d0 `div` numPoints
          go d k
            | d > ((base - tmin) * tmax) `div` 2 = go (d `div` (base - tmin)) (k + base)
            | otherwise = k + ((base - tmin + 1) * d) `div` (d + 38)
       in go d1 0
    lastIndex c str = case [i | (i, x) <- zip [0 :: Int ..] str, x == c] of
      [] -> Nothing
      is -> Just (last is)

isIri :: Text -> Bool
isIri value =
  not (T.any invalidIriChar value)
    && not (regexTest invalidPercentRe value)
    && canParseUrl value
  where
    invalidIriChar c = ord c <= 0x20 || c `elem` ("<>^`{|}\\" :: String)

isIriReference :: Text -> Bool
isIriReference value =
  not (T.any (\c -> ord c <= 0x20 || ord c == 0x7f || c == '\\') value)
    && not (regexTest invalidPercentRe value)
    && not (regexTest malformedSchemeRe value)
    && canParseUrlWithBase value "http://example.com"

invalidPercentRe :: JsRegex
invalidPercentRe = jsRegex "%(?![0-9a-fA-F]{2})"

malformedSchemeRe :: JsRegex
malformedSchemeRe = jsRegex "^[a-zA-Z][a-zA-Z0-9+\\-.]*\\/\\/"

durationRe :: JsRegex
durationRe =
  jsRegex
    "^P((\\d+Y(\\d+M(\\d+D)?)?|\\d+M(\\d+D)?|\\d+D)(T(\\d+H(\\d+M(\\d+S)?)?|\\d+M(\\d+S)?|\\d+S))?|T(\\d+H(\\d+M(\\d+S)?)?|\\d+M(\\d+S)?|\\d+S)|\\d+W)$"

emailRe :: JsRegex
emailRe =
  jsRegexCaseless
    "^(?:[a-z0-9!#$%&'*+/=?^_`{|}~-]+(?:\\.[a-z0-9!#$%&'*+/=?^_`{|}~-]+)*|\"(?:[^\"\\\\]|\\\\[\\x20-\\x7e])*\")@(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?(?:\\.[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?)*|\\[(?:IPv6:[a-f0-9:]+|(?:25[0-5]|2[0-4][0-9]|1[0-9]{2}|[1-9]?[0-9])(?:\\.(?:25[0-5]|2[0-4][0-9]|1[0-9]{2}|[1-9]?[0-9])){3})\\])$"

idnEmailRe :: JsRegex
idnEmailRe =
  jsRegexCaseless
    "^(?:[A-Za-z0-9!#$%&'*+/=?^_`{|}~\\u{0080}-\\u{10FFFF}-]+(?:\\.[A-Za-z0-9!#$%&'*+/=?^_`{|}~\\u{0080}-\\u{10FFFF}-]+)*|\"(?:[^\"\\\\]|\\\\.)*\")@[\\p{L}\\p{N}](?:[\\p{L}\\p{N}\\p{M}-]{0,62})(?<!-)(?:\\.[\\p{L}\\p{N}](?:[\\p{L}\\p{N}\\p{M}-]{0,62})(?<!-))*$"

ipv4Re :: JsRegex
ipv4Re = jsRegex "^(?:(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)\\.){3}(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)$"

ipv6Re :: JsRegex
ipv6Re =
  jsRegexCaseless
    "^(?:(?:(?:[0-9a-f]{1,4}:){6}|::(?:[0-9a-f]{1,4}:){5}|(?:[0-9a-f]{1,4})?::(?:[0-9a-f]{1,4}:){4}|(?:(?:[0-9a-f]{1,4}:)?[0-9a-f]{1,4})?::(?:[0-9a-f]{1,4}:){3}|(?:(?:[0-9a-f]{1,4}:){0,2}[0-9a-f]{1,4})?::(?:[0-9a-f]{1,4}:){2}|(?:(?:[0-9a-f]{1,4}:){0,3}[0-9a-f]{1,4})?::[0-9a-f]{1,4}:|(?:(?:[0-9a-f]{1,4}:){0,4}[0-9a-f]{1,4})?::)(?:[0-9a-f]{1,4}:[0-9a-f]{1,4}|(?:(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)\\.){3}(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d))|(?:(?:[0-9a-f]{1,4}:){0,5}[0-9a-f]{1,4})?::[0-9a-f]{1,4}|(?:(?:[0-9a-f]{1,4}:){0,6}[0-9a-f]{1,4})?::)$"

jsonPointerRe :: JsRegex
jsonPointerRe = jsRegex "^(?:\\/(?:[^~/]|~0|~1)*)*$"

jsonPointerUriFragmentRe :: JsRegex
jsonPointerUriFragmentRe = jsRegexCaseless "^#(?:\\/(?:[a-z0-9_\\-.!$&'()*+,;:=@]|%[0-9a-f]{2}|~0|~1)*)*$"

relativeJsonPointerRe :: JsRegex
relativeJsonPointerRe = jsRegex "^(?:0|[1-9][0-9]*)(?:#|(?:\\/(?:[^~/]|~0|~1)*)*)$"

uuidRe :: JsRegex
uuidRe = jsRegexCaseless "^[0-9a-f]{8}-(?:[0-9a-f]{4}-){3}[0-9a-f]{12}$"

uriTemplateRe :: JsRegex
uriTemplateRe =
  jsRegexCaseless
    "^(?:(?:[^\\x00-\\x20\"<>%\\\\^`{|}\\x7f]|%[0-9a-f]{2})|\\{[+#./;?&=,!@|]?(?:[a-z0-9_]|%[0-9a-f]{2})+(?:\\.(?:[a-z0-9_]|%[0-9a-f]{2})+)*(?::[1-9]\\d{0,3}|\\*)?(?:,(?:[a-z0-9_]|%[0-9a-f]{2})+(?:\\.(?:[a-z0-9_]|%[0-9a-f]{2})+)*(?::[1-9]\\d{0,3}|\\*)?)*\\})*$"

-- uri 与 uri-reference 的大正则共用 IPv6 与主机部分。
ipv6Literal :: Text
ipv6Literal =
  "(?:(?:(?:[\\da-f]{1,4}:){6}(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|::(?:[\\da-f]{1,4}:){5}(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:[\\da-f]{1,4})?::(?:[\\da-f]{1,4}:){4}(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:(?:[\\da-f]{1,4}:){0,1}[\\da-f]{1,4})?::(?:[\\da-f]{1,4}:){3}(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:(?:[\\da-f]{1,4}:){0,2}[\\da-f]{1,4})?::(?:[\\da-f]{1,4}:){2}(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:(?:[\\da-f]{1,4}:){0,3}[\\da-f]{1,4})?::[\\da-f]{1,4}:(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:(?:[\\da-f]{1,4}:){0,4}[\\da-f]{1,4})?::(?:[\\da-f]{1,4}:[\\da-f]{1,4}|" <> ipv4Part <> ")|(?:(?:[\\da-f]{1,4}:){0,5}[\\da-f]{1,4})?::[\\da-f]{1,4}|(?:(?:[\\da-f]{1,4}:){0,6}[\\da-f]{1,4})?::)|v[0-9a-f]+\\.[-a-z0-9._~!$&'()*+,;=:]+)"

ipv4Part :: Text
ipv4Part = "(?:(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)\\.){3}(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)"

-- 权威部分与之后的层级路径：//userinfo@host:port/path。
hierarchical :: Text
hierarchical =
  "\\/\\/(?:(?:[-a-z0-9._~!$&'()*+,;=:]|%[0-9a-f]{2})*@)?(?:\\["
    <> ipv6Literal
    <> "\\]|"
    <> ipv4Part
    <> "|(?:[-a-z0-9._~!$&'()*+,;=]|%[0-9a-f]{2})*)(?::\\d*)?(?:\\/(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})*)*"

pathAbsolute :: Text
pathAbsolute = "\\/(?:(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})+(?:\\/(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})*)*)?"

queryAndFragment :: Text
queryAndFragment = "(?:\\?(?:[-a-z0-9._~!$&'()*+,;=:@/?]|%[0-9a-f]{2})*)?(?:#(?:[-a-z0-9._~!$&'()*+,;=:@/?]|%[0-9a-f]{2})*)?"

uriRe :: JsRegex
uriRe =
  jsRegexCaseless $
    "^[a-z][a-z0-9+\\-.]*:(?:"
      <> hierarchical
      <> "|"
      <> pathAbsolute
      <> "|(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})+(?:\\/(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})*)*)?"
      <> queryAndFragment
      <> "$"

uriReferenceRe :: JsRegex
uriReferenceRe =
  jsRegexCaseless $
    "^(?:[a-z][a-z0-9+\\-.]*:(?:"
      <> hierarchical
      <> "|"
      <> pathAbsolute
      <> "|(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})+(?:\\/(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})*)*)?|(?:"
      <> hierarchical
      <> "|"
      <> pathAbsolute
      <> "|(?:[-a-z0-9._~!$&'()*+,;=@]|%[0-9a-f]{2})+(?:\\/(?:[-a-z0-9._~!$&'()*+,;=:@]|%[0-9a-f]{2})*)*)?)"
      <> queryAndFragment
      <> "$"
