-- OAuth 流程用到的 URL 解析与序列化：对应上游里 `new URL(...)`、`URLSearchParams` 的用法。
--
-- 只实现登录流程需要的那部分 WHATWG URL 规则：判断一段文本是不是绝对 URL，
-- 规范化 http(s) URL（小写的协议与主机、去掉默认端口、空路径补 "/"、按各部分的编码集
-- 百分号编码控制字符与非 ASCII 字符），读取查询参数，以及 application/x-www-form-urlencoded 的编解码。
-- 不处理点号路径段的折叠与 IDNA 主机名。
module Baize.OAuth.Url
  ( Url (..)
  , Authority (..)
  , parseUrl
  , urlHref
  , urlOrigin
  , urlHost
  , urlSearchParams
  , urlQueryParam
  , formEncode
  , formDecode
  , isSpecialScheme
  ) where

import Control.Monad (guard)
import qualified Data.ByteString as B
import Data.Char (chr, digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, ord)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word8)
import Numeric (showHex)
import Text.Read (readMaybe)

-- | 解析后的绝对 URL。各部分已经按 WHATWG 的编码集编码。
data Url = Url
  { urlScheme :: !Text
  -- ^ 小写的协议名，不含冒号。
  , urlAuthority :: !(Maybe Authority)
  , urlPath :: !Text
  , urlQuery :: !(Maybe Text)
  -- ^ 查询串，不含 "?"。
  , urlFragment :: !(Maybe Text)
  -- ^ 片段，不含 "#"。
  }
  deriving (Eq, Show)

-- | URL 的权威部分。
data Authority = Authority
  { authUserInfo :: !Text
  -- ^ 用户信息，不含 "@"；没有时为空。
  , authHostName :: !Text
  -- ^ 小写的主机名；IPv6 地址带方括号。
  , authPort :: !(Maybe Int)
  -- ^ 端口；协议的默认端口记为 Nothing。
  }
  deriving (Eq, Show)

-- | 带主机的特殊协议（file 除外）。
isSpecialScheme :: Text -> Bool
isSpecialScheme scheme = scheme `elem` ["http", "https", "ws", "wss", "ftp", "file"]

defaultPort :: Text -> Maybe Int
defaultPort = \case
  "http" -> Just 80
  "https" -> Just 443
  "ws" -> Just 80
  "wss" -> Just 443
  "ftp" -> Just 21
  _ -> Nothing

-- | 解析一个绝对 URL，对应 `new URL(value)`：失败时为 Nothing。
parseUrl :: Text -> Maybe Url
parseUrl raw = do
  let trimmed = T.dropAround (<= ' ') raw
      cleaned = T.filter (`notElem` ['\t', '\n', '\r']) trimmed
  (schemeText, rest) <- splitScheme cleaned
  let scheme = T.toLower schemeText
  if scheme == "file"
    then pure (parseOpaque scheme rest)
    else
      if isSpecialScheme scheme
        then parseSpecial scheme rest
        else parseNonSpecial scheme rest

splitScheme :: Text -> Maybe (Text, Text)
splitScheme input = case T.uncons input of
  Just (c, _)
    | isAsciiAlpha c ->
        let (scheme, rest) = T.span isSchemeChar input
         in case T.uncons rest of
              Just (':', after) -> Just (scheme, after)
              _ -> Nothing
  _ -> Nothing
  where
    isSchemeChar ch = isAsciiAlpha ch || isDigit ch || ch `elem` ['+', '-', '.']

isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

-- 特殊协议：开头的斜杠与反斜杠都跳过，权威部分必须有非空主机。
parseSpecial :: Text -> Text -> Maybe Url
parseSpecial scheme rest = do
  let afterSlashes = T.dropWhile (`elem` ['/', '\\']) rest
      (authorityText, remainder) = T.break (`elem` ['/', '\\', '?', '#']) afterSlashes
  authority <- parseAuthority scheme authorityText
  guard (not (T.null (authHostName authority)))
  let (pathPart, query, fragment) = splitPathQueryFragment remainder
      path = T.replace "\\" "/" pathPart
  pure
    Url
      { urlScheme = scheme
      , urlAuthority = Just authority
      , urlPath = if T.null path then "/" else percentEncode inPathSet path
      , urlQuery = percentEncode (inQuerySet True) <$> query
      , urlFragment = percentEncode inFragmentSet <$> fragment
      }

-- 非特殊协议："//" 开头时有权威部分（主机可以为空），否则是不透明路径。
parseNonSpecial :: Text -> Text -> Maybe Url
parseNonSpecial scheme rest = case T.stripPrefix "//" rest of
  Just afterSlashes -> do
    let (authorityText, remainder) = T.break (`elem` ['/', '?', '#']) afterSlashes
    authority <- parseAuthority scheme authorityText
    let (path, query, fragment) = splitPathQueryFragment remainder
    pure
      Url
        { urlScheme = scheme
        , urlAuthority = Just authority
        , urlPath = percentEncode inPathSet path
        , urlQuery = percentEncode (inQuerySet False) <$> query
        , urlFragment = percentEncode inFragmentSet <$> fragment
        }
  Nothing -> pure (parseOpaque scheme rest)

parseOpaque :: Text -> Text -> Url
parseOpaque scheme rest =
  let (path, query, fragment) = splitPathQueryFragment rest
   in Url
        { urlScheme = scheme
        , urlAuthority = Nothing
        , urlPath = percentEncode inC0ControlSet path
        , urlQuery = percentEncode (inQuerySet False) <$> query
        , urlFragment = percentEncode inFragmentSet <$> fragment
        }

splitPathQueryFragment :: Text -> (Text, Maybe Text, Maybe Text)
splitPathQueryFragment input =
  let (beforeFragment, fragmentPart) = T.break (== '#') input
      fragment = T.drop 1 fragmentPart <$ T.uncons fragmentPart
      (path, queryPart) = T.break (== '?') beforeFragment
      query = T.drop 1 queryPart <$ T.uncons queryPart
   in (path, query, fragment)

parseAuthority :: Text -> Text -> Maybe Authority
parseAuthority scheme authorityText = do
  let (userInfo, hostPort) = case T.breakOnEnd "@" authorityText of
        ("", whole) -> ("", whole)
        (withAt, after) -> (T.dropEnd 1 withAt, after)
  (host, portText) <-
    if "[" `T.isPrefixOf` hostPort
      then case T.breakOn "]" hostPort of
        (_, "") -> Nothing
        (inside, closing) -> do
          let afterBracket = T.drop 1 closing
          portPart <- portSuffix afterBracket
          pure (inside <> "]", portPart)
      else
        let (h, p) = T.break (== ':') hostPort
         in (h,) <$> portSuffix p
  guard (not (T.any isForbiddenHostChar host))
  port <-
    if T.null portText
      then Just Nothing
      else do
        n <- if T.all isDigit portText then readMaybe (T.unpack portText) else Nothing
        guard (n <= 65535)
        pure (if Just n == defaultPort scheme then Nothing else Just n)
  pure
    Authority
      { authUserInfo = percentEncode inUserInfoSet userInfo
      , authHostName = T.toLower host
      , authPort = port
      }
  where
    portSuffix t = case T.uncons t of
      Nothing -> Just ""
      Just (':', p) -> Just p
      Just _ -> Nothing

isForbiddenHostChar :: Char -> Bool
isForbiddenHostChar c =
  c <= ' ' || c == '\DEL' || c `elem` ['#', '/', '<', '>', '?', '@', '\\', '^', '|']

-- | 序列化，对应 `url.href`。
urlHref :: Url -> Text
urlHref url =
  urlScheme url
    <> ":"
    <> maybe "" (\authority -> "//" <> renderAuthority authority) (urlAuthority url)
    <> urlPath url
    <> maybe "" ("?" <>) (urlQuery url)
    <> maybe "" ("#" <>) (urlFragment url)

renderAuthority :: Authority -> Text
renderAuthority authority =
  (if T.null (authUserInfo authority) then "" else authUserInfo authority <> "@")
    <> hostWithPort authority

hostWithPort :: Authority -> Text
hostWithPort authority = authHostName authority <> maybe "" (\p -> ":" <> T.pack (show p)) (authPort authority)

-- | 源，对应 `url.origin`：协议、主机与非默认端口。没有主机的 URL 的源为 "null"。
urlOrigin :: Url -> Text
urlOrigin url = case urlAuthority url of
  Just authority | urlScheme url /= "file" -> urlScheme url <> "://" <> hostWithPort authority
  _ -> "null"

-- | 主机名，对应 `url.hostname`。
urlHost :: Url -> Text
urlHost = maybe "" authHostName . urlAuthority

-- | 查询参数，对应 `url.searchParams` 的各项。
urlSearchParams :: Url -> [(Text, Text)]
urlSearchParams = maybe [] formDecode . urlQuery

-- | 第一个同名查询参数，对应 `url.searchParams.get(name)`。
urlQueryParam :: Text -> Url -> Maybe Text
urlQueryParam name = lookup name . urlSearchParams

-- | application/x-www-form-urlencoded 编码，对应 `new URLSearchParams(fields).toString()`。
formEncode :: [(Text, Text)] -> Text
formEncode fields = T.intercalate "&" [encodeComponent name <> "=" <> encodeComponent value | (name, value) <- fields]
  where
    encodeComponent = T.concat . map encodeByte . B.unpack . TE.encodeUtf8
    encodeByte byte
      | byte == 0x20 = "+"
      | isFormSafe byte = T.singleton (chr (fromIntegral byte))
      | otherwise = percentByte byte
    isFormSafe byte =
      let c = chr (fromIntegral byte)
       in isAsciiAlpha c || isDigit c || c `elem` ['*', '-', '.', '_']

-- | application/x-www-form-urlencoded 解码，对应 `new URLSearchParams(text)` 的各项。
formDecode :: Text -> [(Text, Text)]
formDecode text =
  [ (decodeComponent name, decodeComponent (T.drop 1 value))
  | part <- T.splitOn "&" (fromMaybe text (T.stripPrefix "?" text))
  , not (T.null part)
  , let (name, value) = T.break (== '=') part
  ]
  where
    decodeComponent = TE.decodeUtf8With lenientDecode . B.pack . percentDecode . B.unpack . TE.encodeUtf8 . T.replace "+" " "

percentDecode :: [Word8] -> [Word8]
percentDecode = \case
  (37 : h : l : rest)
    | isHexByte h && isHexByte l ->
        fromIntegral (digitToInt (byteChar h) * 16 + digitToInt (byteChar l)) : percentDecode rest
  (b : rest) -> b : percentDecode rest
  [] -> []
  where
    byteChar = chr . fromIntegral
    isHexByte = isHexDigit . byteChar

-- 按给定的编码集百分号编码；已有的 "%xx" 原样保留。
percentEncode :: (Char -> Bool) -> Text -> Text
percentEncode inSet = T.concatMap encodeChar
  where
    encodeChar c
      | inSet c = T.concat (map percentByte (B.unpack (TE.encodeUtf8 (T.singleton c))))
      | otherwise = T.singleton c

percentByte :: Word8 -> Text
percentByte byte = "%" <> T.pack (map toUpperHex (pad (showHex byte "")))
  where
    pad s = if length s < 2 then '0' : s else s
    toUpperHex c = if isAsciiLower c then toEnum (ord c - 32) else c

inC0ControlSet :: Char -> Bool
inC0ControlSet c = c < ' ' || c > '~'

inFragmentSet :: Char -> Bool
inFragmentSet c = inC0ControlSet c || c `elem` [' ', '"', '<', '>', '`']

inQuerySet :: Bool -> Char -> Bool
inQuerySet special c = inC0ControlSet c || c `elem` [' ', '"', '#', '<', '>'] || (special && c == '\'')

inPathSet :: Char -> Bool
inPathSet c = inQuerySet False c || c `elem` ['?', '`', '{', '}']

inUserInfoSet :: Char -> Bool
inUserInfoSet c = inPathSet c || c `elem` ['/', ':', ';', '=', '@', '[', '\\', ']', '^', '|']
