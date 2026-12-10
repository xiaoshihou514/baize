-- 校验器用到的 URI 运算：引用的解析（对应上游的 new URL(ref, base)）与 URL 的可解析判定。
--
-- 上游借助 WHATWG 的 URL 解析器。这里实现 RFC 3986 的相对引用解析，外加 WHATWG 的两条约定：
-- 特殊协议（http、https、ws、wss、ftp、file）的路径至少是『/』，协议名与主机名小写；
-- 不透明路径的基址（如 urn:）只能解析纯片段引用。百分号编码不做规范化。
module Baize.Validation.Uri
  ( defaultBase
  , resolveUri
  , documentOf
  , percentDecode
  , canParseUrl
  , canParseUrlWithBase
  ) where

import qualified Data.ByteString as B
import Data.Char (digitToInt, isAlpha, isAlphaNum, isAscii, isDigit, isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

-- | 没有 $id 的根 schema 的基址；相对引用按它解析。
defaultBase :: Text
defaultBase = "https://json-schema.invalid/root.json"

-- | 解析得到的 URI 各部分。权威部分为 Nothing 表示没有『//』。
data Uri = Uri
  { uScheme :: !Text
  , uAuthority :: !(Maybe Text)
  , uPath :: !Text
  , uQuery :: !(Maybe Text)
  , uFragment :: !(Maybe Text)
  }

-- | 『ref』按『base』解析。解析不了时（基址不是层级 URI 等）：纯片段引用接在基址的文档部分后，
-- 其他引用原样返回。对应上游的 resolveUri。
resolveUri :: Text -> Text -> Text
resolveUri ref base = case resolveMaybe ref base of
  Just uri -> uri
  Nothing
    | "#" `T.isPrefixOf` ref -> documentOf base <> ref
    | otherwise -> ref

-- | 去掉片段的部分。
documentOf :: Text -> Text
documentOf = T.takeWhile (/= '#')

resolveMaybe :: Text -> Text -> Maybe Text
resolveMaybe ref base = case parseAbsolute ref of
  Just absolute -> Just (render (normalize absolute))
  Nothing -> do
    b <- normalize <$> parseAbsolute base
    render <$> relative b
  where
    relative b
      | "//" `T.isPrefixOf` ref = do
          let r = splitRelative (T.drop 2 ref)
              (authority, path) = T.break (== '/') (rPath r)
          Just (normalize b {uAuthority = Just authority, uPath = path, uQuery = rQuery r, uFragment = rFragment r})
      | opaque b = if "#" `T.isPrefixOf` ref then Just b {uFragment = Just (T.drop 1 ref)} else Nothing
      | otherwise =
          let r = splitRelative ref
           in Just $
                if
                  | T.null (rPath r) && rQuery r == Nothing ->
                      b {uFragment = rFragment r}
                  | T.null (rPath r) ->
                      b {uQuery = rQuery r, uFragment = rFragment r}
                  | "/" `T.isPrefixOf` rPath r ->
                      b {uPath = removeDots (rPath r), uQuery = rQuery r, uFragment = rFragment r}
                  | otherwise ->
                      b {uPath = removeDots (merge b (rPath r)), uQuery = rQuery r, uFragment = rFragment r}
    -- 引用里写了空片段（『#』）与没有片段不同；splitRelative 已经区分了二者。
    merge b path
      | uAuthority b /= Nothing && T.null (uPath b) = "/" <> path
      | otherwise = T.dropWhileEnd (/= '/') (uPath b) <> path

-- 不透明路径：没有权威部分，路径也不以『/』开头，例如 urn:uuid:…。
opaque :: Uri -> Bool
opaque u = uAuthority u == Nothing && not ("/" `T.isPrefixOf` uPath u) && not (isSpecial (uScheme u))

data Relative = Relative {rPath :: !Text, rQuery :: !(Maybe Text), rFragment :: !(Maybe Text)}

splitRelative :: Text -> Relative
splitRelative t =
  let (beforeFragment, fragment) = breakOn '#' t
      (path, query) = breakOn '?' beforeFragment
   in Relative path query fragment

breakOn :: Char -> Text -> (Text, Maybe Text)
breakOn c t = case T.break (== c) t of
  (before, after)
    | T.null after -> (before, Nothing)
    | otherwise -> (before, Just (T.drop 1 after))

parseAbsolute :: Text -> Maybe Uri
parseAbsolute t = do
  let (scheme, rest) = T.break (== ':') t
  if T.null rest || not (validScheme scheme)
    then Nothing
    else do
      let afterColon = T.drop 1 rest
          r = splitRelative afterColon
          lowered = T.toLower scheme
      if "//" `T.isPrefixOf` rPath r
        then
          let (authority, path) = T.break (== '/') (T.drop 2 (rPath r))
           in Just (Uri lowered (Just authority) path (rQuery r) (rFragment r))
        else Just (Uri lowered Nothing (rPath r) (rQuery r) (rFragment r))

validScheme :: Text -> Bool
validScheme s = case T.uncons s of
  Just (c, rest) -> isAscii c && isAlpha c && T.all (\x -> isAscii x && (isAlphaNum x || x `elem` ("+-." :: String))) rest
  Nothing -> False

isSpecial :: Text -> Bool
isSpecial s = s `elem` ["http", "https", "ws", "wss", "ftp", "file"]

-- 特殊协议：主机名小写、去掉默认端口、路径至少为『/』、去掉点段。
normalize :: Uri -> Uri
normalize u
  | isSpecial (uScheme u) =
      u
        { uAuthority = normalizeAuthority (uScheme u) <$> uAuthority u
        , uPath = if T.null (uPath u) then "/" else removeDots (uPath u)
        }
  | uAuthority u /= Nothing || "/" `T.isPrefixOf` uPath u = u {uPath = removeDots (uPath u)}
  | otherwise = u

normalizeAuthority :: Text -> Text -> Text
normalizeAuthority scheme authority =
  let (userinfo, hostPort) = T.breakOnEnd "@" authority
      (host, port) = splitHostPort hostPort
      defaultPort = lookup scheme [("http", "80"), ("https", "443"), ("ws", "80"), ("wss", "443"), ("ftp", "21")]
      portText
        | T.null port || Just port == defaultPort = ""
        | otherwise = ":" <> port
   in userinfo <> T.toLower host <> portText

-- 主机与端口（不含冒号）。方括号里的 IPv6 字面量里的冒号不是端口分隔符。
splitHostPort :: Text -> (Text, Text)
splitHostPort hostPort
  | "[" `T.isPrefixOf` hostPort = case T.breakOn "]" hostPort of
      (h, rest) | not (T.null rest) -> (h <> "]", T.drop 1 (T.drop 1 rest))
      _ -> (hostPort, "")
  | otherwise = case T.breakOnEnd ":" hostPort of
      ("", _) -> (hostPort, "")
      (h, p) -> (T.dropEnd 1 h, p)

render :: Uri -> Text
render u =
  uScheme u
    <> ":"
    <> maybe "" ("//" <>) (uAuthority u)
    <> uPath u
    <> maybe "" ("?" <>) (uQuery u)
    <> maybe "" ("#" <>) (uFragment u)

-- RFC 3986 第 5.2.4 节：去掉『.』与『..』段。
removeDots :: Text -> Text
removeDots path
  | not ("/" `T.isPrefixOf` path) && not ("." `T.isPrefixOf` path) = path
  | otherwise =
      let segments = T.splitOn "/" path
          leading = "/" `T.isPrefixOf` path
          body = if leading then drop 1 segments else segments
          trailing = case reverse body of
            last' : _ -> last' == "." || last' == ".."
            [] -> False
          kept = reverse (foldl step [] body)
          step acc seg = case seg of
            "." -> acc
            ".." -> drop 1 acc
            _ -> seg : acc
          joined = T.intercalate "/" kept <> (if trailing && not (null kept) then "/" else "")
       in (if leading then "/" else "") <> joined

-- | decodeURIComponent：百分号编码按 UTF-8 解码。编码不完整或不是合法 UTF-8 时为 Nothing。
percentDecode :: Text -> Maybe Text
percentDecode t
  | not (T.any (== '%') t) = Just t
  | otherwise = go (T.unpack t) []
  where
    go :: String -> [Word8] -> Maybe Text
    go [] acc = either (const Nothing) Just (TE.decodeUtf8' (B.pack (reverse acc)))
    go ('%' : a : b : rest) acc
      | isHexDigit a && isHexDigit b = go rest (fromIntegral (digitToInt a * 16 + digitToInt b) : acc)
    go ('%' : _) _ = Nothing
    go (c : rest) acc = go rest (reverse (encodeChar c) ++ acc)

    encodeChar :: Char -> [Word8]
    encodeChar = B.unpack . TE.encodeUtf8 . T.singleton

-- IPv6 字面量末尾嵌入的 IPv4：四段、每段不超过 255、没有前导零。
embeddedIpv4Ok :: Text -> Bool
embeddedIpv4Ok tailPart
  | not (T.any (== '.') tailPart) = True
  | otherwise = case T.splitOn "." tailPart of
      parts@[_, _, _, _] -> all octet parts
      _ -> False
  where
    octet p =
      not (T.null p)
        && T.all isDigit p
        && (p == "0" || T.head p /= '0')
        && T.length p <= 3
        && read (T.unpack p) <= (255 :: Int)

-- | URL.canParse(value) 的近似：要求有协议名；特殊协议（file 除外）要有合法的主机，
-- 端口不超过 65535；其他协议的权威部分不含禁用字符。不检查 IPv6 字面量与国际化域名的细节。
canParseUrl :: Text -> Bool
canParseUrl raw =
  let value = T.filter (`notElem` ("\t\n\r" :: String)) (T.dropAround (<= ' ') raw)
   in case parseAbsolute value of
        Nothing -> False
        Just u -> validUrl u

-- | URL.canParse(value, base) 的近似。
canParseUrlWithBase :: Text -> Text -> Bool
canParseUrlWithBase raw base =
  let value = T.filter (`notElem` ("\t\n\r" :: String)) (T.dropAround (<= ' ') raw)
   in case parseAbsolute value of
        Just u -> validUrl u
        Nothing -> case resolveMaybe value base of
          Just resolved -> maybe False validUrl (parseAbsolute resolved)
          Nothing -> False

validUrl :: Uri -> Bool
validUrl u
  | uScheme u == "file" = True
  | isSpecial (uScheme u) = case uAuthority u of
      Just authority -> validAuthority True authority
      Nothing -> False
  | otherwise = maybe True (validAuthority False) (uAuthority u)

validAuthority :: Bool -> Text -> Bool
validAuthority special authority =
  let (host, port) = splitHostPort (snd (T.breakOnEnd "@" authority))
      portOk = T.all isDigit port && (T.null port || (T.length port <= 5 && read (T.unpack port) <= (65535 :: Int)))
      forbidden = if special then " #%/:<>?@[\\]^|" else " #/<>?@[\\]^|" :: String
      hostOk
        | "[" `T.isPrefixOf` host =
            "]" `T.isSuffixOf` host
              && T.all (\c -> isHexDigit c || c `elem` (":.[]" :: String)) host
              && embeddedIpv4Ok (T.dropEnd 1 (snd (T.breakOnEnd ":" host)))
        | otherwise = not (special && T.null host) && T.all (`notElem` forbidden) host
   in hostOk && portOk
