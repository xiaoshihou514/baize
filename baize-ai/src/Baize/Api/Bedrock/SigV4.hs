-- AWS 签名第 4 版（SigV4），按 AWS 官方文档"Create a signed AWS API request"实现。
--
-- 上游由 AWS SDK（@smithy/signature-v4）签名。这里的规则与它一致：
--   * 规范路径对已编码的路径再编码一次（除 S3 外的服务都如此），斜杠保持原样；
--   * 规范请求头按小写名字排序，值去掉首尾空白并把连续空白压成一个空格；
--   * 不签 authorization、user-agent 等 SDK 认定不可签的请求头；
--   * 会话令牌放进 x-amz-security-token 并参与签名。
module Baize.Api.Bedrock.SigV4
  ( AwsCredentials (..)
  , SigningRequest (..)
  , SigningParams (..)
  , signRequest
  , canonicalRequest
  , stringToSign
  , signingKey
  , credentialScope
  , amzDate
  , parseAmzDate
  , sha256Hex
  , uriEncode
  , canonicalPath
  ) where

import qualified Crypto.Hash as Hash
import qualified Crypto.MAC.HMAC as HMAC
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import qualified Data.ByteString as B
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Text.Printf (printf)

-- | 一组 AWS 凭据。
data AwsCredentials = AwsCredentials
  { awsAccessKeyId :: !Text
  , awsSecretAccessKey :: !Text
  , awsSessionToken :: Maybe Text
  }
  deriving (Eq, Show)

-- | 要签名的请求。
data SigningRequest = SigningRequest
  { srMethod :: !Text
  , srPath :: !Text
  -- ^ 线上发送的、已编码的路径。
  , srQuery :: [(Text, Text)]
  -- ^ 未编码的查询参数。
  , srHeaders :: [(Text, Text)]
  -- ^ 要发送的请求头，必须含 host。
  , srPayload :: !B.ByteString
  }

-- | 签名所需的凭据、区域、服务与时间。
data SigningParams = SigningParams
  { spCredentials :: !AwsCredentials
  , spRegion :: !Text
  , spService :: !Text
  , spTime :: !UTCTime
  }

-- 不参与签名的请求头，与 SDK 的 ALWAYS_UNSIGNABLE_HEADERS 相同。
unsignableHeaders :: [Text]
unsignableHeaders =
  [ "authorization"
  , "cache-control"
  , "connection"
  , "expect"
  , "from"
  , "keep-alive"
  , "max-forwards"
  , "pragma"
  , "referer"
  , "te"
  , "trailer"
  , "transfer-encoding"
  , "upgrade"
  , "user-agent"
  , "x-amzn-trace-id"
  ]

-- | 签名：返回加上 x-amz-date、x-amz-security-token（有会话令牌时）与 authorization 之后的全部请求头。
signRequest :: SigningParams -> SigningRequest -> [(Text, Text)]
signRequest params request = headers ++ [("authorization", authorization)]
  where
    credentials = spCredentials params
    headers =
      srHeaders request
        ++ [("x-amz-date", amzDate (spTime params))]
        ++ maybe [] (\token -> [("x-amz-security-token", token)]) (awsSessionToken credentials)
    signed = request {srHeaders = headers}
    signature = hexOf (hmacSha256 (signingKey (awsSecretAccessKey credentials) (dateStamp (spTime params)) (spRegion params) (spService params)) (TE.encodeUtf8 (stringToSign params signed)))
    authorization =
      "AWS4-HMAC-SHA256 Credential="
        <> awsAccessKeyId credentials
        <> "/"
        <> credentialScope params
        <> ", SignedHeaders="
        <> T.intercalate ";" (map fst (canonicalHeaders signed))
        <> ", Signature="
        <> signature

-- | 规范请求。
canonicalRequest :: SigningRequest -> Text
canonicalRequest request =
  T.intercalate
    "\n"
    [ T.toUpper (srMethod request)
    , canonicalPath (srPath request)
    , canonicalQuery (srQuery request)
    , T.concat [name <> ":" <> value <> "\n" | (name, value) <- headers]
    , T.intercalate ";" (map fst headers)
    , sha256Hex (srPayload request)
    ]
  where
    headers = canonicalHeaders request

-- | 待签字符串。
stringToSign :: SigningParams -> SigningRequest -> Text
stringToSign params request =
  T.intercalate "\n" ["AWS4-HMAC-SHA256", amzDate (spTime params), credentialScope params, sha256Hex (TE.encodeUtf8 (canonicalRequest request))]

-- | 签名密钥：AWS4<密钥> 依次对日期、区域、服务与 aws4_request 做 HMAC-SHA256。
signingKey :: Text -> Text -> Text -> Text -> B.ByteString
signingKey secret date region service =
  foldl hmacSha256 (TE.encodeUtf8 ("AWS4" <> secret)) (map TE.encodeUtf8 [date, region, service, "aws4_request"])

-- | 凭据范围：<日期>/<区域>/<服务>/aws4_request。
credentialScope :: SigningParams -> Text
credentialScope params = T.intercalate "/" [dateStamp (spTime params), spRegion params, spService params, "aws4_request"]

-- | x-amz-date 的格式：YYYYMMDDTHHMMSSZ。
amzDate :: UTCTime -> Text
amzDate = T.pack . formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ"

-- | 解析 x-amz-date 格式的时间。
parseAmzDate :: Text -> Maybe UTCTime
parseAmzDate = parseTimeM False defaultTimeLocale "%Y%m%dT%H%M%SZ" . T.unpack

dateStamp :: UTCTime -> Text
dateStamp = T.pack . formatTime defaultTimeLocale "%Y%m%d"

-- 参与签名的请求头：小写名字、规整后的值，按名字排序。同名的值以逗号相连。
canonicalHeaders :: SigningRequest -> [(Text, Text)]
canonicalHeaders request = merge (sortOn fst [(T.toLower name, normalize value) | (name, value) <- srHeaders request, T.toLower name `notElem` unsignableHeaders])
  where
    normalize = T.unwords . T.words . T.strip
    merge ((a, x) : (b, y) : rest) | a == b = merge ((a, x <> "," <> y) : rest)
    merge (entry : rest) = entry : merge rest
    merge [] = []

canonicalQuery :: [(Text, Text)] -> Text
canonicalQuery query = T.intercalate "&" [uriEncode key <> "=" <> uriEncode value | (key, value) <- sort query]

-- | 规范路径：把已编码的路径再编码一次，斜杠保持原样。
canonicalPath :: Text -> Text
canonicalPath path
  | T.null path = "/"
  | otherwise = T.replace "%2F" "/" (uriEncode path)

-- | 按 RFC 3986 编码：只保留字母、数字与 -_.~，其余按 UTF-8 字节写成大写的 %XX。
uriEncode :: Text -> Text
uriEncode = T.concatMap encodeChar
  where
    encodeChar c
      | isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ("-_.~" :: String) = T.singleton c
      | otherwise = T.concat [T.pack (printf "%%%02X" byte) | byte <- B.unpack (TE.encodeUtf8 (T.singleton c))]

-- | 字节串 SHA-256 的小写十六进制。
sha256Hex :: B.ByteString -> Text
sha256Hex bytes = hexOf (BA.convert (Hash.hashWith Hash.SHA256 bytes))

hmacSha256 :: B.ByteString -> B.ByteString -> B.ByteString
hmacSha256 key message = BA.convert (HMAC.hmacGetDigest (HMAC.hmac key message :: HMAC.HMAC Hash.SHA256))

hexOf :: B.ByteString -> Text
hexOf = TE.decodeUtf8 . convertToBase Base16
