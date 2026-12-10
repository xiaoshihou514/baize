-- PKCE 与登录流程用到的随机值，对应上游 auth/oauth/pkce.ts。
module Baize.OAuth.Pkce
  ( Pkce (..)
  , generatePkce
  , base64Url
  , decodeBase64Url
  , sha256
  , randomToken
  , randomHex
  , randomUuid
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Crypto.Random (getRandomBytes)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.URL as B64U
import Data.Bits (shiftR, (.&.), (.|.))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Numeric (showHex)

-- | PKCE 的验证码与质询。
data Pkce = Pkce
  { pkceVerifier :: !Text
  , pkceChallenge :: !Text
  }

-- | 生成 PKCE：32 个随机字节的 base64url 作验证码，它的 SHA-256 的 base64url 作质询（S256）。
generatePkce :: IO Pkce
generatePkce = do
  verifier <- base64Url <$> getRandomBytes 32
  pure Pkce {pkceVerifier = verifier, pkceChallenge = base64Url (sha256 (TE.encodeUtf8 verifier))}

-- | 不带填充的 base64url 编码。
base64Url :: B.ByteString -> Text
base64Url = TE.decodeLatin1 . B64U.encodeUnpadded

-- | 宽松的 base64url 解码：有无填充都接受，对应 `Buffer.from(value, "base64url")`。
decodeBase64Url :: Text -> Either String B.ByteString
decodeBase64Url = B64U.decodeUnpadded . TE.encodeUtf8 . T.dropWhileEnd (== '=')

-- | SHA-256 摘要。
sha256 :: B.ByteString -> B.ByteString
sha256 bytes = BA.convert (hash bytes :: Digest SHA256)

-- | 给定字节数的随机值的 base64url 编码。
randomToken :: Int -> IO Text
randomToken byteLength = base64Url <$> getRandomBytes byteLength

-- | 给定字节数的随机值的小写十六进制编码，对应 `randomBytes(n).toString("hex")`。
randomHex :: Int -> IO Text
randomHex byteLength = hexText <$> getRandomBytes byteLength

-- | 随机的第 4 版 UUID，对应 `crypto.randomUUID()`。
randomUuid :: IO Text
randomUuid = do
  bytes <- B.unpack <$> getRandomBytes 16
  let versioned = zipWith setBits [0 :: Int ..] bytes
      setBits 6 byte = (byte .&. 0x0f) .|. 0x40
      setBits 8 byte = (byte .&. 0x3f) .|. 0x80
      setBits _ byte = byte
      hex = hexText (B.pack versioned)
      part from count = T.take count (T.drop from hex)
  pure (T.intercalate "-" [part 0 8, part 8 4, part 12 4, part 16 4, part 20 12])

hexText :: B.ByteString -> Text
hexText = T.pack . concatMap byteHex . B.unpack
  where
    byteHex :: Word8 -> String
    byteHex byte = [hexDigit (byte `shiftR` 4), hexDigit (byte .&. 0x0f)]
    hexDigit nibble = case showHex nibble "" of
      [c] -> c
      _ -> '0'
