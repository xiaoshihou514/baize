-- Vertex AI 的应用默认凭据（ADC），代替上游经由 @google/genai 使用的 google-auth-library。
--
-- 凭据文件按 google-auth-library 的顺序查找：GOOGLE_APPLICATION_CREDENTIALS（请求的 env 覆盖优先），
-- 否则是 gcloud 的默认位置 ~/.config/gcloud/application_default_credentials.json（Windows 上在
-- %APPDATA%\gcloud 下）。支持两种凭据：
--
--   * service_account：用私钥以 RS256 签一个 JWT 断言，在令牌端点换取访问令牌（RFC 7523）；
--   * authorized_user（gcloud auth application-default login 的结果）：用刷新令牌换取访问令牌。
--
-- 访问令牌按凭据缓存在进程里，离过期不到 5 分钟时刷新，与 google-auth-library 的提前刷新一致。
-- GCE 元数据服务器、外部账户（工作负载身份联合）与服务账号模拟不支持。
module Baize.Api.Google.VertexCredentials
  ( VertexAccessToken (..)
  , resolveVertexAccessToken
  , cloudPlatformScope
  , googleTokenUrl
  , parseRsaPrivateKeyPem
  , serviceAccountAssertion
  ) where

import Baize.Abort (AbortSignal)
import Baize.Errors (failWith)
import Baize.Fetch
import Baize.Http (fetchFor, readBodyText)
import Baize.Json
import Baize.Options (ProviderRequestOptions (..))
import Baize.ProviderEnv (getProviderEnvValue, lookupProcessEnv)
import Baize.Time (nowMillis)
import Baize.Validation.JsText (jsStringLiteral)
import Control.Exception (IOException, try)
import qualified Crypto.Hash as Hash
import qualified Crypto.PubKey.RSA as RSA
import qualified Crypto.PubKey.RSA.PKCS15 as PKCS15
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Base64.URL as Base64Url
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Network.HTTP.Types.URI as URI
import System.Directory (doesFileExist, getHomeDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Info (os)

-- | 一个访问令牌，以及随它发送的附加请求头（例如计费项目 x-goog-user-project）。
data VertexAccessToken = VertexAccessToken
  { vatToken :: !Text
  , vatHeaders :: [(Text, Text)]
  }
  deriving (Eq, Show)

-- | @google/genai 为 Vertex 请求的 OAuth 范围。
cloudPlatformScope :: Text
cloudPlatformScope = "https://www.googleapis.com/auth/cloud-platform"

-- | Google 的 OAuth 令牌端点。
googleTokenUrl :: Text
googleTokenUrl = "https://oauth2.googleapis.com/token"

-- 访问令牌离过期不到这么多毫秒时刷新。
eagerRefreshMillis :: Int
eagerRefreshMillis = 5 * 60 * 1000

-- 一份解析出的凭据。
data AdcCredential
  = ServiceAccount
      { saClientEmail :: !Text
      , saPrivateKey :: !RSA.PrivateKey
      , saPrivateKeyId :: Maybe Text
      , saTokenUri :: !Text
      , saQuotaProject :: Maybe Text
      }
  | AuthorizedUser
      { auClientId :: !Text
      , auClientSecret :: !Text
      , auRefreshToken :: !Text
      , auQuotaProject :: Maybe Text
      }

-- 进程共用的令牌缓存：凭据的标识到（令牌，过期时刻毫秒）。
tokenCache :: IORef (Map.Map Text (Text, Int))
tokenCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE tokenCache #-}

-- | 按 ADC 规则找到凭据并给出访问令牌。令牌请求经由选项里的传输发出，受取消信号约束。
resolveVertexAccessToken :: ProviderRequestOptions -> AbortSignal -> IO VertexAccessToken
resolveVertexAccessToken options signal = do
  credential <- loadCredential options
  let key = credentialKey credential
      extraHeaders = maybe [] (\project -> [("x-goog-user-project", project)]) (quotaProject credential)
  now <- nowMillis
  cached <- Map.lookup key <$> readIORef tokenCache
  token <- case cached of
    Just (token, expiresAt) | expiresAt - now > eagerRefreshMillis -> pure token
    _ -> do
      (token, expiresInSeconds) <- requestAccessToken options signal credential now
      atomicModifyIORef' tokenCache (\cache -> (Map.insert key (token, now + expiresInSeconds * 1000) cache, ()))
      pure token
  pure VertexAccessToken {vatToken = token, vatHeaders = extraHeaders}
  where
    credentialKey = \case
      ServiceAccount {..} -> "service_account:" <> saClientEmail <> ":" <> maybe "" id saPrivateKeyId
      AuthorizedUser {..} -> "authorized_user:" <> auClientId <> ":" <> auRefreshToken
    quotaProject = \case
      ServiceAccount {..} -> saQuotaProject
      AuthorizedUser {..} -> auQuotaProject

-- 找到并解析凭据文件。
loadCredential :: ProviderRequestOptions -> IO AdcCredential
loadCredential options = do
  explicit <- getProviderEnvValue "GOOGLE_APPLICATION_CREDENTIALS" (prEnv options)
  text <- case explicit of
    Just path ->
      readCredentialFile (T.unpack path) >>= \case
        Right contents -> pure contents
        Left err ->
          failWith ("Unable to read the credential file specified by the GOOGLE_APPLICATION_CREDENTIALS environment variable: " <> err)
    Nothing -> do
      wellKnown <- wellKnownCredentialPath
      exists <- maybe (pure False) doesFileExist wellKnown
      case wellKnown of
        Just path | exists -> readCredentialFile path >>= either failWith pure
        _ ->
          failWith "Could not load the default credentials. Browse to https://cloud.google.com/docs/authentication/getting-started for more information."
  either failWith pure (parseCredential text)
  where
    readCredentialFile path = do
      result <- try (B.readFile path)
      pure $ case result of
        Right contents -> Right (TE.decodeUtf8With lenientDecode contents)
        Left (e :: IOException) -> Left (T.pack (show e))

-- gcloud 写入应用默认凭据的位置。
wellKnownCredentialPath :: IO (Maybe FilePath)
wellKnownCredentialPath
  | os == "mingw32" = fmap (\appData -> T.unpack appData </> "gcloud" </> "application_default_credentials.json") <$> lookupProcessEnv "APPDATA"
  | otherwise = do
      home <- getHomeDirectory
      pure (Just (home </> ".config" </> "gcloud" </> "application_default_credentials.json"))

-- 解析凭据文件的 JSON。
parseCredential :: Text -> Either Text AdcCredential
parseCredential text = do
  object <- either (const (Left "The credential file is not valid JSON")) Right (parseJsonObjectWithRepair text)
  let field name = jsonLookup name object >>= jsonText
      required name = maybe (Left ("The incoming JSON object does not contain a " <> name <> " field")) Right (field name)
  case field "type" of
    Just "service_account" -> do
      email <- required "client_email"
      pem <- required "private_key"
      privateKey <- parseRsaPrivateKeyPem pem
      Right
        ServiceAccount
          { saClientEmail = email
          , saPrivateKey = privateKey
          , saPrivateKeyId = field "private_key_id"
          , saTokenUri = maybe googleTokenUrl id (field "token_uri")
          , saQuotaProject = field "quota_project_id"
          }
    Just "authorized_user" -> do
      clientId <- required "client_id"
      clientSecret <- required "client_secret"
      refreshToken <- required "refresh_token"
      Right AuthorizedUser {auClientId = clientId, auClientSecret = clientSecret, auRefreshToken = refreshToken, auQuotaProject = field "quota_project_id"}
    Just other -> Left ("Unsupported Google credential type for Vertex AI: " <> other)
    Nothing -> Left "The incoming JSON object does not contain a type field"

-- 向令牌端点换取访问令牌，返回令牌与有效秒数。
requestAccessToken :: ProviderRequestOptions -> AbortSignal -> AdcCredential -> Int -> IO (Text, Int)
requestAccessToken options signal credential now = do
  (url, form) <- case credential of
    ServiceAccount {..} -> do
      assertion <- either failWith pure (serviceAccountAssertion saPrivateKey saPrivateKeyId saClientEmail saTokenUri (now `div` 1000))
      pure (saTokenUri, [("grant_type", "urn:ietf:params:oauth:grant-type:jwt-bearer"), ("assertion", assertion)])
    AuthorizedUser {..} ->
      pure
        ( googleTokenUrl
        , [("client_id", auClientId), ("client_secret", auClientSecret), ("refresh_token", auRefreshToken), ("grant_type", "refresh_token")]
        )
  response <-
    runFetch
      (fetchFor options)
      HttpRequest
        { requestMethod = "POST"
        , requestUrl = url
        , requestHeaders = [("content-type", "application/x-www-form-urlencoded")]
        , requestBody = URI.renderSimpleQuery False [(TE.encodeUtf8 name, TE.encodeUtf8 value) | (name, value) <- form]
        , requestSignal = signal
        }
  body <- readBodyText response
  let parsed = either (const Nothing) jsonValueObject (parseJsonWithRepair body)
      field name = parsed >>= jsonLookup name
      status = responseStatusCode response
  if status < 200 || status >= 300
    then
      failWith
        ( "Google credentials token request failed with status "
            <> T.pack (show status)
            <> ": "
            <> case (field "error" >>= jsonText, field "error_description" >>= jsonText) of
              (Just err, Just description) -> err <> ": " <> description
              (Just err, Nothing) -> err
              _ -> T.strip body
        )
    else case field "access_token" >>= jsonText of
      Just token -> pure (token, maybe 3600 id (field "expires_in" >>= jsonInt))
      Nothing -> failWith "Google credentials token response has no access_token"

-- | 服务账号的 JWT 断言（RFC 7523）：RS256 签名，范围是 cloud-platform，一小时有效。
-- 参数依次是私钥、私钥 id（作为 kid）、服务账号邮箱、令牌端点（作为 aud）与签发时刻（Unix 秒）。
serviceAccountAssertion :: RSA.PrivateKey -> Maybe Text -> Text -> Text -> Int -> Either Text Text
serviceAccountAssertion privateKey keyId email audience issuedAt = do
  -- 手写 JSON 以固定键的顺序。
  let header =
        "{\"alg\":\"RS256\",\"typ\":\"JWT\"" <> maybe "" (\kid -> ",\"kid\":" <> jsStringLiteral kid) keyId <> "}"
      payload =
        "{\"iss\":"
          <> jsStringLiteral email
          <> ",\"scope\":"
          <> jsStringLiteral cloudPlatformScope
          <> ",\"aud\":"
          <> jsStringLiteral audience
          <> ",\"exp\":"
          <> T.pack (show (issuedAt + 3600))
          <> ",\"iat\":"
          <> T.pack (show issuedAt)
          <> "}"
      signingInput = encodeSegment (TE.encodeUtf8 header) <> "." <> encodeSegment (TE.encodeUtf8 payload)
  signature <- either (\e -> Left ("Could not sign the service account assertion: " <> T.pack (show e))) Right $
    PKCS15.signDigest Nothing privateKey (Hash.hash (TE.encodeUtf8 signingInput) :: Hash.Digest Hash.SHA256)
  Right (signingInput <> "." <> encodeSegment signature)
  where
    encodeSegment = TE.decodeUtf8 . Base64Url.encodeUnpadded

-- | 解析 PEM 编码的 RSA 私钥：PKCS#8（BEGIN PRIVATE KEY，服务账号文件里的形式）或 PKCS#1（BEGIN RSA PRIVATE KEY）。
parseRsaPrivateKeyPem :: Text -> Either Text RSA.PrivateKey
parseRsaPrivateKeyPem pem = do
  let body = T.concat (takeWhile (not . T.isPrefixOf "-----END") (drop 1 (dropWhile (not . T.isPrefixOf "-----BEGIN") (map T.strip (T.lines pem)))))
  der <- either (const (Left "The private key is not valid PEM")) Right (Base64.decode (TE.encodeUtf8 body))
  (outer, _) <- parseDer der
  integers <- case outer of
    -- PKCS#8 的 PrivateKeyInfo：版本、算法标识、装着 PKCS#1 私钥的八位组串。
    DerSequence [DerInteger _, DerSequence _, DerOctets inner] -> pkcs1 . fst =<< parseDer inner
    DerSequence (DerInteger _ : DerSequence _ : DerOctets inner : _) -> pkcs1 . fst =<< parseDer inner
    other -> pkcs1 other
  case integers of
    [n, e, d, p, q, dP, dQ, qinv] ->
      Right
        RSA.PrivateKey
          { RSA.private_pub = RSA.PublicKey {RSA.public_size = byteLength n, RSA.public_n = n, RSA.public_e = e}
          , RSA.private_d = d
          , RSA.private_p = p
          , RSA.private_q = q
          , RSA.private_dP = dP
          , RSA.private_dQ = dQ
          , RSA.private_qinv = qinv
          }
    _ -> Left "The private key is not an RSA key"
  where
    -- PKCS#1 的 RSAPrivateKey：版本之后的八个整数。
    pkcs1 = \case
      DerSequence (DerInteger _ : rest) | Just values <- mapM integerOf rest, length values >= 8 -> Right (take 8 values)
      _ -> Left "The private key is not an RSA key"
    integerOf = \case
      DerInteger value -> Just value
      _ -> Nothing
    byteLength :: Integer -> Int
    byteLength = go 0
      where
        go acc value = if value <= 0 then acc else go (acc + 1) (value `div` 256)

-- 解析私钥需要的 DER 子集。
data Der = DerSequence [Der] | DerInteger Integer | DerOctets B.ByteString | DerOther

-- 读一个 DER 元素，返回它与剩下的字节。
parseDer :: B.ByteString -> Either Text (Der, B.ByteString)
parseDer bytes = do
  (tag, afterTag) <- maybe (Left malformed) Right (B.uncons bytes)
  (lengthByte, afterLength) <- maybe (Left malformed) Right (B.uncons afterTag)
  (len, contentStart) <-
    if lengthByte < 0x80
      then Right (fromIntegral lengthByte, afterLength)
      else do
        let count = fromIntegral (lengthByte - 0x80)
            (lengthBytes, rest) = B.splitAt count afterLength
        if count == 0 || B.length lengthBytes /= count
          then Left malformed
          else Right (B.foldl' (\acc byte -> acc `shiftL` 8 .|. fromIntegral byte) 0 lengthBytes, rest)
  let (content, rest) = B.splitAt len contentStart
  if B.length content /= len
    then Left malformed
    else do
      element <- case tag of
        0x30 -> DerSequence <$> parseAll content
        0x02 -> Right (DerInteger (B.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0 content))
        0x04 -> Right (DerOctets content)
        _ -> Right DerOther
      Right (element, rest)
  where
    malformed = "The private key is not valid DER"
    parseAll content
      | B.null content = Right []
      | otherwise = do
          (element, rest) <- parseDer content
          (element :) <$> parseAll rest
