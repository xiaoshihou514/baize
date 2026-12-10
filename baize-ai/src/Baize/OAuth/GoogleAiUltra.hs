-- Google AI Ultra 套餐的登录，对应上游 auth/oauth/google-ai-ultra.ts。
--
-- 用应用自己的 Google「桌面应用」OAuth 客户端：回环重定向、PKCE 与 DPoP（RFC 9449）。Google 把刷新令牌
-- 绑定到本机生成的密钥对，每次调用令牌端点都附带用这把密钥签名的证明。模型请求只把访问令牌作为
-- 普通的 Bearer 令牌，不带 DPoP。
-- 凭据的额外字段（oaExtra）：dpopKey（P-256 私钥的 JWK）、dpopNonce（最近一次刷新响应的 DPoP-Nonce）。
module Baize.OAuth.GoogleAiUltra
  ( GoogleAiUltraClient (..)
  , createGoogleAiUltraOAuth
  , createGoogleAiUltraOAuthWith
  ) where

import Baize.Abort (AbortSignal)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (JsonObject, jsonLookup, jsonValueObject, objectFromList)
import Baize.OAuth.CallbackServer
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.Url (formEncode, parseUrl, urlQueryParam)
import Baize.Options (ProviderHeaders (..))
import Control.Exception (finally)
import Control.Monad (unless, when)
import Crypto.Hash.Algorithms (SHA256 (..))
import Crypto.Number.Serialize (i2ospOf_, os2ip)
import qualified Crypto.PubKey.ECC.ECDSA as ECDSA
import Crypto.PubKey.ECC.Generate (generate)
import Crypto.PubKey.ECC.Types (CurveName (SEC_p256r1), Point (..), getCurveByName)
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, parseTimeM)

-- | 应用自己的 Google「桌面应用」OAuth 客户端，经 Google 批准用于 AI Ultra 套餐。Google 逐个批准应用的客户端，
-- 不允许一个应用用另一个应用的，所以白泽不附带任何客户端。
data GoogleAiUltraClient = GoogleAiUltraClient
  { clientId :: !Text
  , clientSecret :: !Text
  }

authorizeUrl :: Text
authorizeUrl = "https://accounts.google.com/o/oauth2/v2/auth"

tokenUrl :: Text
tokenUrl = "https://oauth2.googleapis.com/token"

quotaScope :: Text
quotaScope = "https://www.googleapis.com/auth/generative-language.peruserquota"

scopes :: Text
scopes = "openid email profile " <> quotaScope

callbackPath :: Text
callbackPath = "/oauth2callback"

-- 足够在浏览器里完成套餐升级的结账。
callbackTimeoutMs :: Int
callbackTimeoutMs = 10 * 60 * 1000

signInAgain :: Text
signInAgain = "Your Google AI Ultra plan sign-in is no longer valid. Run /login to sign in again."

unpaidServicesTermsUrl :: Text
unpaidServicesTermsUrl = "https://ai.google.dev/gemini-api/terms#unpaid-services"

-- | 用应用自己的 Google 客户端的 Google AI Ultra 套餐登录。
createGoogleAiUltraOAuth :: GoogleAiUltraClient -> OAuthAuth
createGoogleAiUltraOAuth = createGoogleAiUltraOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Google AI Ultra 套餐登录。
createGoogleAiUltraOAuthWith :: OAuthRuntime -> GoogleAiUltraClient -> OAuthAuth
createGoogleAiUltraOAuthWith runtime client =
  OAuthAuth
    { oauthName = "Google AI Ultra plan"
    , oauthIsSubscription = True
    , oauthLoginLabel = Just "Sign in with Google (AI Ultra)"
    , oauthSignedInLabel = Just "Google AI Ultra plan connected"
    , oauthLogin = \interaction _ -> login runtime client interaction
    , oauthRefresh = refresh runtime client
    , oauthToAuth = \credential ->
        pure emptyModelAuth {authHeaders = Just (ProviderHeaders [("Authorization", Just ("Bearer " <> oaAccess credential))])}
    }

-- P-256 私钥，存在凭据里。DPoP 头只带公开的 kty、crv、x、y。
data EcPrivateJwk = EcPrivateJwk
  { jwkKty :: !Text
  , jwkCrv :: !Text
  , jwkX :: !Text
  , jwkY :: !Text
  , jwkD :: !Text
  }

jwkObject :: EcPrivateJwk -> JsonObject
jwkObject key =
  objectFromList
    [ ("kty", A.String (jwkKty key))
    , ("crv", A.String (jwkCrv key))
    , ("x", A.String (jwkX key))
    , ("y", A.String (jwkY key))
    , ("d", A.String (jwkD key))
    ]

createDpopKey :: IO EcPrivateJwk
createDpopKey = do
  (publicKey, privateKey) <- generate (getCurveByName SEC_p256r1)
  case ECDSA.public_q publicKey of
    Point x y ->
      pure
        EcPrivateJwk
          { jwkKty = "EC"
          , jwkCrv = "P-256"
          , jwkX = coordinate x
          , jwkY = coordinate y
          , jwkD = coordinate (ECDSA.private_d privateKey)
          }
    PointO -> failWith "Failed to export DPoP key"
  where
    coordinate = base64Url . i2ospOf_ 32

-- DPoP 证明的声明。
data ProofClaims = ProofClaims
  { claimJti :: !Text
  , claimNonce :: Maybe Text
  , claimIat :: Maybe Int
  }

-- 为令牌端点签一个 DPoP 证明。签名是原始的 R||S（64 字节），Google 要求这个格式，拒绝 DER 签名。
createDpopProof :: OAuthRuntime -> EcPrivateJwk -> ProofClaims -> IO Text
createDpopProof runtime key claims = do
  now <- runtimeNow runtime
  d <- either (const (failWith signInAgain)) pure (decodeBase64Url (jwkD key))
  let header =
        orderedJson
          [ ("typ", A.String "dpop+jwt")
          , ("alg", A.String "ES256")
          , ("jwk", A.Object (objectFromList [("kty", A.String (jwkKty key)), ("crv", A.String (jwkCrv key)), ("x", A.String (jwkX key)), ("y", A.String (jwkY key))]))
          ]
      -- 与上游的 `{ ...rest, htm, htu, iat }` 相同的字段顺序。
      payload =
        orderedJson $
          [("jti", A.String (claimJti claims))]
            ++ [("nonce", A.String nonce) | Just nonce <- [claimNonce claims]]
            ++ [ ("htm", A.String "POST")
               , ("htu", A.String tokenUrl)
               , ("iat", A.toJSON (fromMaybe (now `div` 1000) (claimIat claims)))
               ]
      input = base64Url header <> "." <> base64Url payload
      privateKey = ECDSA.PrivateKey (getCurveByName SEC_p256r1) (os2ip d)
  signature <- ECDSA.sign privateKey SHA256 (TE.encodeUtf8 input)
  let raw = i2ospOf_ 32 (ECDSA.sign_r signature) <> i2ospOf_ 32 (ECDSA.sign_s signature) :: B.ByteString
  pure (input <> "." <> base64Url raw)

-- 令牌端点的响应体。
data TokenBody = TokenBody
  { bodyAccessToken :: Maybe Text
  , bodyRefreshToken :: Maybe Text
  , bodyExpiresIn :: Maybe Double
  , bodyScope :: Maybe Text
  , bodyIdToken :: Maybe Text
  , bodyError :: Maybe Text
  , bodyErrorDescription :: Maybe Text
  }

data TokenResult = TokenResult
  { resultStatus :: !Int
  , resultBody :: !TokenBody
  , resultNonce :: Maybe Text
  , resultServerTime :: Maybe Int
  -- ^ Google 的时钟（Unix 秒），取自 Date 响应头；本机时钟不准时使用。
  }

postToken :: OAuthRuntime -> GoogleAiUltraClient -> [(Text, Text)] -> Text -> AbortSignal -> IO TokenResult
postToken runtime client params dpop signal = do
  response <-
    withRequestTimeout 30_000 signal $ \requestSignal ->
      oauthPostForm
        runtime
        requestSignal
        tokenUrl
        [("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json"), ("DPoP", dpop)]
        (params ++ [("client_id", clientId client), ("client_secret", clientSecret client)])
  let body = case A.eitherDecodeStrict (oauthBody response) of
        Right value -> tokenBody (fromMaybe mempty (jsonValueObject value))
        Left _ ->
          emptyBody
            { bodyError = Just ("HTTP " <> T.pack (show (oauthStatus response)))
            , bodyErrorDescription = Just (responseText response)
            }
  pure
    TokenResult
      { resultStatus = oauthStatus response
      , resultBody = body
      , resultNonce = responseHeaderValue "dpop-nonce" response
      , resultServerTime = responseHeaderValue "date" response >>= parseHttpDateSeconds
      }
  where
    emptyBody = TokenBody Nothing Nothing Nothing Nothing Nothing Nothing Nothing
    tokenBody object =
      TokenBody
        { bodyAccessToken = stringField "access_token" object
        , bodyRefreshToken = stringField "refresh_token" object
        , bodyExpiresIn = numberField "expires_in" object
        , bodyScope = stringField "scope" object
        , bodyIdToken = stringField "id_token" object
        , bodyError = stringField "error" object
        , bodyErrorDescription = stringField "error_description" object
        }

parseHttpDateSeconds :: Text -> Maybe Int
parseHttpDateSeconds text =
  floor . utcTimeToPOSIXSeconds
    <$> parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (T.unpack (T.strip text))

describeTokenError :: Text -> Int -> TokenBody -> IO a
describeTokenError prefix status body =
  failWith
    ( T.strip
        ( prefix
            <> ": "
            <> T.pack (show status)
            <> " "
            <> fromMaybe "" (bodyError body)
            <> " "
            <> fromMaybe "" (bodyErrorDescription body)
        )
    )

-- 按 Google 文档的要求检查 ID 令牌的签发者、受众、有效期与 nonce。令牌经 TLS 直接来自 Google 的
-- 令牌端点，所以只读声明，不验证签名（OpenID Connect Core 3.1.3.7）。
checkIdToken :: OAuthRuntime -> Maybe Text -> Text -> Text -> IO ()
checkIdToken runtime idToken nonce expectedClientId = do
  token <- maybe (failWith "Google sign-in returned no ID token") pure (presentText idToken)
  now <- runtimeNow runtime
  let claims = case T.splitOn "." token of
        _ : payload : _ -> either (const Nothing) Just (decodeBase64Url payload) >>= A.decodeStrict >>= jsonValueObject
        _ -> Nothing
      valid = case claims of
        Nothing -> False
        Just object ->
          let issuerOk = stringField "iss" object `elem` [Just "https://accounts.google.com", Just "accounts.google.com"]
              notExpired = fromMaybe 0 (numberField "exp" object) * 1000 > fromIntegral (now - 60_000)
           in issuerOk && stringField "aud" object == Just expectedClientId && stringField "nonce" object == Just nonce && notExpired
  unless valid (failWith "Google sign-in returned an ID token that failed validation")

-- 一次登录会话的固定值。
data Session = Session
  { sessionVerifier :: !Text
  , sessionNonce :: !Text
  , sessionKey :: !EcPrivateJwk
  , sessionRedirectUri :: !Text
  }

login :: OAuthRuntime -> GoogleAiUltraClient -> ProviderAuthInteraction -> IO OAuthCredential
login runtime client interaction = do
  pkce <- generatePkce
  state <- randomToken 32
  nonce <- randomToken 32
  key <- createDpopKey
  redirectRef <- newIORef ""
  let finish code = do
        redirect <- readIORef redirectRef
        finishSignIn runtime client code (Session (pkceVerifier pkce) nonce key redirect) interaction
  -- 只用回环地址与空闲端口：桌面应用客户端接受任何端口，不允许 0.0.0.0。
  -- 在回调里完成登录，浏览器页面就能显示交换或检查的失败，而不是"已登录"。
  callback <-
    startCallbackServer
      (callbackServerOptions "Google AI Ultra plan" "127.0.0.1" 0 callbackPath finish)
        { cbState = Just state
        , cbSignal = Just (providerSignal interaction)
        , cbTimeoutMs = Just callbackTimeoutMs
        }
  writeIORef redirectRef (callbackRedirectUri callback)
  let params =
        formEncode
          [ ("client_id", clientId client)
          , ("redirect_uri", callbackRedirectUri callback)
          , ("response_type", "code")
          , ("scope", scopes)
          , ("code_challenge", pkceChallenge pkce)
          , ("code_challenge_method", "S256")
          , ("state", state)
          , ("nonce", nonce)
          ]
      run = do
        providerNotify interaction (AuthUrl (authorizeUrl <> "?" <> params) Nothing)
        -- Google 的品牌规则要求登录时显示这条说明。它放在链接之后，因为界面显示链接时可能清掉之前的输出。
        providerNotify
          interaction
          ( AuthInfo
              "Requests on the Google AI Ultra plan follow Google's Unpaid Services terms: Google may log and review prompts and responses."
              [AuthInfoLink unpaidServicesTermsUrl (Just "Unpaid Services terms")]
          )
        result <-
          waitForCallbackOrManualInput
            interaction
            (Just callback)
            "Continue with Google in your browser. If the browser is on another machine, paste the final URL from its address bar here:"
            (callbackRedirectUri callback)
        case result of
          FromCallback credential -> pure credential
          FromManual input -> do
            -- 授权后浏览器被送去的地址（Google 远程主机的 "Option B"）；state 匹配证明它属于这次登录。
            url <- maybe (failWith "Invalid URL") pure (parseUrl (T.strip input))
            when (urlQueryParam "state" url /= Just state) (failWith "Sign-in state mismatch")
            case presentText (urlQueryParam "error" url) of
              Just "access_denied" -> failWith "Sign-in was canceled"
              Just err -> failWith ("Google sign-in failed: " <> err)
              Nothing -> pure ()
            code <- maybe (failWith "Missing authorization code") pure (presentText (urlQueryParam "code" url))
            finish code
  run `finally` callbackClose callback

-- 用授权码换令牌，检查结果，构造凭据。
finishSignIn :: OAuthRuntime -> GoogleAiUltraClient -> Text -> Session -> ProviderAuthInteraction -> IO OAuthCredential
finishSignIn runtime client code session interaction = do
  providerNotify interaction (AuthProgress "Finishing sign-in...")
  -- 交换授权码的证明以授权码的哈希作 jti；随机的 jti 会失败，并作废这个一次性的授权码。
  -- 交换的响应也带 DPoP-Nonce，但刷新用另一个 nonce，所以不保存。
  proof <- createDpopProof runtime (sessionKey session) (ProofClaims (base64Url (sha256 (TE.encodeUtf8 code))) Nothing Nothing)
  result <-
    postToken
      runtime
      client
      [ ("grant_type", "authorization_code")
      , ("code", code)
      , ("code_verifier", sessionVerifier session)
      , ("redirect_uri", sessionRedirectUri session)
      ]
      proof
      (providerSignal interaction)
  let body = resultBody result
  case (resultStatus result, presentText (bodyAccessToken body), presentText (bodyRefreshToken body)) of
    (200, Just access, Just refreshToken) -> do
      unless (quotaScope `elem` T.splitOn " " (fromMaybe "" (bodyScope body))) $
        failWith "Google did not grant access to the Google AI Ultra plan. Try signing in again."
      checkIdToken runtime (bodyIdToken body) (sessionNonce session) (clientId client)
      expires <- accessExpiry runtime body
      pure
        OAuthCredential
          { oaAccess = access
          , oaRefresh = refreshToken
          , oaExpires = expires
          , oaExtra = objectFromList [("dpopKey", A.Object (jwkObject (sessionKey session)))]
          }
    _ -> describeTokenError "Google sign-in failed" (resultStatus result) body

refresh :: OAuthRuntime -> GoogleAiUltraClient -> OAuthCredential -> AbortSignal -> IO OAuthCredential
refresh runtime client credential signal = do
  key <- readDpopKey credential
  let storedNonce = stringField "dpopNonce" (oaExtra credential)
      postRefresh nonce iat = do
        jti <- randomToken 24
        proof <- createDpopProof runtime key (ProofClaims jti nonce iat)
        result <- postToken runtime client [("grant_type", "refresh_token"), ("refresh_token", oaRefresh credential)] proof signal
        pure (result, nonce, iat)
      -- 两种拒绝各重试一次，顺序不限。过期的 nonce（登录后还没有 nonce 也算）得到带新 nonce 的
      -- use_dpop_nonce；本机时钟比 Google 快 10 秒以上得到 invalid_dpop_proof，重试时证明的时间取自响应的 Date 头。
      retrying :: Int -> (TokenResult, Maybe Text, Maybe Int) -> IO (TokenResult, Maybe Text, Maybe Int)
      retrying retry current@(result, nonce, iat)
        | retry >= 2 = pure current
        | bodyError (resultBody result) == Just "use_dpop_nonce"
        , Just fresh <- presentText (resultNonce result)
        , nonce /= Just fresh =
            postRefresh (Just fresh) iat >>= retrying (retry + 1)
        | bodyError (resultBody result) == Just "invalid_dpop_proof"
        , Nothing <- iat
        , Just serverTime <- resultServerTime result
        , serverTime /= 0 =
            postRefresh nonce (Just serverTime) >>= retrying (retry + 1)
        | otherwise = pure current
  (result, usedNonce, _) <- postRefresh storedNonce Nothing >>= retrying 0
  let body = resultBody result
  case (resultStatus result, presentText (bodyAccessToken body)) of
    (200, Just access) -> do
      expires <- accessExpiry runtime body
      -- 保留 Google 最新的 nonce，否则保留这次请求成功用过的那个。
      let nonce = presentText (maybe usedNonce Just (resultNonce result))
      pure
        credential
          { oaAccess = access
          , oaExpires = expires
          , oaExtra = maybe id (\n -> (objectFromList [("dpopNonce", A.String n)] <>)) nonce (oaExtra credential)
          }
    (status, _)
      -- Google 的文档说这两种是最终的：授权过期（7 天）或被撤销，或者客户端不再被允许使用这个令牌。
      | bodyError body `elem` [Just "invalid_grant", Just "unauthorized_client"] -> failWith signInAgain
      | otherwise -> describeTokenError "Google token refresh failed" status body

-- 存储凭据里的 DPoP 密钥。auth.json 从磁盘读来，所以在这里检查形状。
readDpopKey :: OAuthCredential -> IO EcPrivateJwk
readDpopKey credential =
  case jsonLookup "dpopKey" (oaExtra credential) >>= jsonValueObject of
    Just key
      | Just kty <- stringField "kty" key
      , Just crv <- stringField "crv" key
      , Just x <- stringField "x" key
      , Just y <- stringField "y" key
      , Just d <- stringField "d" key ->
          pure (EcPrivateJwk kty crv x y d)
    _ -> failWith signInAgain

-- 访问令牌真正过期的时间。pi 在它之前 5 分钟刷新（resolve.ts），正是 Google 文档的要求。
accessExpiry :: OAuthRuntime -> TokenBody -> IO Int
accessExpiry runtime body = do
  now <- runtimeNow runtime
  pure (now + floor (fromMaybe 3599 (bodyExpiresIn body) * 1000))
