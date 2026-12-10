-- Meta Model API 的 OAuth 登录，对应上游 auth/oauth/meta.ts。
--
-- 针对 https://auth.meta.com 的 RFC 8628 设备授权（JSON 响应）。Meta 把身份与 API 访问分开：得到的身份令牌
-- 不能用于推理，要经 Muse Code 的密钥铸造端点换成 Model API 密钥（铸造的密钥约一天有效）。
-- 身份令牌存为 refresh、铸造的密钥存为 access，于是标准的 OAuth 调度在密钥过期时重新铸造，无需专门的续期机制。
-- 身份令牌本身不能续期（auth.meta.com 对 grant_type=refresh_token 回 404，也不发 refresh_token），
-- 所以铸造返回 401/403 表示会话已失效，用户必须重新登录。
module Baize.OAuth.Meta
  ( metaOAuth
  , metaOAuthWith
  ) where

import Baize.Abort (AbortSignal)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (JsonObject, jsonLookup)
import Baize.OAuth.DeviceCode
import Baize.OAuth.Runtime
import Baize.OAuth.TrustedUrl (trustedHttpUrlValue)
import Baize.Validation.JsText (jsonStringify)
import Control.Applicative ((<|>))
import Control.Monad (unless)
import qualified Data.Aeson as A
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- Muse Code 命令行工具的客户端 id。
clientId :: Text
clientId = "1031625952748946"

authHost :: Text
authHost = "https://auth.meta.com"

deviceAuthorizationUrl :: Text
deviceAuthorizationUrl = authHost <> "/oidc/device/authorization/"

deviceTokenUrl :: Text
deviceTokenUrl = authHost <> "/oidc/device/token/"

apiKeyMintUrl :: Text
apiKeyMintUrl = "https://api.meta.ai/muse-code/key"

apiKeyLifetimeMs :: Int
apiKeyLifetimeMs = 24 * 60 * 60 * 1000

requestTimeoutMs :: Int
requestTimeoutMs = 30 * 1000

-- | Meta（Muse 订阅）的 OAuth 认证。
metaOAuth :: OAuthAuth
metaOAuth = metaOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Meta OAuth 认证。
metaOAuthWith :: OAuthRuntime -> OAuthAuth
metaOAuthWith runtime =
  OAuthAuth
    { oauthName = "Meta (Muse subscription)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Just "Sign in with Meta"
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> loginMeta runtime interaction
    , oauthRefresh = \credential signal -> mintApiKey runtime (oaRefresh credential) signal
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

formHeaders :: [(Text, Text)]
formHeaders = [("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json")]

errorDetail :: Maybe JsonObject -> Text
errorDetail json =
  maybe "" (": " <>) . listToMaybe $
    mapMaybe (\key -> json >>= stringField key >>= nonBlank) ["error_description", "detail", "message", "error"]
  where
    nonBlank value = let trimmed = T.strip value in if T.null trimmed then Nothing else Just trimmed

statusText :: OAuthResponse -> Text
statusText = T.pack . show . oauthStatus

data DeviceAuthorization = DeviceAuthorization
  { deviceCode :: Text
  , userCode :: Text
  , verificationUri :: Text
  , intervalSeconds :: Maybe Double
  , expiresInSeconds :: Maybe Double
  }

startDeviceAuthorization :: OAuthRuntime -> AbortSignal -> IO DeviceAuthorization
startDeviceAuthorization runtime signal = do
  response <-
    withRequestTimeout requestTimeoutMs signal $ \requestSignal ->
      oauthPostForm runtime requestSignal deviceAuthorizationUrl formHeaders [("client_id", clientId)]
  let json = responseJsonObject response
  unless (responseOk response) $
    failWith ("Meta device authorization failed with status " <> statusText response <> errorDetail json)
  let uri name = json >>= trustedHttpUrlValue . jsonLookup name
  case (json >>= nonEmptyStringField "device_code", json >>= nonEmptyStringField "user_code", uri "verification_uri_complete" <|> uri "verification_uri") of
    (Just code, Just user, Just verification) ->
      pure
        DeviceAuthorization
          { deviceCode = code
          , userCode = user
          , verificationUri = verification
          , intervalSeconds = json >>= positiveNumberField "interval"
          , expiresInSeconds = json >>= positiveNumberField "expires_in"
          }
    _ -> failWith ("Invalid Meta device authorization response: " <> maybe "null" (jsonStringify . A.Object) json)

pollForIdentityToken :: OAuthRuntime -> DeviceAuthorization -> AbortSignal -> IO Text
pollForIdentityToken runtime device signal =
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = intervalSeconds device
      , pollExpiresInSeconds = expiresInSeconds device
      , pollWaitBeforeFirst = True
      , pollSignal = signal
      , pollOnce = do
          response <-
            withRequestTimeout requestTimeoutMs signal $ \requestSignal ->
              oauthPostForm
                runtime
                requestSignal
                deviceTokenUrl
                formHeaders
                [ ("grant_type", "urn:ietf:params:oauth:grant-type:device_code")
                , ("device_code", deviceCode device)
                , ("client_id", clientId)
                ]
          let json = responseJsonObject response
          pure $ case json >>= nonEmptyStringField "access_token" of
            Just token | responseOk response -> PollComplete token
            _ -> case json >>= jsonLookup "error" of
              Just (A.String "authorization_pending") -> PollPending
              Just (A.String "slow_down") -> PollSlowDown (json >>= positiveNumberField "interval")
              Just (A.String "access_denied") -> PollFailed "Meta login was denied."
              Just (A.String "expired_token") -> PollFailed "Meta device authorization expired. Please restart login."
              _ -> PollFailed ("Meta device token request failed with status " <> statusText response <> errorDetail json)
      }

-- 用身份令牌换一个 Model API 密钥。密钥约一天有效。
mintApiKey :: OAuthRuntime -> Text -> AbortSignal -> IO OAuthCredential
mintApiKey runtime identityToken signal = do
  response <-
    withRequestTimeout requestTimeoutMs signal $ \requestSignal ->
      oauthRequest
        runtime
        requestSignal
        "POST"
        apiKeyMintUrl
        [ ("Accept", "application/json")
        , ("Authorization", "Bearer " <> identityToken)
        , ("Content-Type", "application/json")
        , ("x-api-version", "1.0.0")
        ]
        "{}"
  let json = responseJsonObject response
      status = oauthStatus response
  if
    -- 身份令牌不能续期（见文件开头）；只有重新走设备授权才行。
    | status == 401 || status == 403 ->
        failWith ("Meta session expired (status " <> statusText response <> "). Run `/login meta` to sign in again." <> errorDetail json)
    | not (responseOk response) -> failWith ("Meta API key mint failed with status " <> statusText response <> errorDetail json)
    | otherwise -> case json >>= nonEmptyStringField "api_key" of
        Just apiKey -> do
          now <- runtimeNow runtime
          pure OAuthCredential {oaRefresh = identityToken, oaAccess = apiKey, oaExpires = now + apiKeyLifetimeMs, oaExtra = mempty}
        Nothing ->
          let actionUrl = json >>= trustedHttpUrlValue . jsonLookup "action_url"
           in failWith ("Meta did not issue an API key." <> maybe "" (" Complete setup at " <>) actionUrl)

loginMeta :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginMeta runtime interaction =
  -- 进行中的请求被取消时抛出的是底层异常；登录界面按 "Login cancelled" 识别取消。
  cancelledOnAbort signal $ do
    device <- startDeviceAuthorization runtime signal
    providerNotify
      interaction
      AuthDeviceCode
        { deviceUserCode = userCode device
        , deviceVerificationUri = verificationUri device
        , deviceOpenBrowserOnConfirm = Nothing
        , deviceCopyCodeOnConfirm = Nothing
        , deviceIntervalSeconds = floor <$> intervalSeconds device
        , deviceExpiresInSeconds = floor <$> expiresInSeconds device
        }
    identityToken <- pollForIdentityToken runtime device signal
    providerNotify interaction (AuthProgress "Enabling Meta Model API access...")
    mintApiKey runtime identityToken signal
  where
    signal = providerSignal interaction
