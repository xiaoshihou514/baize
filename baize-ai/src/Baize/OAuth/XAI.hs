-- xAI 的 OAuth 设备码登录，对应上游 auth/oauth/xai.ts。
module Baize.OAuth.XAI
  ( xaiOAuth
  , xaiOAuthWith
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (JsonObject, jsonLookup, jsonValueObject)
import Baize.OAuth.DeviceCode
import Baize.OAuth.Runtime
import Baize.OAuth.Url (parseUrl, urlHref, urlScheme)
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

xaiClientId :: Text
xaiClientId = "b1a00492-073a-47ea-816f-4c329264a828"

xaiScope :: Text
xaiScope = "openid profile email offline_access grok-cli:access api:access"

xaiDeviceCodeUrl :: Text
xaiDeviceCodeUrl = "https://auth.x.ai/oauth2/device/code"

xaiTokenUrl :: Text
xaiTokenUrl = "https://auth.x.ai/oauth2/token"

-- 比报告的过期时间略早刷新，免得令牌在请求中途失效。
refreshSkewMs :: Int
refreshSkewMs = 5 * 60 * 1000

defaultTokenLifetimeSeconds :: Double
defaultTokenLifetimeSeconds = 3600

-- | xAI（Grok/X 订阅）的 OAuth 认证。
xaiOAuth :: OAuthAuth
xaiOAuth = xaiOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 xAI OAuth 认证。
xaiOAuthWith :: OAuthRuntime -> OAuthAuth
xaiOAuthWith runtime =
  OAuthAuth
    { oauthName = "xAI (Grok/X subscription)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Just "Sign in with SuperGrok or X Premium"
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> loginXai runtime interaction
    , oauthRefresh = \credential signal -> refreshXaiToken runtime (oaRefresh credential) signal
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

requiredString :: JsonObject -> Text -> IO Text
requiredString body field =
  maybe (failWith ("Invalid xAI OAuth response field: " <> field)) pure (nonEmptyStringField field body)

positiveNumber :: JsonObject -> Text -> IO Double
positiveNumber body field =
  maybe (failWith ("Invalid xAI OAuth response field: " <> field)) pure (positiveNumberField field body)

-- 验证地址会在用户的浏览器里打开；强制它是 https 地址，免得恶意响应让 open 启动别的东西。
validateVerificationUri :: Text -> IO Text
validateVerificationUri raw = case parseUrl raw of
  Just url | urlScheme url == "https" -> pure (urlHref url)
  _ -> failWith "Untrusted verification URI in xAI OAuth response"

-- 状态与响应体（不是对象时为空对象）。
data XaiResponse = XaiResponse
  { responseIsOk :: Bool
  , responseStatus :: Int
  , responseBody :: JsonObject
  }

postForm :: OAuthRuntime -> Text -> [(Text, Text)] -> AbortSignal -> IO XaiResponse
postForm runtime url fields signal = do
  response <-
    cancelledOnAbort signal $
      oauthPostForm runtime signal url [("Accept", "application/json"), ("Content-Type", "application/x-www-form-urlencoded")] fields
  body <- case A.decodeStrict (oauthBody response) of
    Just value -> pure (fromMaybe mempty (jsonValueObject value))
    Nothing -> do
      aborted <- isAborted signal
      when aborted loginCancelled
      failWith ("xAI OAuth returned invalid JSON (HTTP " <> T.pack (show (oauthStatus response)) <> ")")
  pure XaiResponse {responseIsOk = responseOk response, responseStatus = oauthStatus response, responseBody = body}

requestFailure :: Text -> XaiResponse -> Text
requestFailure action response =
  let body = responseBody response
      detail = T.intercalate ": " (catMaybes [presentText (stringField "error" body), presentText (stringField "error_description" body)])
   in "xAI OAuth "
        <> action
        <> " failed (HTTP "
        <> T.pack (show (responseStatus response))
        <> ")"
        <> (if T.null detail then "" else ": " <> detail)

data XaiDeviceCode = XaiDeviceCode
  { deviceCode :: Text
  , userCode :: Text
  , verificationUri :: Text
  , verificationUriComplete :: Maybe Text
  , intervalSeconds :: Maybe Double
  , expiresInSeconds :: Double
  }

parseDeviceCode :: JsonObject -> IO XaiDeviceCode
parseDeviceCode body = do
  -- RFC 8628 允许 interval 为 0（不必等待）；不为正或格式不对时用轮询器的默认值，而不是失败。
  let interval = positiveNumberField "interval" body
  complete <- traverse validateVerificationUri (nonEmptyStringField "verification_uri_complete" body)
  code <- requiredString body "device_code"
  user <- requiredString body "user_code"
  uri <- requiredString body "verification_uri" >>= validateVerificationUri
  expires <- positiveNumber body "expires_in"
  pure
    XaiDeviceCode
      { deviceCode = code
      , userCode = user
      , verificationUri = uri
      , verificationUriComplete = complete
      , intervalSeconds = interval
      , expiresInSeconds = expires
      }

credentialsFromTokenResponse :: OAuthRuntime -> JsonObject -> Maybe Text -> IO OAuthCredential
credentialsFromTokenResponse runtime body previousRefreshToken = do
  access <- requiredString body "access_token"
  -- 不轮换刷新令牌时，xAI 的刷新响应可能不带 refresh_token。
  refresh <- case (jsonLookup "refresh_token" body, presentText previousRefreshToken) of
    (Nothing, Just previous) -> pure previous
    _ -> requiredString body "refresh_token"
  expiresIn <- case jsonLookup "expires_in" body of
    Nothing -> pure defaultTokenLifetimeSeconds
    Just _ -> positiveNumber body "expires_in"
  now <- runtimeNow runtime
  pure
    OAuthCredential
      { oaAccess = access
      , oaRefresh = refresh
      , oaExpires = now + floor (expiresIn * 1000) - refreshSkewMs
      , oaExtra = mempty
      }

requestDeviceCode :: OAuthRuntime -> AbortSignal -> IO XaiDeviceCode
requestDeviceCode runtime signal = do
  response <- postForm runtime xaiDeviceCodeUrl [("client_id", xaiClientId), ("scope", xaiScope), ("referrer", "pi")] signal
  unless (responseIsOk response) (failWith (requestFailure "device authorization" response))
  parseDeviceCode (responseBody response)

pollForTokens :: OAuthRuntime -> XaiDeviceCode -> AbortSignal -> IO OAuthCredential
pollForTokens runtime device signal =
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = intervalSeconds device
      , pollExpiresInSeconds = Just (expiresInSeconds device)
      , pollWaitBeforeFirst = True
      , pollSignal = signal
      , pollOnce = do
          response <-
            postForm
              runtime
              xaiTokenUrl
              [ ("grant_type", "urn:ietf:params:oauth:grant-type:device_code")
              , ("client_id", xaiClientId)
              , ("device_code", deviceCode device)
              ]
              signal
          if responseIsOk response
            then PollComplete <$> credentialsFromTokenResponse runtime (responseBody response) Nothing
            else pure $ case jsonLookup "error" (responseBody response) of
              Just (A.String "authorization_pending") -> PollPending
              Just (A.String "slow_down") -> PollSlowDown (numberField "interval" (responseBody response))
              Just (A.String "access_denied") -> PollFailed "xAI device authorization was denied"
              Just (A.String "authorization_denied") -> PollFailed "xAI device authorization was denied"
              Just (A.String "expired_token") -> PollFailed "xAI device code expired"
              _ -> PollFailed (requestFailure "device token polling" response)
      }

loginXai :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginXai runtime interaction = do
  let signal = providerSignal interaction
  device <- requestDeviceCode runtime signal
  providerNotify
    interaction
    AuthDeviceCode
      { deviceUserCode = userCode device
      , deviceVerificationUri = fromMaybe (verificationUri device) (verificationUriComplete device)
      , deviceOpenBrowserOnConfirm = Nothing
      , deviceCopyCodeOnConfirm = Nothing
      , deviceIntervalSeconds = floor <$> intervalSeconds device
      , deviceExpiresInSeconds = Just (floor (expiresInSeconds device))
      }
  pollForTokens runtime device signal

refreshXaiToken :: OAuthRuntime -> Text -> AbortSignal -> IO OAuthCredential
refreshXaiToken runtime refresh signal = do
  response <-
    postForm runtime xaiTokenUrl [("grant_type", "refresh_token"), ("client_id", xaiClientId), ("refresh_token", refresh)] signal
  unless (responseIsOk response) (failWith (requestFailure "token refresh" response))
  credentialsFromTokenResponse runtime (responseBody response) (Just refresh)
