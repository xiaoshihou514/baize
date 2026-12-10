-- Kimi Code（订阅）的 OAuth 登录，对应上游 auth/oauth/kimi-coding.ts。
--
-- 针对 https://auth.kimi.com 的 RFC 8628 设备授权，响应为 JSON。访问令牌以 `Authorization: Bearer`
-- 请求头认证对 https://api.kimi.com/coding 的请求。
module Baize.OAuth.KimiCoding
  ( kimiCodingOAuth
  , kimiCodingOAuthWith
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors (ProviderFailure (..), failWith)
import Baize.Json (JsonObject, jsonLookup)
import Baize.OAuth.DeviceCode
import Baize.OAuth.Runtime
import Baize.OAuth.TrustedUrl (trustedHttpUrlValue)
import Baize.Options (ProviderHeaders (..))
import Baize.Validation.JsText (jsonStringify)
import Control.Applicative ((<|>))
import Control.Exception (SomeException, throwIO, toException, try)
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

clientId :: Text
clientId = "17e5f671-d194-4dfb-9706-5516cb48c098"

defaultOauthHost :: Text
defaultOauthHost = "https://auth.kimi.com"

deviceCodeTimeoutSeconds :: Double
deviceCodeTimeoutSeconds = 15 * 60

defaultPollIntervalSeconds :: Double
defaultPollIntervalSeconds = 5

requestTimeoutMs :: Int
requestTimeoutMs = 30 * 1000

refreshMaxRetries :: Int
refreshMaxRetries = 3

-- | Kimi Code（订阅）的 OAuth 认证。
kimiCodingOAuth :: OAuthAuth
kimiCodingOAuth = kimiCodingOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Kimi Code OAuth 认证。
kimiCodingOAuthWith :: OAuthRuntime -> OAuthAuth
kimiCodingOAuthWith runtime =
  OAuthAuth
    { oauthName = "Kimi Code (subscription)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Just "Sign in with Kimi Code"
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> loginKimiCoding runtime interaction
    , oauthRefresh = \credential signal -> do
        host <- oauthHost runtime
        refreshToken runtime host (oaRefresh credential) signal
    , oauthToAuth = \credential ->
        pure emptyModelAuth {authHeaders = Just (ProviderHeaders [("Authorization", Just ("Bearer " <> oaAccess credential))])}
    }

oauthHost :: OAuthRuntime -> IO Text
oauthHost runtime = do
  primary <- runtimeEnvValue runtime "KIMI_CODE_OAUTH_HOST"
  secondary <- runtimeEnvValue runtime "KIMI_OAUTH_HOST"
  pure (T.dropWhileEnd (== '/') (fromMaybe defaultOauthHost (primary <|> secondary)))

formHeaders :: [(Text, Text)]
formHeaders = [("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json")]

postForm :: OAuthRuntime -> AbortSignal -> Text -> [(Text, Text)] -> IO OAuthResponse
postForm runtime signal url fields =
  withRequestTimeout requestTimeoutMs signal $ \requestSignal -> oauthPostForm runtime requestSignal url formHeaders fields

-- `JSON.stringify(json)`：不是对象时为 null。
stringifyObject :: Maybe JsonObject -> Text
stringifyObject = maybe "null" (jsonStringify . A.Object)

statusSuffix :: Text -> Text
statusSuffix text = if T.null text then "" else ": " <> text

data DeviceAuthorization = DeviceAuthorization
  { deviceCode :: Text
  , userCode :: Text
  , verificationUriComplete :: Text
  , intervalSeconds :: Double
  , expiresInSeconds :: Double
  }

startDeviceAuthorization :: OAuthRuntime -> Text -> AbortSignal -> IO DeviceAuthorization
startDeviceAuthorization runtime host signal = do
  response <- postForm runtime signal (host <> "/api/oauth/device_authorization") [("client_id", clientId)]
  unless (responseOk response) $
    failWith ("Kimi Code device authorization failed with status " <> T.pack (show (oauthStatus response)) <> statusSuffix (responseText response))
  let json = responseJsonObject response
      field name = json >>= stringField name
      uri name = json >>= trustedHttpUrlValue . jsonLookup name
  case (field "device_code", field "user_code", uri "verification_uri", uri "verification_uri_complete") of
    (Just code, Just user, Just _, Just complete) ->
      pure
        DeviceAuthorization
          { deviceCode = code
          , userCode = user
          , verificationUriComplete = complete
          , intervalSeconds = fromMaybe defaultPollIntervalSeconds (json >>= positiveNumberField "interval")
          , expiresInSeconds = fromMaybe deviceCodeTimeoutSeconds (json >>= positiveNumberField "expires_in")
          }
    _ -> failWith ("Invalid Kimi Code device authorization response: " <> stringifyObject json)

data TokenResponse = TokenResponse Text Text Int

parseTokenResponse :: OAuthRuntime -> Maybe JsonObject -> Text -> IO (Either Text TokenResponse)
parseTokenResponse runtime json operation = do
  now <- runtimeNow runtime
  pure $ case (json >>= nonEmptyStringField "access_token", json >>= nonEmptyStringField "refresh_token", json >>= positiveNumberField "expires_in") of
    (Just access, Just refresh, Just expiresIn) -> Right (TokenResponse access refresh (now + floor (expiresIn * 1000)))
    _ -> Left ("Kimi Code token " <> operation <> " response missing fields: " <> stringifyObject json)

pollForToken :: OAuthRuntime -> Text -> DeviceAuthorization -> AbortSignal -> IO TokenResponse
pollForToken runtime host device signal =
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = Just (intervalSeconds device)
      , pollExpiresInSeconds = Just (expiresInSeconds device)
      , pollWaitBeforeFirst = True
      , pollSignal = signal
      , pollOnce = do
          response <-
            postForm
              runtime
              signal
              (host <> "/api/oauth/token")
              [ ("client_id", clientId)
              , ("device_code", deviceCode device)
              , ("grant_type", "urn:ietf:params:oauth:grant-type:device_code")
              ]
          let status = oauthStatus response
              json = responseJsonObject response
          if status >= 500
            then pure (PollFailed ("Kimi Code device token request failed with status " <> T.pack (show status) <> statusSuffix (responseText response)))
            else
              if responseOk response && isJust (json >>= stringField "access_token")
                then either PollFailed PollComplete <$> parseTokenResponse runtime json "poll"
                else
                  let description = maybe "" (": " <>) (json >>= stringField "error_description")
                      errorField = json >>= jsonLookup "error"
                   in pure $ case errorField of
                        Just (A.String "authorization_pending") -> PollPending
                        Just (A.String "slow_down") -> PollSlowDown (json >>= positiveNumberField "interval")
                        Just (A.String "expired_token") -> PollFailed "Kimi Code device authorization expired. Please restart login."
                        Just (A.String "access_denied") -> PollFailed "Kimi Code login was denied."
                        Just (A.String err) ->
                          PollFailed ("Kimi Code device token request failed (status " <> T.pack (show status) <> "): " <> err <> description)
                        _ -> PollFailed ("Kimi Code device token request failed (status " <> T.pack (show status) <> ")")
      }

refreshToken :: OAuthRuntime -> Text -> Text -> AbortSignal -> IO OAuthCredential
refreshToken runtime host refresh signal = go 0 Nothing
  where
    go attempt lastError
      | attempt > refreshMaxRetries = maybe (failWith "Kimi Code token refresh failed") throwIO lastError
      | otherwise = do
          when (attempt > 0) (runtimeSleep runtime signal (1000 * 2 ^ (attempt - 1)))
          aborted <- isAborted signal
          when aborted (failWith "Kimi Code token refresh aborted")
          try @SomeException
            (postForm runtime signal (host <> "/api/oauth/token") [("client_id", clientId), ("grant_type", "refresh_token"), ("refresh_token", refresh)])
            >>= \case
              Left e -> go (attempt + 1) (Just e)
              Right response -> handleResponse attempt response
    handleResponse attempt response = do
      let status = oauthStatus response
          json = responseJsonObject response
      if
        | responseOk response -> parseTokenResponse runtime json "refresh" >>= either failWith (pure . toCredential)
        -- 未授权：存储的凭据已经失效；集合会清除它并提示重新登录。
        | status == 401 || status == 403 || (json >>= stringField "error") == Just "invalid_grant" ->
            let description = maybe "" (": " <>) (json >>= stringField "error_description")
             in failWith ("Kimi Code token refresh unauthorized (status " <> T.pack (show status) <> ")" <> description)
        | (status == 429 || status >= 500) && attempt < refreshMaxRetries ->
            go (attempt + 1) (Just (toException (ProviderFailure ("Kimi Code token refresh failed with status " <> T.pack (show status)))))
        | otherwise ->
            failWith ("Kimi Code token refresh failed with status " <> T.pack (show status) <> ": " <> stringifyObject json)

loginKimiCoding :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginKimiCoding runtime interaction = do
  host <- oauthHost runtime
  device <- startDeviceAuthorization runtime host (providerSignal interaction)
  providerNotify
    interaction
    AuthDeviceCode
      { deviceUserCode = userCode device
      , deviceVerificationUri = verificationUriComplete device
      , deviceOpenBrowserOnConfirm = Nothing
      , deviceCopyCodeOnConfirm = Nothing
      , deviceIntervalSeconds = Just (floor (intervalSeconds device))
      , deviceExpiresInSeconds = Just (floor (expiresInSeconds device))
      }
  toCredential <$> pollForToken runtime host device (providerSignal interaction)

toCredential :: TokenResponse -> OAuthCredential
toCredential (TokenResponse access refresh expires) =
  OAuthCredential {oaAccess = access, oaRefresh = refresh, oaExpires = expires, oaExtra = mempty}
