-- Radius 网关的 OAuth 登录，对应上游 auth/oauth/radius.ts。
--
-- Radius 是 pi-messages 网关。OAuth 客户端接口就在配置的网关上；只有交互式浏览器授权端点需要发现。
-- 模型目录的加载归 Radius 提供商负责。凭据的额外字段（oaExtra）：scope（令牌端点给出时）。
module Baize.OAuth.Radius
  ( RadiusOAuthOptions (..)
  , createRadiusOAuth
  , createRadiusOAuthWith
  ) where

import Baize.Abort (AbortSignal)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (jsonLookup, jsonValueObject, objectFromList)
import Baize.OAuth.CallbackServer
import Baize.OAuth.DeviceCode
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.TrustedUrl (trustedHttpUrl, trustedHttpUrlValue)
import Baize.OAuth.Url (Url (..), formEncode, parseUrl, urlHref, urlOrigin)
import Control.Exception
import Control.Monad (unless)
import qualified Data.Aeson as A
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T

-- | 网关的显示名与地址。
data RadiusOAuthOptions = RadiusOAuthOptions
  { radiusName :: !Text
  , radiusGateway :: !Text
  }

callbackHost :: Text
callbackHost = "127.0.0.1"

callbackPort :: Int
callbackPort = 1456

callbackPath :: Text
callbackPath = "/oauth/callback"

redirectUri :: Text
redirectUri = "http://" <> callbackHost <> ":" <> T.pack (show callbackPort) <> callbackPath

tokenExpirySkewMs :: Int
tokenExpirySkewMs = 60_000

oauthClientId :: Text
oauthClientId = "pi-gateway"

oauthScope :: Text
oauthScope = "gateway offline_access"

deviceCodeGrantType :: Text
deviceCodeGrantType = "urn:ietf:params:oauth:grant-type:device_code"

-- | 一个 Radius 网关的 OAuth 认证。
createRadiusOAuth :: RadiusOAuthOptions -> OAuthAuth
createRadiusOAuth = createRadiusOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Radius 网关 OAuth 认证。
createRadiusOAuthWith :: OAuthRuntime -> RadiusOAuthOptions -> OAuthAuth
createRadiusOAuthWith runtime options =
  OAuthAuth
    { oauthName = radiusName options
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> do
        method <-
          providerPrompt
            interaction
            ( AuthPrompt
                ( PromptSelect
                    ("Sign in to " <> radiusName options <> ":")
                    [ SelectOption "browser" "Sign in with browser (recommended)" Nothing
                    , SelectOption "device-code" "Sign in with device code (when signing in from another device)" Nothing
                    ]
                )
                Nothing
            )
        case method of
          "device-code" -> loginWithDeviceCode runtime gateway interaction
          "browser" -> do
            endpoint <- loadDiscovery runtime gateway (providerSignal interaction)
            loginWithBrowser runtime gateway endpoint interaction
          other -> failWith ("Unknown " <> radiusName options <> " sign-in method: " <> other)
    , oauthRefresh = \credential signal ->
        requestOAuthToken
          runtime
          gateway
          [("grant_type", "refresh_token"), ("client_id", oauthClientId), ("refresh_token", oaRefresh credential)]
          signal
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }
  where
    gateway = normalizeGatewayUrl (radiusGateway options)

-- 网关地址：没有协议时补 https://，去掉末尾的斜杠。对应上游 providers/radius-config.ts 的 normalizeRadiusGatewayUrl。
normalizeGatewayUrl :: Text -> Text
normalizeGatewayUrl value =
  let lower = T.map toLower value
      withScheme = if "http://" `T.isPrefixOf` lower || "https://" `T.isPrefixOf` lower then value else "https://" <> value
   in T.dropWhileEnd (== '/') withScheme

-- `new URL(path, gateway)`：以斜杠开头的路径相对网关的源解析。
gatewayEndpoint :: Text -> Text -> IO Text
gatewayEndpoint gateway path = case parseUrl gateway of
  Just url -> pure (urlOrigin url <> path)
  Nothing -> failWith "Invalid URL"

-- OAuth 端点返回的错误：OAuth 错误码与完整的消息。
data RadiusOAuthError = RadiusOAuthError
  { radiusOAuthError :: Maybe Text
  , radiusErrorMessage :: !Text
  }
  deriving (Show)

instance Exception RadiusOAuthError where
  displayException = T.unpack . radiusErrorMessage

readOAuthResponseError :: OAuthResponse -> Text -> RadiusOAuthError
readOAuthResponseError response message =
  let text = responseText response
      (oauthError, description)
        | T.null text = (Nothing, Nothing)
        | otherwise = case A.decodeStrict (oauthBody response) of
            Just value ->
              let object = jsonValueObject value
               in (object >>= stringField "error", object >>= stringField "error_description")
            Nothing -> (Nothing, Just text)
      status = oauthStatus response
      detail = case oauthError of
        Just err -> maybe err (\d -> err <> ": " <> d) description
        Nothing -> maybe (T.pack (show status)) id (presentText description)
   in RadiusOAuthError {radiusOAuthError = oauthError, radiusErrorMessage = message <> ": " <> detail}

loadDiscovery :: OAuthRuntime -> Text -> AbortSignal -> IO Text
loadDiscovery runtime gateway signal = do
  url <- gatewayEndpoint gateway "/v1/oauth"
  response <- oauthGet runtime signal url [("accept", "application/json")]
  unless (responseOk response) $
    failWith
      ("Could not load Radius OAuth config from " <> gateway <> ": " <> T.pack (show (oauthStatus response)) <> " " <> responseText response)
  json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
  maybe
    (failWith ("Invalid Radius OAuth config from " <> gateway))
    pure
    (jsonValueObject json >>= trustedHttpUrlValue . jsonLookup "authorizationEndpoint")

requestOAuthToken :: OAuthRuntime -> Text -> [(Text, Text)] -> AbortSignal -> IO OAuthCredential
requestOAuthToken runtime gateway body signal = do
  url <- gatewayEndpoint gateway "/v1/oauth/token"
  response <-
    cancelledOnAbort signal $
      oauthPostForm runtime signal url [("accept", "application/json"), ("content-type", "application/x-www-form-urlencoded")] body
  unless (responseOk response) (throwIO (readOAuthResponseError response "Radius OAuth token request failed"))
  json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
  let object = jsonValueObject json
  case (object >>= stringField "access_token", object >>= stringField "refresh_token", object >>= numberField "expires_in") of
    (Just access, Just refresh, Just expiresIn) -> do
      now <- runtimeNow runtime
      pure
        OAuthCredential
          { oaAccess = access
          , oaRefresh = refresh
          , oaExpires = now + floor (expiresIn * 1000) - tokenExpirySkewMs
          , oaExtra = objectFromList [("scope", A.String granted) | Just granted <- [object >>= stringField "scope"]]
          }
    _ -> failWith "Radius OAuth token response is missing required fields"

loginWithBrowser :: OAuthRuntime -> Text -> Text -> ProviderAuthInteraction -> IO OAuthCredential
loginWithBrowser runtime gateway authorizationEndpoint interaction = do
  pkce <- generatePkce
  state <- randomUuid
  let signal = providerSignal interaction
      query =
        formEncode
          [ ("response_type", "code")
          , ("client_id", oauthClientId)
          , ("redirect_uri", redirectUri)
          , ("scope", oauthScope)
          , ("code_challenge", pkceChallenge pkce)
          , ("code_challenge_method", "S256")
          , ("handoff", "url")
          , ("state", state)
          ]
  -- 端点在发现时已经是可信的 http(s) 地址；设置查询串会替换原有的查询串。
  authorizeUrl <- case parseUrl authorizationEndpoint of
    Just url -> pure (urlHref url {urlQuery = Just query})
    Nothing -> failWith "Invalid URL"
  callback <-
    startCallbackServer
      ( callbackServerOptions
          "Radius"
          callbackHost
          callbackPort
          callbackPath
          ( \code ->
              requestOAuthToken
                runtime
                gateway
                [ ("grant_type", "authorization_code")
                , ("client_id", oauthClientId)
                , ("redirect_uri", redirectUri)
                , ("code", code)
                , ("code_verifier", pkceVerifier pkce)
                ]
                signal
          )
      )
        { cbState = Just state
        , cbSignal = Just signal
        }
  providerNotify interaction (AuthProgress ("Listening for OAuth callback on " <> redirectUri))
  providerNotify interaction (AuthUrl authorizeUrl (Just "Continue in your browser."))
  ( callbackWait callback >>= \case
      Just credential -> pure credential
      Nothing -> failWith "OAuth callback did not complete."
    )
    `finally` callbackClose callback

data DeviceAuthorization = DeviceAuthorization
  { deviceCode :: Text
  , userCode :: Text
  , verificationUri :: Text
  , expiresIn :: Double
  , interval :: Maybe Double
  }

requestDeviceAuthorization :: OAuthRuntime -> Text -> AbortSignal -> IO DeviceAuthorization
requestDeviceAuthorization runtime gateway signal = do
  url <- gatewayEndpoint gateway "/v1/oauth/device"
  response <-
    cancelledOnAbort signal $
      oauthPostForm
        runtime
        signal
        url
        [("accept", "application/json"), ("content-type", "application/x-www-form-urlencoded")]
        [("client_id", oauthClientId), ("scope", oauthScope)]
  unless (responseOk response) (throwIO (readOAuthResponseError response "Radius OAuth device authorization failed"))
  json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
  let object = jsonValueObject json
  case ( object >>= nonEmptyStringField "device_code"
       , object >>= nonEmptyStringField "user_code"
       , object >>= nonEmptyStringField "verification_uri"
       , object >>= numberField "expires_in"
       ) of
    (Just code, Just user, Just uri, Just expires) | expires /= 0 && not (isNaN expires) -> do
      trusted <- maybe (failWith "Untrusted verification_uri in Radius OAuth device authorization response") pure (trustedHttpUrl uri)
      pure
        DeviceAuthorization
          { deviceCode = code
          , userCode = user
          , verificationUri = trusted
          , expiresIn = expires
          , interval = object >>= numberField "interval"
          }
    _ -> failWith "Radius OAuth device authorization response is missing required fields"

loginWithDeviceCode :: OAuthRuntime -> Text -> ProviderAuthInteraction -> IO OAuthCredential
loginWithDeviceCode runtime gateway interaction = do
  let signal = providerSignal interaction
  device <- requestDeviceAuthorization runtime gateway signal
  providerNotify
    interaction
    AuthDeviceCode
      { deviceUserCode = userCode device
      , deviceVerificationUri = verificationUri device
      , deviceOpenBrowserOnConfirm = Nothing
      , deviceCopyCodeOnConfirm = Nothing
      , deviceIntervalSeconds = floor <$> interval device
      , deviceExpiresInSeconds = Just (floor (expiresIn device))
      }
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = interval device
      , pollExpiresInSeconds = Just (expiresIn device)
      , pollWaitBeforeFirst = False
      , pollSignal = signal
      , pollOnce =
          try
            ( requestOAuthToken
                runtime
                gateway
                [("grant_type", deviceCodeGrantType), ("client_id", oauthClientId), ("device_code", deviceCode device)]
                signal
            )
            >>= \case
              Right credential -> pure (PollComplete credential)
              Left err -> case radiusOAuthError err of
                Just "authorization_pending" -> pure PollPending
                Just "slow_down" -> pure (PollSlowDown Nothing)
                Just "expired_token" -> pure (PollFailed "Device authorization expired.")
                Just "access_denied" -> pure (PollFailed "Device authorization was denied.")
                _ -> throwIO err
      }
