-- OpenAI Codex（ChatGPT OAuth）的登录，对应上游 auth/oauth/openai-codex.ts。
--
-- 两种方式：浏览器登录（回调端口 1455 与 Codex 命令行工具共用，被占用时只靠粘贴的重定向 URL）与设备码登录。
-- 凭据的额外字段（oaExtra）：accountId，取自访问令牌里的 ChatGPT 账户 id。
module Baize.OAuth.OpenAICodex
  ( openaiCodexOAuth
  , openaiCodexOAuthWith
  ) where

import Baize.Abort (AbortSignal)
import Baize.Auth.Types
import Baize.Errors (failWith, formatThrownValue)
import Baize.Json (JsonValue, jsonDouble, jsonLookup, jsonValueObject, objectFromList)
import Baize.OAuth.CallbackServer
import Baize.OAuth.DeviceCode
import Baize.OAuth.ManualInput
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.Url (formEncode)
import Baize.Validation.JsText (jsStringToNumber, jsonStringify)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless)
import qualified Data.Aeson as A
import qualified Data.ByteString.Base64 as B64
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

clientId :: Text
clientId = "app_EMoamEEZ73f0CkXaXp7hrann"

openaiAuthBase :: Text
openaiAuthBase = "https://auth.openai.com"

authorizeUrl :: Text
authorizeUrl = openaiAuthBase <> "/oauth/authorize"

tokenUrl :: Text
tokenUrl = openaiAuthBase <> "/oauth/token"

redirectUri :: Text
redirectUri = "http://localhost:1455/auth/callback"

deviceUserCodeUrl :: Text
deviceUserCodeUrl = openaiAuthBase <> "/api/accounts/deviceauth/usercode"

deviceTokenUrl :: Text
deviceTokenUrl = openaiAuthBase <> "/api/accounts/deviceauth/token"

codexVerificationUri :: Text
codexVerificationUri = openaiAuthBase <> "/codex/device"

deviceRedirectUri :: Text
deviceRedirectUri = openaiAuthBase <> "/deviceauth/callback"

deviceCodeTimeoutSeconds :: Double
deviceCodeTimeoutSeconds = 15 * 60

scope :: Text
scope = "openid profile email offline_access"

jwtClaimPath :: Text
jwtClaimPath = "https://api.openai.com/auth"

-- | ChatGPT Plus/Pro（Codex）的 OAuth 认证。
openaiCodexOAuth :: OAuthAuth
openaiCodexOAuth = openaiCodexOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Codex OAuth 认证。
openaiCodexOAuthWith :: OAuthRuntime -> OAuthAuth
openaiCodexOAuthWith runtime =
  OAuthAuth
    { oauthName = "OpenAI (ChatGPT Plus/Pro)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction options -> do
        method <-
          providerPrompt
            interaction
            ( AuthPrompt
                ( PromptSelect
                    "Select OpenAI Codex login method:"
                    [ SelectOption "browser" "Browser login (default)" Nothing
                    , SelectOption "device_code" "Device code login (headless)" Nothing
                    ]
                )
                Nothing
            )
        case method of
          "device_code" -> loginDeviceCode runtime interaction
          "browser" -> loginBrowser runtime interaction options
          other -> failWith ("Unknown OpenAI Codex login method: " <> other)
    , oauthRefresh = \credential signal -> refreshAccessToken runtime (oaRefresh credential) signal >>= credentialFromToken
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

-- 访问令牌、刷新令牌与过期时间（Unix 毫秒）。
data OAuthToken = OAuthToken Text Text Int

-- 宽松的标准 base64 解码，对应浏览器的 atob：缺少的填充补上。
decodeBase64Forgiving :: Text -> Maybe A.Value
decodeBase64Forgiving text =
  let stripped = T.dropWhileEnd (== '=') (T.filter (`notElem` [' ', '\t', '\n', '\f', '\r']) text)
      padded = stripped <> T.replicate ((4 - T.length stripped `mod` 4) `mod` 4) "="
   in either (const Nothing) Just (B64.decode (TE.encodeUtf8 padded)) >>= A.decodeStrict

decodeJwt :: Text -> Maybe A.Value
decodeJwt token = case T.splitOn "." token of
  [_, payload, _] -> decodeBase64Forgiving payload
  _ -> Nothing

accountIdOf :: Text -> Maybe Text
accountIdOf access =
  decodeJwt access >>= jsonValueObject >>= jsonLookup jwtClaimPath >>= jsonValueObject >>= nonEmptyStringField "chatgpt_account_id"

credentialFromToken :: OAuthToken -> IO OAuthCredential
credentialFromToken (OAuthToken access refresh expires) = case accountIdOf access of
  Nothing -> failWith "Failed to extract accountId from token"
  Just accountId ->
    pure OAuthCredential {oaAccess = access, oaRefresh = refresh, oaExpires = expires, oaExtra = objectFromList [("accountId", A.String accountId)]}

stringify :: Maybe JsonValue -> Text
stringify = maybe "null" jsonStringify

readTokenResponse :: OAuthRuntime -> OAuthResponse -> Text -> IO OAuthToken
readTokenResponse runtime response operation = do
  unless (responseOk response) $ do
    let text = responseText response
    failWith
      ( "OpenAI Codex token "
          <> operation
          <> " failed ("
          <> T.pack (show (oauthStatus response))
          <> "): "
          <> (if T.null text then oauthStatusText response else text)
      )
  json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
  let object = jsonValueObject json
  case (object >>= nonEmptyStringField "access_token", object >>= nonEmptyStringField "refresh_token", object >>= numberField "expires_in") of
    (Just access, Just refresh, Just expiresIn) -> do
      now <- runtimeNow runtime
      pure (OAuthToken access refresh (now + floor (expiresIn * 1000)))
    _ -> failWith ("OpenAI Codex token " <> operation <> " response missing fields: " <> stringify (Just json))

formHeaders :: [(Text, Text)]
formHeaders = [("Content-Type", "application/x-www-form-urlencoded")]

jsonHeaders :: [(Text, Text)]
jsonHeaders = [("Content-Type", "application/json")]

exchangeAuthorizationCode :: OAuthRuntime -> Text -> Text -> Text -> AbortSignal -> IO OAuthCredential
exchangeAuthorizationCode runtime code verifier redirect signal = do
  response <-
    cancelledOnAbort signal $
      oauthPostForm
        runtime
        signal
        tokenUrl
        formHeaders
        [ ("grant_type", "authorization_code")
        , ("client_id", clientId)
        , ("code", code)
        , ("code_verifier", verifier)
        , ("redirect_uri", redirect)
        ]
  readTokenResponse runtime response "exchange" >>= credentialFromToken

refreshAccessToken :: OAuthRuntime -> Text -> AbortSignal -> IO OAuthToken
refreshAccessToken runtime refresh signal = do
  response <-
    try @SomeException
      (oauthPostForm runtime signal tokenUrl formHeaders [("grant_type", "refresh_token"), ("refresh_token", refresh), ("client_id", clientId)])
      >>= either (\e -> failWith ("OpenAI Codex token refresh error: " <> formatThrownValue e)) pure
  readTokenResponse runtime response "refresh"

-- 设备授权 id、用户码与轮询间隔（秒）。
data DeviceAuthInfo = DeviceAuthInfo Text Text Double

startDeviceAuth :: OAuthRuntime -> AbortSignal -> IO DeviceAuthInfo
startDeviceAuth runtime signal = do
  response <- cancelledOnAbort signal (oauthPostJson runtime signal deviceUserCodeUrl jsonHeaders [("client_id", A.String clientId)])
  unless (responseOk response) $
    if oauthStatus response == 404
      then failWith "OpenAI Codex device code login is not enabled for this server. Use browser login or verify the server URL."
      else
        let body = responseText response
         in failWith
              ( "OpenAI Codex device code request failed with status "
                  <> T.pack (show (oauthStatus response))
                  <> (if T.null body then "" else ": " <> body)
              )
  json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
  let object = jsonValueObject json
      intervalSeconds = case object >>= jsonLookup "interval" of
        Just (A.String text) -> jsStringToNumber text
        Just value -> jsonDouble value
        Nothing -> Nothing
  case (object >>= nonEmptyStringField "device_auth_id", object >>= nonEmptyStringField "user_code", intervalSeconds) of
    (Just authId, Just userCode, Just interval)
      | not (isNaN interval || isInfinite interval) && interval >= 0 -> pure (DeviceAuthInfo authId userCode interval)
    _ -> failWith ("Invalid OpenAI Codex device code response: " <> stringify (Just json))

pollDeviceAuth :: OAuthRuntime -> DeviceAuthInfo -> AbortSignal -> IO (Text, Text)
pollDeviceAuth runtime (DeviceAuthInfo authId userCode interval) signal =
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = Just interval
      , pollExpiresInSeconds = Just deviceCodeTimeoutSeconds
      , pollWaitBeforeFirst = False
      , pollSignal = signal
      , pollOnce = do
          response <-
            cancelledOnAbort signal $
              oauthPostJson runtime signal deviceTokenUrl jsonHeaders [("device_auth_id", A.String authId), ("user_code", A.String userCode)]
          let status = oauthStatus response
              body = responseText response
          if
            | responseOk response -> do
                json <- either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))
                let object = jsonValueObject json
                pure $ case (object >>= nonEmptyStringField "authorization_code", object >>= nonEmptyStringField "code_verifier") of
                  (Just code, Just verifier) -> PollComplete (code, verifier)
                  _ -> PollFailed ("Invalid OpenAI Codex device auth token response: " <> stringify (Just json))
            | status == 403 || status == 404 -> pure PollPending
            | otherwise -> do
                let errorCode = do
                      object <- A.decodeStrict (oauthBody response) >>= jsonValueObject
                      case jsonLookup "error" object of
                        Just (A.String code) -> Just code
                        Just (A.Object nested) -> stringField "code" nested
                        _ -> Nothing
                pure $ case errorCode of
                  Just "deviceauth_authorization_pending" -> PollPending
                  Just "slow_down" -> PollSlowDown Nothing
                  _ ->
                    PollFailed
                      ( "OpenAI Codex device auth failed with status "
                          <> T.pack (show status)
                          <> (if T.null body then "" else ": " <> body)
                      )
      }

loginDeviceCode :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginDeviceCode runtime interaction = do
  let signal = providerSignal interaction
  device@(DeviceAuthInfo _ userCode interval) <- startDeviceAuth runtime signal
  providerNotify
    interaction
    AuthDeviceCode
      { deviceUserCode = userCode
      , deviceVerificationUri = codexVerificationUri
      , deviceOpenBrowserOnConfirm = Nothing
      , deviceCopyCodeOnConfirm = Nothing
      , deviceIntervalSeconds = Just (floor interval)
      , deviceExpiresInSeconds = Just (floor deviceCodeTimeoutSeconds)
      }
  (code, verifier) <- pollDeviceAuth runtime device signal
  exchangeAuthorizationCode runtime code verifier deviceRedirectUri signal

loginBrowser :: OAuthRuntime -> ProviderAuthInteraction -> LoginOptions -> IO OAuthCredential
loginBrowser runtime interaction options = do
  pkce <- generatePkce
  state <- randomHex 16
  host <- fromMaybe "127.0.0.1" <$> runtimeEnvValue runtime "PI_OAUTH_CALLBACK_HOST"
  let signal = providerSignal interaction
      url =
        authorizeUrl
          <> "?"
          <> formEncode
            [ ("response_type", "code")
            , ("client_id", clientId)
            , ("redirect_uri", redirectUri)
            , ("scope", scope)
            , ("code_challenge", pkceChallenge pkce)
            , ("code_challenge_method", "S256")
            , ("state", state)
            , ("id_token_add_organizations", "true")
            , ("codex_cli_simplified_flow", "true")
            , ("originator", fromMaybe "pi" (loginAgentName options))
            ]
  -- 端口 1455 与 Codex 命令行工具共用；被占用时改用粘贴的重定向 URL。
  callback <-
    either (const Nothing) Just
      <$> try @SomeException
        ( startCallbackServer
            (callbackServerOptions "OpenAI" host 1455 "/auth/callback" pure)
              { cbState = Just state
              , cbSignal = Just signal
              }
        )
  providerNotify interaction (AuthUrl url (Just "A browser window should open. Complete login to finish."))
  let run = do
        result <-
          waitForCallbackOrManualInput
            interaction
            callback
            "Complete login in your browser, or paste the authorization code / redirect URL here:"
            redirectUri
        code <- case result of
          FromCallback code -> pure (Just code)
          FromManual input -> do
            let parsed = parseAuthorizationInput input
            case presentText (inputState parsed) of
              Just parsedState | parsedState /= state -> failWith "State mismatch"
              _ -> pure ()
            pure (inputCode parsed)
        case presentText code of
          Nothing -> failWith "Missing authorization code"
          Just presentCode -> exchangeAuthorizationCode runtime presentCode (pkceVerifier pkce) redirectUri signal
  run `finally` mapM_ callbackClose callback
