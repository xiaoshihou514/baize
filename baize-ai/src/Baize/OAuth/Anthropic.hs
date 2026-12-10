-- Anthropic（Claude Pro/Max）的 OAuth 登录，对应上游 auth/oauth/anthropic.ts。
--
-- 两种登录方式：浏览器登录用本地回调服务器（优先固定端口，绑定失败时改用空闲端口，再不行就只靠
-- 手工粘贴重定向 URL）；复制授权码登录用 Anthropic 自己的回调页面，用户把页面上的 "code#state" 粘贴回来。
module Baize.OAuth.Anthropic
  ( anthropicOAuth
  , anthropicOAuthWith
  ) where

import Baize.Abort (AbortSignal)
import Baize.Auth.Types
import Baize.Errors (failWith, formatThrownValue)
import Baize.Json (JsonValue)
import Baize.OAuth.CallbackServer
import Baize.OAuth.ManualInput
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.Url (formEncode)
import Control.Exception (SomeException, finally, try)
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T

-- 上游以 base64 存放这个 id，这里直接写出解码后的值。
clientId :: Text
clientId = "9d1c250a-e61b-44d9-88ed-5944d1962f5e"

authorizeUrl :: Text
authorizeUrl = "https://claude.ai/oauth/authorize"

tokenUrl :: Text
tokenUrl = "https://platform.claude.com/v1/oauth/token"

-- 优先用这个端口，便于转发进容器或经 SSH 转发。Anthropic 接受任何回环端口，
-- 所以绑定失败时改用空闲端口（上游 #10571）。
callbackPort :: Int
callbackPort = 53692

callbackPath :: Text
callbackPath = "/callback"

redirectUri :: Text
redirectUri = "http://localhost:" <> T.pack (show callbackPort) <> callbackPath

copyCodeRedirectUri :: Text
copyCodeRedirectUri = "https://platform.claude.com/oauth/code/callback"

scopes :: Text
scopes = "org:create_api_key user:profile user:inference user:sessions:claude_code user:mcp_servers user:file_upload"

-- | Anthropic（Claude Pro/Max）的 OAuth 认证。
anthropicOAuth :: OAuthAuth
anthropicOAuth = anthropicOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 Anthropic OAuth 认证。
anthropicOAuthWith :: OAuthRuntime -> OAuthAuth
anthropicOAuthWith runtime =
  OAuthAuth
    { oauthName = "Anthropic (Claude Pro/Max)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> do
        method <-
          providerPrompt
            interaction
            ( AuthPrompt
                ( PromptSelect
                    "Select Anthropic login method:"
                    [ SelectOption "browser" "Browser login (default)" Nothing
                    , SelectOption "copy_code" "Copy code login (headless)" Nothing
                    ]
                )
                Nothing
            )
        case method of
          "copy_code" -> loginCopyCode runtime interaction
          "browser" -> loginBrowser runtime interaction
          other -> failWith ("Unknown Anthropic login method: " <> other)
    , oauthRefresh = \credential signal -> refreshToken runtime (oaRefresh credential) signal
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

authorizationUrl :: Text -> Pkce -> Text
authorizationUrl redirect pkce =
  authorizeUrl
    <> "?"
    <> formEncode
      [ ("code", "true")
      , ("client_id", clientId)
      , ("response_type", "code")
      , ("redirect_uri", redirect)
      , ("scope", scopes)
      , ("code_challenge", pkceChallenge pkce)
      , ("code_challenge_method", "S256")
      , ("state", pkceVerifier pkce)
      ]

loginBrowser :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginBrowser runtime interaction = do
  pkce <- generatePkce
  host <- maybe "127.0.0.1" id <$> runtimeEnvValue runtime "PI_OAUTH_CALLBACK_HOST"
  let verifier = pkceVerifier pkce
      start port =
        try @SomeException . startCallbackServer $
          (callbackServerOptions "Anthropic" host port callbackPath pure)
            { cbRedirectHost = Just "localhost"
            , cbState = Just verifier
            , cbSignal = Just (providerSignal interaction)
            }
  -- 没有回调服务器时，登录靠粘贴的重定向 URL 继续。
  callback <-
    start callbackPort >>= \case
      Right server -> pure (Just server)
      Left _ -> either (const Nothing) Just <$> start 0
  let redirect = maybe redirectUri callbackRedirectUri callback
      run = do
        providerNotify
          interaction
          (AuthUrl (authorizationUrl redirect pkce) (Just "Complete login in your browser. If the browser is on another machine, paste the final redirect URL here."))
        result <-
          waitForCallbackOrManualInput
            interaction
            callback
            "Complete login in your browser, or paste the authorization code / redirect URL here:"
            redirect
        (code, state) <- case result of
          FromCallback code -> pure (Just code, verifier)
          FromManual input -> do
            let parsed = parseAuthorizationInput input
            case presentText (inputState parsed) of
              Just state | state /= verifier -> failWith "OAuth state mismatch"
              _ -> pure ()
            pure (inputCode parsed, maybe verifier id (inputState parsed))
        case presentText code of
          Nothing -> failWith "Missing authorization code"
          Just presentCode -> do
            providerNotify interaction (AuthProgress "Exchanging authorization code for tokens...")
            exchangeAuthorizationCode runtime presentCode state verifier redirect (providerSignal interaction)
  run `finally` mapM_ callbackClose callback

loginCopyCode :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginCopyCode runtime interaction = do
  pkce <- generatePkce
  let verifier = pkceVerifier pkce
  providerNotify
    interaction
    (AuthUrl (authorizationUrl copyCodeRedirectUri pkce) (Just "Complete login in your browser, then copy the code Anthropic shows and paste it here."))
  input <-
    providerPrompt
      interaction
      (AuthPrompt (PromptManualCode "Paste the code Anthropic shows after you sign in:" (Just "code#state")) (Just (providerSignal interaction)))
  let parsed = parseAuthorizationInput input
  case presentText (inputState parsed) of
    Just state | state /= verifier -> failWith "OAuth state mismatch"
    _ -> pure ()
  case presentText (inputCode parsed) of
    Nothing -> failWith "Missing authorization code"
    Just code -> do
      providerNotify interaction (AuthProgress "Exchanging authorization code for tokens...")
      exchangeAuthorizationCode runtime code (maybe verifier id (inputState parsed)) verifier copyCodeRedirectUri (providerSignal interaction)

-- 以 JSON 发出请求，30 秒超时。非 2xx 时以带状态、地址与响应体的消息失败。
postJson :: OAuthRuntime -> Text -> [(Text, JsonValue)] -> AbortSignal -> IO OAuthResponse
postJson runtime url body signal = do
  response <-
    withRequestTimeout 30_000 signal $ \requestSignal ->
      oauthPostJson runtime requestSignal url [("Content-Type", "application/json"), ("Accept", "application/json")] body
  if responseOk response
    then pure response
    else
      failWith
        ( "HTTP request failed. status="
            <> T.pack (show (oauthStatus response))
            <> "; url="
            <> url
            <> "; body="
            <> responseText response
        )

-- 上游 formatErrorDetails 的近似：错误名与消息。Haskell 的异常没有调用栈与 errno，不附带。
formatErrorDetails :: SomeException -> Text
formatErrorDetails e = "Error: " <> formatThrownValue e

-- 令牌端点的响应：access_token、refresh_token 与 expires_in。字段缺失按无效 JSON 处理。
parseTokenResponse :: OAuthResponse -> Either Text (Text, Text, Double)
parseTokenResponse response = case A.eitherDecodeStrict (oauthBody response) of
  Left err -> Left ("SyntaxError: " <> T.pack err)
  Right value -> case value of
    A.Object object
      | Just access <- stringField "access_token" object
      , Just refresh <- stringField "refresh_token" object
      , Just expiresIn <- numberField "expires_in" object ->
          Right (access, refresh, expiresIn)
    _ -> Left "TypeError: token response is missing access_token, refresh_token or expires_in"

credentialFromToken :: OAuthRuntime -> (Text, Text, Double) -> IO OAuthCredential
credentialFromToken runtime (access, refresh, expiresIn) = do
  now <- runtimeNow runtime
  pure
    OAuthCredential
      { oaRefresh = refresh
      , oaAccess = access
      , oaExpires = now + floor (expiresIn * 1000) - 5 * 60 * 1000
      , oaExtra = mempty
      }

exchangeAuthorizationCode :: OAuthRuntime -> Text -> Text -> Text -> Text -> AbortSignal -> IO OAuthCredential
exchangeAuthorizationCode runtime code state verifier redirect signal = do
  response <-
    try @SomeException
      ( postJson
          runtime
          tokenUrl
          [ ("grant_type", A.String "authorization_code")
          , ("client_id", A.String clientId)
          , ("code", A.String code)
          , ("state", A.String state)
          , ("redirect_uri", A.String redirect)
          , ("code_verifier", A.String verifier)
          ]
          signal
      )
      >>= either
        ( \e ->
            failWith
              ( "Token exchange request failed. url="
                  <> tokenUrl
                  <> "; redirect_uri="
                  <> redirect
                  <> "; response_type=authorization_code; details="
                  <> formatErrorDetails e
              )
        )
        pure
  case parseTokenResponse response of
    Right token -> credentialFromToken runtime token
    Left details ->
      failWith ("Token exchange returned invalid JSON. url=" <> tokenUrl <> "; body=" <> responseText response <> "; details=" <> details)

refreshToken :: OAuthRuntime -> Text -> AbortSignal -> IO OAuthCredential
refreshToken runtime refresh signal = do
  response <-
    try @SomeException
      ( postJson
          runtime
          tokenUrl
          [ ("grant_type", A.String "refresh_token")
          , ("client_id", A.String clientId)
          , ("refresh_token", A.String refresh)
          ]
          signal
      )
      >>= either
        (\e -> failWith ("Anthropic token refresh request failed. url=" <> tokenUrl <> "; details=" <> formatErrorDetails e))
        pure
  case parseTokenResponse response of
    Right token -> credentialFromToken runtime token
    Left details ->
      failWith ("Anthropic token refresh returned invalid JSON. url=" <> tokenUrl <> "; body=" <> responseText response <> "; details=" <> details)
