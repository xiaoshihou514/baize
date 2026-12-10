-- OpenRouter 的 OAuth PKCE 登录，对应上游 auth/oauth/openrouter.ts。
--
-- OpenRouter 用授权码换的是一个永久、由用户管理的 API 密钥，而不是会过期的访问/刷新令牌对。回调由临时端口上
-- 一次性的回环服务器处理，并与手工输入竞速，远程或无界面的会话可以在浏览器连不到回环服务器时粘贴重定向 URL。
module Baize.OAuth.OpenRouter
  ( openRouterOAuth
  , openRouterOAuthWith
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (JsonObject, jsonLookup, jsonValueObject)
import Baize.OAuth.CallbackServer
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.Url (formDecode, formEncode, parseUrl, urlQueryParam)
import Control.Applicative ((<|>))
import Control.Exception
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

authorizeUrl :: Text
authorizeUrl = "https://openrouter.ai/auth"

tokenUrl :: Text
tokenUrl = "https://openrouter.ai/api/v1/auth/keys"

loginTimeoutMs :: Int
loginTimeoutMs = 5 * 60 * 1000

tokenExchangeTimeoutMs :: Int
tokenExchangeTimeoutMs = 30_000

-- JavaScript 的 Number.MAX_SAFE_INTEGER：永久密钥的"过期时间"。
maxSafeInteger :: Int
maxSafeInteger = 9007199254740991

-- | OpenRouter 的 OAuth 认证。
openRouterOAuth :: OAuthAuth
openRouterOAuth = openRouterOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 OpenRouter OAuth 认证。
openRouterOAuthWith :: OAuthRuntime -> OAuthAuth
openRouterOAuthWith runtime =
  OAuthAuth
    { oauthName = "OpenRouter OAuth"
    , oauthIsSubscription = False
    , oauthLoginLabel = Just "Sign in with OpenRouter"
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> loginOpenRouter runtime interaction
    , oauthRefresh = \credential _ -> pure credential
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

parseAuthorizationInput :: Text -> Maybe Text
parseAuthorizationInput input
  | T.null value = Nothing
  | Just url <- parseUrl value = urlQueryParam "code" url
  | "code=" `T.isInfixOf` value = lookup "code" (formDecode value)
  | otherwise = Just value
  where
    value = T.strip input

errorDetail :: JsonObject -> Maybe Text
errorDetail body =
  stringField "error_description" body
    <|> stringField "message" body
    <|> stringField "error" body
    <|> (jsonLookup "error" body >>= jsonValueObject >>= stringField "message")

exchangeAuthorizationCode :: OAuthRuntime -> Text -> Text -> AbortSignal -> IO OAuthCredential
exchangeAuthorizationCode runtime code verifier signal = do
  alreadyAborted <- isAborted signal
  when alreadyAborted loginCancelled
  let request = do
        response <-
          withRequestTimeout tokenExchangeTimeoutMs signal $ \requestSignal ->
            oauthPostJson
              runtime
              requestSignal
              tokenUrl
              [("accept", "application/json"), ("content-type", "application/json")]
              [("code", A.String code), ("code_verifier", A.String verifier), ("code_challenge_method", A.String "S256")]
        body <- case A.decodeStrict (oauthBody response) of
          Just value -> pure (fromMaybe mempty (jsonValueObject value))
          Nothing
            | responseOk response -> failWith "OpenRouter OAuth returned invalid JSON"
            | otherwise -> pure mempty
        pure (response, body)
  (response, body) <-
    request `catch` \(e :: SomeException) -> do
      aborted <- isAborted signal
      if
        | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
        | aborted -> loginCancelled
        | isJust (fromException e :: Maybe TimedOut) -> failWith "OpenRouter OAuth token exchange timed out"
        | otherwise -> throwIO e
  unless (responseOk response) $
    failWith
      ( "OpenRouter OAuth key exchange failed (HTTP "
          <> T.pack (show (oauthStatus response))
          <> ")"
          <> maybe "" (": " <>) (errorDetail body)
      )
  case nonEmptyStringField "key" body of
    Nothing -> failWith "OpenRouter OAuth response carries no \"key\""
    Just key -> pure OAuthCredential {oaAccess = key, oaRefresh = "", oaExpires = maxSafeInteger, oaExtra = mempty}

loginOpenRouter :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginOpenRouter runtime interaction = do
  pkce <- generatePkce
  host <- fromMaybe "127.0.0.1" <$> runtimeEnvValue runtime "PI_OAUTH_CALLBACK_HOST"
  pathId <- randomUuid
  let signal = providerSignal interaction
      exchange code = exchangeAuthorizationCode runtime code (pkceVerifier pkce) signal
  -- OpenRouter 不发 state；随机的路径让无关的请求完成不了登录。
  callback <-
    startCallbackServer
      (callbackServerOptions "OpenRouter" host 0 ("/oauth/callback/" <> pathId) exchange)
        { cbSignal = Just signal
        , cbTimeoutMs = Just loginTimeoutMs
        }
  let redirect = callbackRedirectUri callback
      run = do
        let url =
              authorizeUrl
                <> "?"
                <> formEncode
                  [ ("callback_url", redirect)
                  , ("code_challenge", pkceChallenge pkce)
                  , ("code_challenge_method", "S256")
                  ]
        providerNotify interaction (AuthProgress ("Listening for OpenRouter OAuth callback on " <> redirect))
        providerNotify
          interaction
          (AuthUrl url (Just "Complete sign-in in your browser. If the browser is on another machine, paste the final redirect URL here."))
        result <-
          waitForCallbackOrManualInput
            interaction
            (Just callback)
            "Complete sign-in in your browser, or paste the authorization code / redirect URL here:"
            redirect
        case result of
          FromCallback credential -> pure credential
          FromManual input -> case presentText (parseAuthorizationInput input) of
            Nothing -> failWith "Missing authorization code"
            Just code -> do
              providerNotify interaction (AuthProgress "Exchanging authorization code for an API key...")
              exchange code
  run `finally` callbackClose callback
