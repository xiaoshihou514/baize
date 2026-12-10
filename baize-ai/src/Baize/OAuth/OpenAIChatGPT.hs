-- 经「用 ChatGPT 登录」共享 OpenAI Responses API 的令牌，对应上游 auth/oauth/openai-chatgpt.ts。
--
-- 这是不带客户端密钥的公开客户端流程，得到的用户访问令牌直接发给 api.openai.com。每次登录都注册一个
-- 新客户端，OpenAI 在回调里返回签发的客户端 id。凭据的额外字段（oaExtra）：clientId、scopes。
module Baize.OAuth.OpenAIChatGPT
  ( openaiChatGPTOAuth
  , openaiChatGPTOAuthWith
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Json (JsonObject, objectFromList)
import Baize.OAuth.Loopback
import Baize.OAuth.Page (oauthErrorHtml, oauthSuccessHtml)
import Baize.OAuth.Pkce
import Baize.OAuth.Runtime
import Baize.OAuth.Url
import Control.Concurrent.Async (race)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (unless, void, when)
import qualified Data.Aeson as A
import Data.Char (isHexDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Error (isAlreadyInUseError)

-- 每次登录都以这个 id 注册新客户端；OpenAI 在回调里返回签发的客户端 id。
dynamicClientId :: Text
dynamicClientId = "dynamic_agent_client"

agentNameHint :: Text
agentNameHint = "Pi"

authorizeUrl :: Text
authorizeUrl = "https://auth.openai.com/api/accounts/authorize"

tokenUrl :: Text
tokenUrl = "https://auth.openai.com/api/accounts/oauth/token"

resource :: Text
resource = "https://api.openai.com/v1"

callbackPort :: Int
callbackPort = 1455

callbackPath :: Text
callbackPath = "/auth/callback"

redirectUri :: Text
redirectUri = "http://127.0.0.1:" <> T.pack (show callbackPort) <> callbackPath

directTokenScope :: Text
directTokenScope = "chatgpt.tokens.use.direct"

scope :: Text
scope = "openid profile email offline_access resource.invoke " <> directTokenScope

-- 比真正的过期时间提前这么久刷新，免得请求开始时令牌即将过期。
expiryMarginMs :: Int
expiryMarginMs = 3 * 60 * 1000

-- | ChatGPT（订阅）的 OAuth 认证。
openaiChatGPTOAuth :: OAuthAuth
openaiChatGPTOAuth = openaiChatGPTOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 ChatGPT OAuth 认证。
openaiChatGPTOAuthWith :: OAuthRuntime -> OAuthAuth
openaiChatGPTOAuthWith runtime =
  OAuthAuth
    { oauthName = "OpenAI (ChatGPT subscription)"
    , oauthIsSubscription = True
    , oauthLoginLabel = Just "Sign in with ChatGPT"
    , oauthSignedInLabel = Nothing
    , oauthLogin = loginOpenAIChatGPT runtime
    , oauthRefresh = refreshAccessToken runtime
    , oauthToAuth = \credential -> pure emptyModelAuth {authApiKey = Just (oaAccess credential)}
    }

-- 授权的结果：授权码与签发的客户端 id。
data AuthorizationResult = AuthorizationResult Text Text

authorizationResultFromCallback :: [(Text, Text)] -> Text -> Either Text AuthorizationResult
authorizationResultFromCallback params expectedState = do
  code <- maybe (Left "Missing authorization code") Right (presentText (lookup "code" params))
  state <- maybe (Left "Missing OAuth state") Right (presentText (lookup "state" params))
  when (state /= expectedState) (Left "OAuth state mismatch")
  issued <-
    maybe
      (Left "OpenAI OAuth registration callback did not contain an issued client ID")
      Right
      (presentText (T.strip <$> lookup "client_id" params))
  pure (AuthorizationResult code issued)

authorizationResultFromManualInput :: Text -> Text -> Either Text AuthorizationResult
authorizationResultFromManualInput input expectedState = do
  url <- maybe (Left "Paste the full callback URL from the browser") Right (parseUrl (T.strip input))
  expected <- maybe (Left "Invalid redirect URI") Right (parseUrl redirectUri)
  when (urlOrigin url /= urlOrigin expected || urlPath url /= urlPath expected) $
    Left ("The pasted callback URL must start with " <> redirectUri)
  case presentText (urlQueryParam "error" url) of
    Just err -> Left ("ChatGPT authorization failed: " <> err)
    Nothing -> authorizationResultFromCallback (urlSearchParams url) expectedState

htmlPage :: Int -> Text -> LoopbackPage
htmlPage status body = LoopbackPage {pageStatus = status, pageHeaders = [("Content-Type", "text/html; charset=utf-8")], pageBody = body}

-- 这个流程自己的回调服务器：每个请求都回一个页面；第一个成功或带错误的回调决定结果。
startChatGPTCallbackServer :: Text -> Text -> IO (LoopbackServer, TMVar (Either Text AuthorizationResult))
startChatGPTCallbackServer host expectedState = do
  result <- newEmptyTMVarIO
  let settle value = atomically (void (tryPutTMVar result value))
      respondTo request respond
        | loopbackPath request /= callbackPath = respond (htmlPage 404 (oauthErrorHtml "Callback route not found." Nothing))
        | Just err <- presentText (lookup "error" (loopbackQuery request)) = do
            respond (htmlPage 400 (oauthErrorHtml "ChatGPT was not connected." (Just ("Error: " <> err))))
            settle (Left ("ChatGPT authorization failed: " <> err))
        | otherwise = case authorizationResultFromCallback (loopbackQuery request) expectedState of
            Left message -> respond (htmlPage 400 (oauthErrorHtml message Nothing))
            Right authorization -> do
              respond (htmlPage 200 (oauthSuccessHtml "ChatGPT authentication completed. You can close this window."))
              settle (Right authorization)
  server <- listenLoopback host callbackPort respondTo
  pure (server, result)

requestToken :: OAuthRuntime -> [(Text, Text)] -> AbortSignal -> IO JsonObject
requestToken runtime body signal = do
  response <-
    oauthPostForm runtime signal tokenUrl [("accept", "application/json"), ("content-type", "application/x-www-form-urlencoded")] body
  unless (responseOk response) $ do
    let text = responseText response
    failWith
      ( "OpenAI OAuth token request failed ("
          <> T.pack (show (oauthStatus response))
          <> "): "
          <> (if T.null text then oauthStatusText response else text)
      )
  case A.eitherDecodeStrict (oauthBody response) of
    Left err -> failWith (T.pack err)
    Right (A.Object object) -> pure object
    Right _ -> failWith "OpenAI OAuth token response must be an object"

requireTokenString :: JsonObject -> Text -> IO Text
requireTokenString token field = case stringField field token of
  Just value | not (T.null (T.strip value)) -> pure value
  _ -> failWith ("OpenAI OAuth token response has invalid " <> field)

credentialFromTokenResponse :: OAuthRuntime -> JsonObject -> Text -> IO OAuthCredential
credentialFromTokenResponse runtime token issuedClientId = do
  access <- requireTokenString token "access_token"
  refresh <- requireTokenString token "refresh_token"
  grantedScope <- requireTokenString token "scope"
  expiresIn <- maybe (failWith "OpenAI OAuth token response has invalid expires_in") pure (positiveNumberField "expires_in" token)
  let scopes = T.words grantedScope
  unless (directTokenScope `elem` scopes) (failWith ("OpenAI OAuth grant did not include " <> directTokenScope))
  now <- runtimeNow runtime
  pure
    OAuthCredential
      { oaAccess = access
      , oaRefresh = refresh
      , oaExpires = now + floor (expiresIn * 1000) - expiryMarginMs
      , oaExtra = objectFromList [("clientId", A.String issuedClientId), ("scopes", A.toJSON scopes)]
      }

exchangeAuthorizationCode :: OAuthRuntime -> Text -> Text -> Text -> AbortSignal -> IO OAuthCredential
exchangeAuthorizationCode runtime code verifier issuedClientId signal = do
  token <-
    requestToken
      runtime
      [ ("grant_type", "authorization_code")
      , ("client_id", issuedClientId)
      , ("code", code)
      , ("code_verifier", verifier)
      , ("redirect_uri", redirectUri)
      , ("resource", resource)
      ]
      signal
  -- pi 不用 ID 令牌识别用户或读取资料；保留存在性检查，作为令牌响应约定的一部分。
  case stringField "id_token" token of
    Just idToken | not (T.null (T.strip idToken)) -> pure ()
    _ -> failWith "OpenAI OAuth token response did not contain an ID token"
  credentialFromTokenResponse runtime token issuedClientId

refreshAccessToken :: OAuthRuntime -> OAuthCredential -> AbortSignal -> IO OAuthCredential
refreshAccessToken runtime credential signal = do
  issuedClientId <- case stringField "clientId" (oaExtra credential) of
    Just value | not (T.null (T.strip value)) -> pure value
    _ -> failWith "Stored OpenAI OAuth credential does not contain an issued client ID; reconnect ChatGPT"
  token <-
    requestToken
      runtime
      [ ("grant_type", "refresh_token")
      , ("client_id", issuedClientId)
      , ("refresh_token", oaRefresh credential)
      , ("resource", resource)
      ]
      signal
  credentialFromTokenResponse runtime token issuedClientId

-- OpenAI 以稳定的 URI（如 `urn:uuid:<uuid>`）标识每个安装（"代理宿主"）。
agentHostId :: Maybe Text -> Either Text Text
agentHostId = \case
  Just deviceId | isUuid deviceId -> Right ("urn:uuid:" <> T.toLower deviceId)
  _ -> Left "Sign in with ChatGPT requires a device ID (UUID) for this installation"
  where
    isUuid value =
      map T.length (T.splitOn "-" value) == [8, 4, 4, 4, 12] && T.all (\c -> c == '-' || isHexDigit c) value

loginOpenAIChatGPT :: OAuthRuntime -> ProviderAuthInteraction -> LoginOptions -> IO OAuthCredential
loginOpenAIChatGPT runtime interaction options = do
  deviceId <- sequence (loginDeviceId options)
  hostId <- either failWith pure (agentHostId deviceId)
  pkce <- generatePkce
  state <- randomToken 32
  nonce <- randomToken 32
  host <- fromMaybe "127.0.0.1" <$> runtimeEnvValue runtime "PI_OAUTH_CALLBACK_HOST"
  -- 没有这个服务器，浏览器的回调会落到占着端口的别的程序（另一个未完成的登录或 Codex 命令行工具），
  -- 它会以 state 不匹配拒绝。改为明确地失败。
  (server, callbackResult) <-
    startChatGPTCallbackServer host state `catch` \(e :: IOException) ->
      if isAlreadyInUseError e
        then
          failWith
            ( "Port "
                <> T.pack (show callbackPort)
                <> " is in use, probably by an unfinished login in another pi session or by the Codex CLI. Cancel that login and try again."
            )
        else throwIO e
  let signal = providerSignal interaction
      query =
        formEncode
          [ ("client_id", dynamicClientId)
          , ("agent_name_hint", fromMaybe agentNameHint (loginAgentName options))
          , ("ext_agent_host_id", hostId)
          , ("response_type", "code")
          , ("redirect_uri", redirectUri)
          , ("resource", resource)
          , ("scope", scope)
          , ("state", state)
          , ("code_challenge", pkceChallenge pkce)
          , ("code_challenge_method", "S256")
          , ("nonce", nonce)
          ]
  providerNotify
    interaction
    (AuthUrl (authorizeUrl <> "?" <> query) (Just "Complete sign-in in your browser. If the callback does not complete, paste the final redirect URL here."))
  manualAbort <- newAbortController
  let manualCode = withAnyOfSignals [controllerSignal manualAbort, signal] $ \promptSignal -> do
        input <-
          providerPrompt
            interaction
            (AuthPrompt (PromptManualCode "Complete login in your browser, or paste the final redirect URL here:" (Just redirectUri)) (Just promptSignal))
        either failWith pure (authorizationResultFromManualInput input state)
      fromCallback = atomically (readTMVar callbackResult) >>= either failWith pure
      -- 提示不理会取消信号时也不能一直等下去。
      fromCallbackOrCancel = either id id <$> race fromCallback (waitAborted signal >> loginCancelled)
      run = do
        AuthorizationResult code issuedClientId <- either id id <$> race fromCallbackOrCancel manualCode
        providerNotify interaction (AuthProgress "Exchanging authorization code for tokens...")
        exchangeAuthorizationCode runtime code (pkceVerifier pkce) issuedClientId signal
  cancelledOnAbort signal run
    `finally` do
      abort (controllerSignal manualAbort)
      -- 关闭服务器时一并断开所有连接：浏览器可能留着从未发出请求的空闲连接，
      -- 同一端口上后来的登录的回调会落到它上面并以 "OAuth state mismatch" 失败。
      loopbackClose server
