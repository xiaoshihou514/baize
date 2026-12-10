-- Anthropic 的工作负载身份联合（workload identity federation），对应上游 anthropic-messages.ts 的
-- getAnthropicFederation，以及上游交给 Anthropic SDK 做的令牌交换与缓存
-- （@anthropic-ai/sdk 的 lib/credentials/oidc-federation、token-cache）。
--
-- 没有 API 密钥也没有认证请求头时，anthropic 提供商可以用 ANTHROPIC_* 环境变量配置联合：
-- 读取身份提供方签发的 OIDC JWT，按 RFC 7523 的 jwt-bearer 授权在 POST {baseUrl}/v1/oauth/token
-- 换成短期的访问令牌，再以 Bearer 认证调用 API。令牌按端点与配置缓存，在过期前刷新。
module Baize.Api.Anthropic.Federation
  ( FederationConfig (..)
  , getAnthropicFederation
  , hasRequestAuth
  , federatedAccessToken
  , invalidateFederatedToken
  , WorkloadIdentityError (..)
  ) where

import Baize.Abort (AbortSignal)
import Baize.Fetch
import Baize.Headers (hasHeader)
import Baize.Http (readBodyText)
import Baize.Json
import Baize.Options (ProviderEnv, ProviderHeaders)
import Baize.ProviderEnv (getProviderEnvValue)
import Control.Concurrent.MVar
import Control.Exception
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.IO.Unsafe (unsafePerformIO)

-- | 联合认证的配置，对应 SDK 的 config.authentication.type = "oidc_federation"。
data FederationConfig = FederationConfig
  { fcOrganizationId :: !Text
  , fcWorkspaceId :: Maybe Text
  , fcFederationRuleId :: !Text
  , fcServiceAccountId :: Maybe Text
  , fcIdentityTokenFile :: !Text
  -- ^ 每次交换都重新读取，支持自动轮换（例如 Kubernetes 投射的服务账户令牌）。
  }
  deriving (Eq, Ord, Show)

-- | 请求是否已经带着认证：非空的 API 密钥，或 authorization、x-api-key、cf-aig-authorization 请求头。
hasRequestAuth :: Maybe Text -> Maybe ProviderHeaders -> Bool
hasRequestAuth apiKey headers =
  maybe False (not . T.null) apiKey
    || any (hasHeader [headers]) ["authorization", "x-api-key", "cf-aig-authorization"]

-- | ANTHROPIC_* 变量给出的联合配置。只用于 anthropic 提供商（交换是 Anthropic API 的端点），
-- 而且只在没有解析出密钥或认证请求头时使用。规则、组织与令牌文件缺一不可。
getAnthropicFederation :: Text -> Maybe Text -> Maybe ProviderHeaders -> Maybe ProviderEnv -> IO (Maybe FederationConfig)
getAnthropicFederation provider apiKey headers env
  | provider /= "anthropic" || hasRequestAuth apiKey headers = pure Nothing
  | otherwise = do
      ruleId <- getProviderEnvValue "ANTHROPIC_FEDERATION_RULE_ID" env
      organizationId <- getProviderEnvValue "ANTHROPIC_ORGANIZATION_ID" env
      tokenFile <- getProviderEnvValue "ANTHROPIC_IDENTITY_TOKEN_FILE" env
      case (ruleId, organizationId, tokenFile) of
        (Just rule, Just organization, Just file) -> do
          workspace <- getProviderEnvValue "ANTHROPIC_WORKSPACE_ID" env
          serviceAccount <- getProviderEnvValue "ANTHROPIC_SERVICE_ACCOUNT_ID" env
          pure . Just $
            FederationConfig
              { fcOrganizationId = organization
              , fcWorkspaceId = workspace
              , fcFederationRuleId = rule
              , fcServiceAccountId = serviceAccount
              , fcIdentityTokenFile = file
              }
        _ -> pure Nothing

-- | 联合认证失败：读不到身份令牌、端点不安全，或令牌交换被拒绝。消息与 SDK 一致。
newtype WorkloadIdentityError = WorkloadIdentityError Text
  deriving (Show)

instance Exception WorkloadIdentityError where
  displayException (WorkloadIdentityError message) = T.unpack message

-- 缓存的访问令牌与它的过期时间（Unix 秒）。
data CachedToken = CachedToken
  { ctToken :: !Text
  , ctExpiresAt :: !Double
  }

-- 进程共用的令牌缓存，键是端点与配置。上游每次请求新建客户端，但让它们共用一个 SDK 客户端的令牌缓存；
-- 这里直接按配置缓存。锁让并发的请求合并成一次交换。
tokenCache :: MVar (Map.Map (Text, FederationConfig) CachedToken)
tokenCache = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE tokenCache #-}

-- 剩余寿命不足这么多秒时刷新。SDK 在 30 到 120 秒之间先返回旧令牌并在后台刷新，
-- 不足 30 秒时阻塞刷新；这里一律阻塞刷新。
refreshThresholdSeconds :: Double
refreshThresholdSeconds = 120

-- | 一个可用的访问令牌：缓存的令牌还新鲜时直接用，否则做一次令牌交换。
federatedAccessToken :: Fetch -> AbortSignal -> Text -> FederationConfig -> IO Text
federatedAccessToken fetch signal baseUrl config = modifyMVar tokenCache $ \cache -> do
  now <- realToFrac <$> getPOSIXTime
  case Map.lookup (baseUrl, config) cache of
    Just cached | ctExpiresAt cached - now > refreshThresholdSeconds -> pure (cache, ctToken cached)
    _ -> do
      cached <- exchangeToken fetch signal baseUrl config
      pure (Map.insert (baseUrl, config) cached cache, ctToken cached)

-- | 丢掉缓存的令牌，下次强制交换。服务端以 401 拒绝了一个看起来还新鲜的令牌时调用。
invalidateFederatedToken :: Text -> FederationConfig -> IO ()
invalidateFederatedToken baseUrl config = modifyMVar_ tokenCache (pure . Map.delete (baseUrl, config))

-- 身份令牌的上限：令牌端点拒绝超过 16 KiB 的断言。
maxAssertionChars :: Int
maxAssertionChars = 16 * 1024

-- 用身份令牌换一个访问令牌。
exchangeToken :: Fetch -> AbortSignal -> Text -> FederationConfig -> IO CachedToken
exchangeToken fetch signal baseUrl config = do
  requireSecureTokenEndpoint baseUrl
  jwt <- readIdentityToken (fcIdentityTokenFile config)
  if T.length jwt > maxAssertionChars
    then throwIO (WorkloadIdentityError ("Identity token is " <> T.pack (show ((T.length jwt + 1023) `div` 1024)) <> " KiB, exceeds the 16 KiB assertion limit"))
    else pure ()
  let url = T.dropWhileEnd (== '/') baseUrl <> "/v1/oauth/token"
      body =
        A.Object . objectFromList $
          [ ("grant_type", "urn:ietf:params:oauth:grant-type:jwt-bearer")
          , ("assertion", A.String jwt)
          , ("federation_rule_id", A.String (fcFederationRuleId config))
          , ("organization_id", A.String (fcOrganizationId config))
          ]
            ++ [("service_account_id", A.String value) | Just value <- [fcServiceAccountId config], not (T.null value)]
            ++ [("workspace_id", A.String value) | Just value <- [fcWorkspaceId config], not (T.null value)]
      request =
        HttpRequest
          { requestMethod = "POST"
          , requestUrl = url
          , requestHeaders =
              [ ("Content-Type", "application/json")
              , ("anthropic-beta", "oauth-2025-04-20,oidc-federation-2026-04-01")
              , ("User-Agent", "Anthropic/JS 0.129.0")
              ]
          , requestBody = BL.toStrict (A.encode body)
          , requestSignal = signal
          }
  response <-
    runFetch fetch request `catch` \(e :: SomeException) ->
      case fromException e of
        Just (asyncError :: SomeAsyncException) -> throwIO asyncError
        Nothing -> throwIO (WorkloadIdentityError ("Failed to reach token endpoint " <> url <> ": " <> T.pack (displayException e)))
  text <- readBodyText response
  let status = responseStatusCode response
      requestId = lookup "request-id" (responseHeaderList response)
  if status < 200 || status >= 300
    then do
      -- 只凭状态码很难排查 401，所以附上提示。
      let hint
            | status /= 401 = ""
            | otherwise =
                " Ensure your federation rule matches your identity token. "
                  <> (if isJust (fcWorkspaceId config) then "" else "If your federation rule is scoped to multiple workspaces, set the ANTHROPIC_WORKSPACE_ID environment variable, the 'workspace_id' config key, or the `workspaceId` option. ")
                  <> "View your authentication events in the Workload identity page of Claude Console for more details."
      throwIO
        ( WorkloadIdentityError
            ( "Token exchange failed with status "
                <> T.pack (show status)
                <> maybe "" (\rid -> " (request-id " <> rid <> ")") requestId
                <> ": "
                <> redactSensitive text
                <> hint
            )
        )
    else case parseJsonWithRepair text of
      Right (A.Object object) -> do
        token <- case jsonLookup "access_token" object >>= jsonText of
          Just value | not (T.null value) -> pure value
          _ -> throwIO (WorkloadIdentityError ("Token endpoint response missing access_token: " <> redactObject object))
        case jsonLookup "token_type" object >>= jsonText of
          Just tokenType | not (T.null tokenType), T.toLower tokenType /= "bearer" ->
            throwIO (WorkloadIdentityError ("Token endpoint response: unsupported token_type \"" <> tokenType <> "\" (want Bearer)"))
          _ -> pure ()
        expiresIn <- case jsonLookup "expires_in" object of
          Just value | Just seconds <- jsonDouble value -> pure seconds
          Just (A.String value) | [(seconds, "")] <- reads (T.unpack value) -> pure seconds
          _ -> throwIO (WorkloadIdentityError ("Token endpoint response missing required fields: " <> redactObject object))
        now <- realToFrac <$> getPOSIXTime
        pure CachedToken {ctToken = token, ctExpiresAt = now + expiresIn}
      _ -> throwIO (WorkloadIdentityError ("Token endpoint returned non-JSON response (status " <> T.pack (show status) <> ")"))

-- 读身份令牌文件，去掉首尾空白。
readIdentityToken :: Text -> IO Text
readIdentityToken path = do
  content <-
    TIO.readFile (T.unpack path) `catch` \(e :: IOException) ->
      throwIO (WorkloadIdentityError ("Failed to read identity token file at " <> path <> ": " <> T.pack (displayException e)))
  let token = T.strip content
  if T.null token
    then throwIO (WorkloadIdentityError ("Identity token file at " <> path <> " is empty"))
    else pure token

-- 拒绝会以明文 HTTP 发送断言的端点；本机回环地址允许用于本地开发。
requireSecureTokenEndpoint :: Text -> IO ()
requireSecureTokenEndpoint baseUrl
  | "https://" `T.isPrefixOf` lower = pure ()
  | Just rest <- T.stripPrefix "http://" lower
  , hostOf rest `elem` ["localhost", "127.0.0.1", "::1"] =
      pure ()
  | otherwise = throwIO (WorkloadIdentityError ("Refusing to send credential over non-https token endpoint \"" <> baseUrl <> "\""))
  where
    lower = T.toLower (T.strip baseUrl)
    hostOf rest =
      let authority = T.takeWhile (`notElem` ['/', '?', '#']) rest
          hostPort = snd (T.breakOnEnd "@" authority)
       in if "[" `T.isPrefixOf` hostPort
            then T.takeWhile (/= ']') (T.drop 1 hostPort)
            else T.takeWhile (/= ':') hostPort

-- 错误响应体里可能回显输入（断言、令牌），只保留 RFC 6749 第 5.2 节的错误字段；
-- 不是 JSON 时截断到 2000 个字符。
redactSensitive :: Text -> Text
redactSensitive text = case parseJsonWithRepair text of
  Right (A.Object object) -> redactObject object
  Right _ -> "null"
  Left _
    | T.length text <= maxErrorBodyChars -> text
    | otherwise -> T.take maxErrorBodyChars text <> "... <" <> T.pack (show (T.length text - maxErrorBodyChars)) <> " more chars>"
  where
    maxErrorBodyChars = 2000

redactObject :: JsonObject -> Text
redactObject object =
  jsonEncodeText (A.Object (objectFromList [(key, value) | (key, value) <- jsonMembers object, key `elem` ["error", "error_description", "error_uri"]]))
  where
    jsonEncodeText = TE.decodeUtf8 . BL.toStrict . A.encode
