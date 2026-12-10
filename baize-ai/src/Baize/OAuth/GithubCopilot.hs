-- GitHub Copilot 的 OAuth 登录，对应上游 auth/oauth/github-copilot.ts。
--
-- 设备码登录得到 GitHub 访问令牌，它作为刷新令牌换取短期的 Copilot 令牌。刷新与登录时都读取账户的
-- 模型目录，把可用的模型 id 存进凭据；登录时还尽力为账户启用尚未配置策略的已知模型。
-- 凭据的额外字段（oaExtra）：enterpriseUrl、availableModelIds、availableClassifierModelIds。
module Baize.OAuth.GithubCopilot
  ( githubCopilotOAuth
  , githubCopilotOAuthWith
  , githubCopilotBaseUrl
  ) where

import Baize.Abort
import Baize.Auth.Types
import Baize.Catalog (builtinChatModelsOf)
import Baize.Errors (failWith)
import Baize.Json (JsonValue, jsonBool, jsonDouble, jsonList, jsonLookup, jsonText, jsonValueObject, objectFromList)
import Baize.OAuth.DeviceCode
import Baize.OAuth.Runtime
import Baize.OAuth.TrustedUrl (trustedHttpUrl)
import Baize.OAuth.Url (authHostName, parseUrl, urlAuthority)
import Baize.Types (modelInfoId)
import Control.Exception
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Text.Read (readMaybe)

-- 上游以 base64 存放这个 id，这里直接写出解码后的值。
clientId :: Text
clientId = "Iv1.b507a08c87ecfe98"

copilotHeaders :: [(Text, Text)]
copilotHeaders =
  [ ("User-Agent", "GitHubCopilotChat/0.35.0")
  , ("Editor-Version", "vscode/1.107.0")
  , ("Editor-Plugin-Version", "copilot-chat/0.35.0")
  , ("Copilot-Integration-Id", "vscode-chat")
  ]

copilotApiVersion :: Text
copilotApiVersion = "2026-06-01"

-- | GitHub Copilot 的 OAuth 认证。
githubCopilotOAuth :: OAuthAuth
githubCopilotOAuth = githubCopilotOAuthWith defaultOAuthRuntime

-- | 在给定运行环境下的 GitHub Copilot OAuth 认证。
githubCopilotOAuthWith :: OAuthRuntime -> OAuthAuth
githubCopilotOAuthWith runtime =
  OAuthAuth
    { oauthName = "GitHub Copilot"
    , oauthIsSubscription = True
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> loginGitHubCopilot runtime interaction
    , oauthRefresh = \credential signal ->
        refreshGitHubCopilotToken runtime (oaRefresh credential) (copilotEnterpriseDomain credential) signal
    , -- 每个请求都按凭据导出代理端点。
      oauthToAuth = \credential ->
        pure
          emptyModelAuth
            { authApiKey = Just (oaAccess credential)
            , authBaseUrl = Just (githubCopilotBaseUrl (Just (oaAccess credential)) (copilotEnterpriseDomain credential))
            }
    }

normalizeDomain :: Text -> Maybe Text
normalizeDomain input
  | T.null trimmed = Nothing
  | otherwise = do
      url <- parseUrl (if "://" `T.isInfixOf` trimmed then trimmed else "https://" <> trimmed)
      authHostName <$> urlAuthority url
  where
    trimmed = T.strip input

data Urls = Urls
  { deviceCodeUrl :: Text
  , accessTokenUrl :: Text
  , copilotTokenUrl :: Text
  }

getUrls :: Text -> Urls
getUrls domain =
  Urls
    { deviceCodeUrl = "https://" <> domain <> "/login/device/code"
    , accessTokenUrl = "https://" <> domain <> "/login/oauth/access_token"
    , copilotTokenUrl = "https://api." <> domain <> "/copilot_internal/v2/token"
    }

-- 从 Copilot 令牌的 proxy-ep 推出 API 地址。
-- 令牌形如 tid=...;exp=...;proxy-ep=proxy.individual.githubcopilot.com;...，得到 https://api.individual.githubcopilot.com。
baseUrlFromToken :: Text -> Maybe Text
baseUrlFromToken token = case T.breakOn "proxy-ep=" token of
  (_, "") -> Nothing
  (_, found) ->
    let proxyHost = T.takeWhile (/= ';') (T.drop (T.length "proxy-ep=") found)
        apiHost = maybe proxyHost ("api." <>) (T.stripPrefix "proxy." proxyHost)
     in if T.null proxyHost then Nothing else Just ("https://" <> apiHost)

-- | Copilot 请求的 API 地址：令牌里的 proxy-ep 优先，其次是企业域名，最后是个人版的地址。
githubCopilotBaseUrl :: Maybe Text -> Maybe Text -> Text
githubCopilotBaseUrl token enterpriseDomain =
  case presentText token >>= baseUrlFromToken of
    Just url -> url
    Nothing -> case enterpriseDomain of
      Just domain -> "https://copilot-api." <> domain
      Nothing -> "https://api.individual.githubcopilot.com"

-- 账户模型目录解析出的三组 id。
data ModelCatalog = ModelCatalog
  { availableModelIds :: [Text]
  , classifierModelIds :: [Text]
  , policyModelIds :: [Text]
  }

data AccountModel = AccountModel
  { accountModelId :: Text
  , accountModelType :: Maybe Text
  , accountPickerEnabled :: Bool
  , accountPolicyState :: Maybe Text
  }

-- 内置目录里 GitHub Copilot 的聊天模型 id，对应上游的 GITHUB_COPILOT_MODELS。
knownModelIds :: Set.Set Text
knownModelIds = Set.fromList (map modelInfoId (builtinChatModelsOf "github-copilot"))

parseModelCatalog :: JsonValue -> Bool -> IO ModelCatalog
parseModelCatalog raw allowPolicyFallback = do
  items <- case jsonValueObject raw >>= jsonLookup "data" >>= jsonList of
    Just list -> pure list
    Nothing -> failWith "Invalid Copilot models response"
  let accountModels = mapMaybe accountModel items
      usable model = accountPolicyState model /= Just "disabled"
      -- 决策模型从不出现在选择器里；目录只列出账户能调用的那些。
      classifiers = [accountModelId m | m <- accountModels, accountModelType m == Just "decisions", usable m]
      pickers = [accountModelId m | m <- accountModels, accountPickerEnabled m, usable m]
      usePolicyFallback = allowPolicyFallback && null pickers
      available
        | not (null pickers) || not allowPolicyFallback = pickers
        | otherwise = [accountModelId m | m <- accountModels, accountPolicyState m == Just "enabled"]
      policies =
        [ accountModelId m
        | m <- accountModels
        , accountPolicyState m == Just "unconfigured"
        , Set.member (accountModelId m) knownModelIds
        , accountPickerEnabled m || usePolicyFallback
        ]
  pure ModelCatalog {availableModelIds = available, classifierModelIds = classifiers, policyModelIds = policies}
  where
    accountModel value = do
      item <- jsonValueObject value
      modelId <- stringField "id" item
      let capabilities = jsonLookup "capabilities" item >>= jsonValueObject
          supports = capabilities >>= jsonLookup "supports" >>= jsonValueObject
      if (supports >>= jsonLookup "tool_calls" >>= jsonBool) == Just False
        then Nothing
        else
          Just
            AccountModel
              { accountModelId = modelId
              , accountModelType = capabilities >>= stringField "type"
              , accountPickerEnabled = (jsonLookup "model_picker_enabled" item >>= jsonBool) == Just True
              , accountPolicyState = jsonLookup "policy" item >>= jsonValueObject >>= stringField "state"
              }

data RetryPolicy = RetryPolicy
  { maxRetries :: Int
  , maxElapsedMs :: Int
  }

-- 每次尝试 5 秒超时；429 时按 Retry-After（秒数或 HTTP 日期）或指数退避重试，等待超出预算时直接返回 429。
fetchWithRateLimitRetry :: OAuthRuntime -> AbortSignal -> RetryPolicy -> (AbortSignal -> IO OAuthResponse) -> IO OAuthResponse
fetchWithRateLimitRetry runtime signal policy send
  | maxRetries policy > 0 && maxElapsedMs policy > 0 =
      withTimeoutSignal (maxElapsedMs policy) $ \budget ->
        withAnyOfSignals [signal, budget] $ \requestSignal -> do
          start <- runtimeNow runtime
          attempt requestSignal (Just (start + maxElapsedMs policy)) 0
  | otherwise = attempt signal Nothing 0
  where
    attempt requestSignal deadline retry = do
      response <- withRequestTimeout 5000 requestSignal send
      if oauthStatus response /= 429 || retry == maxRetries policy
        then pure response
        else do
          now <- runtimeNow runtime
          let backoff = 500 * 2 ^ retry
              delay = case responseHeaderValue "retry-after" response of
                Nothing -> Just backoff
                Just header -> case readMaybe (T.unpack (T.strip header)) :: Maybe Double of
                  Just seconds -> Just (floor (seconds * 1000))
                  Nothing -> subtract now <$> parseHttpDate header
          case delay of
            Nothing -> pure response
            Just rawDelay -> do
              let delayMs = max 0 rawDelay
              if maybe False (\d -> delayMs >= d - now) deadline
                then pure response
                else do
                  runtimeSleep runtime requestSignal delayMs
                  attempt requestSignal deadline (retry + 1)

-- HTTP 日期（RFC 7231 的 IMF-fixdate）转成 Unix 毫秒。
parseHttpDate :: Text -> Maybe Int
parseHttpDate text =
  floor . (* 1000) . utcTimeToPOSIXSeconds
    <$> parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (T.unpack (T.strip text))

statusFailure :: OAuthResponse -> IO a
statusFailure response =
  failWith (T.pack (show (oauthStatus response)) <> " " <> oauthStatusText response <> ": " <> responseText response)

fetchModels :: OAuthRuntime -> Text -> Maybe Text -> AbortSignal -> RetryPolicy -> IO ModelCatalog
fetchModels runtime copilotToken enterpriseDomain signal policy = do
  let baseUrl = githubCopilotBaseUrl (Just copilotToken) enterpriseDomain
      -- 有些个人账户对每个模型都报告选择器关闭，策略却明确启用。只对这个端点放宽，
      -- 其他账户类型保持严格的选择器语义。
      allowPolicyFallback = baseUrl == "https://api.individual.githubcopilot.com"
  response <-
    fetchWithRateLimitRetry runtime signal policy $ \requestSignal ->
      oauthGet
        runtime
        requestSignal
        (baseUrl <> "/models")
        ( [("Accept", "application/json"), ("Authorization", "Bearer " <> copilotToken)]
            ++ copilotHeaders
            ++ [("X-GitHub-Api-Version", copilotApiVersion)]
        )
  unless (responseOk response) (statusFailure response)
  case A.eitherDecodeStrict (oauthBody response) of
    Right value -> parseModelCatalog value allowPolicyFallback
    Left err -> failWith (T.pack err)

-- 发出请求并解析 JSON；非 2xx 时以 "状态 状态文本: 响应体" 失败。
fetchJson :: IO OAuthResponse -> IO JsonValue
fetchJson send = do
  response <- send
  unless (responseOk response) (statusFailure response)
  either (failWith . T.pack) pure (A.eitherDecodeStrict (oauthBody response))

formHeaders :: [(Text, Text)]
formHeaders =
  [ ("Accept", "application/json")
  , ("Content-Type", "application/x-www-form-urlencoded")
  , ("User-Agent", "GitHubCopilotChat/0.35.0")
  ]

data DeviceCodeResponse = DeviceCodeResponse
  { deviceCode :: Text
  , userCode :: Text
  , verificationUri :: Text
  , interval :: Maybe Double
  , expiresIn :: Double
  }

startDeviceFlow :: OAuthRuntime -> Text -> AbortSignal -> IO DeviceCodeResponse
startDeviceFlow runtime domain signal = do
  raw <- fetchJson (oauthPostForm runtime signal (deviceCodeUrl (getUrls domain)) formHeaders [("client_id", clientId), ("scope", "read:user")])
  object <- maybe (failWith "Invalid device code response") pure (jsonValueObject raw)
  -- interval 可以没有，有就必须是数字。
  let intervalValid = maybe True (isJust . jsonDouble) (jsonLookup "interval" object)
  case ( stringField "device_code" object
       , stringField "user_code" object
       , stringField "verification_uri" object
       , numberField "expires_in" object
       ) of
    (Just code, Just user, Just uri, Just expires)
      | intervalValid -> do
          trusted <- maybe (failWith "Untrusted verification_uri in device code response") pure (trustedHttpUrl uri)
          pure
            DeviceCodeResponse
              { deviceCode = code
              , userCode = user
              , verificationUri = trusted
              , interval = numberField "interval" object
              , expiresIn = expires
              }
    _ -> failWith "Invalid device code response fields"

pollForGitHubAccessToken :: OAuthRuntime -> Text -> DeviceCodeResponse -> AbortSignal -> IO Text
pollForGitHubAccessToken runtime domain device signal =
  pollDeviceCodeFlow
    runtime
    DeviceCodePollOptions
      { pollIntervalSeconds = interval device
      , pollExpiresInSeconds = Just (expiresIn device)
      , pollWaitBeforeFirst = True
      , pollSignal = signal
      , pollOnce = do
          raw <-
            fetchJson . oauthPostForm runtime signal (accessTokenUrl (getUrls domain)) formHeaders $
              [ ("client_id", clientId)
              , ("device_code", deviceCode device)
              , ("grant_type", "urn:ietf:params:oauth:grant-type:device_code")
              ]
          pure $ case jsonValueObject raw of
            Just object
              | Just token <- stringField "access_token" object -> PollComplete token
              | Just err <- stringField "error" object -> case err of
                  "authorization_pending" -> PollPending
                  "slow_down" -> PollSlowDown (numberField "interval" object)
                  _ ->
                    let suffix = maybe "" (": " <>) (presentText (stringField "error_description" object))
                     in PollFailed ("Device flow failed: " <> err <> suffix)
            _ -> PollFailed "Invalid device token response"
      }

refreshAccessToken :: OAuthRuntime -> Text -> Maybe Text -> AbortSignal -> IO OAuthCredential
refreshAccessToken runtime refresh enterpriseDomain signal = do
  let domain = fromMaybe "github.com" enterpriseDomain
  raw <-
    fetchJson . oauthGet runtime signal (copilotTokenUrl (getUrls domain)) $
      [("Accept", "application/json"), ("Authorization", "Bearer " <> refresh)] ++ copilotHeaders
  object <- maybe (failWith "Invalid Copilot token response") pure (jsonValueObject raw)
  case (stringField "token" object, numberField "expires_at" object) of
    (Just token, Just expiresAt) ->
      pure
        OAuthCredential
          { oaRefresh = refresh
          , oaAccess = token
          , oaExpires = floor (expiresAt * 1000) - 5 * 60 * 1000
          , oaExtra = objectFromList [("enterpriseUrl", A.String domainValue) | Just domainValue <- [enterpriseDomain]]
          }
    _ -> failWith "Invalid Copilot token response fields"

withModelIds :: [Text] -> [Text] -> OAuthCredential -> OAuthCredential
withModelIds available classifiers credential =
  credential
    { oaExtra =
        oaExtra credential
          <> objectFromList
            [ ("availableModelIds", A.toJSON available)
            , ("availableClassifierModelIds", A.toJSON classifiers)
            ]
    }

refreshGitHubCopilotToken :: OAuthRuntime -> Text -> Maybe Text -> AbortSignal -> IO OAuthCredential
refreshGitHubCopilotToken runtime refresh enterpriseDomain signal = do
  credential <- refreshAccessToken runtime refresh enterpriseDomain signal
  catalog <- fetchModels runtime (oaAccess credential) enterpriseDomain signal (RetryPolicy 0 0)
  pure (withModelIds (availableModelIds catalog) (classifierModelIds catalog) credential)

-- 为账户启用一个模型；有些模型（如 Claude、Grok）启用后才能用。传输失败返回 False，限流用尽时抛出。
enableModel :: OAuthRuntime -> Text -> Text -> Maybe Text -> AbortSignal -> IO Bool
enableModel runtime token modelId enterpriseDomain signal = do
  let url = githubCopilotBaseUrl (Just token) enterpriseDomain <> "/models/" <> modelId <> "/policy"
  result <-
    try @SomeException . fetchWithRateLimitRetry runtime signal (RetryPolicy 2 5000) $ \requestSignal ->
      oauthPostJson
        runtime
        requestSignal
        url
        ( [("Content-Type", "application/json"), ("Authorization", "Bearer " <> token)]
            ++ copilotHeaders
            ++ [("openai-intent", "chat-policy"), ("x-interaction-type", "chat-policy")]
        )
        [("state", A.String "enabled")]
  case result of
    Left e -> do
      aborted <- isAborted signal
      if aborted then throwIO e else pure False
    Right response
      | oauthStatus response == 429 -> statusFailure response
      | otherwise -> pure (responseOk response)

-- 依次启用给定的模型，返回成功的 id。策略更新尽力而为；限流用尽时停止整批。
enableModels :: OAuthRuntime -> Text -> [Text] -> Maybe Text -> AbortSignal -> IO [Text]
enableModels runtime token modelIds enterpriseDomain signal = go modelIds []
  where
    go [] enabled = pure (reverse enabled)
    go (modelId : rest) enabled =
      try @SomeException (enableModel runtime token modelId enterpriseDomain signal) >>= \case
        Right True -> go rest (modelId : enabled)
        Right False -> go rest enabled
        Left e -> do
          aborted <- isAborted signal
          if aborted then throwIO e else pure (reverse enabled)

loginGitHubCopilot :: OAuthRuntime -> ProviderAuthInteraction -> IO OAuthCredential
loginGitHubCopilot runtime interaction = do
  let signal = providerSignal interaction
  input <-
    providerPrompt
      interaction
      (AuthPrompt (PromptText "GitHub Enterprise URL/domain (blank for github.com)" (Just "company.ghe.com")) Nothing)
  aborted <- isAborted signal
  when aborted loginCancelled
  let enterpriseDomain = normalizeDomain input
  when (not (T.null (T.strip input)) && isNothing enterpriseDomain) (failWith "Invalid GitHub Enterprise URL/domain")
  let domain = fromMaybe "github.com" enterpriseDomain
  device <- startDeviceFlow runtime domain signal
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
  githubAccessToken <- pollForGitHubAccessToken runtime domain device signal
  credential <- refreshAccessToken runtime githubAccessToken enterpriseDomain signal
  catalog <- fetchModels runtime (oaAccess credential) enterpriseDomain signal (RetryPolicy 2 5000)
  enabled <-
    if null (policyModelIds catalog)
      then pure []
      else do
        providerNotify interaction (AuthProgress "Enabling models...")
        enableModels runtime (oaAccess credential) (policyModelIds catalog) enterpriseDomain signal
  pure (withModelIds (nub (availableModelIds catalog ++ enabled)) (classifierModelIds catalog) credential)

copilotEnterpriseDomain :: OAuthCredential -> Maybe Text
copilotEnterpriseDomain credential =
  presentText (jsonLookup "enterpriseUrl" (oaExtra credential) >>= jsonText) >>= normalizeDomain
