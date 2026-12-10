-- Bedrock 客户端的配置解析：配置文件档案、区域、端点与凭据。
--
-- 上游把这些交给 AWS SDK 的 BedrockRuntimeClient 与默认凭据链（@aws-sdk/credential-provider-node）。
-- 这里按上游的优先级给出同样的结果，并实现默认凭据链里不需要额外服务的部分：
--   * 环境变量 AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY / AWS_SESSION_TOKEN；
--   * ~/.aws/credentials 与 ~/.aws/config 里档案的静态密钥（路径可由 AWS_SHARED_CREDENTIALS_FILE、
--     AWS_CONFIG_FILE 改写）；
--   * 档案的 credential_process；
--   * 容器凭据端点（AWS_CONTAINER_CREDENTIALS_RELATIVE_URI / FULL_URI，ECS 与 EKS Pod Identity）。
-- 需要调用 STS、SSO 或实例元数据服务的来源（role_arn、sso_*、web_identity_token_file、IMDS）不支持，
-- 遇到时给出明确的错误。
module Baize.Api.Bedrock.Config
  ( -- * 环境
    AmbientEnv (..)
  , processEnvironment
  , scopedEnvValue
    -- * 客户端配置
  , ClientConfig (..)
  , resolveClientConfig
  , configuredRegion
  , standardEndpointRegion
  , arnRegion
  , runtimeEndpoint
  , resolveRegion
    -- * 凭据
  , resolveCredentials
  , dummyCredentials
    -- * 配置文件
  , IniSections
  , parseIni
  , loadProfile
  ) where

import Baize.Abort (AbortSignal)
import Baize.Api.Bedrock.SigV4 (AwsCredentials (..))
import Baize.Errors (failWith)
import Baize.Fetch
import Baize.Http (readBodyText)
import Baize.Json (jsonLookup, jsonText, jsonValueObject, parseJsonWithRepair)
import Baize.Options (ProviderEnv)
import Baize.ProviderEnv (lookupProcessEnv)
import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Data.Char (isAsciiLower, isDigit)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Network.URI (parseURI, uriAuthority, uriRegName)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readCreateProcessWithExitCode, shell)

-- | 进程环境的来源。默认是真实的进程环境；测试可以换成固定的表，而不必改动进程的环境。
data AmbientEnv = AmbientEnv
  { ambientLookup :: Text -> IO (Maybe Text)
  -- ^ 查一个环境变量；空串视为未设置。
  }

-- | 真实的进程环境。
processEnvironment :: AmbientEnv
processEnvironment = AmbientEnv lookupProcessEnv

-- | 先查请求的 env 覆盖，再查进程环境，对应上游的 getProviderEnvValue。
scopedEnvValue :: AmbientEnv -> Maybe ProviderEnv -> Text -> IO (Maybe Text)
scopedEnvValue ambient env name = case env >>= Map.lookup name of
  Just value | not (T.null value) -> pure (Just value)
  _ -> ambientLookup ambient name

nonEmpty :: Maybe Text -> Maybe Text
nonEmpty = \case
  Just value | not (T.null value) -> Just value
  _ -> Nothing

-- | 解析出的客户端配置，对应上游传给 BedrockRuntimeClient 的 config。
data ClientConfig = ClientConfig
  { ccProfile :: Maybe Text
  -- ^ 读取配置文件与默认凭据链时用的档案。
  , ccRegion :: Maybe Text
  -- ^ 签名区域与默认端点的区域。Nothing 表示交给档案的配置文件决定。
  , ccEndpoint :: Maybe Text
  -- ^ 显式端点（自定义 baseUrl 或钉住的标准端点）；Nothing 表示按区域的默认端点。
  , ccCredentials :: Maybe AwsCredentials
  -- ^ 显式凭据；Nothing 表示走默认凭据链。
  , ccBearerToken :: Maybe Text
  -- ^ Bedrock API 密钥。设置时不做 SigV4 签名。
  }
  deriving (Eq, Show)

-- | 跳过认证（AWS_BEDROCK_SKIP_AUTH=1）时用的假凭据，供不需要认证的代理使用。
dummyCredentials :: AwsCredentials
dummyCredentials = AwsCredentials "dummy-access-key" "dummy-secret-key" Nothing

-- | 显式配置的区域：选项、AWS_REGION、AWS_DEFAULT_REGION。
configuredRegion :: AmbientEnv -> Maybe ProviderEnv -> Maybe Text -> IO (Maybe Text)
configuredRegion ambient env region = case nonEmpty region of
  Just value -> pure (Just value)
  Nothing -> do
    fromRegion <- scopedEnvValue ambient env "AWS_REGION"
    fromDefault <- scopedEnvValue ambient env "AWS_DEFAULT_REGION"
    pure (fromRegion <|> fromDefault)

-- | 标准 Bedrock 运行时端点（bedrock-runtime[-fips].<区域>.amazonaws.com[.cn]）里的区域。
standardEndpointRegion :: Text -> Maybe Text
standardEndpointRegion baseUrl = do
  uri <- parseURI (T.unpack baseUrl)
  authority <- uriAuthority uri
  let host = T.toLower (T.pack (uriRegName authority))
  rest <- T.stripPrefix "bedrock-runtime-fips." host <|> T.stripPrefix "bedrock-runtime." host
  region <- T.stripSuffix ".amazonaws.com.cn" rest <|> T.stripSuffix ".amazonaws.com" rest
  if not (T.null region) && T.all regionChar region then Just region else Nothing
  where
    regionChar c = isAsciiLower c || isDigit c || c == '-'

-- | 推理配置 ARN（arn:aws[-分区]:bedrock:<区域>:...）里的区域。
arnRegion :: Text -> Maybe Text
arnRegion modelId = case T.splitOn ":" modelId of
  ("arn" : partition : "bedrock" : region : _ : _)
    | partition == "aws" || maybe False validPartition (T.stripPrefix "aws-" partition)
    , not (T.null region)
    , T.all regionChar region ->
        Just region
  _ -> Nothing
  where
    regionChar c = isAsciiLower c || isDigit c || c == '-'
    validPartition suffix = not (T.null suffix) && T.all regionChar suffix

-- | 解析客户端配置，优先级与上游相同。
--
-- 参数依次是环境来源、模型 id、模型 baseUrl、请求的 env 覆盖、选项里的区域、档案与 Bearer 令牌，
-- 以及通用的 API 密钥（同样当作 Bearer 令牌）。
resolveClientConfig :: AmbientEnv -> Text -> Text -> Maybe ProviderEnv -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO ClientConfig
resolveClientConfig ambient modelId baseUrl env region profile bearerToken apiKey = do
  -- 通过 pi 的认证流程显式配置的档案（profile 选项或作用域内的 AWS_PROFILE）优先于环境里的密钥（#6957）。
  let optionsProfile = nonEmpty profile <|> nonEmpty (env >>= Map.lookup "AWS_PROFILE")
  scopedProfile <- scopedEnvValue ambient env "AWS_PROFILE"
  configured <- configuredRegion ambient env region
  hasAmbientProfile <- isJust <$> ambientLookup ambient "AWS_PROFILE"
  let endpointRegion = standardEndpointRegion baseUrl
      -- 只在没有配置区域与环境档案时钉住标准端点，自定义端点（VPC、代理）总是原样使用（#3402）。
      useExplicitEndpoint = case endpointRegion of
        Nothing -> True
        Just _ -> isNothing configured && not hasAmbientProfile
      -- 区域：ARN 里的区域 > 显式配置 > 钉住的端点的区域 > 没有环境档案时的 us-east-1。
      resolvedRegion =
        arnRegion modelId
          <|> configured
          <|> (if useExplicitEndpoint then endpointRegion else Nothing)
          <|> (if hasAmbientProfile then Nothing else Just "us-east-1")
  skipAuth <- (== Just "1") <$> scopedEnvValue ambient env "AWS_BEDROCK_SKIP_AUTH"
  accessKeyId <- scopedEnvValue ambient env "AWS_ACCESS_KEY_ID"
  secretAccessKey <- scopedEnvValue ambient env "AWS_SECRET_ACCESS_KEY"
  sessionToken <- scopedEnvValue ambient env "AWS_SESSION_TOKEN"
  envBearer <- scopedEnvValue ambient env "AWS_BEARER_TOKEN_BEDROCK"
  let envCredentials = AwsCredentials <$> accessKeyId <*> secretAccessKey <*> pure sessionToken
      credentials
        | skipAuth = Just dummyCredentials
        | Just _ <- optionsProfile = Nothing
        | otherwise = envCredentials
      bearer = nonEmpty bearerToken <|> nonEmpty apiKey <|> envBearer
  pure
    ClientConfig
      { ccProfile = optionsProfile <|> scopedProfile
      , ccRegion = resolvedRegion
      , ccEndpoint = if useExplicitEndpoint then Just baseUrl else Nothing
      , ccCredentials = credentials
      , ccBearerToken = if skipAuth then Nothing else bearer
      }

-- | 区域的标准运行时端点。中国区域在 amazonaws.com.cn 下。
runtimeEndpoint :: Text -> Text
runtimeEndpoint region
  | "cn-" `T.isPrefixOf` region = "https://bedrock-runtime." <> region <> ".amazonaws.com.cn"
  | otherwise = "https://bedrock-runtime." <> region <> ".amazonaws.com"

-- | 最终的区域：配置里没有时读档案的 region 设置，都没有时失败。
resolveRegion :: AmbientEnv -> Maybe ProviderEnv -> ClientConfig -> IO Text
resolveRegion ambient env config = case ccRegion config of
  Just region -> pure region
  Nothing -> do
    settings <- loadProfile ambient env (profileName config)
    maybe (failWith "Region is missing") pure (nonEmpty (Map.lookup "region" settings))

profileName :: ClientConfig -> Text
profileName config = maybe "default" id (ccProfile config)

-- | 配置文件：节名到键值表。
type IniSections = Map.Map Text (Map.Map Text Text)

-- | 解析 AWS 的 INI 配置文件。注释行以 # 或 ; 开头；缩进的子设置当作普通键。
parseIni :: Text -> IniSections
parseIni = snd . foldl' step (Nothing, Map.empty) . T.lines
  where
    step (section, sections) rawLine
      | T.null line || "#" `T.isPrefixOf` line || ";" `T.isPrefixOf` line = (section, sections)
      | Just inner <- T.stripPrefix "[" line >>= T.stripSuffix "]" =
          let name = T.unwords (T.words inner) in (Just name, Map.insertWith (\_ old -> old) name Map.empty sections)
      | Just name <- section
      , (key, value) <- T.breakOn "=" line
      , not (T.null value) =
          (section, Map.adjust (Map.insert (T.strip key) (T.strip (T.drop 1 value))) name sections)
      | otherwise = (section, sections)
      where
        line = T.strip rawLine

-- 读一个配置文件；文件不存在或不可读时为空。
readIniFile :: FilePath -> IO IniSections
readIniFile path = do
  result <- try (TIO.readFile path) :: IO (Either IOException Text)
  pure (either (const Map.empty) parseIni result)

-- 主目录：HOME，其次 USERPROFILE。
homeDirectory :: AmbientEnv -> Maybe ProviderEnv -> IO (Maybe FilePath)
homeDirectory ambient env = do
  home <- scopedEnvValue ambient env "HOME"
  profile <- scopedEnvValue ambient env "USERPROFILE"
  pure (T.unpack <$> (home <|> profile))

-- | 一个档案的全部设置：config 文件的 [profile 名]（default 档案也可以是 [default]），
-- 再由 credentials 文件的 [名] 覆盖。
loadProfile :: AmbientEnv -> Maybe ProviderEnv -> Text -> IO (Map.Map Text Text)
loadProfile ambient env name = do
  home <- homeDirectory ambient env
  let underHome file = (</> ".aws" </> file) <$> home
  configPath <- fmap T.unpack <$> scopedEnvValue ambient env "AWS_CONFIG_FILE"
  credentialsPath <- fmap T.unpack <$> scopedEnvValue ambient env "AWS_SHARED_CREDENTIALS_FILE"
  config <- maybe (pure Map.empty) readIniFile (configPath <|> underHome "config")
  credentials <- maybe (pure Map.empty) readIniFile (credentialsPath <|> underHome "credentials")
  let fromConfig =
        Map.findWithDefault Map.empty ("profile " <> name) config
          `Map.union` (if name == "default" then Map.findWithDefault Map.empty "default" config else Map.empty)
  pure (Map.findWithDefault Map.empty name credentials `Map.union` fromConfig)

-- | 解析签名用的凭据：显式凭据优先，否则走默认凭据链（档案、credential_process、容器端点）。
-- 容器端点的请求经过给定的传输与取消信号。
resolveCredentials :: AmbientEnv -> Maybe ProviderEnv -> Fetch -> AbortSignal -> ClientConfig -> IO AwsCredentials
resolveCredentials ambient env fetch signal config = case ccCredentials config of
  Just credentials -> pure credentials
  Nothing -> do
    let name = profileName config
    settings <- loadProfile ambient env name
    let setting key = nonEmpty (Map.lookup key settings)
    case (setting "aws_access_key_id", setting "aws_secret_access_key") of
      (Just keyId, Just secret) -> pure (AwsCredentials keyId secret (setting "aws_session_token"))
      _
        | Just command <- setting "credential_process" -> processCredentials name command
        | Just feature <- unsupportedFeature setting ->
            failWith ("Profile " <> name <> " uses " <> feature <> ", which the Amazon Bedrock adapter cannot resolve; export AWS_ACCESS_KEY_ID/AWS_SECRET_ACCESS_KEY/AWS_SESSION_TOKEN or use a Bedrock API key instead")
        | otherwise -> containerCredentials ambient env fetch signal
  where
    unsupportedFeature setting
      | isJust (setting "role_arn") = Just "role_arn"
      | isJust (setting "sso_session") || isJust (setting "sso_start_url") = Just "AWS IAM Identity Center (SSO)"
      | isJust (setting "web_identity_token_file") = Just "web_identity_token_file"
      | otherwise = Nothing

-- 运行档案的 credential_process，读它输出的 JSON（Version 1）。
processCredentials :: Text -> Text -> IO AwsCredentials
processCredentials name command = do
  (exitCode, out, err) <- readCreateProcessWithExitCode (shell (T.unpack command)) ""
  case exitCode of
    ExitFailure code ->
      failWith ("Profile " <> name <> " credential_process exited with code " <> T.pack (show code) <> ": " <> T.strip (T.pack err))
    ExitSuccess -> case parseJsonWithRepair (T.pack out) >>= maybe (Left "not an object") Right . jsonValueObject of
      Right object
        | Just keyId <- jsonLookup "AccessKeyId" object >>= jsonText
        , Just secret <- jsonLookup "SecretAccessKey" object >>= jsonText ->
            pure (AwsCredentials keyId secret (jsonLookup "SessionToken" object >>= jsonText))
      _ -> failWith ("Profile " <> name <> " credential_process returned invalid JSON.")

-- 容器凭据端点；没有配置时默认凭据链到此为止。
containerCredentials :: AmbientEnv -> Maybe ProviderEnv -> Fetch -> AbortSignal -> IO AwsCredentials
containerCredentials ambient env fetch signal = do
  relative <- scopedEnvValue ambient env "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI"
  full <- scopedEnvValue ambient env "AWS_CONTAINER_CREDENTIALS_FULL_URI"
  token <- scopedEnvValue ambient env "AWS_CONTAINER_AUTHORIZATION_TOKEN"
  tokenFile <- scopedEnvValue ambient env "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE"
  fileToken <- case tokenFile of
    Just path -> Just . T.strip <$> TIO.readFile (T.unpack path)
    Nothing -> pure Nothing
  case (("http://169.254.170.2" <>) <$> relative) <|> full of
    Nothing -> failWith "Could not load credentials from any providers"
    Just url -> do
      response <-
        runFetch
          fetch
          HttpRequest
            { requestMethod = "GET"
            , requestUrl = url
            , requestHeaders = maybe [] (\value -> [("authorization", value)]) (fileToken <|> token)
            , requestBody = mempty
            , requestSignal = signal
            }
      body <- readBodyText response
      case parseJsonWithRepair body >>= maybe (Left "not an object") Right . jsonValueObject of
        Right object
          | responseStatusCode response == 200
          , Just keyId <- jsonLookup "AccessKeyId" object >>= jsonText
          , Just secret <- jsonLookup "SecretAccessKey" object >>= jsonText ->
              pure (AwsCredentials keyId secret (jsonLookup "Token" object >>= jsonText))
        _ -> failWith ("Failed to load container credentials from " <> url <> " (" <> T.pack (show (responseStatusCode response)) <> ")")
