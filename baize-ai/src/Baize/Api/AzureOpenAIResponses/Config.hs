-- Azure OpenAI 的端点与部署名解析，对应上游 api/azure-openai-config.ts。
--
-- Azure 模型不带 baseUrl：每个用户有自己的资源，每次请求时解析。上游的 Azure 提供商
-- （providers/azure.ts）也用这里的 resolveAzureBaseUrl 与 resolveDeploymentName。
module Baize.Api.AzureOpenAIResponses.Config
  ( defaultAzureApiVersion
  , resolveDeploymentName
  , resolveAzureBaseUrl
  , AzureConfig (..)
  , resolveAzureConfig
  ) where

import Baize.Errors (failWith)
import Baize.Options (ProviderEnv)
import Baize.ProviderEnv (getProviderEnvValue)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Network.URI (URI (..), URIAuth (..), parseURI, uriToString)

-- | 默认的 API 版本。
defaultAzureApiVersion :: Text
defaultAzureApiVersion = "v1"

-- 显式给出的非空文本。
nonEmpty :: Maybe Text -> Maybe Text
nonEmpty = \case
  Just value | not (T.null value) -> Just value
  _ -> Nothing

-- AZURE_OPENAI_DEPLOYMENT_NAME_MAP 的格式：逗号分隔的 模型id=部署名。
parseDeploymentNameMap :: Maybe Text -> Map.Map Text Text
parseDeploymentNameMap = \case
  Nothing -> Map.empty
  Just value ->
    Map.fromList
      [ (T.strip modelId, T.strip deploymentName)
      | entry <- T.splitOn "," value
      , let trimmed = T.strip entry
      , not (T.null trimmed)
      , (modelId, rest) <- [T.breakOn "=" trimmed]
      , Just deploymentName <- [T.stripPrefix "=" rest >>= \d -> Just (T.takeWhile (/= '=') d)]
      , not (T.null modelId)
      , not (T.null deploymentName)
      ]

-- | 部署名：显式给出的优先，其次 AZURE_OPENAI_DEPLOYMENT_NAME_MAP 里的映射，最后是模型 id。
resolveDeploymentName :: Text -> Maybe Text -> Maybe ProviderEnv -> IO Text
resolveDeploymentName modelId explicit env = case nonEmpty explicit of
  Just name -> pure name
  Nothing -> do
    mapping <- parseDeploymentNameMap <$> getProviderEnvValue "AZURE_OPENAI_DEPLOYMENT_NAME_MAP" env
    pure $ case Map.lookup modelId mapping of
      Just name | not (T.null name) -> name
      _ -> modelId

-- Azure 的主机的基础路径规范成 /openai/v1，SDK 才能正确地接上路径与 ?api-version。
normalizeAzureBaseUrl :: Text -> IO Text
normalizeAzureBaseUrl baseUrl = do
  let trimmed = T.dropWhileEnd (== '/') (T.strip baseUrl)
  uri <- maybe (failWith ("Invalid Azure OpenAI base URL: " <> baseUrl)) pure (parseURI (T.unpack trimmed))
  let host = maybe "" (T.toLower . T.pack . uriRegName) (uriAuthority uri)
      isAzureHost = any (`T.isSuffixOf` host) [".openai.azure.com", ".cognitiveservices.azure.com", ".ai.azure.com"]
      normalizedPath = T.dropWhileEnd (== '/') (T.pack (uriPath uri))
      normalized
        | isAzureHost && normalizedPath `elem` ["", "/", "/openai", "/openai/v1/responses"] = uri {uriPath = "/openai/v1", uriQuery = ""}
        | otherwise = uri
      -- URL 把主机写成小写。
      lowered = normalized {uriAuthority = (\auth -> auth {uriRegName = T.unpack host}) <$> uriAuthority normalized}
  pure (T.dropWhileEnd (== '/') (T.pack (uriToString id lowered "")))

-- | 基础网址：显式的 azureBaseUrl、AZURE_OPENAI_BASE_URL、由资源名构造、模型的 baseUrl，依次取第一个。
resolveAzureBaseUrl :: Text -> Maybe Text -> Maybe Text -> Maybe ProviderEnv -> IO Text
resolveAzureBaseUrl modelBaseUrl explicitBaseUrl explicitResourceName env = do
  envBaseUrl <- getProviderEnvValue "AZURE_OPENAI_BASE_URL" env
  envResourceName <- getProviderEnvValue "AZURE_OPENAI_RESOURCE_NAME" env
  let baseUrl = case nonEmpty (T.strip <$> explicitBaseUrl) of
        Just value -> Just value
        Nothing -> nonEmpty (T.strip <$> envBaseUrl)
      resourceName = case nonEmpty explicitResourceName of
        Just value -> Just value
        Nothing -> envResourceName
      resolved = case (baseUrl, resourceName) of
        (Just value, _) -> Just value
        (Nothing, Just name) -> Just ("https://" <> name <> ".openai.azure.com/openai/v1")
        (Nothing, Nothing) -> nonEmpty (Just modelBaseUrl)
  case resolved of
    Just value -> normalizeAzureBaseUrl value
    Nothing ->
      failWith
        "Azure OpenAI base URL is required. Set AZURE_OPENAI_BASE_URL or AZURE_OPENAI_RESOURCE_NAME, or pass azureBaseUrl, azureResourceName, or model.baseUrl."

-- | 解析出的端点。
data AzureConfig = AzureConfig
  { azureBaseUrl :: !Text
  , azureApiVersion :: !Text
  }
  deriving (Eq, Show)

-- | 基础网址与 API 版本。版本取显式值、AZURE_OPENAI_API_VERSION，最后是 "v1"。
resolveAzureConfig :: Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe ProviderEnv -> IO AzureConfig
resolveAzureConfig modelBaseUrl explicitBaseUrl explicitResourceName explicitApiVersion env = do
  baseUrl <- resolveAzureBaseUrl modelBaseUrl explicitBaseUrl explicitResourceName env
  envVersion <- getProviderEnvValue "AZURE_OPENAI_API_VERSION" env
  let apiVersion = case nonEmpty explicitApiVersion of
        Just value -> value
        Nothing -> maybe defaultAzureApiVersion id envVersion
  pure AzureConfig {azureBaseUrl = baseUrl, azureApiVersion = apiVersion}
