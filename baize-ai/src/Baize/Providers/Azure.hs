-- Azure 提供商，对应上游 providers/azure.ts 与它用到的 api/azure-openai-config.ts 的端点解析。
--
-- Azure 的模型不带 baseUrl：每个用户一个资源，每次请求解析。Responses 模型由 Azure OpenAI
-- Responses 的实现自己解析；Chat Completions 模型在这里先解析端点与部署名，再交给 OpenAI
-- Completions 的实现。
--
-- 与上游的差异：OpenAI Completions 的选项没有 azureBaseUrl、azureResourceName、azureDeploymentName，
-- 所以这里只从提供商 env（AZURE_OPENAI_BASE_URL、AZURE_OPENAI_RESOURCE_NAME、
-- AZURE_OPENAI_DEPLOYMENT_NAME_MAP）与模型的 baseUrl 解析。
module Baize.Providers.Azure
  ( azureProvider
  , azureStreams
  , resolveAzureBaseUrl
  , normalizeAzureBaseUrl
  , resolveDeploymentName
  , parseDeploymentNameMap
  ) where

import Baize.Api.AzureOpenAIResponses (azureOpenAIResponsesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types (ProviderAuth (..))
import Baize.Errors (failWith)
import Baize.Options
import Baize.Provider
import Baize.ProviderEnv (getProviderEnvValue)
import Baize.Providers.Common (builtinProviderOptions, chatByApi, prepareChatRequest)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.URI (URI (..), URIAuth (..), parseAbsoluteURI, uriToString)

-- | Azure 提供商：AZURE_OPENAI_API_KEY 或存储的密钥。
azureProvider :: IO Provider
azureProvider =
  createProvider $
    builtinProviderOptions
      "azure"
      "Azure"
      Nothing
      (ApiKeyOnly (envApiKeyAuth "Azure OpenAI API key" ["AZURE_OPENAI_API_KEY"]))
      (chatByApi [someChatApi azureOpenAIResponsesApi, someChatApi (azureStreams openAICompletionsApi)])

-- | 在分派之前解析 Azure 的端点与部署名。解析在流的准备阶段进行，所以未配置的端点让流出错，
-- 而不是从 stream 抛出。
azureStreams :: ChatApi api -> ChatApi api
azureStreams = prepareChatRequest $ \model options -> do
  let env = prEnv (streamBase options)
  baseUrl <- resolveAzureBaseUrl (modelBaseUrlOf model) env
  deploymentName <- resolveDeploymentName (modelIdOf model) env
  pure
    ( mapModelFields (\fields -> fields {mfBaseUrl = baseUrl}) model
    , if deploymentName == modelIdOf model then options else withDeploymentName deploymentName options
    )

-- 把部署名作为请求的 model 发送，模型的 id 仍是目录 id。调用方的请求体钩子看到的是改写后的请求体。
withDeploymentName :: Text -> StreamOptions ext -> StreamOptions ext
withDeploymentName deploymentName options =
  options {streamBase = base {prOnPayload = Just hook}}
  where
    base = streamBase options
    hook payload model = do
      let params = case payload of
            A.Object object -> A.Object (KeyMap.insert "model" (A.String deploymentName) object)
            _ -> A.object ["model" A..= deploymentName]
      replaced <- maybe (pure Nothing) (\original -> original params model) (prOnPayload base)
      pure (Just (fromMaybe params replaced))

-- | 解析部署名的映射 "模型 id=部署名,..."：空项与缺少任一边的项被跳过；同一模型 id 以最后一项为准。
parseDeploymentNameMap :: Text -> [(Text, Text)]
parseDeploymentNameMap = mapMaybe entry . T.splitOn ","
  where
    entry raw = case T.splitOn "=" (T.strip raw) of
      -- 与上游的 split("=", 2) 一致：只取前两段。
      (modelId : deploymentName : _)
        | not (T.null modelId) && not (T.null deploymentName) -> Just (T.strip modelId, T.strip deploymentName)
      _ -> Nothing

-- | 模型的部署名：AZURE_OPENAI_DEPLOYMENT_NAME_MAP 里的映射，否则就是模型 id。
resolveDeploymentName :: Text -> Maybe ProviderEnv -> IO Text
resolveDeploymentName modelId env = do
  mapping <- getProviderEnvValue "AZURE_OPENAI_DEPLOYMENT_NAME_MAP" env
  pure $ case mapping >>= lookup modelId . reverse . parseDeploymentNameMap of
    Just deploymentName | not (T.null deploymentName) -> deploymentName
    _ -> modelId

-- | Azure 的 baseUrl：AZURE_OPENAI_BASE_URL，否则由 AZURE_OPENAI_RESOURCE_NAME 构造，否则用模型的 baseUrl。
-- 都没有时失败。
resolveAzureBaseUrl :: Text -> Maybe ProviderEnv -> IO Text
resolveAzureBaseUrl modelBaseUrl env = do
  explicit <- nonEmpty . fmap T.strip <$> getProviderEnvValue "AZURE_OPENAI_BASE_URL" env
  resourceName <- nonEmpty <$> getProviderEnvValue "AZURE_OPENAI_RESOURCE_NAME" env
  let resolved = case (explicit, resourceName) of
        (Just baseUrl, _) -> Just baseUrl
        (Nothing, Just resource) -> Just ("https://" <> resource <> ".openai.azure.com/openai/v1")
        (Nothing, Nothing) | not (T.null modelBaseUrl) -> Just modelBaseUrl
        _ -> Nothing
  case resolved of
    Nothing ->
      failWith
        "Azure OpenAI base URL is required. Set AZURE_OPENAI_BASE_URL or AZURE_OPENAI_RESOURCE_NAME, or pass azureBaseUrl, azureResourceName, or model.baseUrl."
    Just baseUrl -> either failWith pure (normalizeAzureBaseUrl baseUrl)
  where
    nonEmpty (Just value) | not (T.null value) = Just value
    nonEmpty _ = Nothing

-- | 规范化 Azure 的 baseUrl：Azure 主机的基础路径为空、/、/openai 或 /openai/v1/responses 时
-- 换成 /openai/v1 并去掉查询串，让实现能接上 /deployments/<model>/… 与 ?api-version=v1。
-- 不是合法 URL 时给出上游的错误消息。
normalizeAzureBaseUrl :: Text -> Either Text Text
normalizeAzureBaseUrl baseUrl = case parseAbsoluteURI (T.unpack trimmed) of
  Just uri | Just authority <- uriAuthority uri -> Right (stripSlashes (render (adjust authority uri)))
  _ -> Left ("Invalid Azure OpenAI base URL: " <> baseUrl)
  where
    trimmed = stripSlashes (T.strip baseUrl)
    stripSlashes = T.dropWhileEnd (== '/')
    render uri = T.pack (uriToString id uri "")
    adjust authority uri =
      let host = T.toLower (T.pack (uriRegName authority))
          isAzureHost = any (`T.isSuffixOf` host) [".openai.azure.com", ".cognitiveservices.azure.com", ".ai.azure.com"]
          path = stripSlashes (T.pack (uriPath uri))
       in if isAzureHost && path `elem` ["", "/", "/openai", "/openai/v1/responses"]
            then uri {uriPath = "/openai/v1", uriQuery = ""}
            else uri
