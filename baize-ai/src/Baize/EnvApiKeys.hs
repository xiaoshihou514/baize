-- 环境变量中的 API 密钥，对应上游 env-api-keys.ts。
--
-- 『findEnvKeys』只报告真正的 API 密钥变量，不含 AWS 配置、Google ADC 这类环境凭据；
-- 『getEnvApiKey』在 Vertex 与 Bedrock 的环境凭据齐全时返回占位值 "<authenticated>"。
--
-- 与上游的差异：上游把 ADC 文件是否存在的结果缓存在进程里；这里每次都检查文件。
-- 带 In 后缀的函数从给定的认证环境读取，便于测试。
module Baize.EnvApiKeys
  ( -- * Anthropic 的环境变量
    anthropicAuthTokenEnv
  , anthropicOAuthTokenEnv
  , anthropicApiKeyEnv
  , anthropicFederationRuleIdEnv
  , anthropicOrganizationIdEnv
  , anthropicServiceAccountIdEnv
  , anthropicIdentityTokenFileEnv
  , anthropicWorkspaceIdEnv
    -- * 查找
  , apiKeyEnvVars
  , ambientCredentialsMarker
  , providerEnvContext
  , findEnvKeys
  , findEnvKeysIn
  , getEnvApiKey
  , getEnvApiKeyIn
  ) where

import Baize.Auth (defaultAuthContext)
import Baize.Auth.Types (AuthContext (..))
import Baize.Options (ProviderEnv)
import Baize.ProviderEnv (getProviderEnvValue)
import Control.Monad (filterM)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T

anthropicAuthTokenEnv, anthropicOAuthTokenEnv, anthropicApiKeyEnv :: Text
anthropicAuthTokenEnv = "ANTHROPIC_AUTH_TOKEN"
anthropicOAuthTokenEnv = "ANTHROPIC_OAUTH_TOKEN"
anthropicApiKeyEnv = "ANTHROPIC_API_KEY"

anthropicFederationRuleIdEnv, anthropicOrganizationIdEnv, anthropicServiceAccountIdEnv :: Text
anthropicFederationRuleIdEnv = "ANTHROPIC_FEDERATION_RULE_ID"
anthropicOrganizationIdEnv = "ANTHROPIC_ORGANIZATION_ID"
anthropicServiceAccountIdEnv = "ANTHROPIC_SERVICE_ACCOUNT_ID"

anthropicIdentityTokenFileEnv, anthropicWorkspaceIdEnv :: Text
anthropicIdentityTokenFileEnv = "ANTHROPIC_IDENTITY_TOKEN_FILE"
anthropicWorkspaceIdEnv = "ANTHROPIC_WORKSPACE_ID"

-- | 环境凭据齐全、但没有密钥本身时『getEnvApiKey』返回的占位值。
ambientCredentialsMarker :: Text
ambientCredentialsMarker = "<authenticated>"

-- | 能为一个提供商提供 API 密钥的环境变量，按优先顺序。未知的提供商为 Nothing。
--
-- ANTHROPIC_AUTH_TOKEN 参与发现与状态显示，但『getEnvApiKey』跳过它：它必须作为
-- Authorization: Bearer 发送。Qwen Token Plan 先查各套餐自己的变量，再查两个套餐曾经共用的地区变量。
apiKeyEnvVars :: Text -> Maybe [Text]
apiKeyEnvVars provider = case provider of
  "github-copilot" -> Just ["COPILOT_GITHUB_TOKEN"]
  "anthropic" -> Just [anthropicAuthTokenEnv, anthropicOAuthTokenEnv, anthropicApiKeyEnv]
  "ant-ling" -> one "ANT_LING_API_KEY"
  "qwen-token-plan" -> Just ["QWEN_TOKEN_PLAN_TEAM_API_KEY", "QWEN_TOKEN_PLAN_API_KEY"]
  "qwen-token-plan-cn" -> Just ["QWEN_TOKEN_PLAN_TEAM_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY"]
  "qwen-token-plan-individual" -> Just ["QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY", "QWEN_TOKEN_PLAN_API_KEY"]
  "qwen-token-plan-individual-cn" -> Just ["QWEN_TOKEN_PLAN_INDIVIDUAL_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY"]
  "openai" -> one "OPENAI_API_KEY"
  "azure" -> one "AZURE_OPENAI_API_KEY"
  "nvidia" -> one "NVIDIA_API_KEY"
  "deepseek" -> one "DEEPSEEK_API_KEY"
  "google" -> one "GEMINI_API_KEY"
  "google-vertex" -> one "GOOGLE_CLOUD_API_KEY"
  "groq" -> one "GROQ_API_KEY"
  "cerebras" -> one "CEREBRAS_API_KEY"
  "xai" -> one "XAI_API_KEY"
  "typesafe" -> one "TYPESAFE_API_KEY"
  "radius" -> one "RADIUS_API_KEY"
  "openrouter" -> one "OPENROUTER_API_KEY"
  "vercel-ai-gateway" -> one "AI_GATEWAY_API_KEY"
  "zai" -> one "ZAI_API_KEY"
  "zai-coding-cn" -> one "ZAI_CODING_CN_API_KEY"
  "mistral" -> one "MISTRAL_API_KEY"
  "minimax" -> one "MINIMAX_API_KEY"
  "minimax-cn" -> one "MINIMAX_CN_API_KEY"
  "moonshotai" -> one "MOONSHOT_API_KEY"
  "moonshotai-cn" -> one "MOONSHOT_API_KEY"
  "huggingface" -> one "HF_TOKEN"
  "fireworks" -> one "FIREWORKS_API_KEY"
  "together" -> one "TOGETHER_API_KEY"
  "baseten" -> one "BASETEN_API_KEY"
  "opencode" -> one "OPENCODE_API_KEY"
  "opencode-go" -> one "OPENCODE_API_KEY"
  "kimi-coding" -> one "KIMI_API_KEY"
  "meta" -> one "META_API_KEY"
  "cloudflare-workers-ai" -> one "CLOUDFLARE_API_KEY"
  "cloudflare-ai-gateway" -> one "CLOUDFLARE_API_KEY"
  "xiaomi" -> one "XIAOMI_API_KEY"
  "xiaomi-token-plan-cn" -> one "XIAOMI_TOKEN_PLAN_CN_API_KEY"
  "xiaomi-token-plan-ams" -> one "XIAOMI_TOKEN_PLAN_AMS_API_KEY"
  "xiaomi-token-plan-sgp" -> one "XIAOMI_TOKEN_PLAN_SGP_API_KEY"
  _ -> Nothing
  where
    one name = Just [name]

-- | 由提供商作用域的 env 覆盖与进程环境组成的认证环境，与上游的 getProviderEnvValue 一致：
-- 覆盖优先，空串视为未设置。文件检查用本地文件系统。
providerEnvContext :: Maybe ProviderEnv -> AuthContext
providerEnvContext env = defaultAuthContext {ctxEnv = (`getProviderEnvValue` env)}

-- | 已设置的、能提供 API 密钥的环境变量；一个都没有时为 Nothing。
findEnvKeys :: Text -> Maybe ProviderEnv -> IO (Maybe [Text])
findEnvKeys provider env = findEnvKeysIn (providerEnvContext env) provider

-- | 同『findEnvKeys』，从给定的认证环境读取。
findEnvKeysIn :: AuthContext -> Text -> IO (Maybe [Text])
findEnvKeysIn context provider = case apiKeyEnvVars provider of
  Nothing -> pure Nothing
  Just names -> do
    found <- filterM (fmap isJust . ctxEnv context) names
    pure (if null found then Nothing else Just found)

-- | 从已知的环境变量取一个提供商的 API 密钥，例如 OPENAI_API_KEY。
--
-- Vertex 在 ADC 文件、项目与位置齐全时、Bedrock 在任一 AWS 凭据来源存在时返回
-- 『ambientCredentialsMarker』。
getEnvApiKey :: Text -> Maybe ProviderEnv -> IO (Maybe Text)
getEnvApiKey provider env = getEnvApiKeyIn (providerEnvContext env) provider

-- | 同『getEnvApiKey』，从给定的认证环境读取。
getEnvApiKeyIn :: AuthContext -> Text -> IO (Maybe Text)
getEnvApiKeyIn context provider = do
  found <- findEnvKeysIn context provider
  let apiKeyVar = case found of
        Just names
          | provider == "anthropic" -> firstWhere (/= anthropicAuthTokenEnv) names
          | otherwise -> firstWhere (const True) names
        Nothing -> Nothing
  fromKey <- maybe (pure Nothing) (ctxEnv context) apiKeyVar
  case fromKey of
    Just key -> pure (Just key)
    Nothing -> ambient
  where
    env = ctxEnv context
    has name = isJust <$> env name
    anyM [] = pure False
    anyM (check : rest) = check >>= \ok -> if ok then pure True else anyM rest
    firstWhere test names = case filter test names of
      (name : _) -> Just name
      [] -> Nothing
    marker ok = pure (if ok then Just ambientCredentialsMarker else Nothing)
    ambient = case provider of
      "google-vertex" -> do
        credentialsPath <- env "GOOGLE_APPLICATION_CREDENTIALS"
        hasCredentials <- ctxFileExists context (maybe defaultAdcPath T.unpack credentialsPath)
        hasProject <- anyM [has "GOOGLE_CLOUD_PROJECT", has "GCLOUD_PROJECT"]
        hasLocation <- has "GOOGLE_CLOUD_LOCATION"
        marker (hasCredentials && hasProject && hasLocation)
      "amazon-bedrock" ->
        anyM
          [ has "AWS_PROFILE"
          , (&&) <$> has "AWS_ACCESS_KEY_ID" <*> has "AWS_SECRET_ACCESS_KEY"
          , has "AWS_BEARER_TOKEN_BEDROCK"
          , has "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI"
          , has "AWS_CONTAINER_CREDENTIALS_FULL_URI"
          , has "AWS_WEB_IDENTITY_TOKEN_FILE"
          ]
          >>= marker
      _ -> pure Nothing

-- gcloud 的默认 ADC 文件。
defaultAdcPath :: FilePath
defaultAdcPath = "~/.config/gcloud/application_default_credentials.json"
