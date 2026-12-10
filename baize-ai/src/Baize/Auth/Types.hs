-- 认证的类型，对应上游 auth/types.ts。
--
-- 上游的约束"apiKey 与 oauth 至少有一个"只写在注释里；这里是类型『ProviderAuth』的三个构造子，
-- 没有认证的提供商构造不出来。
module Baize.Auth.Types
  ( ModelAuth (..)
  , emptyModelAuth
  , ApiKeyCredential (..)
  , OAuthCredential (..)
  , Credential (..)
  , CredentialType (..)
  , credentialTypeText
  , credentialType
  , CredentialInfo (..)
  , CredentialStore (..)
  , AuthContext (..)
  , AuthResult (..)
  , AuthCheck (..)
  , SelectOption (..)
  , PromptKind (..)
  , AuthPrompt (..)
  , AuthInfoLink (..)
  , AuthEvent (..)
  , AuthInteraction (..)
  , ProviderAuthInteraction (..)
  , AuthInput (..)
  , ApiKeyAuth (..)
  , LoginOptions (..)
  , defaultLoginOptions
  , OAuthAuth (..)
  , ProviderAuth (..)
  , providerApiKeyAuth
  , providerOAuth
  ) where

import Baize.Abort (AbortSignal)
import Baize.Json (JsonObject)
import Baize.Options (ProviderEnv, ProviderHeaders)
import Data.Text (Text)

-- | 一次模型请求的认证。不能表示成 apiKey、headers 或 baseUrl 的东西是提供商配置，不是认证。
data ModelAuth = ModelAuth
  { authApiKey :: Maybe Text
  , authHeaders :: Maybe ProviderHeaders
  , authBaseUrl :: Maybe Text
  }
  deriving (Eq, Show)

-- | 什么都没有的认证：无需密钥的本地服务用它表示"已配置"。
emptyModelAuth :: ModelAuth
emptyModelAuth = ModelAuth Nothing Nothing Nothing

-- | 存储的 API 密钥凭据。『akEnv』存提供商作用域的环境与配置值，例如 Cloudflare 的账户与网关 id。
data ApiKeyCredential = ApiKeyCredential
  { akKey :: Maybe Text
  , akEnv :: Maybe ProviderEnv
  }
  deriving (Eq, Show)

-- | 存储的 OAuth 凭据。
data OAuthCredential = OAuthCredential
  { oaRefresh :: !Text
  , oaAccess :: !Text
  , oaExpires :: !Int
  -- ^ 过期时间，Unix 毫秒。
  , oaExtra :: !JsonObject
  -- ^ 提供商自己的其他字段，例如 GitHub Copilot 的企业域名。原样保存。
  }
  deriving (Eq, Show)

-- | 每个提供商一条、带类型标签的凭据，即 auth.json 的形状。
data Credential = ApiKeyCredentialOf !ApiKeyCredential | OAuthCredentialOf !OAuthCredential
  deriving (Eq, Show)

-- | 凭据的类型。
data CredentialType = ApiKeyType | OAuthType
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 凭据类型的线格式："api_key" 或 "oauth"。
credentialTypeText :: CredentialType -> Text
credentialTypeText ApiKeyType = "api_key"
credentialTypeText OAuthType = "oauth"

credentialType :: Credential -> CredentialType
credentialType ApiKeyCredentialOf {} = ApiKeyType
credentialType OAuthCredentialOf {} = OAuthType

-- | 不含机密的凭据元数据，用于账户与状态的列举。
data CredentialInfo = CredentialInfo
  { infoProviderId :: !Text
  , infoType :: !CredentialType
  }
  deriving (Eq, Show)

-- | 应用自有的凭据存储，按提供商 id 存，每个提供商一条。
--
-- 『csModify』是唯一的写入路径：每次修改都是串行的读-改-写。刷新 OAuth 令牌在它里面进行，
-- 所以并发的请求不会把一个已经轮换的令牌刷新两次。读不到时返回 Nothing；只在存储本身失败时抛异常。
data CredentialStore = CredentialStore
  { csRead :: Text -> AbortSignal -> IO (Maybe Credential)
  -- ^ 读取存储的凭据，可能已经过期。
  , csList :: AbortSignal -> IO [CredentialInfo]
  -- ^ 列出元数据，不解析也不暴露机密。
  , csModify :: Text -> (Maybe Credential -> IO (Maybe Credential)) -> AbortSignal -> IO (Maybe Credential)
  -- ^ 串行的写入：函数看到当前凭据，返回新凭据，或者 Nothing 表示不改。返回写入后的凭据。
  , csDelete :: Text -> AbortSignal -> IO ()
  -- ^ 删除凭据（登出），与修改串行。
  }

-- | 认证解析所需的环境访问。可以注入，便于测试。
data AuthContext = AuthContext
  { ctxEnv :: Text -> IO (Maybe Text)
  -- ^ 环境变量；空白值视为未设置。
  , ctxFileExists :: FilePath -> IO Bool
  -- ^ 文件是否存在；支持开头的 ~。
  }

-- | 为一个模型解析认证的结果。
data AuthResult = AuthResult
  { resultAuth :: !ModelAuth
  , resultEnv :: Maybe ProviderEnv
  -- ^ 从凭据与环境解析出的提供商作用域的值。
  , resultSource :: Maybe Text
  -- ^ 供状态界面显示的来源，例如 "ANTHROPIC_API_KEY"、"OAuth"。
  }
  deriving (Eq, Show)

-- | 认证是否已配置，以及来源。
data AuthCheck = AuthCheck
  { checkSource :: Maybe Text
  , checkType :: !CredentialType
  }
  deriving (Eq, Show)

-- | 选择题的一个选项。
data SelectOption = SelectOption
  { optionId :: !Text
  , optionLabel :: !Text
  , optionDescription :: Maybe Text
  }
  deriving (Eq, Show)

-- | 登录时向用户显示的提示种类。
data PromptKind
  = PromptText !Text (Maybe Text)
  -- ^ 普通文字输入：消息与占位符。
  | PromptSecret !Text (Maybe Text)
  -- ^ 机密输入。
  | PromptSelect !Text [SelectOption]
  -- ^ 选择题，返回选中选项的 id。
  | PromptManualCode !Text (Maybe Text)
  -- ^ 手工粘贴授权码；与本地回调服务器竞速，回调先到时提示被取消。
  deriving (Eq, Show)

-- | 一个提示。『promptSignal』让登录流程在带外事件解决这一步时取消提示。
data AuthPrompt = AuthPrompt
  { promptKind :: !PromptKind
  , promptSignal :: Maybe AbortSignal
  }

-- | 说明信息里的链接。
data AuthInfoLink = AuthInfoLink
  { linkUrl :: !Text
  , linkLabel :: Maybe Text
  }
  deriving (Eq, Show)

-- | 登录过程中给用户的通知。
data AuthEvent
  = AuthInfo !Text [AuthInfoLink]
  | AuthUrl !Text (Maybe Text)
  -- ^ 让用户打开的网址与说明。
  | AuthDeviceCode
      { deviceUserCode :: !Text
      , deviceVerificationUri :: !Text
      , deviceOpenBrowserOnConfirm :: Maybe Bool
      , deviceCopyCodeOnConfirm :: Maybe Bool
      , deviceIntervalSeconds :: Maybe Int
      , deviceExpiresInSeconds :: Maybe Int
      }
  | AuthProgress !Text
  deriving (Eq, Show)

-- | 登录交互：API 密钥与 OAuth 流程共用。『interactionPrompt』取消时抛异常。
data AuthInteraction = AuthInteraction
  { interactionSignal :: Maybe AbortSignal
  , interactionPrompt :: AuthPrompt -> IO Text
  , interactionNotify :: AuthEvent -> IO ()
  }

-- | 交给提供商登录实现的交互：取消信号总是存在。
data ProviderAuthInteraction = ProviderAuthInteraction
  { providerSignal :: !AbortSignal
  , providerPrompt :: AuthPrompt -> IO Text
  , providerNotify :: AuthEvent -> IO ()
  }

-- | API 密钥认证的检查与解析的输入。
data AuthInput = AuthInput
  { inputContext :: AuthContext
  , inputCredential :: Maybe ApiKeyCredential
  , inputSignal :: AbortSignal
  }

-- | API 密钥认证：存储的密钥与提供商环境，加上环境中的来源（环境变量、AWS 配置、ADC 文件）。
data ApiKeyAuth = ApiKeyAuth
  { apiKeyName :: !Text
  -- ^ 显示名，例如 "Anthropic API key"。
  , apiKeyLogin :: Maybe (ProviderAuthInteraction -> IO ApiKeyCredential)
  -- ^ 交互式设置；没有时只能从环境取得。
  , apiKeyCheck :: Maybe (AuthInput -> IO (Maybe AuthCheck))
  -- ^ 没有副作用的可用性检查；没有时用解析代替检查。
  , apiKeyResolve :: AuthInput -> IO (Maybe AuthResult)
  -- ^ 解析认证；Nothing 表示未配置。
  }

-- | 应用提供给登录的上下文。
data LoginOptions = LoginOptions
  { loginDeviceId :: Maybe (IO Text)
  -- ^ 这个应用安装的稳定 id，例如作为 OpenAI 的代理宿主 id。
  , loginAgentName :: Maybe Text
  -- ^ 应用在登录时的自称，默认是 pi。
  }

defaultLoginOptions :: LoginOptions
defaultLoginOptions = LoginOptions Nothing Nothing

-- | OAuth 认证。『oauthRefresh』与『oauthToAuth』分开，让集合负责加锁的刷新：
-- 刷新产生新凭据，toAuth 从最终存下的凭据导出请求认证。
data OAuthAuth = OAuthAuth
  { oauthName :: !Text
  , oauthIsSubscription :: !Bool
  , oauthLoginLabel :: Maybe Text
  , oauthSignedInLabel :: Maybe Text
  , oauthLogin :: ProviderAuthInteraction -> LoginOptions -> IO OAuthCredential
  , oauthRefresh :: OAuthCredential -> AbortSignal -> IO OAuthCredential
  -- ^ 用刷新令牌换新令牌。网络调用，失败时抛异常。
  , oauthToAuth :: OAuthCredential -> IO ModelAuth
  -- ^ 从有效凭据导出请求认证，包括按凭据而定的 baseUrl（GitHub Copilot）。
  }

-- | 提供商的认证：至少有 API 密钥与 OAuth 中的一种。
data ProviderAuth
  = ApiKeyOnly !ApiKeyAuth
  | OAuthOnly !OAuthAuth
  | ApiKeyAndOAuth !ApiKeyAuth !OAuthAuth

-- | 提供商的 API 密钥认证，如果有。
providerApiKeyAuth :: ProviderAuth -> Maybe ApiKeyAuth
providerApiKeyAuth (ApiKeyOnly apiKey) = Just apiKey
providerApiKeyAuth OAuthOnly {} = Nothing
providerApiKeyAuth (ApiKeyAndOAuth apiKey _) = Just apiKey

-- | 提供商的 OAuth 认证，如果有。
providerOAuth :: ProviderAuth -> Maybe OAuthAuth
providerOAuth ApiKeyOnly {} = Nothing
providerOAuth (OAuthOnly oauth) = Just oauth
providerOAuth (ApiKeyAndOAuth _ oauth) = Just oauth
