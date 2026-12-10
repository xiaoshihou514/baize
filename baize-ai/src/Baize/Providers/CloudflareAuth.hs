-- Cloudflare 的认证，对应上游 providers/cloudflare-auth.ts：API 密钥加上账户 id（AI Gateway 还要网关 id）。
module Baize.Providers.CloudflareAuth
  ( cloudflareWorkersAIAuth
  , cloudflareAIGatewayAuth
  , cloudflareAccountIdEnv
  , cloudflareGatewayIdEnv
  ) where

import Baize.Abort (throwIfAborted)
import Baize.Auth.Types
import Baize.Options (ProviderEnv, ProviderHeaders (..))
import Baize.Providers.Common (bearer)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T

cloudflareApiKeyEnv :: Text
cloudflareApiKeyEnv = "CLOUDFLARE_API_KEY"

-- | 账户 id 的环境变量名，也是 baseUrl 里的占位符名。
cloudflareAccountIdEnv :: Text
cloudflareAccountIdEnv = "CLOUDFLARE_ACCOUNT_ID"

-- | 网关 id 的环境变量名，也是 baseUrl 里的占位符名。
cloudflareGatewayIdEnv :: Text
cloudflareGatewayIdEnv = "CLOUDFLARE_GATEWAY_ID"

-- 两种 Cloudflare 认证。
data CloudflareAuthKind = WorkersAI | AIGateway
  deriving (Eq)

-- 解析出的密钥、提供商作用域的值与来源。
data ResolvedCloudflare = ResolvedCloudflare
  { resolvedApiKey :: Text
  , resolvedEnv :: ProviderEnv
  , resolvedSource :: Text
  }

-- 逐字段合并：凭据里有这个值（即使是空串）就用它，否则读环境。只带密钥的凭据
-- 仍然从环境取得账户与网关 id。
resolveValue :: Text -> AuthInput -> IO (Maybe Text)
resolveValue name input = case fromCredential of
  Just value -> pure (Just value)
  Nothing -> do
    throwIfAborted (inputSignal input)
    value <- ctxEnv (inputContext input) name
    throwIfAborted (inputSignal input)
    pure value
  where
    fromCredential = case inputCredential input of
      Nothing -> Nothing
      Just credential
        | name == cloudflareApiKeyEnv -> akKey credential
        | otherwise -> akEnv credential >>= Map.lookup name

resolveCloudflareEnv :: CloudflareAuthKind -> AuthInput -> IO (Maybe ResolvedCloudflare)
resolveCloudflareEnv kind input = do
  apiKey <- resolveValue cloudflareApiKeyEnv input
  accountId <- resolveValue cloudflareAccountIdEnv input
  gatewayId <- if kind == AIGateway then resolveValue cloudflareGatewayIdEnv input else pure Nothing
  let present = maybe False (not . T.null)
  pure $ case (apiKey, accountId) of
    (Just key, Just account)
      | present apiKey && present accountId && (kind /= AIGateway || present gatewayId) ->
          Just
            ResolvedCloudflare
              { resolvedApiKey = key
              , resolvedEnv =
                  Map.fromList ((cloudflareAccountIdEnv, account) : [(cloudflareGatewayIdEnv, gateway) | Just gateway <- [gatewayId], not (T.null gateway)])
              , resolvedSource = if isJust (inputCredential input) then "stored credential" else cloudflareApiKeyEnv
              }
    _ -> Nothing

-- 提示输入一段机密或文字。
ask :: ProviderAuthInteraction -> PromptKind -> IO Text
ask interaction kind = providerPrompt interaction (AuthPrompt kind Nothing)

-- | Workers AI 的认证：API 密钥作为请求的密钥，账户 id 放在提供商作用域的 env 里。
cloudflareWorkersAIAuth :: ApiKeyAuth
cloudflareWorkersAIAuth =
  ApiKeyAuth
    { apiKeyName = "Cloudflare API key"
    , apiKeyLogin = Just $ \interaction -> do
        key <- ask interaction (PromptSecret "Enter Cloudflare API key" Nothing)
        accountId <- ask interaction (PromptText "Enter Cloudflare account ID" Nothing)
        pure ApiKeyCredential {akKey = Just key, akEnv = Just (Map.singleton cloudflareAccountIdEnv accountId)}
    , apiKeyCheck = Nothing
    , apiKeyResolve = \input ->
        fmap
          (\resolved -> AuthResult emptyModelAuth {authApiKey = Just (resolvedApiKey resolved)} (Just (resolvedEnv resolved)) (Just (resolvedSource resolved)))
          <$> resolveCloudflareEnv WorkersAI input
    }

-- | AI Gateway 的认证：密钥放在 cf-aig-authorization 头里，并抑制 Authorization 与 x-api-key；
-- 账户与网关 id 放在提供商作用域的 env 里。
cloudflareAIGatewayAuth :: ApiKeyAuth
cloudflareAIGatewayAuth =
  ApiKeyAuth
    { apiKeyName = "Cloudflare API key"
    , apiKeyLogin = Just $ \interaction -> do
        key <- ask interaction (PromptSecret "Enter Cloudflare API key" Nothing)
        accountId <- ask interaction (PromptText "Enter Cloudflare account ID" Nothing)
        gatewayId <- ask interaction (PromptText "Enter Cloudflare AI Gateway ID" Nothing)
        pure
          ApiKeyCredential
            { akKey = Just key
            , akEnv = Just (Map.fromList [(cloudflareAccountIdEnv, accountId), (cloudflareGatewayIdEnv, gatewayId)])
            }
    , apiKeyCheck = Nothing
    , apiKeyResolve = \input ->
        fmap
          ( \resolved ->
              AuthResult
                emptyModelAuth
                  { authHeaders =
                      Just
                        ( ProviderHeaders
                            [ ("cf-aig-authorization", Just (bearer (resolvedApiKey resolved)))
                            , ("Authorization", Nothing)
                            , ("x-api-key", Nothing)
                            ]
                        )
                  }
                (Just (resolvedEnv resolved))
                (Just (resolvedSource resolved))
          )
          <$> resolveCloudflareEnv AIGateway input
    }
