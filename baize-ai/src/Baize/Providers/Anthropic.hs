-- Anthropic 提供商，对应上游 providers/anthropic.ts。
module Baize.Providers.Anthropic
  ( anthropicProvider
  , anthropicApiKeyAuth
  ) where

import Baize.Abort (throwIfAborted)
import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Auth.Types
import Baize.EnvApiKeys
import Baize.OAuth.Anthropic (anthropicOAuth)
import Baize.Options (ProviderHeaders (..))
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (bearer, builtinProviderOptions, chatByApi, oauthLabels)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- | Anthropic 提供商：API 密钥、Bearer 令牌、工作负载身份联合，或 Claude Pro/Max 订阅登录。
anthropicProvider :: IO Provider
anthropicProvider =
  createProvider $
    builtinProviderOptions
      "anthropic"
      "Anthropic"
      (Just "https://api.anthropic.com")
      (ApiKeyAndOAuth anthropicApiKeyAuth (oauthLabels "Anthropic (Claude Pro/Max)" True Nothing Nothing anthropicOAuth))
      (chatByApi [someChatApi anthropicMessagesApi])

-- | Anthropic 的 API 密钥认证。来源的优先顺序：存储的密钥；ANTHROPIC_AUTH_TOKEN（作为
-- Authorization: Bearer 发送）；ANTHROPIC_OAUTH_TOKEN 与 ANTHROPIC_API_KEY；最后是工作负载身份联合。
--
-- 身份联合由 Anthropic 用身份令牌换取短期访问令牌并自行刷新。它排在最后，所以密钥与
-- ANTHROPIC_AUTH_TOKEN 仍然优先，与 SDK 一致。联合的各个 id 是提供商配置而不是认证，放在 env 里。
anthropicApiKeyAuth :: ApiKeyAuth
anthropicApiKeyAuth =
  ApiKeyAuth
    { apiKeyName = "Anthropic API key"
    , apiKeyLogin = Just $ \interaction -> do
        throwIfAborted (providerSignal interaction)
        key <- providerPrompt interaction (AuthPrompt (PromptSecret "Enter Anthropic API key" Nothing) Nothing)
        throwIfAborted (providerSignal interaction)
        pure ApiKeyCredential {akKey = Just key, akEnv = Nothing}
    , apiKeyCheck = Nothing
    , apiKeyResolve = resolve
    }
  where
    resolve input = do
      let signal = inputSignal input
          env name = do
            value <- ctxEnv (inputContext input) name
            throwIfAborted signal
            pure value
      throwIfAborted signal
      case inputCredential input of
        Just credential
          | Just key <- akKey credential
          , not (T.null key) ->
              pure (Just (AuthResult emptyModelAuth {authApiKey = Just key} (akEnv credential) (Just "stored credential")))
        _ ->
          env anthropicAuthTokenEnv >>= \case
            Just token ->
              pure
                ( Just
                    ( AuthResult
                        emptyModelAuth {authHeaders = Just (ProviderHeaders [("Authorization", Just (bearer token))])}
                        Nothing
                        (Just anthropicAuthTokenEnv)
                    )
                )
            Nothing -> firstKey env [anthropicOAuthTokenEnv, anthropicApiKeyEnv]
    firstKey env [] = federation env
    firstKey env (name : rest) =
      env name >>= \case
        Just key -> pure (Just (AuthResult emptyModelAuth {authApiKey = Just key} Nothing (Just name)))
        Nothing -> firstKey env rest
    federation env = do
      required <- collect env [anthropicFederationRuleIdEnv, anthropicOrganizationIdEnv, anthropicIdentityTokenFileEnv]
      case required of
        Nothing -> pure Nothing
        Just values -> do
          optional <- mapM (\name -> fmap (name,) <$> env name) [anthropicServiceAccountIdEnv, anthropicWorkspaceIdEnv]
          let federationEnv = Map.fromList (values ++ [entry | Just entry <- optional])
          pure (Just (AuthResult emptyModelAuth (Just federationEnv) (Just "workload identity federation")))
    -- 三个必需的值逐个读取，缺一个就停止。
    collect _ [] = pure (Just [])
    collect env (name : rest) =
      env name >>= \case
        Nothing -> pure Nothing
        Just value -> fmap ((name, value) :) <$> collect env rest
