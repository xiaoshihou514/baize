-- Amazon Bedrock 提供商，对应上游 providers/amazon-bedrock.ts。
module Baize.Providers.AmazonBedrock
  ( amazonBedrockProvider
  , bedrockAuth
  ) where

import Baize.Abort (throwIfAborted)
import Baize.Api.BedrockConverseStream (bedrockConverseStreamApi)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | Amazon Bedrock 提供商。没有默认的 baseUrl：端点由模型与区域决定。
amazonBedrockProvider :: IO Provider
amazonBedrockProvider =
  createProvider $
    builtinProviderOptions
      "amazon-bedrock"
      "Amazon Bedrock"
      Nothing
      (ApiKeyOnly bedrockAuth)
      (chatByApi [someChatApi bedrockConverseStreamApi])

-- | Bedrock 接受 Bearer 令牌或 AWS 的默认凭据链。登录可以存下令牌或选定的配置档；
-- 解析也会检测环境中的 AWS 凭据，但不把它们复制进凭据存储。
bedrockAuth :: ApiKeyAuth
bedrockAuth =
  ApiKeyAuth
    { apiKeyName = "AWS credentials or bearer token"
    , apiKeyLogin = Just login
    , apiKeyCheck = Nothing
    , apiKeyResolve = resolve
    }
  where
    login interaction = do
      let signal = providerSignal interaction
          prompt kind = providerPrompt interaction (AuthPrompt kind Nothing)
      throwIfAborted signal
      method <-
        prompt
          ( PromptSelect
              "Select Amazon Bedrock authentication method:"
              [ SelectOption "bearer-token" "Bearer token" Nothing
              , SelectOption "aws-profile" "AWS profile" Nothing
              , SelectOption "credential-chain" "Existing AWS credential chain" Nothing
              ]
          )
      throwIfAborted signal
      if method == "bearer-token"
        then do
          key <- prompt (PromptSecret "Enter Amazon Bedrock bearer token" Nothing)
          pure ApiKeyCredential {akKey = Just key, akEnv = Nothing}
        else do
          providerNotify interaction $
            AuthInfo
              "Amazon Bedrock supports AWS profiles, IAM credentials, and role-based credentials."
              [AuthInfoLink "https://docs.aws.amazon.com/sdkref/latest/guide/standardized-credentials.html" (Just "AWS credential provider chain")]
          if
            | method == "aws-profile" -> do
                profile <- prompt (PromptText "Enter AWS profile name" Nothing)
                pure ApiKeyCredential {akKey = Nothing, akEnv = Just (Map.singleton "AWS_PROFILE" profile)}
            | method == "credential-chain" -> do
                _ <- prompt (PromptText "Configure AWS credentials, then press Enter to continue" Nothing)
                pure ApiKeyCredential {akKey = Nothing, akEnv = Nothing}
            | otherwise -> failWith ("Unknown Amazon Bedrock auth method: " <> method)
    resolve input = do
      let signal = inputSignal input
          credential = inputCredential input
          env name = do
            throwIfAborted signal
            value <- ctxEnv (inputContext input) name
            throwIfAborted signal
            pure value
          has name = isJust <$> env name
          ambient :: Text -> IO (Maybe AuthResult)
          ambient source = pure (Just (AuthResult emptyModelAuth Nothing (Just source)))
          storedProfile = credential >>= akEnv >>= Map.lookup "AWS_PROFILE"
      case credential >>= akKey of
        Just key
          | not (T.null key) ->
              pure (Just (AuthResult emptyModelAuth {authApiKey = Just key} (credential >>= akEnv) (Just "stored credential")))
        _ -> do
          bearerToken <- has "AWS_BEARER_TOKEN_BEDROCK"
          if bearerToken
            then ambient "AWS_BEARER_TOKEN_BEDROCK"
            else do
              -- 存储的配置档（即使是空串）优先于环境变量，与上游的 ?? 一致。
              profile <- maybe (env "AWS_PROFILE") (pure . Just) storedProfile
              if maybe False (not . T.null) profile
                then
                  pure
                    ( Just
                        ( AuthResult
                            emptyModelAuth
                            (credential >>= akEnv)
                            (Just (if maybe False (not . T.null) storedProfile then "stored credential" else "AWS_PROFILE"))
                        )
                    )
                else do
                  accessKeys <- (&&) <$> has "AWS_ACCESS_KEY_ID" <*> has "AWS_SECRET_ACCESS_KEY"
                  relativeUri <- has "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI"
                  fullUri <- has "AWS_CONTAINER_CREDENTIALS_FULL_URI"
                  webIdentity <- has "AWS_WEB_IDENTITY_TOKEN_FILE"
                  if
                    | accessKeys -> ambient "AWS access keys"
                    | relativeUri || fullUri -> ambient "ECS task role"
                    | webIdentity -> ambient "web identity token"
                    | otherwise -> pure Nothing
