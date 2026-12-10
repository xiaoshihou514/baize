-- OpenRouter 提供商，对应上游 providers/openrouter.ts。
module Baize.Providers.OpenRouter
  ( openrouterProvider
  , openRouterBaseUrl
  , personalizeOpenRouterCatalog
  ) where

import Baize.Abort (withAnyOfSignals, withTimeoutSignal)
import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Api.OpenRouterChatImages (openRouterChatImagesApi)
import Baize.Api.OpenRouterImages (openRouterImagesApi)
import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Auth (envApiKeyAuth)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Fetch
import Baize.Http (readBody)
import Baize.OAuth.OpenRouter (openRouterOAuth)
import Baize.Provider
import Baize.Providers.Common (bearer, builtinProviderOptions, chatByApi, oauthLabels)
import Baize.Providers.OpenRouterApi
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as B
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | OpenRouter 的默认 baseUrl。
openRouterBaseUrl :: Text
openRouterBaseUrl = "https://openrouter.ai/api/v1"

-- | OpenRouter 提供商：聊天（Anthropic Messages 与 OpenAI Completions）、两种图像 API，
-- 以及 /api/v1/systemone 上的 TypeSafe System One 分类。
openrouterProvider :: IO Provider
openrouterProvider =
  createProvider
    ( builtinProviderOptions
        "openrouter"
        "OpenRouter"
        (Just openRouterBaseUrl)
        ( ApiKeyAndOAuth
            (envApiKeyAuth "OpenRouter API key" ["OPENROUTER_API_KEY"])
            (oauthLabels "OpenRouter OAuth" False (Just "Sign in with OpenRouter") Nothing openRouterOAuth)
        )
        (chatByApi [someChatApi anthropicMessagesApi, someChatApi openAICompletionsApi])
    )
      { cpImages =
          Map.fromList
            [ (imageApiText OpenrouterChatImages, openRouterChatImagesApi)
            , (imageApiText OpenrouterImages, openRouterImagesApi)
            ]
      , cpClassifiers = Map.fromList [(classifierApiText TypesafeSystemOne, typesafeSystemOneApi)]
      }

-- 请求用户模型列表的超时。
userModelsTimeoutMs :: Int
userModelsTimeoutMs = 15_000

-- | 把 OpenRouter 的目录限制为这个密钥能用的聊天模型，并换上 GET /models/user 给出的该密钥的
-- 限制与价格。图像与分类模型原样返回；缺少的限制沿用目录的值。请求用提供商配置的 baseUrl，
-- 所以地区端点（例如 https://us.openrouter.ai/api/v1）按地区过滤。端点拒绝密钥（401/403）
-- 或不存在（404，例如配置了代理）时目录原样返回。没有凭据时不发请求。
personalizeOpenRouterCatalog :: Fetch -> [AnyModel] -> RefreshModelsContext -> IO [AnyModel]
personalizeOpenRouterCatalog fetch catalog context = case credentialKey of
  Nothing -> pure catalog
  Just key -> do
    let url = T.dropWhileEnd (== '/') (maybe openRouterBaseUrl id (refreshBaseUrl context)) <> "/models/user"
    (status, body) <-
      withTimeoutSignal userModelsTimeoutMs $ \timeout ->
        withAnyOfSignals [refreshSignal context, timeout] $ \signal -> do
          response <-
            runFetch
              fetch
              HttpRequest
                { requestMethod = "GET"
                , requestUrl = url
                , requestHeaders = [("accept", "application/json"), ("authorization", bearer key)]
                , requestBody = B.empty
                , requestSignal = signal
                }
          bytes <- readBody response
          pure (responseStatusCode response, bytes)
    if
      | status `elem` [401, 403, 404] -> pure catalog
      | status < 200 || status >= 300 -> failWith ("OpenRouter model list request failed: " <> T.pack (show status))
      | otherwise -> case A.decodeStrict body >>= A.parseMaybe listEntries of
          Nothing -> failWith "Invalid OpenRouter model list response"
          Just entries -> pure (concatMap (personalize (Map.fromList [(ormId entry, entry) | entry <- entries])) catalog)
  where
    credentialKey = case refreshCredential context of
      Just (OAuthCredentialOf credential) -> nonEmpty (oaAccess credential)
      Just (ApiKeyCredentialOf credential) -> akKey credential >>= nonEmpty
      Nothing -> Nothing
    nonEmpty value = if T.null value then Nothing else Just value
    -- 只要求 data 是数组；其中 id 不是字符串的条目被跳过。
    listEntries = A.withObject "OpenRouter model list" $ \o -> case KeyMap.lookup "data" o of
      Just (A.Array values) -> pure (mapMaybe (A.parseMaybe A.parseJSON) (toList values))
      _ -> fail "data is not an array"
    personalize allowed = \case
      AnyChat (SomeModel model) -> case Map.lookup (modelIdOf model) allowed of
        Nothing -> []
        Just entry ->
          let positive = \case
                Just value | value > 0 -> Just value
                _ -> Nothing
              topProvider field = ormTopProvider entry >>= field
              updated fields =
                fields
                  { mfContextWindow = maybe (mfContextWindow fields) id (positive (topProvider otpContextLength) `orElse` positive (ormContextLength entry))
                  , mfMaxTokens = maybe (mfMaxTokens fields) id (positive (topProvider otpMaxCompletionTokens))
                  , mfCost = maybe (mfCost fields) (openRouterCost . Just) (ormPricing entry)
                  }
           in [AnyChat (SomeModel (mapModelFields updated model))]
      other -> [other]
    orElse (Just value) _ = Just value
    orElse Nothing fallback = fallback
