-- Google Vertex AI 提供商，对应上游 providers/google-vertex.ts。
module Baize.Providers.GoogleVertex
  ( googleVertexProvider
  , vertexAuth
  , vertexAdcPath
  ) where

import Baize.Abort (throwIfAborted)
import Baize.Api.GoogleVertex (googleVertexApi)
import Baize.Auth.Types
import Baize.Errors (failWith)
import Baize.Provider (Provider, createProvider, someChatApi)
import Baize.Providers.Common (builtinProviderOptions, chatByApi)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | Google Vertex AI 提供商。没有默认的 baseUrl：端点由项目与位置决定。
googleVertexProvider :: IO Provider
googleVertexProvider =
  createProvider $
    builtinProviderOptions
      "google-vertex"
      "Google Vertex AI"
      Nothing
      (ApiKeyOnly vertexAuth)
      (chatByApi [someChatApi googleVertexApi])

-- | gcloud 的默认 ADC 文件。
vertexAdcPath :: Text
vertexAdcPath = "~/.config/gcloud/application_default_credentials.json"

-- | Vertex 接受显式的 API 密钥，或应用默认凭据（`gcloud auth application-default login`）。
-- ADC 还需要项目与位置，实现自己读取它们。
vertexAuth :: ApiKeyAuth
vertexAuth =
  ApiKeyAuth
    { apiKeyName = "Google Cloud credentials"
    , apiKeyLogin = Just login
    , apiKeyCheck = Nothing
    , apiKeyResolve = resolve
    }
  where
    login interaction = do
      let signal = providerSignal interaction
          prompt kind = providerPrompt interaction (AuthPrompt kind Nothing)
          text message = prompt (PromptText message Nothing)
      throwIfAborted signal
      method <-
        prompt
          ( PromptSelect
              "Select Google Vertex AI authentication method:"
              [ SelectOption "api-key" "Google Cloud API key" Nothing
              , SelectOption "adc" "Application Default Credentials" Nothing
              , SelectOption "service-account" "Service account credentials file" Nothing
              ]
          )
      throwIfAborted signal
      if
        | method == "api-key" -> do
            key <- prompt (PromptSecret "Enter Google Cloud API key" Nothing)
            pure ApiKeyCredential {akKey = Just key, akEnv = Nothing}
        | method /= "adc" && method /= "service-account" ->
            failWith ("Unknown Google Vertex AI auth method: " <> method)
        | otherwise -> do
            providerNotify interaction $
              AuthInfo
                ( if method == "adc"
                    then "Run `gcloud auth application-default login`, then provide the project and location."
                    else "Provide a service account credentials file, project, and location."
                )
                [AuthInfoLink "https://cloud.google.com/docs/authentication/provide-credentials-adc" (Just "Application Default Credentials")]
            project <- text "Enter Google Cloud project ID"
            location <- text "Enter Google Cloud location"
            credentialsPath <-
              if method == "service-account"
                then Just <$> text "Enter service account credentials file path"
                else pure Nothing
            pure
              ApiKeyCredential
                { akKey = Nothing
                , akEnv =
                    Just . Map.fromList $
                      [("GOOGLE_CLOUD_PROJECT", project), ("GOOGLE_CLOUD_LOCATION", location)]
                        ++ [("GOOGLE_APPLICATION_CREDENTIALS", path) | Just path <- [credentialsPath], not (T.null path)]
                }
    resolve input = do
      let signal = inputSignal input
          credential = inputCredential input
          stored name = credential >>= akEnv >>= Map.lookup name
          env name = do
            throwIfAborted signal
            value <- ctxEnv (inputContext input) name
            throwIfAborted signal
            pure value
          -- 存储的值（即使是空串）优先于环境变量，与上游的 ?? 一致。
          orEnv value fallback = maybe fallback (pure . Just) value
          present = maybe False (not . T.null)
      key <- orEnv (credential >>= akKey) (env "GOOGLE_CLOUD_API_KEY")
      if present key
        then
          pure
            ( Just
                ( AuthResult
                    emptyModelAuth {authApiKey = key}
                    Nothing
                    (Just (if present (credential >>= akKey) then "stored credential" else "GOOGLE_CLOUD_API_KEY"))
                )
            )
        else do
          adcPath <- orEnv (stored "GOOGLE_APPLICATION_CREDENTIALS") (env "GOOGLE_APPLICATION_CREDENTIALS")
          throwIfAborted signal
          hasCredentials <- ctxFileExists (inputContext input) (T.unpack (maybe vertexAdcPath id adcPath))
          throwIfAborted signal
          project <- orEnv (stored "GOOGLE_CLOUD_PROJECT") (orEnvM (env "GOOGLE_CLOUD_PROJECT") (env "GCLOUD_PROJECT"))
          location <- orEnv (stored "GOOGLE_CLOUD_LOCATION") (env "GOOGLE_CLOUD_LOCATION")
          pure $
            if hasCredentials && present project && present location
              then
                Just
                  ( AuthResult
                      emptyModelAuth
                      (credential >>= akEnv)
                      (Just (if isJust credential then "stored credential" else "gcloud application default credentials"))
                  )
              else Nothing
    orEnvM first second = first >>= maybe second (pure . Just)
