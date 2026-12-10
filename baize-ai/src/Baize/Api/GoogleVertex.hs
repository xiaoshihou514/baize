{-# LANGUAGE DataKinds #-}

-- Google Vertex AI，对应上游 api/google-vertex.ts。
--
-- 认证有两种，与上游相同：
--
--   * API 密钥（Vertex 快速模式）：x-goog-api-key 请求头，网址里没有项目与区域，
--     https://aiplatform.googleapis.com/v1/publishers/google/models/{model}:streamGenerateContent；
--   * 应用默认凭据：需要项目与区域，Authorization: Bearer 访问令牌（见 "Baize.Api.Google.VertexCredentials"），
--     https://{location}-aiplatform.googleapis.com/v1/projects/{project}/locations/{location}/publishers/google/models/{model}:…。
--
-- 模型的 baseUrl 不含 {location} 占位时作为自定义端点使用（SDK 的 ResourceScope.COLLECTION）：
-- 网址里不再加项目与区域；它已经带版本路径（如 /v1）时不再追加版本。
module Baize.Api.GoogleVertex
  ( googleVertexApi
  , streamGoogleVertex
  , streamGoogleVertexSimple
  , VertexEndpoint (..)
  , vertexUrl
  , resolveVertexApiKey
  ) where

import Baize.Adapter
import Baize.Api (ApiKind (GoogleVertex))
import Baize.Api.Google.GenerateContent
import Baize.Api.Google.VertexCredentials
import Baize.Errors (failWith)
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.ProviderEnv (getProviderEnvValue)
import Baize.SimpleOptions (buildBaseOptions)
import Baize.Transcript (collapseSystemMessages)
import Baize.Types
import Baize.Validation.Regex (JsRegex, jsRegex, regexTest)
import Data.Text (Text)
import qualified Data.Text as T
import Network.URI (parseAbsoluteURI, uriPath)

-- | Google Vertex 的实现。
googleVertexApi :: ChatApi 'GoogleVertex
googleVertexApi =
  ChatApi
    { chatStream = streamGoogleVertex
    , chatStreamSimple = streamGoogleVertexSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- 凭据管理里表示"用 ADC"的密钥标记。
gcpVertexCredentialsMarker :: Text
gcpVertexCredentialsMarker = "gcp-vertex-credentials"

-- | 选项里可用的 Vertex API 密钥：空、ADC 标记与形如 <authenticated> 的占位都不算。
resolveVertexApiKey :: Maybe Text -> Maybe Text
resolveVertexApiKey apiKey = case T.strip <$> apiKey of
  Just key
    | not (T.null key)
    , key /= gcpVertexCredentialsMarker
    , not (isPlaceholder key) ->
        Just key
  _ -> Nothing
  where
    isPlaceholder key =
      T.length key > 2 && "<" `T.isPrefixOf` key && ">" `T.isSuffixOf` key && not (T.any (== '>') (T.drop 1 (T.dropEnd 1 key)))

-- | 请求发往哪里。
data VertexEndpoint
  = VertexApiKeyEndpoint
  -- ^ API 密钥：全球端点，网址里没有项目与区域。
  | VertexProjectEndpoint !Text !Text
  -- ^ ADC：项目与区域。
  deriving (Eq, Show)

-- | 以 Google Vertex 的完整选项流式请求。
streamGoogleVertex :: Model 'GoogleVertex -> TranscriptContext -> ApiStreamOptions 'GoogleVertex -> IO (EventStream 'Pending)
streamGoogleVertex model context options =
  runAdapter model base Nothing $ \adapter sink -> do
    let extra = streamExtra options
        apiKey = resolveVertexApiKey (prApiKey base)
    endpoint <- case apiKey of
      Just _ -> pure VertexApiKeyEndpoint
      Nothing -> VertexProjectEndpoint <$> resolveProject extra <*> resolveLocation extra
    (modelName, body) <-
      prepareGenerateContent
        adapter
        model
        (collapseSystemMessages context)
        options
        GenerateContentOptions {gcoToolChoice = gvToolChoice extra, gcoThinking = gvThinking extra}
    url <- either failWith pure (vertexUrl (modelBaseUrlOf model) endpoint modelName)
    auth <- case apiKey of
      Just key -> pure [("x-goog-api-key", key)]
      Nothing -> do
        token <- resolveVertexAccessToken base (adapterSignal adapter)
        pure (("Authorization", "Bearer " <> vatToken token) : vatHeaders token)
    streamGenerateContent adapter options model "Google Vertex" url (googleHeaders adapter auth) body sink
  where
    base = streamBase options
    nonEmpty = \case
      Just value | not (T.null value) -> Just value
      _ -> Nothing
    resolveProject extra = do
      fromEnv <- getProviderEnvValue "GOOGLE_CLOUD_PROJECT" (prEnv base)
      fallback <- getProviderEnvValue "GCLOUD_PROJECT" (prEnv base)
      case nonEmpty (gvProject extra) `orElse` fromEnv `orElse` fallback of
        Just project -> pure project
        Nothing -> failWith "Vertex AI requires a project ID. Set GOOGLE_CLOUD_PROJECT/GCLOUD_PROJECT or pass project in options."
    resolveLocation extra = do
      fromEnv <- getProviderEnvValue "GOOGLE_CLOUD_LOCATION" (prEnv base)
      case nonEmpty (gvLocation extra) `orElse` fromEnv of
        Just location -> pure location
        Nothing -> failWith "Vertex AI requires a location. Set GOOGLE_CLOUD_LOCATION or pass location in options."
    orElse a b = maybe b Just a

-- | 统一接口：推理等级换算成思考等级或词元预算，没有请求推理时关闭思考。
-- 项目与区域来自 env（上游的统一接口也不转发它们）。
streamGoogleVertexSimple :: Model 'GoogleVertex -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamGoogleVertexSimple model context options = case simpleThinking model (streamExtra options) of
  Left message -> failedStream model options message
  Right thinking ->
    streamGoogleVertex model context $
      (buildBaseOptions model (transcriptMessages context) Nothing options)
        { streamExtra =
            GoogleVertexExtra
              { gvToolChoice = simpleToolChoice (seToolChoice (streamExtra options))
              , gvThinking = Just thinking
              , gvProject = Nothing
              , gvLocation = Nothing
              }
        }

-- | streamGenerateContent 的网址，按 @google/genai 的规则拼出：基础网址、API 版本、
-- 项目与区域（只在 ADC 且没有自定义端点时）、模型路径。
vertexUrl :: Text -> VertexEndpoint -> Text -> Either Text Text
vertexUrl modelBaseUrl endpoint modelName = do
  path <- modelPath
  let (baseUrl, apiVersion, resource) = case customBaseUrl of
        Just custom -> (custom, if baseUrlIncludesApiVersion custom then "" else "v1", Nothing)
        Nothing -> case endpoint of
          VertexApiKeyEndpoint -> ("https://aiplatform.googleapis.com", "v1", Nothing)
          VertexProjectEndpoint project location ->
            ( if location == "global" then "https://aiplatform.googleapis.com" else "https://" <> location <> "-aiplatform.googleapis.com"
            , "v1"
            , Just ("projects/" <> project <> "/locations/" <> location)
            )
      -- 已经是完整资源名的模型不再加项目路径。
      resource' = if "projects/" `T.isPrefixOf` path then Nothing else resource
      segments = T.dropWhileEnd (== '/') baseUrl : filter (not . T.null) [apiVersion, maybe "" id resource', path]
  Right (T.intercalate "/" segments <> ":streamGenerateContent?alt=sse")
  where
    -- 生成的目录里的 https://{location}-aiplatform.googleapis.com 是占位，交给 SDK 的默认端点。
    customBaseUrl =
      let trimmed = T.strip modelBaseUrl
       in if T.null trimmed || "{location}" `T.isInfixOf` trimmed then Nothing else Just trimmed
    -- SDK 的 tModel：Vertex 的模型名补成 publishers/{发布者}/models/{模型}。
    modelPath
      | T.null modelName = Left "model is required and must be a string"
      | any (`T.isInfixOf` modelName) ["..", "?", "&"] = Left "invalid model parameter"
      | any (`T.isPrefixOf` modelName) ["publishers/", "projects/", "models/"] = Right modelName
      | otherwise = case T.breakOn "/" modelName of
          (publisher, rest)
            | not (T.null rest) -> Right ("publishers/" <> publisher <> "/models/" <> T.takeWhile (/= '/') (T.drop 1 rest))
            | otherwise -> Right ("publishers/google/models/" <> modelName)

-- 路径里的 v1、v1beta、v1beta1 之类的版本段。
apiVersionSegment :: JsRegex
apiVersionSegment = jsRegex "^v\\d+(?:beta\\d*)?$"
{-# NOINLINE apiVersionSegment #-}

apiVersionInText :: JsRegex
apiVersionInText = jsRegex "(?:^|/)v\\d+(?:beta\\d*)?(?:/|$)"
{-# NOINLINE apiVersionInText #-}

-- 自定义端点是否已经带着 API 版本。
baseUrlIncludesApiVersion :: Text -> Bool
baseUrlIncludesApiVersion baseUrl = case parseAbsoluteURI (T.unpack baseUrl) of
  Just uri -> any (regexTest apiVersionSegment) (T.splitOn "/" (T.pack (uriPath uri)))
  Nothing -> regexTest apiVersionInText baseUrl
