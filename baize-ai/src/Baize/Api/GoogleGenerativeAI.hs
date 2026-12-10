{-# LANGUAGE DataKinds #-}

-- Google Generative AI（Gemini API），对应上游 api/google-generative-ai.ts。
--
-- 上游经由 @google/genai SDK 请求；这里直接发 REST：
-- POST {baseUrl}/models/{model}:streamGenerateContent?alt=sse，API 密钥放在 x-goog-api-key 请求头里。
-- 请求构造与流处理见 "Baize.Api.Google.GenerateContent"。
module Baize.Api.GoogleGenerativeAI
  ( googleGenerativeAIApi
  , streamGoogleGenerativeAI
  , streamGoogleGenerativeAISimple
  , generativeLanguageUrl
  ) where

import Baize.Adapter
import Baize.Api (ApiKind (GoogleGenerativeAI))
import Baize.Api.Google.GenerateContent
import Baize.Errors (failWith)
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.SimpleOptions (buildBaseOptions)
import Baize.Transcript (collapseSystemMessages)
import Baize.Types
import Data.Text (Text)
import qualified Data.Text as T

-- | Google Generative AI 的实现。
googleGenerativeAIApi :: ChatApi 'GoogleGenerativeAI
googleGenerativeAIApi =
  ChatApi
    { chatStream = streamGoogleGenerativeAI
    , chatStreamSimple = streamGoogleGenerativeAISimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- | 以 Google Generative AI 的完整选项流式请求。
streamGoogleGenerativeAI :: Model 'GoogleGenerativeAI -> TranscriptContext -> ApiStreamOptions 'GoogleGenerativeAI -> IO (EventStream 'Pending)
streamGoogleGenerativeAI model context options =
  runAdapter model (streamBase options) Nothing $ \adapter sink -> do
    apiKey <- requireApiKey adapter
    let extra = streamExtra options
    (modelName, body) <-
      prepareGenerateContent
        adapter
        model
        (collapseSystemMessages context)
        options
        GenerateContentOptions {gcoToolChoice = ggToolChoice extra, gcoThinking = ggThinking extra}
    url <- either failWith pure (generativeLanguageUrl (modelBaseUrlOf model) modelName)
    streamGenerateContent adapter options model "Google" url (googleHeaders adapter [("x-goog-api-key", apiKey)]) body sink

-- | 统一接口：推理等级换算成思考等级或词元预算，没有请求推理时关闭思考。
streamGoogleGenerativeAISimple :: Model 'GoogleGenerativeAI -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamGoogleGenerativeAISimple model context options = case prApiKey (streamBase options) of
  Just key
    | not (T.null key) -> case simpleThinking model (streamExtra options) of
        Left message -> failedStream model options message
        Right thinking ->
          streamGoogleGenerativeAI model context $
            (buildBaseOptions model (transcriptMessages context) Nothing options)
              { streamExtra = GoogleExtra {ggToolChoice = simpleToolChoice (seToolChoice (streamExtra options)), ggThinking = Just thinking}
              }
  _ -> failedStream model options ("No API key for provider: " <> modelProviderOf model)

-- | generateContent 流式请求的网址。模型没有 baseUrl 时用 SDK 的默认端点与 v1beta；
-- 有 baseUrl 时它已经带着版本路径，不再追加。
generativeLanguageUrl :: Text -> Text -> Either Text Text
generativeLanguageUrl baseUrl modelName = do
  path <- modelPath modelName
  let base
        | T.null (T.strip baseUrl) = "https://generativelanguage.googleapis.com/v1beta"
        | otherwise = baseUrl
  Right (appendPath base path <> ":streamGenerateContent?alt=sse")
  where
    -- SDK 的 tModel：Gemini API 的模型名以 models/ 或 tunedModels/ 开头，否则补上 models/。
    modelPath name
      | T.null name = Left "model is required and must be a string"
      | any (`T.isInfixOf` name) ["..", "?", "&"] = Left "invalid model parameter"
      | "models/" `T.isPrefixOf` name || "tunedModels/" `T.isPrefixOf` name = Right name
      | otherwise = Right ("models/" <> name)
