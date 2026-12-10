-- 经 OpenRouter 的聊天补全端点生成图像，对应上游 api/openrouter-chat-images.ts。
module Baize.Api.OpenRouterChatImages (openRouterChatImagesApi) where

import Baize.Api.Shared.OpenRouterImages
import Baize.Json
import Baize.ModelSchema (Modality (..))
import Baize.Options
import Baize.Provider (ImagesApi (..))
import Baize.Types
import qualified Data.Aeson as A
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Text as T

-- | 图像生成的实现。
openRouterChatImagesApi :: ImagesApi
openRouterChatImagesApi = ImagesApi $ \model context options ->
  generateOpenRouterImages "chat/completions" model options (buildChatParams model context options) (parseChatResponse model)

-- 请求体：一条用户消息，非流式，按模型的输出模态请求 image 或 image 与 text。
buildChatParams :: ImageModel -> ImagesContext -> ImagesOptions -> JsonValue
buildChatParams model context options =
  A.Object . objectFromList $
    [ ("model", A.String (imgId model))
    , ("messages", A.toJSON [A.object [("role", A.String "user"), ("content", A.toJSON (map part (imagesInput context)))]])
    , ("stream", A.Bool False)
    , ("modalities", A.toJSON (if TextModality `elem` imgOutput model then ["image", "text"] else ["image" :: T.Text]))
    ]
      ++ [("image_config", A.Object (objectFromList imageConfig)) | not (null imageConfig)]
  where
    part = \case
      UText text -> A.object [("type", A.String "text"), ("text", A.String (txText text))]
      UImage image -> A.object [("type", A.String "image_url"), ("image_url", A.object [("url", A.String (imageDataUrl image))])]
    imageConfig =
      catMaybes
        [ ("aspect_ratio",) . A.String <$> nonEmpty (imagesAspectRatio options)
        , ("image_size",) . A.String <$> nonEmpty (imagesSize options)
        ]
    nonEmpty value = case value of
      Just text | not (T.null text) -> Just text
      _ -> Nothing

-- 解析补全：响应标识、用量、第一个选项的错误与结束原因、文字与图片。
parseChatResponse :: ImageModel -> JsonValue -> AssistantImages -> AssistantImages
parseChatResponse model body output0 = case jsonValueObject body of
  Nothing -> failImageResult output0 "Provider returned an unexpected response"
  Just object ->
    let output =
          output0
            { aiResponseId = case jsonLookup "id" object >>= jsonText of
                Just responseId | not (T.null responseId) -> Just responseId
                _ -> Nothing
            , aiUsage = parseOpenRouterImageUsage model False (jsonLookup "usage" object)
            }
        bodyError = parseOpenRouterError (jsonLookup "error" object)
        firstChoice = case jsonLookup "choices" object >>= jsonList of
          Just (first : _) -> jsonValueObject first
          _ -> Nothing
     in case firstChoice of
          Nothing -> failImageResult output (maybe "Provider returned no choices" id bodyError)
          Just choice -> case maybe bodyError Just (parseOpenRouterError (jsonLookup "error" choice)) of
            Just message -> failImageResult output message
            Nothing -> case jsonLookup "finish_reason" choice >>= jsonText of
              Just finishReason
                | finishReason /= "stop" && finishReason /= "end" ->
                    failImageResult output $ case nativeFinishReason choice of
                      Just nativeReason
                        | nativeReason /= finishReason ->
                            "Provider finish_reason: " <> finishReason <> " (native_finish_reason: " <> nativeReason <> ")"
                      _ -> "Provider finish_reason: " <> finishReason
              _ -> output {aiOutput = contentOf (jsonLookup "message" choice >>= jsonValueObject)}
  where
    contentOf message =
      let text = case message >>= jsonLookup "content" >>= jsonText of
            Just content | not (T.null content) -> [UText (TextContent content Nothing)]
            _ -> []
          images = maybe [] (mapMaybe imageOf) (message >>= jsonLookup "images" >>= jsonList)
       in text ++ map UImage images
    imageOf value = do
      image <- jsonValueObject value
      url <- case jsonLookup "image_url" image of
        Just (A.String url) -> Just url
        Just (A.Object inner) -> jsonLookup "url" inner >>= jsonText
        _ -> Nothing
      if T.null url then Nothing else parseDataUrl url

-- OpenRouter 的 native_finish_reason：上游提供商自己的结束原因，非空时才有。
nativeFinishReason :: JsonObject -> Maybe T.Text
nativeFinishReason choice = case jsonLookup "native_finish_reason" choice >>= jsonText of
  Just reason | not (T.null reason) -> Just reason
  _ -> Nothing
