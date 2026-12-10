-- OpenRouter 的图像生成端点 POST /api/v1/images，对应上游 api/openrouter-images.ts。
module Baize.Api.OpenRouterImages
  ( openRouterImagesApi
  , generateOpenRouterImagesEndpoint
  ) where

import Baize.Api.Shared.JsonOperation (failureStopReason)
import Baize.Api.Shared.OpenRouterImages
import Baize.Json
import Baize.Options
import Baize.Provider (ImagesApi (..))
import Baize.Types
import qualified Data.Aeson as A
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

-- | 图像生成的实现。
openRouterImagesApi :: ImagesApi
openRouterImagesApi = ImagesApi generateOpenRouterImagesEndpoint

-- | 经 POST <baseUrl>/images 生成图像。从不抛异常。
generateOpenRouterImagesEndpoint :: ImageModel -> ImagesContext -> ImagesOptions -> IO AssistantImages
generateOpenRouterImagesEndpoint model context options =
  case buildParams model context options of
    Left message -> do
      -- 与上游相同：请求体在 try 块里构造，缺少提示也是一个失败的结果。
      output <- newImagesResult model
      reason <- failureStopReason (imagesBase options)
      pure output {aiStopReason = reason, aiErrorMessage = Just message}
    Right payload -> generateOpenRouterImages "images" model options payload (parseResponse model)

-- 请求体：文字块连成提示，图片块作为 input_references。
buildParams :: ImageModel -> ImagesContext -> ImagesOptions -> Either Text JsonValue
buildParams model context options
  | T.null prompt = Left "Image generation request requires a text prompt"
  | otherwise =
      Right . A.Object . objectFromList $
        [ ("model", A.String (imgId model))
        , ("prompt", A.String prompt)
        , ("response_format", A.String "b64_json")
        ]
          ++ catMaybes
            [ ("aspect_ratio",) . A.String <$> nonEmpty (imagesAspectRatio options)
            , ("resolution",) . A.String <$> nonEmpty (imagesSize options)
            ]
          ++ [("input_references", A.toJSON references) | not (null references)]
  where
    prompt = T.strip (T.intercalate "\n\n" [txText text | UText text <- imagesInput context])
    references =
      [ A.object [("type", A.String "image_url"), ("image_url", A.object [("url", A.String (imageDataUrl image))])]
      | UImage image <- imagesInput context
      ]
    nonEmpty value = case value of
      Just text | not (T.null text) -> Just text
      _ -> Nothing

-- 解析响应：用量、错误、内联的 base64 图片。
parseResponse :: ImageModel -> JsonValue -> AssistantImages -> AssistantImages
parseResponse model body output0 = case jsonValueObject body of
  Nothing -> failImageResult output0 "Provider returned an unexpected response"
  Just object ->
    let output = output0 {aiUsage = parseOpenRouterImageUsage model True (jsonLookup "usage" object)}
     in case parseOpenRouterError (jsonLookup "error" object) of
          Just message -> failImageResult output message
          Nothing -> case jsonLookup "data" object >>= jsonList of
            Just items@(_ : _) -> case collect items of
              Left message -> failImageResult output message
              Right [] -> failImageResult output "Provider returned no inline image data"
              Right images -> output {aiOutput = map UImage images}
            _ -> failImageResult output "Provider returned no images"
  where
    collect = fmap catMaybes . traverse item
    item value = case jsonValueObject value of
      Nothing -> Right Nothing
      Just object -> case jsonLookup "b64_json" object >>= jsonText of
        Just encoded | not (T.null encoded) -> case parseDataUrl encoded of
          Just image -> Right (Just image)
          Nothing ->
            -- media_type 缺席时 OpenRouter 也不知道格式，猜一个会标错图片。
            case T.strip <$> (jsonLookup "media_type" object >>= jsonText) of
              Just mimeType | not (T.null mimeType) -> Right (Just ImageContent {icData = encoded, icMimeType = mimeType})
              _ -> Left "Provider returned an image without a media type"
        _ -> Right Nothing
