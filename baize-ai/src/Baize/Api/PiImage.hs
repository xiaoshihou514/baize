-- pi-image API，对应上游 api/pi-image.ts。
--
-- 把 pi 自己的图像生成协议直接发给后端：一次 POST，把 { model, context, options } 发到
-- <baseUrl>/image；200 响应是完整的 { output, usage?, responseId? }。错误用非 2xx 状态与
-- { error: { message, code?, details? } } 信封，与 pi-messages、pi-decision 相同。
module Baize.Api.PiImage (piImageApi) where

import Baize.Api.Shared.JsonOperation
import Baize.Api.Shared.OpenRouterImages (newImagesResult)
import Baize.Api.Shared.PiUsage (parsePiUsage)
import Baize.Codec ()
import Baize.Errors (failWith)
import Baize.Http (PostJsonOptions (..), postJsonRequest)
import Baize.Json
import Baize.ModelSchema (Modality (..))
import Baize.Options
import Baize.Provider (ImagesApi (..))
import Baize.Types
import Control.Monad (when)
import qualified Data.Aeson as A
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

-- 错误消息里的服务名。
label :: Text
label = "Pi Image"

-- | 图像生成的实现。
piImageApi :: ImagesApi
piImageApi = ImagesApi generatePiImages

-- 经 POST <baseUrl>/image 生成图像。从不抛异常。
generatePiImages :: ImageModel -> ImagesContext -> ImagesOptions -> IO AssistantImages
generatePiImages model context options = do
  output <- newImagesResult model
  let base = imagesBase options
  catchOperation
    ( do
        when (imgApi model /= PiImage) $ failWith ("不支持的图像 API：" <> imageApiText (imgApi model))
        let hasInputImages = not (null [() | UImage _ <- imagesInput context])
        when (hasInputImages && ImageModality `notElem` imgInput model) $
          failWith (label <> " 模型「" <> imgId model <> "」不支持图片输入")
        let wireOptions =
              catMaybes
                [ ("aspectRatio",) . A.String <$> imagesAspectRatio options
                , ("size",) . A.String <$> imagesSize options
                , ("sessionId",) . A.String <$> imagesSessionId options
                , ("metadata",) . A.Object <$> imagesMetadata options
                ]
            requestBody =
              A.Object . objectFromList $
                [ ("model", A.String (imgId model))
                , ("context", A.object [("input", A.toJSON (imagesInput context))])
                ]
                  ++ [("options", A.Object (objectFromList wireOptions)) | not (null wireOptions)]
        body <- postJsonRequest label (endpointUrl (imgBaseUrl model) "image") model requestBody base (PostJsonOptions [] [])
        object <- maybe (failWith (label <> " 返回了意外的响应")) pure (jsonValueObject body)
        blocks <- either failWith pure (parseOutput (jsonLookup "output" object))
        pure
          output
            { aiResponseId = case jsonLookup "responseId" object >>= jsonText of
                Just responseId | not (T.null responseId) -> Just responseId
                _ -> Nothing
            , aiUsage = parsePiUsage model (jsonLookup "usage" object)
            , aiOutput = blocks
            }
    )
    ( \e -> do
        reason <- failureStopReason base
        pure output {aiOutput = [], aiStopReason = reason, aiErrorMessage = Just (formatOperationError (Just (label <> " API 错误")) e)}
    )

-- 输出块：文字块要有字符串 text，图片块要有非空的 data 与 mimeType。
parseOutput :: Maybe JsonValue -> Either Text [UserContentBlock]
parseOutput raw = case raw >>= jsonList of
  Nothing -> Left (label <> " 返回了意外的响应")
  Just items -> traverse block (zip [0 :: Int ..] items)
  where
    block (index, value) = case jsonValueObject value of
      Nothing -> Left (label <> " 返回的输出块无效，下标为 " <> showIndex index)
      Just item -> case jsonLookup "type" item of
        Just (A.String "text") -> case jsonLookup "text" item >>= jsonText of
          Just text -> Right (UText (TextContent text Nothing))
          Nothing -> Left (label <> " 返回的文字块无效，下标为 " <> showIndex index)
        Just (A.String "image") -> case (nonEmpty (jsonLookup "data" item), nonEmpty (jsonLookup "mimeType" item)) of
          (Just imageData, Just mimeType) -> Right (UImage ImageContent {icData = imageData, icMimeType = mimeType})
          _ -> Left (label <> " 返回的图片块无效，下标为 " <> showIndex index)
        _ -> Left (label <> " 返回的输出块类型未知，下标为 " <> showIndex index)
    nonEmpty value = case value >>= jsonText of
      Just text | not (T.null text) -> Just text
      _ -> Nothing
    showIndex = T.pack . show
