-- OpenRouter 两种图像生成 API 共用的部分，对应上游 api/openrouter-images-shared.ts。
module Baize.Api.Shared.OpenRouterImages
  ( newImagesResult
  , failImageResult
  , parseOpenRouterError
  , parseDataUrl
  , parseOpenRouterImageUsage
  , imageDataUrl
  , generateOpenRouterImages
  ) where

import Baize.Api.Shared.JsonOperation
import Baize.Cost (applyOpenRouterReportedCost, calculateCostFor)
import Baize.Http (PostJsonOptions (..), postJsonRequest)
import Baize.Json
import Baize.Options
import Baize.Time (nowMillis)
import Baize.Types
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T

-- | 一个空的、停止原因为 stop 的结果。
newImagesResult :: ImageModel -> IO AssistantImages
newImagesResult model = do
  now <- nowMillis
  pure
    AssistantImages
      { aiApi = imgApi model
      , aiProvider = imgProvider model
      , aiModel = imgId model
      , aiOutput = []
      , aiResponseId = Nothing
      , aiUsage = Nothing
      , aiStopReason = ResultStop
      , aiErrorMessage = Nothing
      , aiTimestamp = now
      }

-- | 把结果标成失败，保留已经读到的用量与响应标识。
failImageResult :: AssistantImages -> Text -> AssistantImages
failImageResult output message = output {aiStopReason = ResultError, aiErrorMessage = Just message}

-- | OpenRouter 的 error 对象的消息：非空的 message，否则非空的 code 写成 "Provider error (<code>)"。
parseOpenRouterError :: Maybe JsonValue -> Maybe Text
parseOpenRouterError raw = do
  value <- raw >>= jsonValueObject
  let message = jsonLookup "message" value >>= jsonText
      code = case jsonLookup "code" value of
        Just (A.String text) -> Just text
        Just (A.Number _) -> jsNumberText <$> (jsonLookup "code" value >>= jsonDouble)
        _ -> Nothing
  case T.strip <$> message of
    Just trimmed | not (T.null trimmed) -> Just trimmed
    _ -> case T.strip <$> code of
      Just trimmed | not (T.null trimmed) -> Just ("Provider error (" <> trimmed <> ")")
      _ -> Nothing

-- | 解析 data:<类型>;base64,<数据> 形式的网址。
parseDataUrl :: Text -> Maybe ImageContent
parseDataUrl value = do
  rest <- T.stripPrefix "data:" value
  let (mimeType, afterType) = T.breakOn ";" rest
  payload <- T.stripPrefix ";base64," afterType
  -- 与上游的正则 ^data:([^;]+);base64,(.+)$ 相同：类型非空，数据非空且不跨行。
  if T.null mimeType || T.null payload || T.any (`elem` ['\n', '\r', '\x2028', '\x2029']) payload
    then Nothing
    else Just ImageContent {icData = payload, icMimeType = mimeType}

-- | 图片的 data 网址。
imageDataUrl :: ImageContent -> Text
imageDataUrl image = "data:" <> icMimeType image <> ";base64," <> icData image

-- | 解析 OpenRouter 的用量。prompt_tokens 含缓存读写，completion_tokens 含推理与图像词元。
--
-- 带 is_byok 时采信 OpenRouter 报告的计费额；第二个参数为 True 时（POST /api/v1/images），
-- 没有 is_byok 的 usage.cost 也直接采信。
parseOpenRouterImageUsage :: ImageModel -> Bool -> Maybe JsonValue -> Maybe Usage
parseOpenRouterImageUsage model allowDirectCostWithoutByok raw = do
  value <- raw >>= jsonValueObject
  let field name = jsonLookup name value
      promptTokens = finiteNonNegative (field "prompt_tokens")
      promptDetails = field "prompt_tokens_details" >>= jsonValueObject
      reportedCachedTokens = finiteNonNegative (promptDetails >>= jsonLookup "cached_tokens")
      cacheWriteTokens = finiteNonNegative (promptDetails >>= jsonLookup "cache_write_tokens")
      cacheReadTokens = if cacheWriteTokens > 0 then max 0 (reportedCachedTokens - cacheWriteTokens) else reportedCachedTokens
      input = max 0 (promptTokens - cacheReadTokens - cacheWriteTokens)
      output = finiteNonNegative (field "completion_tokens")
      completionDetails = field "completion_tokens_details" >>= jsonValueObject
      -- 没有拆分时是 Nothing 而不是 0：0 会声称没有图像词元。
      imageTokens = case finiteNumber (completionDetails >>= jsonLookup "image_tokens") of
        Just number | number >= 0 -> Just (tokenCountOf number)
        _ -> Nothing
      usage =
        Usage
          { usageInput = tokenCountOf input
          , usageOutput = tokenCountOf output
          , usageCacheRead = tokenCountOf cacheReadTokens
          , usageCacheWrite = tokenCountOf cacheWriteTokens
          , usageCacheWrite1h = Nothing
          , -- completion_tokens 已经包含 reasoning_tokens。
            usageReasoning = Just (tokenCountOf (finiteNonNegative (completionDetails >>= jsonLookup "reasoning_tokens")))
          , usageImageOutput = imageTokens
          , usageTotalTokens = tokenCountOf (max (input + output + cacheReadTokens + cacheWriteTokens) (finiteNonNegative (field "total_tokens")))
          , usageCost = zeroCostValue
          }
      priced = usage {usageCost = calculateCostFor model usage}
      directCost = case finiteNumber (field "cost") of
        Just cost | allowDirectCostWithoutByok, cost >= 0 -> Just cost
        _ -> Nothing
  Just $ case (field "is_byok" >>= jsonBool, directCost) of
    (Just _, _) -> priced {usageCost = applyOpenRouterReportedCost (usageCost priced) (parseOpenRouterAccounting value)}
    -- POST /api/v1/images 可能不带 is_byok 而直接报告 usage.cost。
    (Nothing, Just cost) -> priced {usageCost = (usageCost priced) {costTotal = cost, costTotalFromProvider = Just True}}
    (Nothing, Nothing) -> priced

-- | 两种 OpenRouter 图像 API 共同的请求流程：POST 到端点，成功时交给解析函数，失败时变成出错的结果。
-- 按张计费，所以默认不自动重试。
generateOpenRouterImages ::
  Text ->
  ImageModel ->
  ImagesOptions ->
  JsonValue ->
  (JsonValue -> AssistantImages -> AssistantImages) ->
  IO AssistantImages
generateOpenRouterImages path model options payload parse = do
  output <- newImagesResult model
  let base = imagesBase options
  catchOperation
    ( do
        body <-
          postJsonRequest
            "OpenRouter Images"
            (endpointUrl (imgBaseUrl model) path)
            model
            payload
            base {prMaxRetries = Just (maybe 0 id (prMaxRetries base))}
            PostJsonOptions {noRetryStatuses = [], extraHeaders = []}
        pure (parse body output)
    )
    ( \e -> do
        reason <- failureStopReason base
        pure output {aiStopReason = reason, aiErrorMessage = Just (formatOperationError Nothing e)}
    )
