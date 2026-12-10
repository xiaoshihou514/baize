-- 图像生成与分类 API 共用的辅助：端点网址、失败时的消息与停止原因、读取 JSON 数字，
-- 以及 OpenRouter 报告的计费信息。
--
-- 这些 API 都是"一次 JSON 请求、一个完整结果"，对应上游 api/json-request.ts 的
-- postJsonRequest 与各适配器 catch 块里的 formatProviderError(normalizeProviderError(error))。
-- 它们从不抛异常：失败变成停止原因为 error 或 aborted 的结果。
module Baize.Api.Shared.JsonOperation
  ( -- * 网址
    endpointUrl
    -- * 失败
  , catchOperation
  , formatOperationError
  , failureStopReason
    -- * JSON 读取
  , finiteNumber
  , finiteNonNegative
  , tokenCountOf
  , jsNumberText
    -- * OpenRouter
  , isOpenRouterModel
  , parseOpenRouterAccounting
  ) where

import Baize.Abort (Aborted (..), TimedOut (..), isAborted)
import Baize.Adapter (appendPath)
import Baize.Cost (OpenRouterCostDetails (..), OpenRouterUsageAccounting (..), isOpenRouterTarget)
import Baize.ErrorBody (maxProviderErrorBodyChars, truncateErrorText)
import Baize.EventStream (errorMessageOf)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json
import Baize.Options (ProviderRequestOptions (..))
import Baize.Types (IsModel (..), ResultStopReason (..))
import Control.Exception
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (floatToDigits)

-- | 上游的 new URL(path, base.replace(/\/+$/u, "") + "/")：基础网址去掉末尾斜杠后接一段路径。
endpointUrl :: Text -> Text -> Text
endpointUrl = appendPath

-- | 运行一次操作，同步异常交给处理函数；异步异常（线程被杀、超时）照常传播。
catchOperation :: IO a -> (SomeException -> IO a) -> IO a
catchOperation action handler =
  action `catch` \(e :: SomeException) -> case fromException e of
    Just (_ :: SomeAsyncException) -> throwIO e
    Nothing -> handler e

-- | 把失败格式化成结果的 errorMessage，与上游 formatProviderError(normalizeProviderError(error), prefix) 一致。
--
-- HTTP 失败的消息是 "<名称> returned <状态>"：响应体非空且不在消息里时，带前缀为
-- "<前缀> (<状态>): <响应体>"，不带前缀为 "<状态>: <响应体>"；响应体为空时带前缀为
-- "<前缀> (<状态>): <消息>"，不带前缀就是消息本身。取消是 "Request aborted"，单次请求超时是
-- "Request timed out after <毫秒>ms"，与上游的重试与超时包装相同。其他异常用它自己的消息。
formatOperationError :: Maybe Text -> SomeException -> Text
formatOperationError prefix e
  | Just Aborted {} <- fromException e = "Request aborted"
  | Just (TimedOut milliseconds) <- fromException e = "Request timed out after " <> T.pack (show milliseconds) <> "ms"
  | Just statusError <- fromException e =
      let status = T.pack (show (httpErrorStatus statusError))
          body = truncateErrorText (T.strip (httpErrorBody statusError)) maxProviderErrorBodyChars
          message = httpErrorLabel statusError <> " returned " <> status
          -- 消息已经含有响应体（或没有响应体）时只展示消息。
          carriesBody = T.null body || body `T.isInfixOf` message
       in case prefix of
            Just label -> label <> " (" <> status <> "): " <> (if carriesBody then message else body)
            Nothing -> if carriesBody then message else status <> ": " <> body
  | otherwise = errorMessageOf e

-- | 失败结果的停止原因：调用方的信号已触发时是 aborted，否则是 error。
failureStopReason :: ProviderRequestOptions -> IO ResultStopReason
failureStopReason options = do
  aborted <- maybe (pure False) isAborted (prSignal options)
  pure (if aborted then ResultAborted else ResultError)

-- | 有限的数字。JSON 里的数字总是有限的，所以就是"是不是数字"。
finiteNumber :: Maybe JsonValue -> Maybe Double
finiteNumber value = value >>= jsonDouble >>= \number -> if isNaN number || isInfinite number then Nothing else Just number

-- | 上游的 finiteNonNegative：有限的非负数，否则为 0。
finiteNonNegative :: Maybe JsonValue -> Double
finiteNonNegative value = case finiteNumber value of
  Just number | number >= 0 -> number
  _ -> 0

-- | 词元数取整。上游的词元数是 JavaScript 数字，白泽的『Usage』用整数。
tokenCountOf :: Double -> Int
tokenCountOf = round

-- | JavaScript 的 String(number)：最短的往返十进制表示，整数不带小数点，
-- 绝对值小于 1e-6 或不小于 1e21 时用指数形式（例如 "1e-7"、"1.5e+21"）。
jsNumberText :: Double -> Text
jsNumberText number
  | isNaN number = "NaN"
  | isInfinite number = if number > 0 then "Infinity" else "-Infinity"
  | number == 0 = "0"
  | number < 0 = "-" <> jsNumberText (negate number)
  | otherwise =
      let (digits, pointPosition) = floatToDigits 10 number
          digitText = T.pack (concatMap show digits)
          count = length digits
       in if
            | count <= pointPosition && pointPosition <= 21 -> digitText <> T.replicate (pointPosition - count) "0"
            | 0 < pointPosition && pointPosition <= 21 -> T.take pointPosition digitText <> "." <> T.drop pointPosition digitText
            | -6 < pointPosition && pointPosition <= 0 -> "0." <> T.replicate (negate pointPosition) "0" <> digitText
            | otherwise ->
                let power = pointPosition - 1
                    mantissa = if count == 1 then digitText else T.take 1 digitText <> "." <> T.drop 1 digitText
                 in mantissa <> "e" <> (if power >= 0 then "+" else "-") <> T.pack (show (abs power))

-- | 请求是否走 OpenRouter：按提供商 id（baseUrl 被覆盖后仍然成立），或按主机名。
isOpenRouterModel :: IsModel m => m -> Bool
isOpenRouterModel model = isOpenRouterTarget (modelInfoProvider model) (modelInfoBaseUrl model)

-- | 从 OpenRouter 的 usage 对象读出计费信息（cost、is_byok、cost_details）。
--
-- 上游区分 upstream_inference_cost 为 null（改用提示与补全成本之和）与缺席（不采信）；
-- 缺席时这里把整个明细当作缺席，结果相同：不采信上游成本。
parseOpenRouterAccounting :: JsonObject -> OpenRouterUsageAccounting
parseOpenRouterAccounting usage =
  OpenRouterUsageAccounting
    { orCost = jsonLookup "cost" usage >>= jsonDouble
    , orIsByok = jsonLookup "is_byok" usage >>= jsonBool
    , orCostDetails = jsonLookup "cost_details" usage >>= jsonValueObject >>= details
    }
  where
    details object = case jsonLookup "upstream_inference_cost" object of
      Nothing -> Nothing
      Just upstream ->
        Just
          OpenRouterCostDetails
            { upstreamInferenceCost = case upstream of
                A.Null -> Nothing
                -- 不是数字的值不可采信：用一个无效的成本表示。
                _ -> Just (maybe (-1) id (jsonDouble upstream))
            , upstreamInferencePromptCost = jsonLookup "upstream_inference_prompt_cost" object >>= jsonDouble
            , upstreamInferenceCompletionsCost = jsonLookup "upstream_inference_completions_cost" object >>= jsonDouble
            }
