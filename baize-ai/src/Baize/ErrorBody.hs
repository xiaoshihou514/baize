-- 提供商 HTTP 错误的展示，对应上游 utils/error-body.ts。
--
-- 上游要在多个 SDK 的错误对象里探测状态码与响应体；白泽直接用原始 HTTP，所以状态码与响应体
-- 总在『HttpStatusError』里。这里只负责按上游的消息格式拼出展示文本：溢出判定与重试判定的正则
-- 依赖这些格式。
module Baize.ErrorBody
  ( maxProviderErrorBodyChars
  , truncateErrorText
  , formatProviderError
  , errorMessageText
  , jsonErrorMessage
  ) where

import Baize.EventStream (errorMessageOf)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json (jsonLookup, jsonText, jsonValueObject, parseJsonWithRepair)
import Baize.Text (truncateText)
import Control.Exception (SomeException, fromException)
import Data.Text (Text)
import qualified Data.Text as T

-- | 展示的响应体的最大长度。
maxProviderErrorBodyChars :: Int
maxProviderErrorBodyChars = 4000

-- | 截断过长的错误文本，并注明截掉了多少字符。
truncateErrorText :: Text -> Int -> Text
truncateErrorText = truncateText

-- | 响应体里 error.message（或顶层 message）的文字，如果响应体是这样的 JSON。
jsonErrorMessage :: Text -> Maybe Text
jsonErrorMessage body = case parseJsonWithRepair body of
  Right value -> do
    object <- jsonValueObject value
    case jsonLookup "error" object of
      Just errorValue
        | Just errorObject <- jsonValueObject errorValue -> jsonLookup "message" errorObject >>= jsonText
        | otherwise -> jsonText errorValue
      Nothing -> jsonLookup "message" object >>= jsonText
  Left _ -> Nothing

-- | 把一个异常格式化成展示文本。
--
-- HTTP 错误：带前缀时是 "<前缀> (<状态>): <响应体>"，不带前缀时是 "<状态> <响应体>"
-- （与 Anthropic SDK 的消息相同）。响应体为空时只有状态。其他异常用它自己的说明。
formatProviderError :: Maybe Text -> SomeException -> Text
formatProviderError prefix e = case fromException e of
  Just statusError ->
    let status = T.pack (show (httpErrorStatus statusError))
        body = truncateErrorText (T.strip (httpErrorBody statusError)) maxProviderErrorBodyChars
        shown = if T.null body then statusFallback statusError else body
     in case prefix of
          Just label -> label <> " (" <> status <> "): " <> shown
          Nothing -> status <> " " <> shown
  Nothing -> errorMessageOf e
  where
    statusFallback statusError
      | T.null (httpErrorStatusText statusError) = "status code (no body)"
      | otherwise = httpErrorStatusText statusError

-- | 异常的展示文本，不带提供商前缀。
errorMessageText :: SomeException -> Text
errorMessageText = formatProviderError Nothing
