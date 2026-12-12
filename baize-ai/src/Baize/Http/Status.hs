-- 提供商的非 2xx 响应。单独成模块，让重试逻辑与传输层都能引用它而不互相依赖。
module Baize.Http.Status (HttpStatusError (..)) where

import Control.Exception (Exception (..))
import Data.Text (Text)
import qualified Data.Text as T

-- | 提供商返回了非 2xx 状态。重试逻辑与错误格式化读它的状态码、响应头与响应体。
data HttpStatusError = HttpStatusError
  { httpErrorLabel :: !Text
  -- ^ 请求的名称，用于消息，例如 "pi-image"。
  , httpErrorStatus :: !Int
  , httpErrorStatusText :: !Text
  , httpErrorHeaders :: ![(Text, Text)]
  , httpErrorBody :: !Text
  }

instance Show HttpStatusError where
  show e = T.unpack (httpErrorLabel e <> " 返回 HTTP 状态码 " <> T.pack (show (httpErrorStatus e)))

instance Exception HttpStatusError where
  displayException e
    | T.null (httpErrorBody e) = show e
    | otherwise = T.unpack (T.pack (show (httpErrorStatus e)) <> " " <> httpErrorBody e)
