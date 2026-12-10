-- 可注入的 HTTP 传输：对应上游 StreamOptions.fetch。这里只有类型，实现在 baize-ai 的 Baize.Http。
module Baize.Fetch
  ( HttpRequest (..)
  , HttpResponse (..)
  , Fetch (..)
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)

-- | 一次 HTTP 请求。请求头已合并完毕，不含被抑制的项。
data HttpRequest = HttpRequest
  { requestMethod :: !Text
  , requestUrl :: !Text
  , requestHeaders :: ![(Text, Text)]
  , requestBody :: !ByteString
  , requestTimeoutMs :: Maybe Int
  -- ^ 整个请求（含读取响应体）的超时，毫秒。
  }

-- | 一次 HTTP 响应。状态行与请求头已经到达，响应体按块读取。
data HttpResponse = HttpResponse
  { responseStatus :: !Int
  , responseHeaders :: ![(Text, Text)]
  , responseBodyChunk :: IO ByteString
  -- ^ 读取下一块响应体；响应体读完后返回空字节串。
  }

-- | 传输函数。调用方可以用它替换默认的 HTTP 客户端，例如在测试里返回固定响应。
newtype Fetch = Fetch {runFetch :: HttpRequest -> IO HttpResponse}
