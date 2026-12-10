-- 可注入的 HTTP 传输：对应上游 StreamOptions.fetch。这里只有类型，默认实现在 baize-ai 的 Baize.Http。
module Baize.Fetch
  ( HttpRequest (..)
  , HttpResponse (..)
  , Fetch (..)
  ) where

import Baize.Abort (AbortSignal)
import Data.ByteString (ByteString)
import Data.Text (Text)

-- | 一次 HTTP 请求。请求头已合并完毕，不含被抑制的项。
data HttpRequest = HttpRequest
  { requestMethod :: !Text
  , requestUrl :: !Text
  , requestHeaders :: ![(Text, Text)]
  , requestBody :: !ByteString
  , requestSignal :: !AbortSignal
  -- ^ 取消信号。触发时正在进行的连接、等待与读取都要尽快结束并抛出信号的原因。
  }

-- | 一次 HTTP 响应。状态行与响应头已经到达，响应体按块读取。
data HttpResponse = HttpResponse
  { responseStatusCode :: !Int
  , responseStatusText :: !Text
  -- ^ 状态行里的原因短语；HTTP/2 没有它，此时为空。
  , responseHeaderList :: ![(Text, Text)]
  -- ^ 响应头，名字为小写。
  , responseReadChunk :: IO ByteString
  -- ^ 读取下一块响应体；读完后返回空字节串。
  , responseClose :: IO ()
  -- ^ 释放连接。可以重复调用；读完响应体之后调用也无害。
  }

-- | 传输函数。调用方可以用它替换默认的 HTTP 客户端，例如在测试里返回固定响应。
newtype Fetch = Fetch {runFetch :: HttpRequest -> IO HttpResponse}
