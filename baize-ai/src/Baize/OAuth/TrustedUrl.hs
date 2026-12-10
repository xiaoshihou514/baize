-- 可信的 http(s) 地址，对应上游 auth/oauth/trusted-url.ts。
--
-- 登录流程会用平台的 URL 处理程序打开服务端给出的地址，而处理程序也会启动 file: 地址或自定义协议。
-- 规范化会把控制字符百分号编码，所以结果也可以安全地嵌进终端超链接。
module Baize.OAuth.TrustedUrl
  ( trustedHttpUrl
  , trustedHttpUrlValue
  ) where

import Baize.Json (JsonValue, jsonText)
import Baize.OAuth.Url (parseUrl, urlHref, urlScheme)
import Data.Text (Text)

-- | 文本是 http 或 https 地址时返回规范化后的地址，否则为 Nothing。
trustedHttpUrl :: Text -> Maybe Text
trustedHttpUrl value = do
  url <- parseUrl value
  if urlScheme url `elem` ["http", "https"] then Just (urlHref url) else Nothing

-- | 线格式里的值：只有字符串可能可信。
trustedHttpUrlValue :: Maybe JsonValue -> Maybe Text
trustedHttpUrlValue value = value >>= jsonText >>= trustedHttpUrl
