-- Cloudflare 端点占位符的展开，对应上游 providers/cloudflare-stream.ts。
--
-- 目录里的 baseUrl 含有 {CLOUDFLARE_ACCOUNT_ID} 与 {CLOUDFLARE_GATEWAY_ID}；分派之前用解析出的
-- 提供商 env 替换它们。
module Baize.Providers.CloudflareStream
  ( resolveCloudflareBaseUrl
  , cloudflareStreams
  , cloudflareClassifier
  ) where

import Baize.Options
import Baize.Provider
import Baize.Providers.CloudflareAuth (cloudflareAccountIdEnv, cloudflareGatewayIdEnv)
import Baize.Providers.Common (mapChatRequest, withoutDeferred)
import Baize.Types
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | 用 env 里的账户与网关 id 替换 baseUrl 中的占位符；env 缺某个值时保留它的占位符。
resolveCloudflareBaseUrl :: Maybe ProviderEnv -> Text -> Text
resolveCloudflareBaseUrl Nothing baseUrl = baseUrl
resolveCloudflareBaseUrl (Just env) baseUrl = foldr substitute baseUrl [cloudflareAccountIdEnv, cloudflareGatewayIdEnv]
  where
    substitute name url = case Map.lookup name env of
      Just value -> T.replace ("{" <> name <> "}") value url
      Nothing -> url

-- | 包装一个聊天实现，使端点占位符在分派之前由解析出的提供商 env 展开。
cloudflareStreams :: ChatApi api -> ChatApi api
cloudflareStreams =
  withoutDeferred
    . mapChatRequest
      ( \model options ->
          let env = prEnv (streamBase options)
           in (mapModelFields (\fields -> fields {mfBaseUrl = resolveCloudflareBaseUrl env (mfBaseUrl fields)}) model, options)
      )

-- | 分类实现的对应包装。
cloudflareClassifier :: ClassifierApi' -> ClassifierApi'
cloudflareClassifier classifier = ClassifierApi' $ \model context options ->
  classifyWith
    classifier
    model {clfBaseUrl = resolveCloudflareBaseUrl (prEnv (classifierBase options)) (clfBaseUrl model)}
    context
    options
