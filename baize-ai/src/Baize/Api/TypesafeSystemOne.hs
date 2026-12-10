-- TypeSafe 的原生 System One 协议，对应上游 api/typesafe-system-one.ts。
--
-- OpenRouter 提供同一协议，所以两个提供商都用这个 API，只是 baseUrl 不同。
-- TypeSafe 以 assets 收图片；这是实验功能，需要 TypeSafe-Danger-Zone-Images 开启头，没有它 API 回答 400。
-- OpenRouter 静默丢弃 assets，改为在状态里收 image_url 部件。藏起了提供商 id 与 OpenRouter 主机的代理
-- 后面的模型必须设置 compat.imageInput。
module Baize.Api.TypesafeSystemOne (typesafeSystemOneApi) where

import Baize.Api.Shared.JsonOperation (endpointUrl, isOpenRouterModel)
import Baize.Api.Shared.SystemOne
import Baize.Compat (ImageInputMode (..))
import Baize.Errors (failWith)
import Baize.Json
import Baize.Provider (ClassifierApi' (..))
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap

-- | 分类的实现：公开的 bool 映射到线上的 noul。
typesafeSystemOneApi :: ClassifierApi'
typesafeSystemOneApi = ClassifierApi' (classifySystemOne transport)

-- TypeSafe 与 OpenRouter 的 System One 端点。
transport :: SystemOneTransport
transport =
  SystemOneTransport
    { transportApi = TypesafeSystemOne
    , transportLabel = "System One API"
    , transportDetectCompat = \model ->
        if isOpenRouterModel model
          then ResolvedSystemOneCompat {resolvedImageInput = ImageInputStateImageUrls, resolvedSendImageOptInHeader = False}
          else ResolvedSystemOneCompat {resolvedImageInput = ImageInputAssets, resolvedSendImageOptInHeader = True}
    , transportUrl = \model -> endpointUrl (clfBaseUrl model) "systemone"
    , transportPayload = \model request -> A.Object (KeyMap.insert "model" (A.String (clfId model)) request)
    , transportOutput = \body -> maybe (failWith "System One API returned an unexpected response") pure (jsonValueObject body)
    }
