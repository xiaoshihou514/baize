-- Cloudflare Workers AI 上的 System One 模型，对应上游 api/cloudflare-workers-ai-system-one.ts。
--
-- REST 端点是 POST /accounts/{account}/ai/run，请求体 { model, input }。REST API 把模型输出包在
-- Cloudflare 的信封里。typesafe/jev 这类第三方模型还多一层运行记录：
-- { success, result: { state: "Completed", result: { answers, usage } } }；
-- @cf/cloudflare/clef 这类 Cloudflare 托管的模型直接返回输出：{ success, result: { model, answers, usage } }。
--
-- Clef 模型以 data 网址的 images 列表收图片；TypeSafe 的模型以 System One 的 assets 收图片，
-- 不需要 TypeSafe 的开启头。目录设置了 compat.imageInput；按模型 id 的判断只覆盖没有设置的模型。
module Baize.Api.CloudflareWorkersAISystemOne (cloudflareWorkersAISystemOneApi) where

import Baize.Api.Shared.JsonOperation (endpointUrl, jsNumberText)
import Baize.Api.Shared.SystemOne
import Baize.Compat (ImageInputMode (..))
import Baize.Errors (failWith)
import Baize.Json
import Baize.Provider (ClassifierApi' (..))
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 错误消息里的服务名。
label :: Text
label = "Cloudflare Workers AI"

-- | 分类的实现：公开的 bool 映射到线上的 noul。
cloudflareWorkersAISystemOneApi :: ClassifierApi'
cloudflareWorkersAISystemOneApi = ClassifierApi' (classifySystemOne transport)

-- Cloudflare 信封里的错误消息。
cloudflareErrorMessage :: Maybe JsonValue -> Text
cloudflareErrorMessage errors =
  case mapMaybe (\value -> jsonValueObject value >>= jsonLookup "message" >>= jsonText) (maybe [] id (errors >>= jsonList)) of
    [] -> label <> " request failed"
    messages -> label <> " error: " <> T.intercalate "; " messages

-- Workers AI 的 /ai/run 端点。
transport :: SystemOneTransport
transport =
  SystemOneTransport
    { transportApi = CloudflareWorkersAISystemOne
    , transportLabel = label
    , transportDetectCompat = \model ->
        ResolvedSystemOneCompat
          { resolvedImageInput = if "@cf/cloudflare/clef" `T.isPrefixOf` clfId model then ImageInputImages else ImageInputAssets
          , resolvedSendImageOptInHeader = False
          }
    , transportUrl = \model -> endpointUrl (clfBaseUrl model) "run"
    , transportPayload = \model request -> A.object [("model", A.String (clfId model)), ("input", A.Object request)]
    , transportOutput = output
    }
  where
    unexpected = failWith (label <> " returned an unexpected response")
    output body = do
      envelope <- maybe unexpected pure (jsonValueObject body)
      case jsonLookup "success" envelope of
        Just (A.Bool False) -> failWith (cloudflareErrorMessage (jsonLookup "errors" envelope))
        _ -> pure ()
      result <- maybe unexpected pure (jsonLookup "result" envelope >>= jsonValueObject)
      if KeyMap.member "answers" result
        then pure result
        else do
          case jsonLookup "state" result of
            Just (A.String "Completed") -> pure ()
            other -> failWith (label <> " run did not complete (state: " <> stateText other <> ")")
          maybe unexpected pure (jsonLookup "result" result >>= jsonValueObject)
    -- JavaScript 的 String(value)：运行状态通常是字符串。
    stateText = \case
      Nothing -> "undefined"
      Just (A.String text) -> text
      Just A.Null -> "null"
      Just (A.Bool flag) -> if flag then "true" else "false"
      Just value@(A.Number _) -> maybe "" jsNumberText (jsonDouble value)
      -- 数组与对象不会出现在合法的运行记录里，这里取 JavaScript 的大致写法。
      Just (A.Array _) -> "[array]"
      Just (A.Object _) -> "[object Object]"
