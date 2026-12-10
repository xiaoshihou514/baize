{-# LANGUAGE DataKinds #-}

-- Radius 网关的配置与目录，对应上游 providers/radius-config.ts。
--
-- 网关的 GET /v1/config 给出 baseUrl 与这个账户可用的聊天、决策（分类）与图像模型。配置是线上
-- 输入：逐项检查形状，丢弃不合格的条目，再交给模型目录的编解码器变成类型化的模型。
module Baize.Providers.RadiusConfig
  ( defaultRadiusGateway
  , RadiusGatewayConfig (..)
  , sanitizeRadiusGatewayConfig
  , normalizeRadiusGatewayUrl
  , getRadiusCredentialConfig
  , getRadiusModelsFromConfig
  , getRadiusClassifierModelsFromConfig
  , getRadiusImageModelsFromConfig
  , getRadiusAllModelsFromConfig
  , getRadiusModels
  , loadRadiusGatewayConfig
  ) where

import Baize.Abort (AbortSignal)
import Baize.Api (ApiKind (..))
import Baize.Auth.Types (OAuthCredential (..))
import Baize.Codec ()
import Baize.Errors (failWith)
import Baize.Fetch
import Baize.Http (readBody)
import Baize.Json (JsonObject)
import Baize.Providers.Common (bearer)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as A
import qualified Data.ByteString as B
import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.URI (URI (..), parseAbsoluteURI, uriToString)

-- | 默认的 Radius 网关。
defaultRadiusGateway :: Text
defaultRadiusGateway = "https://radius.pi.dev"

-- | 检查过形状的网关配置。各条目保留原始字段，由『getRadius*FromConfig』补上 api、provider、
-- baseUrl 与 type 之后解码成模型。
data RadiusGatewayConfig = RadiusGatewayConfig
  { radiusBaseUrl :: !Text
  , radiusChatModels :: [JsonObject]
  , radiusDecisionModels :: Maybe [JsonObject]
  , radiusImageModels :: Maybe [JsonObject]
  }
  deriving (Eq, Show)

-- 条目的一个字段是否有某种形状。
fieldIs :: (A.Value -> Bool) -> A.Key -> JsonObject -> Bool
fieldIs test key object = maybe False test (KeyMap.lookup key object)

isString, isArray, isNumber, isBool, isObject :: A.Value -> Bool
isString = \case A.String _ -> True; _ -> False
isArray = \case A.Array _ -> True; _ -> False
isNumber = \case A.Number _ -> True; _ -> False
isBool = \case A.Bool _ -> True; _ -> False
isObject = \case A.Object _ -> True; _ -> False

-- 决策模型：id、name、input 数组、cost 对象与 contextWindow 数字。
isClassifierEntry :: JsonObject -> Bool
isClassifierEntry object =
  fieldIs isString "id" object
    && fieldIs isString "name" object
    && fieldIs isArray "input" object
    && fieldIs isObject "cost" object
    && fieldIs isNumber "contextWindow" object

-- 聊天模型：决策模型的字段，加上 reasoning 布尔值与 maxTokens 数字。
isChatEntry :: JsonObject -> Bool
isChatEntry object = isClassifierEntry object && fieldIs isBool "reasoning" object && fieldIs isNumber "maxTokens" object

-- 图像模型：id、name、input 与 output 数组（output 含 "image"）、cost 对象。
isImageEntry :: JsonObject -> Bool
isImageEntry object =
  fieldIs isString "id" object
    && fieldIs isString "name" object
    && fieldIs isArray "input" object
    && fieldIs (\case A.Array values -> A.String "image" `elem` values; _ -> False) "output" object
    && fieldIs isObject "cost" object

-- 只保留认识的模态 text 与 image。
sanitizeModalities :: A.Key -> JsonObject -> JsonObject
sanitizeModalities key object = maybe object (\value -> KeyMap.insert key (keep value) object) (KeyMap.lookup key object)
  where
    keep = \case
      A.Array values -> A.toJSON [value | value <- toList values, value `elem` [A.String "text", A.String "image"]]
      other -> other

-- 数组里的对象。
objects :: A.Value -> Maybe [JsonObject]
objects = \case
  A.Array values -> Just [object | A.Object object <- toList values]
  _ -> Nothing

-- | 检查网关配置的形状：baseUrl 必须是字符串，models 必须是数组；不合格的条目被丢弃，
-- 图像条目的模态只保留 text 与 image。
sanitizeRadiusGatewayConfig :: A.Value -> Maybe RadiusGatewayConfig
sanitizeRadiusGatewayConfig = \case
  A.Object object -> do
    A.String baseUrl <- KeyMap.lookup "baseUrl" object
    models <- KeyMap.lookup "models" object >>= objects
    pure
      RadiusGatewayConfig
        { radiusBaseUrl = baseUrl
        , radiusChatModels = filter isChatEntry models
        , radiusDecisionModels = filter isClassifierEntry <$> (KeyMap.lookup "decision" object >>= objects)
        , radiusImageModels =
            map (sanitizeModalities "output" . sanitizeModalities "input") . filter isImageEntry
              <$> (KeyMap.lookup "images" object >>= objects)
        }
  _ -> Nothing

-- | 规范化网关地址：没有协议时补 https://，去掉末尾的斜杠。
normalizeRadiusGatewayUrl :: Text -> Text
normalizeRadiusGatewayUrl value =
  let lower = T.toLower value
      withScheme = if "http://" `T.isPrefixOf` lower || "https://" `T.isPrefixOf` lower then value else "https://" <> value
   in T.dropWhileEnd (== '/') withScheme

-- | 旧版 Radius 实现缓存在 OAuth 凭据 gatewayConfig 字段里的配置。
getRadiusCredentialConfig :: Maybe OAuthCredential -> Maybe RadiusGatewayConfig
getRadiusCredentialConfig credential = credential >>= KeyMap.lookup "gatewayConfig" . oaExtra >>= sanitizeRadiusGatewayConfig

-- 补上目录字段之后解码；解码不了的条目被丢弃。
decodeEntries :: (A.Value -> A.Parser a) -> [(A.Key, A.Value)] -> [JsonObject] -> [a]
decodeEntries parser extra = mapMaybe (\object -> A.parseMaybe parser (A.Object (KeyMap.union (KeyMap.fromList extra) object)))

-- | 配置里的聊天模型，api 为 pi-messages。
getRadiusModelsFromConfig :: Text -> RadiusGatewayConfig -> [Model 'PiMessages]
getRadiusModelsFromConfig providerId config =
  [ model
  | AnyChat some <- decodeEntries A.parseJSON (catalogFields "pi-messages" providerId config) (radiusChatModels config)
  , Just model <- [narrowApi some]
  ]

-- | 配置里的决策模型，作为 pi-decision 分类模型。
getRadiusClassifierModelsFromConfig :: Text -> RadiusGatewayConfig -> [ClassifierModel]
getRadiusClassifierModelsFromConfig providerId config =
  decodeEntries A.parseJSON (("type", A.String "classifier") : catalogFields "pi-decision" providerId config) (maybe [] id (radiusDecisionModels config))

-- | 配置里的图像模型，api 为 pi-image。
getRadiusImageModelsFromConfig :: Text -> RadiusGatewayConfig -> [ImageModel]
getRadiusImageModelsFromConfig providerId config =
  decodeEntries A.parseJSON (("type", A.String "image") : catalogFields "pi-image" providerId config) (maybe [] id (radiusImageModels config))

-- 每个条目都要补上的字段。
catalogFields :: Text -> Text -> RadiusGatewayConfig -> [(A.Key, A.Value)]
catalogFields api providerId config =
  [("api", A.String api), ("provider", A.String providerId), ("baseUrl", A.String (radiusBaseUrl config))]

-- | 配置里的全部模型：先聊天，再分类，最后图像。
getRadiusAllModelsFromConfig :: Text -> RadiusGatewayConfig -> [AnyModel]
getRadiusAllModelsFromConfig providerId config =
  map (AnyChat . SomeModel) (getRadiusModelsFromConfig providerId config)
    ++ map AnyClassifier (getRadiusClassifierModelsFromConfig providerId config)
    ++ map AnyImage (getRadiusImageModelsFromConfig providerId config)

-- | 旧版凭据里缓存的聊天模型。
getRadiusModels :: Text -> Maybe OAuthCredential -> [Model 'PiMessages]
getRadiusModels providerId credential = maybe [] (getRadiusModelsFromConfig providerId) (getRadiusCredentialConfig credential)

-- | 从网关取配置：GET <网关的源>/v1/config，有密钥时带 Bearer 认证。
loadRadiusGatewayConfig :: Fetch -> Text -> Maybe Text -> AbortSignal -> IO RadiusGatewayConfig
loadRadiusGatewayConfig fetch gateway apiKey signal = do
  response <-
    runFetch
      fetch
      HttpRequest
        { requestMethod = "GET"
        , requestUrl = configUrl gateway
        , requestHeaders = ("accept", "application/json") : [("authorization", bearer key) | Just key <- [apiKey], not (T.null key)]
        , requestBody = B.empty
        , requestSignal = signal
        }
  body <- readBody response
  let status = responseStatusCode response
  if status < 200 || status >= 300
    then
      failWith
        ("Could not load Radius config from " <> gateway <> ": " <> T.pack (show status) <> ": " <> truncateHttpBody (TE.decodeUtf8With lenientDecode body))
    else case A.decodeStrict body >>= sanitizeRadiusGatewayConfig of
      Just config -> pure config
      Nothing -> failWith ("Invalid Radius config from " <> gateway)

-- 与 new URL("/v1/config", gateway) 一致：绝对路径换掉网关地址的路径、查询与片段。
configUrl :: Text -> Text
configUrl gateway = case parseAbsoluteURI (T.unpack gateway) of
  Just uri -> T.pack (uriToString id uri {uriPath = "/v1/config", uriQuery = "", uriFragment = ""} "")
  Nothing -> T.dropWhileEnd (== '/') gateway <> "/v1/config"

-- 错误消息里的响应体最多 512 个字符。
truncateHttpBody :: Text -> Text
truncateHttpBody body =
  let trimmed = T.strip body
   in if T.length trimmed > 512 then T.take 512 trimmed <> "…" else trimmed
