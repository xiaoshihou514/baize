{-# OPTIONS_GHC -Wno-orphans #-}
-- 模型目录标量类型的 JSON 编解码：思考等级、模态、缓存保留、价格、提示缓存与输入限制。
-- 对应上游 providers/model-schema.ts 的线格式。
--
-- 实例是孤儿实例：核心类型模块（"Baize.ModelSchema"）只描述数据，不依赖线格式，
-- 线格式集中放在 Baize.Codec.* 里，换格式或加格式都不必动核心类型。
module Baize.Codec.Schema () where

import Baize.Codec.Common
import Baize.ModelSchema
import Data.Aeson
import Data.Aeson.Types (Parser, toJSONKeyText)
import qualified Data.Text as T

-- 思考等级

instance ToJSON ThinkingLevel where
  toJSON = enumToJSON thinkingLevelText
  toEncoding = enumToEncoding thinkingLevelText

instance FromJSON ThinkingLevel where
  parseJSON = parseEnum "思考等级" thinkingLevelText

instance ToJSON ModelThinkingLevel where
  toJSON = String . modelThinkingLevelText
  toEncoding = toEncoding . modelThinkingLevelText

instance FromJSON ModelThinkingLevel where
  parseJSON = withText "思考等级" parseModelThinkingLevel

-- | 思考等级作为对象的键：思考等级映射与按等级的采样参数都以它为键。
instance ToJSONKey ModelThinkingLevel where
  toJSONKey = toJSONKeyText modelThinkingLevelText

instance FromJSONKey ModelThinkingLevel where
  fromJSONKey = FromJSONKeyTextParser parseModelThinkingLevel

parseModelThinkingLevel :: T.Text -> Parser ModelThinkingLevel
parseModelThinkingLevel t = case modelThinkingLevelFromText t of
  Just level -> pure level
  Nothing -> fail ("思考等级 不认识的取值 " <> show t <> "，可取 " <> show (map modelThinkingLevelText modelThinkingLevels))

-- 模态与缓存保留

instance ToJSON Modality where
  toJSON = enumToJSON modalityText
  toEncoding = enumToEncoding modalityText

instance FromJSON Modality where
  parseJSON = parseEnum "模态" modalityText

instance ToJSON CacheRetention where
  toJSON = enumToJSON cacheRetentionText
  toEncoding = enumToEncoding cacheRetentionText

instance FromJSON CacheRetention where
  parseJSON = parseEnum "缓存保留" cacheRetentionText

-- 价格

-- | 四项基本单价，价格与价格档共用。
rateFields :: KeyValue e kv => ModelCost -> [kv]
rateFields cost =
  [ "input" .= JsNumber (mcInput cost)
  , "output" .= JsNumber (mcOutput cost)
  , "cacheRead" .= JsNumber (mcCacheRead cost)
  , "cacheWrite" .= JsNumber (mcCacheWrite cost)
  ]

costFields :: KeyValue e kv => ModelCost -> [kv]
costFields cost =
  rateFields cost
    <> optField "imageOutput" (JsNumber <$> mcImageOutput cost)
    <> optField "tiers" (mcTiers cost)

instance ToJSON ModelCost where
  toJSON cost = objectOf (costFields cost)
  toEncoding cost = encodingOf (costFields cost)

-- | 目录里偶有上游类型之外的价格字段（例如 perImage），解码时忽略。
instance FromJSON ModelCost where
  parseJSON = withObject "ModelCost" \o -> do
    rates <- parseRates o
    imageOutput <- o .:? "imageOutput"
    tiers <- o .:? "tiers"
    pure rates {mcImageOutput = imageOutput, mcTiers = tiers}

parseRates :: Object -> Parser ModelCost
parseRates o =
  ModelCost
    <$> o .: "input"
    <*> o .: "output"
    <*> o .: "cacheRead"
    <*> o .: "cacheWrite"
    <*> pure Nothing
    <*> pure Nothing

-- | 价格档在线上是扁平的：门槛与四项单价并列。档内的『mcImageOutput』与『mcTiers』不上线。
tierFields :: KeyValue e kv => ModelCostTier -> [kv]
tierFields tier = ("inputTokensAbove" .= JsNumber (tierInputTokensAbove tier)) : rateFields (tierCost tier)

instance ToJSON ModelCostTier where
  toJSON tier = objectOf (tierFields tier)
  toEncoding tier = encodingOf (tierFields tier)

instance FromJSON ModelCostTier where
  parseJSON = withObject "ModelCostTier" \o -> ModelCostTier <$> o .: "inputTokensAbove" <*> parseRates o

-- 提示缓存

promptCacheFields :: KeyValue e kv => ModelPromptCache -> [kv]
promptCacheFields cache = optField "short" (JsNumber <$> pcShort cache) <> optField "long" (JsNumber <$> pcLong cache)

instance ToJSON ModelPromptCache where
  toJSON cache = objectOf (promptCacheFields cache)
  toEncoding cache = encodingOf (promptCacheFields cache)

instance FromJSON ModelPromptCache where
  parseJSON = withObject "ModelPromptCache" \o -> ModelPromptCache <$> o .:? "short" <*> o .:? "long"

-- 输入限制

resizeFields :: KeyValue e kv => ModelImageResizeOptions -> [kv]
resizeFields r =
  optField "maxWidth" (resizeMaxWidth r)
    <> optField "maxHeight" (resizeMaxHeight r)
    <> optField "maxBytes" (resizeMaxBytes r)
    <> optField "jpegQuality" (resizeJpegQuality r)

instance ToJSON ModelImageResizeOptions where
  toJSON r = objectOf (resizeFields r)
  toEncoding r = encodingOf (resizeFields r)

instance FromJSON ModelImageResizeOptions where
  parseJSON = withObject "ModelImageResizeOptions" \o ->
    ModelImageResizeOptions
      <$> optIntField o "maxWidth"
      <*> optIntField o "maxHeight"
      <*> optIntField o "maxBytes"
      <*> optIntField o "jpegQuality"

imageLimitFields :: KeyValue e kv => ModelImageInputLimits -> [kv]
imageLimitFields l =
  optField "resize" (imageResize l)
    <> optField "maxPerMessage" (imageMaxPerMessage l)
    <> optField "maxPerRequest" (imageMaxPerRequest l)

instance ToJSON ModelImageInputLimits where
  toJSON l = objectOf (imageLimitFields l)
  toEncoding l = encodingOf (imageLimitFields l)

instance FromJSON ModelImageInputLimits where
  parseJSON = withObject "ModelImageInputLimits" \o ->
    ModelImageInputLimits
      <$> o .:? "resize"
      <*> optIntField o "maxPerMessage"
      <*> optIntField o "maxPerRequest"

-- | 线上的图片限制字段名是 images。
inputLimitFields :: KeyValue e kv => ModelInputLimits -> [kv]
inputLimitFields l = optField "maxRequestBytes" (maxRequestBytes l) <> optField "images" (imageLimits l)

instance ToJSON ModelInputLimits where
  toJSON l = objectOf (inputLimitFields l)
  toEncoding l = encodingOf (inputLimitFields l)

instance FromJSON ModelInputLimits where
  parseJSON = withObject "ModelInputLimits" \o ->
    ModelInputLimits <$> optIntField o "maxRequestBytes" <*> o .:? "images"
