-- 模型目录里与具体 API 无关的标量类型：思考等级、输入模态、缓存保留、价格与输入限制。
-- 对应上游 providers/model-schema.ts。
module Baize.ModelSchema
  ( Modality (..)
  , modalityText
  , modalityFromText
  , ThinkingLevel (..)
  , ModelThinkingLevel (..)
  , thinkingLevels
  , modelThinkingLevels
  , thinkingLevelText
  , modelThinkingLevelText
  , thinkingLevelFromText
  , modelThinkingLevelFromText
  , toModelThinkingLevel
  , modelThinkingLevelToLevel
  , ThinkingLevelMap
  , CacheRetention (..)
  , cacheRetentionText
  , cacheRetentionFromText
  , ModelCost (..)
  , ModelCostTier (..)
  , zeroCost
  , ModelPromptCache (..)
  , ModelImageResizeOptions (..)
  , ModelImageInputLimits (..)
  , ModelInputLimits (..)
  ) where

import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | 输入或输出模态。
data Modality = TextModality | ImageModality
  deriving (Eq, Ord, Show, Enum, Bounded)

modalityText :: Modality -> Text
modalityText TextModality = "text"
modalityText ImageModality = "image"

modalityFromText :: Text -> Maybe Modality
modalityFromText t
  | t == "text" = Just TextModality
  | t == "image" = Just ImageModality
  | otherwise = Nothing

-- | 统一思考接口的等级，不含「关闭」。
data ThinkingLevel = TLMinimal | TLLow | TLMedium | TLHigh | TLXhigh | TLMax
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 模型可处的思考等级：「关闭」或一个『ThinkingLevel』。派生的顺序由低到高。
data ModelThinkingLevel = MTLOff | MTLLevel ThinkingLevel
  deriving (Eq, Ord, Show)

thinkingLevels :: [ThinkingLevel]
thinkingLevels = [minBound .. maxBound]

-- | 由低到高的全部等级。
modelThinkingLevels :: [ModelThinkingLevel]
modelThinkingLevels = MTLOff : map MTLLevel thinkingLevels

thinkingLevelText :: ThinkingLevel -> Text
thinkingLevelText level = case level of
  TLMinimal -> "minimal"
  TLLow -> "low"
  TLMedium -> "medium"
  TLHigh -> "high"
  TLXhigh -> "xhigh"
  TLMax -> "max"

modelThinkingLevelText :: ModelThinkingLevel -> Text
modelThinkingLevelText MTLOff = "off"
modelThinkingLevelText (MTLLevel level) = thinkingLevelText level

thinkingLevelFromText :: Text -> Maybe ThinkingLevel
thinkingLevelFromText t = listToMaybe (mapMaybe match thinkingLevels)
  where
    match level = if thinkingLevelText level == t then Just level else Nothing

modelThinkingLevelFromText :: Text -> Maybe ModelThinkingLevel
modelThinkingLevelFromText "off" = Just MTLOff
modelThinkingLevelFromText t = MTLLevel <$> thinkingLevelFromText t

toModelThinkingLevel :: ThinkingLevel -> ModelThinkingLevel
toModelThinkingLevel = MTLLevel

modelThinkingLevelToLevel :: ModelThinkingLevel -> Maybe ThinkingLevel
modelThinkingLevelToLevel MTLOff = Nothing
modelThinkingLevelToLevel (MTLLevel level) = Just level

-- | 模型的思考等级映射。字符串是发给提供商的值，Nothing 表示该等级不受支持；
-- 缺席的等级用提供商的默认值。
type ThinkingLevelMap = Map ModelThinkingLevel (Maybe Text)

-- | 提示缓存保留偏好。
data CacheRetention = CacheNone | CacheShort | CacheLong
  deriving (Eq, Ord, Show, Enum, Bounded)

cacheRetentionText :: CacheRetention -> Text
cacheRetentionText CacheNone = "none"
cacheRetentionText CacheShort = "short"
cacheRetentionText CacheLong = "long"

cacheRetentionFromText :: Text -> Maybe CacheRetention
cacheRetentionFromText t
  | t == "none" = Just CacheNone
  | t == "short" = Just CacheShort
  | t == "long" = Just CacheLong
  | otherwise = Nothing

-- | 每百万词元的美元价格。
data ModelCost = ModelCost
  { mcInput :: !Double
  , mcOutput :: !Double
  , mcCacheRead :: !Double
  , mcCacheWrite :: !Double
  , mcImageOutput :: Maybe Double
  -- ^ 图像输出词元的价格。未设置时图像词元按『mcOutput』计价。
  , mcTiers :: Maybe [ModelCostTier]
  -- ^ 按请求输入量分档的价格。命中的最高一档适用于整个请求。
  }
  deriving (Eq, Ord, Show, Generic)

-- | 一档价格：请求输入超过『tierInputTokensAbove』个词元时适用。
data ModelCostTier = ModelCostTier
  { tierInputTokensAbove :: !Double
  , tierCost :: !ModelCost
  }
  deriving (Eq, Ord, Show, Generic)

zeroCost :: ModelCost
zeroCost = ModelCost 0 0 0 0 Nothing Nothing

-- | 各保留档的提示缓存寿命（秒）。提供商的缓存行为未知时不设置。
data ModelPromptCache = ModelPromptCache
  { pcShort :: Maybe Double
  , pcLong :: Maybe Double
  }
  deriving (Eq, Ord, Show, Generic)

-- | 图片进入对话历史前的缩放配置。
data ModelImageResizeOptions = ModelImageResizeOptions
  { resizeMaxWidth :: Maybe Int
  , resizeMaxHeight :: Maybe Int
  , resizeMaxBytes :: Maybe Int
  , resizeJpegQuality :: Maybe Int
  }
  deriving (Eq, Ord, Show, Generic)

-- | 提供商对图片输入的限制。
data ModelImageInputLimits = ModelImageInputLimits
  { imageResize :: Maybe ModelImageResizeOptions
  , imageMaxPerMessage :: Maybe Int
  , imageMaxPerRequest :: Maybe Int
  }
  deriving (Eq, Ord, Show, Generic)

-- | 提供商的输入限制。
data ModelInputLimits = ModelInputLimits
  { maxRequestBytes :: Maybe Int
  , imageLimits :: Maybe ModelImageInputLimits
  }
  deriving (Eq, Ord, Show, Generic)
