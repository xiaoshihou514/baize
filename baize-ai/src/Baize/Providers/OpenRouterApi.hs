-- OpenRouter 模型列表的价格换算，对应上游 providers/openrouter-api.ts。
module Baize.Providers.OpenRouterApi
  ( OpenRouterPricing (..)
  , OpenRouterPricingOverride (..)
  , OpenRouterTopProvider (..)
  , OpenRouterModel (..)
  , openRouterCost
  , openRouterImageCost
  ) where

import Baize.ModelSchema (ModelCost (..), ModelCostTier (..))
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

-- | OpenRouter 的每词元价格，十进制字符串。
data OpenRouterPricing = OpenRouterPricing
  { orpPrompt :: Maybe Text
  , orpCompletion :: Maybe Text
  , orpInputCacheRead :: Maybe Text
  , orpInputCacheWrite :: Maybe Text
  , orpImageOutput :: Maybe Text
  -- ^ 图像输出词元；同一响应的文本与推理输出仍按 completion 计价。
  , orpOverrides :: [OpenRouterPricingOverride]
  }
  deriving (Eq, Show)

-- | 有条件的价格。min_prompt_tokens 选择按提示长度的价格；utc_* 字段选择按时段或星期的价格。
-- 缺少的价格沿用基础价。
data OpenRouterPricingOverride = OpenRouterPricingOverride
  { oroMinPromptTokens :: Maybe Double
  , oroHasTimeWindow :: Bool
  -- ^ 是否带 utc_start、utc_end 或 utc_days 之一。
  , oroPrompt :: Maybe Text
  , oroCompletion :: Maybe Text
  , oroInputCacheRead :: Maybe Text
  , oroInputCacheWrite :: Maybe Text
  }
  deriving (Eq, Show)

-- | 模型的首选上游的限制；OpenRouter 用缺席、null 或 0 表示未知。
data OpenRouterTopProvider = OpenRouterTopProvider
  { otpContextLength :: Maybe Int
  , otpMaxCompletionTokens :: Maybe Int
  }
  deriving (Eq, Show)

-- | 白泽从 OpenRouter 的 GET /models 与 GET /models/user 读取的模型字段。
data OpenRouterModel = OpenRouterModel
  { ormId :: !Text
  , ormContextLength :: Maybe Int
  , ormTopProvider :: Maybe OpenRouterTopProvider
  , ormPricing :: Maybe OpenRouterPricing
  }
  deriving (Eq, Show)

instance FromJSON OpenRouterPricing where
  parseJSON = withObject "OpenRouterPricing" $ \o ->
    OpenRouterPricing
      <$> price o "prompt"
      <*> price o "completion"
      <*> price o "input_cache_read"
      <*> price o "input_cache_write"
      <*> price o "image_output"
      <*> (fromMaybe [] <$> o .:? "overrides")

instance FromJSON OpenRouterPricingOverride where
  parseJSON = withObject "OpenRouterPricingOverride" $ \o ->
    OpenRouterPricingOverride
      <$> o .:? "min_prompt_tokens"
      <*> pure (any (`KeyMap.member` o) ["utc_start", "utc_end", "utc_days"])
      <*> price o "prompt"
      <*> price o "completion"
      <*> price o "input_cache_read"
      <*> price o "input_cache_write"

-- 价格字段：通常是十进制字符串；数字照样接受，交给与 parseFloat 一致的解析。
price :: A.Object -> A.Key -> Parser (Maybe Text)
price o key = case KeyMap.lookup key o of
  Just (A.String text) -> pure (Just text)
  Just number@(A.Number _) -> Just . T.pack . show <$> (parseJSON number :: Parser Double)
  _ -> pure Nothing

instance FromJSON OpenRouterTopProvider where
  parseJSON = withObject "OpenRouterTopProvider" $ \o ->
    OpenRouterTopProvider <$> o .:? "context_length" <*> o .:? "max_completion_tokens"

instance FromJSON OpenRouterModel where
  parseJSON = withObject "OpenRouterModel" $ \o ->
    OpenRouterModel <$> o .: "id" <*> o .:? "context_length" <*> o .:? "top_provider" <*> o .:? "pricing"

-- 把每词元的价格换成每百万词元的价格，保留 6 位小数。0 表示免费；缺少、无效与负数的价格用
-- 备用值：OpenRouter 对 openrouter/auto 这类路由模型报告 -1，它的价格取决于选中的模型。
perMillion :: Maybe Text -> Double -> Double
perMillion value fallback = case parseFloat =<< value of
  Just perToken | perToken >= 0 -> fromIntegral (round (perToken * 1_000_000 * 1_000_000) :: Integer) / 1_000_000
  _ -> fallback
  where
    -- 与 JavaScript 的 parseFloat 一样：跳过开头的空白，读出最长的数字前缀。
    parseFloat text = case TR.double (T.stripStart text) of
      Right (number, _) -> Just number
      Left _ -> Nothing

-- | 把 OpenRouter 的每词元价格换成白泽的每百万词元价格。缺少、无效与负数的基础价为 0。
-- 按提示长度的覆盖变成整个请求的分档，分档没有列出的价格沿用基础价；按时段的覆盖被跳过，
-- 因为『ModelCost』表达不了它们。
openRouterCost :: Maybe OpenRouterPricing -> ModelCost
openRouterCost pricing =
  base {mcTiers = if null tiers then Nothing else Just tiers}
  where
    field f = pricing >>= f
    base =
      ModelCost
        { mcInput = perMillion (field orpPrompt) 0
        , mcOutput = perMillion (field orpCompletion) 0
        , mcCacheRead = perMillion (field orpInputCacheRead) 0
        , mcCacheWrite = perMillion (field orpInputCacheWrite) 0
        , mcImageOutput = Nothing
        , mcTiers = Nothing
        }
    tiers = mapMaybe tier (maybe [] orpOverrides pricing)
    tier override = case oroMinPromptTokens override of
      Just threshold
        | not (oroHasTimeWindow override) ->
            Just
              ModelCostTier
                { tierInputTokensAbove = threshold
                , tierCost =
                    base
                      { mcInput = perMillion (oroPrompt override) (mcInput base)
                      , mcOutput = perMillion (oroCompletion override) (mcOutput base)
                      , mcCacheRead = perMillion (oroInputCacheRead override) (mcCacheRead base)
                      , mcCacheWrite = perMillion (oroInputCacheWrite override) (mcCacheWrite base)
                      }
                }
      _ -> Nothing

-- | 图像模型的『openRouterCost』，加上 image_output 作为图像输出价。图像词元的价格往往是同一
-- 响应里文本与推理词元的 completion 价格的十倍以上。
openRouterImageCost :: Maybe OpenRouterPricing -> ModelCost
openRouterImageCost pricing = case pricing >>= orpImageOutput of
  Nothing -> cost
  Just imageOutput -> cost {mcImageOutput = Just (perMillion (Just imageOutput) (mcOutput cost))}
  where
    cost = openRouterCost pricing
