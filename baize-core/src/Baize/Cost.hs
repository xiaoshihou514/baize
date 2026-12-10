-- 成本计算，对应上游 models.ts 的 calculateCost 与 utils/openrouter-cost.ts。
module Baize.Cost
  ( calculateCost
  , calculateCostFor
  , withCalculatedCost
  , OpenRouterUsageAccounting (..)
  , OpenRouterCostDetails (..)
  , isOpenRouterTarget
  , applyOpenRouterReportedCost
  ) where

import Baize.ModelSchema (ModelCost (..), ModelCostTier (..))
import Baize.Types
import Data.List (maximumBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T

-- 只有四项单价的目录条目：基础价格，或一档价格去掉它所在的列表。
ratesOnly :: ModelCost -> ModelCost
ratesOnly cost =
  ModelCost
    { mcInput = mcInput cost
    , mcOutput = mcOutput cost
    , mcCacheRead = mcCacheRead cost
    , mcCacheWrite = mcCacheWrite cost
    , mcImageOutput = mcImageOutput cost
    , mcTiers = Nothing
    }

-- 命中的价格档：请求输入量超过门槛的最高一档，没有命中时是基础价格。
ratesFor :: ModelCost -> Int -> ModelCost
ratesFor modelCost inputTokens = case mcTiers modelCost of
  Nothing -> ratesOnly modelCost
  Just tiers ->
    case [tier | tier <- tiers, fromIntegral inputTokens > tierInputTokensAbove tier] of
      [] -> ratesOnly modelCost
      matching -> ratesOnly (tierCost (maximumBy (comparing tierInputTokensAbove) matching))

-- | 按模型的目录单价计算一次用量的成本（美元）。
--
-- Anthropic 对保留 1 小时的缓存写入按基础输入价的两倍收费。
-- 图像模型把图像词元按『mcImageOutput』计价，其余输出按『mcOutput』；提供商没有给出拆分时，
-- 全部输出都算图像词元，图像价格永远不会少收。
calculateCost :: ModelCost -> Usage -> Cost
calculateCost modelCost usage =
  Cost
    { costInput = inputCost
    , costOutput = outputCost
    , costCacheRead = cacheReadCost
    , costCacheWrite = cacheWriteCost
    , costTotal = inputCost + outputCost + cacheReadCost + cacheWriteCost
    , costTotalFromProvider = Just False
    }
  where
    inputTokens = usageInput usage + usageCacheRead usage + usageCacheWrite usage
    rates = ratesFor modelCost inputTokens
    perMillion value = value / 1_000_000
    inputCost = perMillion (mcInput rates * fromIntegral (usageInput usage))
    longWrite = fromMaybe 0 (usageCacheWrite1h usage)
    shortWrite = usageCacheWrite usage - longWrite
    cacheWriteCost = perMillion (mcCacheWrite rates * fromIntegral shortWrite + mcInput rates * 2 * fromIntegral longWrite)
    cacheReadCost = perMillion (mcCacheRead rates * fromIntegral (usageCacheRead usage))
    imageRate = fromMaybe 0 (mcImageOutput modelCost)
    imageTokens = case mcImageOutput modelCost of
      Nothing -> 0
      Just _ -> min (usageOutput usage) (fromMaybe (usageOutput usage) (usageImageOutput usage))
    outputCost =
      perMillion
        ( mcOutput rates * fromIntegral (usageOutput usage - imageTokens)
            + imageRate * fromIntegral imageTokens
        )

-- | 同『calculateCost』，接受任意一种模型。
calculateCostFor :: IsModel m => m -> Usage -> Cost
calculateCostFor = calculateCost . modelInfoCost

-- | 把用量替换成算好成本的用量。
withCalculatedCost :: IsModel m => m -> Usage -> Usage
withCalculatedCost model usage = usage {usageCost = calculateCostFor model usage}

-- | OpenRouter 报告的计费信息。
data OpenRouterUsageAccounting = OpenRouterUsageAccounting
  { orCost :: Maybe Double
  -- ^ 向用户的 OpenRouter 账户收取的金额。
  , orIsByok :: Maybe Bool
  -- ^ OpenRouter 是否使用了用户自己的上游提供商密钥。
  , orCostDetails :: Maybe OpenRouterCostDetails
  }

-- | 通过用户的上游提供商账户计费的推理成本明细。
data OpenRouterCostDetails = OpenRouterCostDetails
  { upstreamInferenceCost :: Maybe Double
  -- ^ 推理总成本，可得时才有。
  , upstreamInferencePromptCost :: Maybe Double
  -- ^ 提示处理的成本，含提供商侧的缓存价格。
  , upstreamInferenceCompletionsCost :: Maybe Double
  -- ^ 补全生成的成本。
  }

-- 有效的成本：有限的非负数。
isValidCost :: Maybe Double -> Bool
isValidCost = maybe False (\value -> not (isNaN value || isInfinite value) && value >= 0)

-- | 请求是否走 OpenRouter：按提供商 id（baseUrl 被覆盖后仍然成立），或按主机名（覆盖各区域端点）。
isOpenRouterTarget :: Text -> Text -> Bool
isOpenRouterTarget provider baseUrl = provider == "openrouter" || T.isInfixOf "openrouter.ai" baseUrl

-- 响应里带的上游推理成本：有总值用总值，否则用提示与补全之和；都不全时没有。
reportedUpstreamCost :: OpenRouterCostDetails -> Maybe Double
reportedUpstreamCost details = case upstreamInferenceCost details of
  Just value -> if isValidCost (Just value) then Just value else Nothing
  Nothing ->
    let prompt = upstreamInferencePromptCost details
        completions = upstreamInferenceCompletionsCost details
     in if isValidCost prompt && isValidCost completions
          then Just (fromMaybe 0 prompt + fromMaybe 0 completions)
          else Nothing

-- | 响应带有完整有效的计费信息时，把目录估算的总额换成 OpenRouter 报告的计费额。
applyOpenRouterReportedCost :: Cost -> OpenRouterUsageAccounting -> Cost
applyOpenRouterReportedCost cost reported
  | not (isValidCost (orCost reported)) = cost
  | Just False <- orIsByok reported = cost {costTotal = billed, costTotalFromProvider = Just True}
  | Just True <- orIsByok reported =
      case orCostDetails reported >>= reportedUpstreamCost of
        Nothing -> cost
        Just upstream -> cost {costTotal = billed + upstream, costTotalFromProvider = Just True}
  | otherwise = cost
  where
    billed = fromMaybe 0 (orCost reported)
