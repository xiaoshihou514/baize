{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- 提示缓存预热的策略，对应上游 cache-warming.ts：何时该刷新、一个请求能否重放、刷新是否划算。
-- 调度归宿主程序；这里只给出数字与判断。
module Baize.CacheWarming
  ( CacheWarmingAction (..)
  , CacheWarmingPhase (..)
  , CacheWarmingDecision (..)
  , cacheWarmingMaxAgeMs
  , cacheWarmingMaxIdleAgeMs
  , cacheWarmingMinimumExpectedSavings
  , cacheWarmingIdleContinuationProbability
  , getCacheWarmingDelayMs
  , getPromptCacheTtlMs
  , isCacheWarmingReplayable
  , getCacheWarmingRequestOptions
  , evaluateCacheWarming
  ) where

import Baize.Abort (AbortSignal)
import Baize.Api (ApiWitness (WAnthropicMessages), sameApi)
import Baize.Compat (AnthropicMessagesCompat (..))
import Baize.Cost (calculateCost)
import Baize.ModelSchema (CacheRetention (..), ModelCost (..), ModelPromptCache (..))
import Baize.Options
import Baize.ProviderEnv (getProviderEnvValue)
import Baize.Types
import Data.Type.Equality ((:~:) (Refl))

-- | 发出一次刷新（Warm），或者在下一个真实请求之前不再预热（Stop）。
data CacheWarmingAction = Warm | Stop
  deriving (Eq, Show)

-- | 发出请求的智能体运行仍在进行时为 Streaming，结束之后为 Idle。
data CacheWarmingPhase = Streaming | Idle
  deriving (Eq, Show)

-- | 一次预热与否的判断的输入与结论。
data CacheWarmingDecision = CacheWarmingDecision
  { decisionPhase :: !CacheWarmingPhase
  , decisionWarmCost :: !Double
  -- ^ 这次刷新的价格：读一次提示的缓存，加一个输出词元。
  , decisionMissCost :: !Double
  -- ^ 缓存条目丢失时，下一个真实请求多付的价格。
  , decisionContinuationProbability :: !Double
  -- ^ 条目过期之前来一个真实请求的估计概率。
  , decisionExpectedSavings :: !Double
  -- ^ continuationProbability * missCost - warmCost。
  , decisionEconomicsAvailable :: !Bool
  -- ^ 提示大小或模型价格未知时为 False。
  , decisionAction :: !CacheWarmingAction
  -- ^ expectedSavings 不低于『cacheWarmingMinimumExpectedSavings』时为 Warm。
  }
  deriving (Eq, Show)

-- | 流式阶段的预热不会持续到开启它的真实请求之后超过这么久。
cacheWarmingMaxAgeMs :: Int
cacheWarmingMaxAgeMs = 60 * 60_000

-- | 空闲阶段的估计随时间变得不可靠，所以期限更短。
cacheWarmingMaxIdleAgeMs :: Int
cacheWarmingMaxIdleAgeMs = 30 * 60_000

-- | 只有预期至少省下这么多美元时才发出刷新。
cacheWarmingMinimumExpectedSavings :: Double
cacheWarmingMinimumExpectedSavings = 0.05

-- | 智能体空闲时、缓存条目过期之前来一个真实请求的概率。取自上游自己的用量；
-- 按会话的估计并不比这个常数更好。
cacheWarmingIdleContinuationProbability :: Double
cacheWarmingIdleContinuationProbability = 0.15

-- | 在寿命的 90% 处刷新，同时至少留出十秒的余量；寿命不超过十秒时不刷新。
getCacheWarmingDelayMs :: Int -> Maybe Int
getCacheWarmingDelayMs ttlMs
  | ttlMs <= 10_000 = Nothing
  | otherwise = Just (max 1 (floor (min (fromIntegral ttlMs * 0.9 :: Double) (fromIntegral (ttlMs - 10_000)))))

-- | 一个请求写入的提示缓存条目的寿命（毫秒），取自模型对该请求所用保留档的 promptCache。
-- 保留档未设置时看 PI_CACHE_RETENTION（"long" 为长，否则为短）。模型没有该档的寿命或缓存关闭时为 Nothing。
getPromptCacheTtlMs :: Model api -> Maybe (StreamOptions ext) -> IO (Maybe Int)
getPromptCacheTtlMs model options = do
  retention <- case options >>= streamCacheRetention of
    Just explicit -> pure explicit
    Nothing -> do
      fromEnv <- getProviderEnvValue "PI_CACHE_RETENTION" (options >>= prEnv . streamBase)
      pure (if fromEnv == Just "long" then CacheLong else CacheShort)
  let seconds = case retention of
        CacheNone -> Nothing
        CacheShort -> mfPromptCache (modelFields model) >>= pcShort
        CacheLong -> mfPromptCache (modelFields model) >>= pcLong
  pure (round . (* 1000) <$> seconds)

-- | 把请求的输出上限改成一个词元重放，是否不会碰到它的缓存条目。Anthropic 基于预算的思考
-- （没有自适应思考的 Claude 模型）由 max_tokens 推出 budget_tokens；重放会得到不同的预算，
-- 而 Anthropic 的消息缓存以它为键，模型也可能照样思考上千个词元。
isCacheWarmingReplayable :: Model api -> Maybe SimpleStreamOptions -> Bool
isCacheWarmingReplayable model options = case options >>= seReasoning . streamExtra of
  Nothing -> True
  Just _ -> case sameApi (modelApiTag model) WAnthropicMessages of
    Nothing -> True
    Just Refl -> (modelCompat model >>= anForceAdaptiveThinking) == Just True

-- | 刷新的选项：请求自己的选项，输出上限一个词元，不重试，也不替换会话在提供商侧的续接状态
-- （刷新重复的是上一个请求）。
getCacheWarmingRequestOptions :: StreamOptions ext -> AbortSignal -> StreamOptions ext
getCacheWarmingRequestOptions options signal =
  options
    { streamMaxTokens = Just 1
    , streamDisableContinuation = Just True
    , streamBase = (streamBase options) {prMaxRetries = Just 0, prSignal = Just signal}
    }

-- | 判断在某个阶段刷新一个 promptTokens 个词元的请求的缓存条目是否划算。
evaluateCacheWarming :: Model api -> Int -> CacheWarmingPhase -> CacheWarmingDecision
evaluateCacheWarming model promptTokens phase =
  CacheWarmingDecision
    { decisionPhase = phase
    , decisionWarmCost = warmCost
    , decisionMissCost = missCost
    , decisionContinuationProbability = continuationProbability
    , decisionExpectedSavings = expectedSavings
    , decisionEconomicsAvailable = promptTokens > 0 && (cacheHitCost > 0 || cacheMissCost > 0)
    , decisionAction = if expectedSavings >= cacheWarmingMinimumExpectedSavings then Warm else Stop
    }
  where
    cost = modelCostOf model
    price usage = costTotal (calculateCost cost usage)
    cacheHitCost = price zeroUsage {usageCacheRead = promptTokens}
    cacheMissCost =
      price (if mcCacheWrite cost > 0 then zeroUsage {usageCacheWrite = promptTokens} else zeroUsage {usageInput = promptTokens})
    warmCost = price zeroUsage {usageCacheRead = promptTokens, usageOutput = 1}
    missCost = max 0 (cacheMissCost - cacheHitCost)
    continuationProbability = case phase of
      Idle -> cacheWarmingIdleContinuationProbability
      Streaming -> 1
    expectedSavings = continuationProbability * missCost - warmCost
