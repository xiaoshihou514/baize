-- 统一接口（streamSimple）换算成各 API 选项时共用的规则，对应上游 api/simple-options.ts。
module Baize.SimpleOptions
  ( clampMaxTokensToContext
  , resolveSamplingParams
  , buildBaseOptions
  , minAnswerTokenCount
  , defaultThinkingBudgets
  , clampReasoning
  , thinkingBudgetForLevel
  , clampThinkingBudgetToAnswerRoom
  , adjustMaxTokensForThinking
  ) where

import Baize.Estimate (estimateContextTokens, estimateTokens)
import Baize.Json (JsonObject)
import Baize.ModelSchema
import Baize.Options
import Baize.Thinking (clampThinkingLevel)
import Baize.Types
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- 留给输入被数得比估算更高的余量。
contextSafetyTokens :: Int
contextSafetyTokens = 4096

-- OpenRouter 用自己的分词器数输入，在路由之前就拒绝输入加 max_tokens 超过窗口的请求。
-- 它数出的散文比提供商多至 12%。
contextSafetyRatio :: Double
contextSafetyRatio = 0.15

-- 只在还能留下这么多输出时保留比例余量；否则（几乎满的大窗口，或任何小窗口）只保留固定余量。
minOutputWithRatioMargin :: Int
minOutputWithRatioMargin = 32768

minMaxTokens :: Int
minMaxTokens = 1

-- | 把 maxTokens 限制在上下文窗口之内，并给"输入被数得比估算的高"留出余量。
clampMaxTokensToContext :: Int -> [Message] -> Int -> Int
clampMaxTokensToContext contextWindow messages maxTokens
  | contextWindow <= 0 = max minMaxTokens maxTokens
  | otherwise = min maxTokens (max minMaxTokens room)
  where
    input = estimateTokens (estimateContextTokens messages)
    margin = max contextSafetyTokens (ceiling (fromIntegral input * contextSafetyRatio))
    roomWithRatio = contextWindow - input - margin
    room
      | roomWithRatio < minOutputWithRatioMargin = min minOutputWithRatioMargin (contextWindow - input - contextSafetyTokens)
      | otherwise = roomWithRatio

-- | 生效的采样参数：模型的默认参数、按思考等级的覆盖、请求的参数，后者逐键覆盖前者。
resolveSamplingParams :: Model api -> ModelThinkingLevel -> Maybe JsonObject -> Maybe JsonObject
resolveSamplingParams model thinkingLevel requestParams
  | Nothing <- modelParams
  , Nothing <- levelParams
  , Nothing <- requestParams =
      Nothing
  | otherwise = Just (foldl merge KeyMap.empty [modelParams, levelParams, requestParams])
  where
    fields = modelFields model
    effectiveLevel = clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) thinkingLevel
    modelParams = mfSamplingParams fields
    levelParams = mfSamplingParamsByThinkingLevel fields >>= Map.lookup effectiveLevel
    -- 后面的来源逐键覆盖前面的。
    merge acc (Just overrides) = KeyMap.union overrides acc
    merge acc Nothing = acc

-- | 由统一接口的选项造出各聊天 API 共用的流式选项：算好采样参数与 maxTokens，丢掉统一接口专有的字段。
-- 专属部分留空，由各适配器填上自己的。
-- 第三个参数是可选的显式 API 密钥，优先于选项里的密钥。
buildBaseOptions :: Model api -> [Message] -> Maybe Text -> StreamOptions SimpleExtra -> StreamOptions ()
buildBaseOptions model messages apiKey options =
  StreamOptions
    { streamBase = (streamBase options) {prApiKey = resolvedApiKey}
    , streamOnProviderStreamEvent = streamOnProviderStreamEvent options
    , streamTemperature = streamTemperature options
    , streamSamplingParams =
        resolveSamplingParams model (fromMaybe MTLOff (MTLLevel <$> seReasoning (streamExtra options))) (streamSamplingParams options)
    , streamMaxTokens = Just (clampMaxTokensToContext (mfContextWindow fields) messages (fromMaybe (mfMaxTokens fields) (streamMaxTokens options)))
    , streamTransport = streamTransport options
    , streamCacheRetention = streamCacheRetention options
    , streamSessionId = streamSessionId options
    , streamDisableContinuation = streamDisableContinuation options
    , streamWebsocketConnectTimeoutMs = streamWebsocketConnectTimeoutMs options
    , streamMetadata = streamMetadata options
    , streamExtra = ()
    }
  where
    fields = modelFields model
    -- 显式给出的非空密钥优先，否则沿用选项里的密钥。
    resolvedApiKey = case apiKey of
      Just key | not (T.null key) -> Just key
      _ -> prApiKey (streamBase options)

-- 当思考预算与回答共用响应上限时，始终留给回答的词元数。
minAnswerTokenCount :: Int
minAnswerTokenCount = 1024

-- | 各思考等级的默认词元预算。
defaultThinkingBudgets :: ThinkingBudgets
defaultThinkingBudgets =
  ThinkingBudgets
    { budgetMinimal = Just 1024
    , budgetLow = Just 2048
    , budgetMedium = Just 8192
    , budgetHigh = Just 16384
    }

-- | 超高与最大没有按词元计的预算，钳制到高。
clampReasoning :: ThinkingLevel -> ThinkingLevel
clampReasoning level
  | level `elem` [TLXhigh, TLMax] = TLHigh
  | otherwise = level

-- | 一个思考等级的词元预算：自定义预算覆盖默认预算。
thinkingBudgetForLevel :: ThinkingLevel -> Maybe ThinkingBudgets -> Int
thinkingBudgetForLevel reasoningLevel customBudgets =
  case clampReasoning reasoningLevel of
    TLMinimal -> pick budgetMinimal
    TLLow -> pick budgetLow
    TLMedium -> pick budgetMedium
    TLHigh -> pick budgetHigh
    TLXhigh -> pick budgetHigh
    TLMax -> pick budgetHigh
  where
    pick field = fromMaybe (fromMaybe 0 (field defaultThinkingBudgets)) (customBudgets >>= field)

-- | 给思考预算设上限，使共享的响应上限下至少还剩『minAnswerTokenCount』给回答。
clampThinkingBudgetToAnswerRoom :: Int -> Int -> Int
clampThinkingBudgetToAnswerRoom thinkingBudget ceilingTokens =
  min thinkingBudget (max 0 (ceilingTokens - minAnswerTokenCount))

-- | 让思考预算与回答共处在一个响应上限之下。
--
-- 第一个参数是调用方给的输出上限，Nothing 表示没有显式的上限：用模型的上限，并把思考放进去。
-- 返回最终的输出上限与思考预算。
adjustMaxTokensForThinking :: Maybe Int -> Int -> ThinkingLevel -> Maybe ThinkingBudgets -> (Int, Int)
adjustMaxTokensForThinking baseMaxTokens modelMaxTokens reasoningLevel customBudgets
  | maxTokens <= thinkingBudget = (maxTokens, clampThinkingBudgetToAnswerRoom thinkingBudget maxTokens)
  | otherwise = (maxTokens, thinkingBudget)
  where
    thinkingBudget = thinkingBudgetForLevel reasoningLevel customBudgets
    maxTokens = case baseMaxTokens of
      Nothing -> modelMaxTokens
      Just given -> min (given + thinkingBudget) modelMaxTokens
