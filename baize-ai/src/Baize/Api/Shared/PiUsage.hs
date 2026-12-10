-- pi 后端返回的规范用量，对应上游 api/json-request.ts 的 parsePiUsage。
module Baize.Api.Shared.PiUsage (parsePiUsage) where

import Baize.Api.Shared.JsonOperation (finiteNonNegative, finiteNumber, tokenCountOf)
import Baize.Cost (calculateCostFor)
import Baize.Json
import Baize.Types

-- | 解析 pi-decision 与 pi-image 后端返回的 pi 规范『Usage』对象。
--
-- 后端报告了 cost.total 时采信它，否则按模型目录的单价计算成本。既没有词元数也没有成本时为 Nothing。
parsePiUsage :: IsModel m => m -> Maybe JsonValue -> Maybe Usage
parsePiUsage model raw = do
  value <- raw >>= jsonValueObject
  let field name = jsonLookup name value
      isNumber name = case field name >>= jsonDouble of
        Just _ -> True
        Nothing -> False
      hasTokens = isNumber "input" || isNumber "output"
      rawCost = field "cost" >>= jsonValueObject
      providerTotal = rawCost >>= finiteNumber . jsonLookup "total"
      tokens name = tokenCountOf (finiteNonNegative (field name))
      input = tokens "input"
      output = tokens "output"
      cacheRead = tokens "cacheRead"
      cacheWrite = tokens "cacheWrite"
      -- 可选的拆分只在后端报告时设置。
      optionalSplit name = case finiteNumber (field name) of
        Just number | number >= 0 -> Just (tokenCountOf number)
        _ -> Nothing
      usage =
        Usage
          { usageInput = input
          , usageOutput = output
          , usageCacheRead = cacheRead
          , usageCacheWrite = cacheWrite
          , usageCacheWrite1h = Nothing
          , usageReasoning = optionalSplit "reasoning"
          , usageImageOutput = optionalSplit "imageOutput"
          , usageTotalTokens = maybe (input + output + cacheRead + cacheWrite) id (optionalSplit "totalTokens")
          , usageCost = zeroCostValue
          }
  case (hasTokens, rawCost, providerTotal) of
    (_, Just costObject, Just _) ->
      let costField name = finiteNonNegative (jsonLookup name costObject)
       in Just
            usage
              { usageCost =
                  Cost
                    { costInput = costField "input"
                    , costOutput = costField "output"
                    , costCacheRead = costField "cacheRead"
                    , costCacheWrite = costField "cacheWrite"
                    , costTotal = costField "total"
                    , costTotalFromProvider = jsonLookup "totalFromProvider" costObject >>= jsonBool
                    }
              }
    (True, _, _) -> Just usage {usageCost = calculateCostFor model usage}
    _ -> Nothing
