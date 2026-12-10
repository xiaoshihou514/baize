-- 思考等级的取值与钳制，对应上游 models.ts 的 getSupportedThinkingLevels 与 clampThinkingLevel。
module Baize.Thinking
  ( extendedThinkingLevels
  , getSupportedThinkingLevels
  , clampThinkingLevel
  ) where

import Baize.ModelSchema
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map

-- | 全部等级，由低到高：关闭、极小、低、中、高、超高、最大。
extendedThinkingLevels :: [ModelThinkingLevel]
extendedThinkingLevels = modelThinkingLevels

-- | 一个模型实际支持的思考等级。
--
-- 不支持推理的模型只有「关闭」。其余模型：映射里标为不支持的等级被隐藏；
-- xhigh 与 max 是按模型选择性启用的，只有映射成字符串时才提供。
getSupportedThinkingLevels :: Bool -> Maybe ThinkingLevelMap -> [ModelThinkingLevel]
getSupportedThinkingLevels reasoning thinkingLevelMap
  | not reasoning = [MTLOff]
  | otherwise = filter offered extendedThinkingLevels
  where
    offered level = case Map.lookup level (fromMaybe Map.empty thinkingLevelMap) of
      -- null：该等级不受支持。
      Just Nothing -> False
      -- xhigh 与 max 需要显式的映射。
      _ | level `elem` [MTLLevel TLXhigh, MTLLevel TLMax] -> mappedString level
      _ -> True
    mappedString level = case Map.lookup level (fromMaybe Map.empty thinkingLevelMap) of
      Just (Just _) -> True
      _ -> False

-- | 把请求的等级换成模型支持的最接近的等级：先向上找，再向下找。
clampThinkingLevel :: Bool -> Maybe ThinkingLevelMap -> ModelThinkingLevel -> ModelThinkingLevel
clampThinkingLevel reasoning thinkingLevelMap requested
  | requested `elem` available = requested
  | otherwise = case elemIndex requested extendedThinkingLevels of
      -- 请求的等级不在等级表里：取最低的可用等级。
      Nothing -> case available of
        (lowest : _) -> lowest
        [] -> MTLOff
      Just index ->
        case [level | level <- drop index extendedThinkingLevels, level `elem` available]
          ++ [level | level <- reverse (take index extendedThinkingLevels), level `elem` available] of
          (nearest : _) -> nearest
          [] -> MTLOff
  where
    available = getSupportedThinkingLevels reasoning thinkingLevelMap
