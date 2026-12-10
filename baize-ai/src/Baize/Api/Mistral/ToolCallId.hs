-- Mistral 的工具调用 id，对应上游 api/mistral-conversations.ts 的 createMistralToolCallIdNormalizer
-- 与 deriveMistralToolCallId。
--
-- Mistral 只接受恰好 9 个字母或数字的工具调用 id。其他模型产生的 id 要改写成这种形式，
-- 改写必须确定（回放时同一个 id 得到同一个结果）且在一次请求里不冲突。
module Baize.Api.Mistral.ToolCallId
  ( mistralToolCallIdLength
  , deriveMistralToolCallId
  , mistralToolCallIdNormalizer
  ) where

import Baize.Hash (shortHash)
import Baize.Types
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

-- | Mistral 工具调用 id 的长度。
mistralToolCallIdLength :: Int
mistralToolCallIdLength = 9

-- 只保留 ASCII 字母与数字，对应正则 /[^a-zA-Z0-9]/g 的删除。
asciiAlphanumeric :: Text -> Text
asciiAlphanumeric = T.filter (\c -> isAsciiLower c || isAsciiUpper c || isDigit c)

-- | 第 attempt 次尝试时由原 id 派生的 Mistral id。原 id 去掉非字母数字后恰好 9 位时第一次尝试直接用它；
-- 否则取（带尝试序号的）短哈希的前 9 位。
deriveMistralToolCallId :: Text -> Int -> Text
deriveMistralToolCallId callId attempt
  | attempt == 0 && T.length normalized == mistralToolCallIdLength = normalized
  | otherwise = T.take mistralToolCallIdLength (asciiAlphanumeric (shortHash seed))
  where
    normalized = asciiAlphanumeric callId
    seedBase = if T.null normalized then callId else normalized
    seed = if attempt == 0 then seedBase else seedBase <> ":" <> T.pack (show attempt)

-- | 一次请求的 id 归一化函数。
--
-- 上游的归一化器是有状态的：按调用顺序给每个 id 分配第一个没被别的 id 占用的候选。
-- 『transformMessages』只对其他模型产生的工具调用、按消息顺序调用它，所以这里按同样的顺序
-- 预先走一遍分配，得到一个纯函数。参数依次是请求的提供商、API、模型 id 与消息。
mistralToolCallIdNormalizer :: Text -> Text -> Text -> [Message] -> Text -> Text
mistralToolCallIdNormalizer provider api modelId messages callId =
  Map.findWithDefault (deriveMistralToolCallId callId 0) callId assigned
  where
    foreignIds =
      [ tcId call
      | MAssistant message <- messages
      , not (amProvider message == provider && amApi message == api && amModel message == modelId)
      , AToolCall call <- amContent message
      ]
    assigned = fst (foldl' assign (Map.empty, Map.empty) foreignIds)
    assign (idMap, owners) original
      | Map.member original idMap = (idMap, owners)
      | otherwise =
          let candidate = firstFree owners original 0
           in (Map.insert original candidate idMap, Map.insert candidate original owners)
    firstFree owners original attempt =
      let candidate = deriveMistralToolCallId original attempt
       in case Map.lookup candidate owners of
            Just owner | owner /= original -> firstFree owners original (attempt + 1)
            _ -> candidate
