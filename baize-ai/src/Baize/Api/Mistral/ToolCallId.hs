-- Mistral 的工具调用 id，对应上游 api/mistral-conversations.ts 的 createMistralToolCallIdNormalizer、
-- deriveMistralToolCallId 与 utils/hash.ts 的 shortHash。
--
-- Mistral 只接受恰好 9 个字母或数字的工具调用 id。其他模型产生的 id 要改写成这种形式，
-- 改写必须确定（回放时同一个 id 得到同一个结果）且在一次请求里不冲突。
module Baize.Api.Mistral.ToolCallId
  ( mistralToolCallIdLength
  , shortHash
  , deriveMistralToolCallId
  , mistralToolCallIdNormalizer
  ) where

import Baize.Types
import Data.Bits (shiftR, xor, (.&.))
import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, ord)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Numeric (showIntAtBase)

-- | Mistral 工具调用 id 的长度。
mistralToolCallIdLength :: Int
mistralToolCallIdLength = 9

-- | 快速、确定的短哈希，逐位对应上游的 shortHash：按 UTF-16 码元做两路 32 位乘法散列，
-- 结果是两个无符号数的 36 进制拼接。Word32 的乘法回绕与 Math.imul 的低 32 位相同。
shortHash :: Text -> Text
shortHash str = T.pack (base36 h2' <> base36 h1')
  where
    (h1, h2) = foldl' step (0xdeadbeef, 0x41c6ce57) (utf16Units str)
    step (a, b) ch = ((a `xor` ch) * 2654435761, (b `xor` ch) * 1597334677)
    h1' = ((h1 `xor` (h1 `shiftR` 16)) * 2246822507) `xor` ((h2 `xor` (h2 `shiftR` 13)) * 3266489909)
    h2' = ((h2 `xor` (h2 `shiftR` 16)) * 2246822507) `xor` ((h1' `xor` (h1' `shiftR` 13)) * 3266489909)

-- 文本的 UTF-16 码元，即 JavaScript 的 charCodeAt 序列。
utf16Units :: Text -> [Word32]
utf16Units = concatMap units . T.unpack
  where
    units c
      | ord c <= 0xFFFF = [fromIntegral (ord c)]
      | otherwise =
          let u = fromIntegral (ord c - 0x10000)
           in [0xD800 + u `shiftR` 10, 0xDC00 + (u .&. 0x3FF)]

-- 无符号数的 36 进制小写表示，即 JavaScript 的 toString(36)。
base36 :: Word32 -> String
base36 n = showIntAtBase 36 digit n ""
  where
    digit d
      | d < 10 = chr (ord '0' + d)
      | otherwise = chr (ord 'a' + d - 10)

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
