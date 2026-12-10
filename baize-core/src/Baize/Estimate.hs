-- 上下文词元数的估算，对应上游 utils/estimate.ts。
--
-- 没有提供商的用量可用时，按约 3.5 个 UTF-16 码元一个词元估算，一张图片按 4800 个字符；
-- 最近一条适用的助手消息带有用量时，以它为准，再加上其后消息的估算。
module Baize.Estimate
  ( ContextUsageEstimate (..)
  , calculateContextTokens
  , estimateTextTokens
  , estimateMessageTokens
  , estimateContextTokens
  ) where

import Baize.Json (JsonObject, JsonValue)
import Baize.Text (getSystemMessageText, utf16Length)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Scientific as Scientific
import qualified Data.Vector as V
import Data.List (dropWhileEnd)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (floatToDigits)

charsPerToken :: Double
charsPerToken = 3.5

-- 一张图片按这么多字符估算。
estimatedImageChars :: Double
estimatedImageChars = 4800

-- | 上下文占用的一次估算。
data ContextUsageEstimate = ContextUsageEstimate
  { estimateTokens :: !Int
  -- ^ 估算的上下文总词元数。
  , estimateUsageTokens :: !Int
  -- ^ 最近一条适用的助手用量报告的上下文词元数。
  , estimateTrailingTokens :: !Int
  -- ^ 最近一条适用的助手用量之后的估算词元数。
  , estimateLastUsageIndex :: Maybe Int
  -- ^ 提供用量的消息的下标，没有时为 Nothing。
  }

-- | 用量对应的上下文词元数：优先用总数，否则把各部分相加。
calculateContextTokens :: Usage -> Int
calculateContextTokens usage
  | usageTotalTokens usage /= 0 = usageTotalTokens usage
  | otherwise = usageInput usage + usageOutput usage + usageCacheRead usage + usageCacheWrite usage

-- 字符数换成向上取整的词元数。
ceilTokens :: Double -> Int
ceilTokens chars = ceiling (chars / charsPerToken)

-- | 一段文字的词元数估算。
estimateTextTokens :: Text -> Int
estimateTextTokens value = ceilTokens (fromIntegral (utf16Length value))

-- JSON 值序列化后的词元数估算；空数组不占词元。
estimateJsonTokens :: JsonValue -> Int
estimateJsonTokens value = case value of
  A.Array items | null items -> 0
  _ -> ceilTokens (fromIntegral (jsonLength value))

-- JSON 值经 JSON.stringify 序列化后的长度（UTF-16 码元数），只用于估算。
-- 不能用 aeson 的编码结果代替：它把 \b、\f 写成 \u0008、\u000c，把 0.01 写成 1.0e-2，
-- 把 1e21 写成 22 位整数，长度都与 JSON.stringify 不同。
jsonLength :: JsonValue -> Int
jsonLength = \case
  A.Null -> 4
  A.Bool True -> 4
  A.Bool False -> 5
  A.Number value -> jsNumberLength (Scientific.toRealFloat value)
  A.String value -> jsonStringLength value
  A.Array items -> bracketed (map jsonLength (V.toList items))
  A.Object members -> bracketed [jsonStringLength (Key.toText key) + 1 + jsonLength member | (key, member) <- KeyMap.toList members]
  where
    -- 两个括号，加上元素之间的逗号。
    bracketed parts = 2 + sum parts + max 0 (length parts - 1)

-- JSON 字符串字面量的长度：引号、短转义（\"、\\、\b、\f、\n、\r、\t）、其余控制字符的 \uXXXX。
jsonStringLength :: Text -> Int
jsonStringLength = T.foldl' (\total c -> total + charLength c) 2
  where
    charLength c
      | c `elem` ['"', '\\', '\b', '\f', '\n', '\r', '\t'] = 2
      | c < ' ' = 6
      | c > '\xFFFF' = 2
      | otherwise = 1

-- JavaScript 的 Number.prototype.toString 的结果长度：最短的往返数字，
-- 数量级在 1e-7 与 1e21 之间用定点形式，否则用 1.5e+21 这样的指数形式。非有限值序列化为 null。
jsNumberLength :: Double -> Int
jsNumberLength value
  | isNaN value || isInfinite value = 4
  | value == 0 = 1
  | value < 0 = 1 + jsNumberLength (negate value)
  | digitCount <= power && power <= 21 = power
  | 0 < power && power <= 21 = digitCount + 1
  | -6 < power && power <= 0 = 2 - power + digitCount
  | otherwise = mantissa + 2 + length (show (abs (power - 1)))
  where
    -- value = 0.d1d2…dk × 10^power，k 是能往返的最少位数。
    (digitCount, power) = shortestDigits value
    mantissa = if digitCount == 1 then 1 else digitCount + 1

-- 正的有限浮点数的最短往返十进制表示：(有效数字的位数, power)，value ≈ 0.d1d2…dk × 10^power。
-- 不能直接用 floatToDigits：它并不总是给出最短的位数，例如 1.23e22 给出 23 位。
-- 这里从 1 位起逐位增加精度，取第一个按最近舍入能读回原值的结果；17 位总能往返。
shortestDigits :: Double -> (Int, Int)
shortestDigits value = go 1
  where
    exact = toRational value
    estimatedPower = snd (floatToDigits 10 value)
    go :: Int -> (Int, Int)
    go precision
      | precision >= 17 || fromRational candidate == value =
          let rendered = show scaled
           in (length (dropWhileEnd (== '0') rendered), estimatedPower + length rendered - precision)
      | otherwise = go (precision + 1)
      where
        unit = 10 ^^ (estimatedPower - precision) :: Rational
        scaled = round (exact / unit) :: Integer
        candidate = fromInteger scaled * unit

-- 文本块与图片块的内容的字符数。
userContentChars :: [UserContentBlock] -> Double
userContentChars content =
  sum
    [ case block of
        UText textBlock -> fromIntegral (utf16Length (txText textBlock))
        UImage _ -> estimatedImageChars
    | block <- content
    ]

-- 工具的 JSON 形态：只有发给模型的声明字段。
toolValue :: Tool -> JsonValue
toolValue tool =
  A.object
    ( [ ("name", A.String (toolName tool))
      , ("description", A.String (toolDescription tool))
      , ("parameters", A.Object (toolParameters tool))
      ]
        ++ maybe [] (\config -> [("constrainedSampling", constrainedSamplingValue config)]) (toolConstrainedSampling tool)
    )

constrainedSamplingValue :: ConstrainedSampling -> JsonValue
constrainedSamplingValue = \case
  JsonSchemaStrict strictness ->
    A.object [("type", A.String "json_schema"), ("strict", A.String (case strictness of StrictPrefer -> "prefer"; StrictRequire -> "require"))]
  GrammarConstrained variants ->
    A.object
      ( ("type", A.String "grammar")
          : [("variants", A.object [(Key.fromText (grammarFormatText format), A.String definition) | (format, definition) <- variants])]
      )

grammarFormatText :: GrammarFormat -> Text
grammarFormatText OpenAILark = "openai_lark"
grammarFormatText OpenAIRegex = "openai_regex"

-- | 一条消息的词元数估算。
estimateMessageTokens :: Message -> Int
estimateMessageTokens = \case
  MSystem message ->
    estimateTextTokens (getSystemMessageText message)
      + estimateJsonTokens (A.Array (V.fromList (map toolValue (smToolsAdded message))))
      + estimateJsonTokens (A.Array (V.fromList [A.object [("name", A.String (refName reference))] | reference <- smToolsRemoved message]))
  MUser UserMessage {umContent = UserText value} -> estimateTextTokens value
  MUser UserMessage {umContent = UserBlocks blocks} -> ceilTokens (userContentChars blocks)
  MToolResult message -> ceilTokens (userContentChars (trContent message))
  MAssistant message ->
    ceilTokens
      ( sum
          [ case block of
              AText textBlock -> fromIntegral (utf16Length (txText textBlock))
              AThinking thinkingBlock -> fromIntegral (utf16Length (thText thinkingBlock))
              AToolCall call ->
                fromIntegral (utf16Length (tcName call) + jsonLength (A.Object (argumentsOf call)))
          | block <- amContent message
          ]
      )
  MCustom _ _ -> 0
  where
    argumentsOf :: ToolCall -> JsonObject
    argumentsOf = tcArguments

-- 最近一条适用的助手消息的用量与下标：它之后没有被插入时间戳更早的前缀消息，
-- 它没有出错或被取消，且用量非零。没有时为 Nothing。
lastAssistantUsageInfo :: [Message] -> Maybe (Usage, Int)
lastAssistantUsageInfo = go 0 minBound Nothing
  where
    go _ _ found [] = found
    go index latestPrefixTimestamp found (message : rest) =
      let found' = case message of
            MAssistant assistant
              | amTimestamp assistant >= latestPrefixTimestamp
              , amStopReason assistant `notElem` [StopAborted, StopError]
              , calculateContextTokens (amUsage assistant) > 0 ->
                  Just (amUsage assistant, index)
            _ -> found
       in go (index + 1) (max latestPrefixTimestamp (timestampOf message)) found' rest
    timestampOf = \case
      MSystem message -> smTimestamp message
      MUser message -> umTimestamp message
      MAssistant message -> amTimestamp message
      MToolResult message -> trTimestamp message
      MCustom _ _ -> 0

-- | 估算上下文的词元数。
estimateContextTokens :: [Message] -> ContextUsageEstimate
estimateContextTokens messages = case lastAssistantUsageInfo messages of
  Just (usage, index) ->
    let usageTokens = calculateContextTokens usage
        trailingTokens = sum (map estimateMessageTokens (drop (index + 1) messages))
     in ContextUsageEstimate
          { estimateTokens = usageTokens + trailingTokens
          , estimateUsageTokens = usageTokens
          , estimateTrailingTokens = trailingTokens
          , estimateLastUsageIndex = Just index
          }
  Nothing ->
    let tokens = sum (map estimateMessageTokens messages)
     in ContextUsageEstimate {estimateTokens = tokens, estimateUsageTokens = 0, estimateTrailingTokens = tokens, estimateLastUsageIndex = Nothing}
