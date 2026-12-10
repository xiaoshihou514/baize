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
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector as V
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)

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
  _ -> estimateTextTokens (jsonText value)

-- JSON 值的文本形式，与 JSON.stringify 的长度一致，只用于估算。
jsonText :: JsonValue -> Text
jsonText = TE.decodeUtf8With lenientDecode . BL.toStrict . A.encode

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
                fromIntegral (utf16Length (tcName call))
                  + fromIntegral (utf16Length (jsonText (A.Object (argumentsOf call))))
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
