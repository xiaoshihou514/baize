{-# OPTIONS_GHC -Wno-orphans #-}
-- 内容块、用量、工具、诊断与消息的 JSON 编解码。对应上游 types.ts 与 utils/diagnostics.ts 的线格式，
-- 即 pi 会话文件里消息的样子。
--
-- 实例是孤儿实例：核心类型模块（"Baize.Types"、"Baize.Diagnostic"）只描述数据，不依赖线格式，
-- 线格式集中放在 Baize.Codec.* 里。
module Baize.Codec.Message
  ( nestedCallStatusText
  , grammarFormatText
  , strictnessText
  ) where

import Baize.Codec.Common
import Baize.Codec.Schema ()
import Baize.Diagnostic (AssistantMessageDiagnostic (..), DiagnosticCode (..), DiagnosticErrorInfo (..))
import Baize.Types
import Data.Aeson
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (JSONPathElement (Key), Parser)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 要求对象的判别字段（type 或 role）等于给定的值。
expectTag :: Key -> Text -> Object -> Parser ()
expectTag name expected o = do
  actual <- o .: name
  if actual == expected
    then pure ()
    else fail (T.unpack (Key.toText name) <> " 应为 " <> show expected <> "，实际是 " <> show actual)

-- | 读对象的判别字段。
tagOf :: Key -> Object -> Parser Text
tagOf name o = o .: name

-- 内容块

textFields :: KeyValue e kv => TextContent -> [kv]
textFields c = ["type" .= ("text" :: Text), "text" .= txText c] <> optField "textSignature" (txSignature c)

instance ToJSON TextContent where
  toJSON c = objectOf (textFields c)
  toEncoding c = encodingOf (textFields c)

instance FromJSON TextContent where
  parseJSON = withObject "TextContent" \o -> do
    expectTag "type" "text" o
    TextContent <$> o .: "text" <*> o .:? "textSignature"

-- | redacted 为 False 时省略，与上游只在屏蔽时写这个字段一致。
thinkingFields :: KeyValue e kv => ThinkingContent -> [kv]
thinkingFields c =
  ["type" .= ("thinking" :: Text), "thinking" .= thText c]
    <> optField "thinkingSignature" (thSignature c)
    <> (if thRedacted c then ["redacted" .= True] else [])

instance ToJSON ThinkingContent where
  toJSON c = objectOf (thinkingFields c)
  toEncoding c = encodingOf (thinkingFields c)

instance FromJSON ThinkingContent where
  parseJSON = withObject "ThinkingContent" \o -> do
    expectTag "type" "thinking" o
    ThinkingContent <$> o .: "thinking" <*> o .:? "thinkingSignature" <*> (fromMaybe False <$> o .:? "redacted")

imageFields :: KeyValue e kv => ImageContent -> [kv]
imageFields c = ["type" .= ("image" :: Text), "data" .= icData c, "mimeType" .= icMimeType c]

instance ToJSON ImageContent where
  toJSON c = objectOf (imageFields c)
  toEncoding c = encodingOf (imageFields c)

instance FromJSON ImageContent where
  parseJSON = withObject "ImageContent" \o -> do
    expectTag "type" "image" o
    ImageContent <$> o .: "data" <*> o .: "mimeType"

toolCallFields :: KeyValue e kv => ToolCall -> [kv]
toolCallFields c =
  [ "type" .= ("toolCall" :: Text)
  , "id" .= tcId c
  , "name" .= tcName c
  , "arguments" .= tcArguments c
  ]
    <> optField "thoughtSignature" (tcThoughtSignature c)
    <> optField "namespace" (tcNamespace c)
    <> optField "argumentsError" (tcArgumentsError c)

instance ToJSON ToolCall where
  toJSON c = objectOf (toolCallFields c)
  toEncoding c = encodingOf (toolCallFields c)

instance FromJSON ToolCall where
  parseJSON = withObject "ToolCall" \o -> do
    expectTag "type" "toolCall" o
    ToolCall
      <$> o .: "id"
      <*> o .: "name"
      <*> o .: "arguments"
      <*> o .:? "thoughtSignature"
      <*> o .:? "namespace"
      <*> o .:? "argumentsError"

instance ToJSON AssistantContent where
  toJSON = \case
    AText c -> toJSON c
    AThinking c -> toJSON c
    AToolCall c -> toJSON c
  toEncoding = \case
    AText c -> toEncoding c
    AThinking c -> toEncoding c
    AToolCall c -> toEncoding c

instance FromJSON AssistantContent where
  parseJSON value = flip (withObject "AssistantContent") value \o ->
    tagOf "type" o >>= \case
      "text" -> AText <$> parseJSON value
      "thinking" -> AThinking <$> parseJSON value
      "toolCall" -> AToolCall <$> parseJSON value
      other -> fail ("助手内容块的 type 不认识：" <> show other)

instance ToJSON UserContentBlock where
  toJSON = \case
    UText c -> toJSON c
    UImage c -> toJSON c
  toEncoding = \case
    UText c -> toEncoding c
    UImage c -> toEncoding c

instance FromJSON UserContentBlock where
  parseJSON value = flip (withObject "UserContentBlock") value \o ->
    tagOf "type" o >>= \case
      "text" -> UText <$> parseJSON value
      "image" -> UImage <$> parseJSON value
      other -> fail ("用户内容块的 type 不认识：" <> show other)

-- | 字符串，或文本块与图片块的数组。
instance ToJSON UserContent where
  toJSON = \case
    UserText t -> toJSON t
    UserBlocks blocks -> toJSON blocks
  toEncoding = \case
    UserText t -> toEncoding t
    UserBlocks blocks -> toEncoding blocks

instance FromJSON UserContent where
  parseJSON = \case
    String t -> pure (UserText t)
    value@(Array _) -> UserBlocks <$> parseJSON value
    _ -> fail "用户内容应为字符串或内容块数组"

-- | 字符串，或文本块的数组。
instance ToJSON SystemContent where
  toJSON = \case
    SystemText t -> toJSON t
    SystemTextBlocks blocks -> toJSON blocks
  toEncoding = \case
    SystemText t -> toEncoding t
    SystemTextBlocks blocks -> toEncoding blocks

instance FromJSON SystemContent where
  parseJSON = \case
    String t -> pure (SystemText t)
    value@(Array _) -> SystemTextBlocks <$> parseJSON value
    _ -> fail "系统内容应为字符串或文本块数组"

-- 停止原因

instance ToJSON StopReason where
  toJSON = enumToJSON stopReasonText
  toEncoding = enumToEncoding stopReasonText

instance FromJSON StopReason where
  parseJSON = parseEnum "停止原因" stopReasonText

-- 用量与成本

costFields :: KeyValue e kv => Cost -> [kv]
costFields c =
  [ "input" .= JsNumber (costInput c)
  , "output" .= JsNumber (costOutput c)
  , "cacheRead" .= JsNumber (costCacheRead c)
  , "cacheWrite" .= JsNumber (costCacheWrite c)
  , "total" .= JsNumber (costTotal c)
  ]
    <> optField "totalFromProvider" (costTotalFromProvider c)

instance ToJSON Cost where
  toJSON c = objectOf (costFields c)
  toEncoding c = encodingOf (costFields c)

instance FromJSON Cost where
  parseJSON = withObject "Cost" \o ->
    Cost
      <$> o .: "input"
      <*> o .: "output"
      <*> o .: "cacheRead"
      <*> o .: "cacheWrite"
      <*> o .: "total"
      <*> o .:? "totalFromProvider"

usageFields :: KeyValue e kv => Usage -> [kv]
usageFields u =
  [ "input" .= usageInput u
  , "output" .= usageOutput u
  , "cacheRead" .= usageCacheRead u
  , "cacheWrite" .= usageCacheWrite u
  ]
    <> optField "cacheWrite1h" (usageCacheWrite1h u)
    <> optField "reasoning" (usageReasoning u)
    <> optField "imageOutput" (usageImageOutput u)
    <> ["totalTokens" .= usageTotalTokens u, "cost" .= usageCost u]

instance ToJSON Usage where
  toJSON u = objectOf (usageFields u)
  toEncoding u = encodingOf (usageFields u)

instance FromJSON Usage where
  parseJSON = withObject "Usage" \o ->
    Usage
      <$> intField o "input"
      <*> intField o "output"
      <*> intField o "cacheRead"
      <*> intField o "cacheWrite"
      <*> optIntField o "cacheWrite1h"
      <*> optIntField o "reasoning"
      <*> optIntField o "imageOutput"
      <*> intField o "totalTokens"
      <*> o .: "cost"

-- 工具

grammarFormatText :: GrammarFormat -> Text
grammarFormatText OpenAILark = "openai_lark"
grammarFormatText OpenAIRegex = "openai_regex"

strictnessText :: Strictness -> Text
strictnessText StrictPrefer = "prefer"
strictnessText StrictRequire = "require"

instance ToJSON GrammarFormat where
  toJSON = enumToJSON grammarFormatText
  toEncoding = enumToEncoding grammarFormatText

instance FromJSON GrammarFormat where
  parseJSON = parseEnum "语法格式" grammarFormatText

instance ToJSON Strictness where
  toJSON = enumToJSON strictnessText
  toEncoding = enumToEncoding strictnessText

instance FromJSON Strictness where
  parseJSON = parseEnum "严格模式" strictnessText

constrainedFields :: KeyValue e kv => ConstrainedSampling -> [kv]
constrainedFields = \case
  JsonSchemaStrict strictness -> ["type" .= ("json_schema" :: Text), "strict" .= strictness]
  GrammarConstrained variants ->
    [ "type" .= ("grammar" :: Text)
    , "variants" .= OrderedObject [(grammarFormatText format, grammar) | (format, grammar) <- variants]
    ]

instance ToJSON ConstrainedSampling where
  toJSON c = objectOf (constrainedFields c)
  toEncoding c = encodingOf (constrainedFields c)

instance FromJSON ConstrainedSampling where
  parseJSON = withObject "ConstrainedSampling" \o ->
    tagOf "type" o >>= \case
      "json_schema" -> JsonSchemaStrict <$> o .: "strict"
      "grammar" -> do
        variants <- objectMembers parseJSON o "variants"
        GrammarConstrained <$> traverse grammarVariant variants
      other -> fail ("约束采样的 type 不认识：" <> show other)
    where
      grammarVariant (name, grammar) = (,grammar) <$> parseJSON (String name) <?> Key "variants"

-- | constrainedSampling 缺席或为 false 时都读作 Nothing；Nothing 编码时省略。
toolFields :: KeyValue e kv => Tool -> [kv]
toolFields t =
  ["name" .= toolName t, "description" .= toolDescription t, "parameters" .= toolParameters t]
    <> optField "constrainedSampling" (toolConstrainedSampling t)

instance ToJSON Tool where
  toJSON t = objectOf (toolFields t)
  toEncoding t = encodingOf (toolFields t)

instance FromJSON Tool where
  parseJSON = withObject "Tool" \o ->
    Tool
      <$> o .: "name"
      <*> o .: "description"
      <*> o .: "parameters"
      <*> (o .:? "constrainedSampling" >>= maybe (pure Nothing) constrained)
    where
      constrained :: Value -> Parser (Maybe ConstrainedSampling)
      constrained (Bool False) = pure Nothing
      constrained value = Just <$> parseJSON value <?> Key "constrainedSampling"

instance ToJSON ToolReference where
  toJSON r = object ["name" .= refName r]
  toEncoding r = pairs ("name" .= refName r)

instance FromJSON ToolReference where
  parseJSON = withObject "ToolReference" \o -> ToolReference <$> o .: "name"

-- 延迟响应与嵌套调用

deferredFields :: KeyValue e kv => DeferredHandle -> [kv]
deferredFields d =
  [ "provider" .= deferredProvider d
  , "modelId" .= deferredModelId d
  , "api" .= deferredApi d
  , "id" .= deferredId d
  ]
    <> optField "expiresAt" (deferredExpiresAt d)
    <> optField "pollAfterMs" (deferredPollAfterMs d)
    <> optField "data" (deferredData d)

instance ToJSON DeferredHandle where
  toJSON d = objectOf (deferredFields d)
  toEncoding d = encodingOf (deferredFields d)

instance FromJSON DeferredHandle where
  parseJSON = withObject "DeferredHandle" \o ->
    DeferredHandle
      <$> o .: "provider"
      <*> o .: "modelId"
      <*> o .: "api"
      <*> o .: "id"
      <*> optIntField o "expiresAt"
      <*> optIntField o "pollAfterMs"
      <*> optRawField o "data"

nestedCallStatusText :: NestedCallStatus -> Text
nestedCallStatusText NestedOk = "ok"
nestedCallStatusText NestedError = "error"
nestedCallStatusText NestedUnfinished = "unfinished"

instance ToJSON NestedCallStatus where
  toJSON = enumToJSON nestedCallStatusText
  toEncoding = enumToEncoding nestedCallStatusText

instance FromJSON NestedCallStatus where
  parseJSON = parseEnum "嵌套调用状态" nestedCallStatusText

nestedRecordFields :: KeyValue e kv => NestedToolCallRecord -> [kv]
nestedRecordFields r =
  ["id" .= ntId r, "name" .= ntName r]
    <> optField "arguments" (ntArguments r)
    <> optField "argumentsBytes" (ntArgumentsBytes r)
    <> ["status" .= ntStatus r]
    <> optField "durationMs" (ntDurationMs r)
    <> optField "error" (ntError r)

instance ToJSON NestedToolCallRecord where
  toJSON r = objectOf (nestedRecordFields r)
  toEncoding r = encodingOf (nestedRecordFields r)

instance FromJSON NestedToolCallRecord where
  parseJSON = withObject "NestedToolCallRecord" \o ->
    NestedToolCallRecord
      <$> o .: "id"
      <*> o .: "name"
      <*> o .:? "arguments"
      <*> optIntField o "argumentsBytes"
      <*> o .: "status"
      <*> optIntField o "durationMs"
      <*> o .:? "error"

instance ToJSON NestedToolCalls where
  toJSON n = object ["calls" .= ntCalls n, "complete" .= ntComplete n]
  toEncoding n = pairs ("calls" .= ntCalls n <> "complete" .= ntComplete n)

instance FromJSON NestedToolCalls where
  parseJSON = withObject "NestedToolCalls" \o -> NestedToolCalls <$> o .: "calls" <*> o .: "complete"

-- 诊断

instance ToJSON DiagnosticCode where
  toJSON (CodeText t) = toJSON t
  toJSON (CodeNumber n) = toJSON (JsNumber n)
  toEncoding (CodeText t) = toEncoding t
  toEncoding (CodeNumber n) = toEncoding (JsNumber n)

instance FromJSON DiagnosticCode where
  parseJSON = \case
    String t -> pure (CodeText t)
    Number n -> pure (CodeNumber (realToFrac n))
    _ -> fail "错误码应为字符串或数"

errorInfoFields :: KeyValue e kv => DiagnosticErrorInfo -> [kv]
errorInfoFields e =
  optField "name" (deName e)
    <> ["message" .= deMessage e]
    <> optField "stack" (deStack e)
    <> optField "code" (deCode e)

instance ToJSON DiagnosticErrorInfo where
  toJSON e = objectOf (errorInfoFields e)
  toEncoding e = encodingOf (errorInfoFields e)

instance FromJSON DiagnosticErrorInfo where
  parseJSON = withObject "DiagnosticErrorInfo" \o ->
    DiagnosticErrorInfo <$> o .:? "name" <*> o .: "message" <*> o .:? "stack" <*> o .:? "code"

diagnosticFields :: KeyValue e kv => AssistantMessageDiagnostic -> [kv]
diagnosticFields d =
  ["type" .= diagType d, "timestamp" .= diagTimestamp d]
    <> optField "error" (diagError d)
    <> optField "details" (diagDetails d)

instance ToJSON AssistantMessageDiagnostic where
  toJSON d = objectOf (diagnosticFields d)
  toEncoding d = encodingOf (diagnosticFields d)

instance FromJSON AssistantMessageDiagnostic where
  parseJSON = withObject "AssistantMessageDiagnostic" \o ->
    AssistantMessageDiagnostic <$> o .: "type" <*> intField o "timestamp" <*> o .:? "error" <*> o .:? "details"

-- 消息

-- | sections 的值为 null 表示删除同名片段，所以 Nothing 编码为 null 而不是省略。
-- 空的 sections、toolsAdded、toolsRemoved 省略，解码时缺席读作空。
systemFields :: KeyValue e kv => SystemMessage -> [kv]
systemFields m =
  ["role" .= ("system" :: Text), "content" .= smContent m]
    <> (if null (smSections m) then [] else ["sections" .= OrderedObject (smSections m)])
    <> listField "toolsAdded" (smToolsAdded m)
    <> listField "toolsRemoved" (smToolsRemoved m)
    <> ["timestamp" .= smTimestamp m]

instance ToJSON SystemMessage where
  toJSON m = objectOf (systemFields m)
  toEncoding m = encodingOf (systemFields m)

instance FromJSON SystemMessage where
  parseJSON = withObject "SystemMessage" \o -> do
    expectTag "role" "system" o
    SystemMessage
      <$> o .: "content"
      <*> objectMembers parseJSON o "sections"
      <*> (fromMaybe [] <$> o .:? "toolsAdded")
      <*> (fromMaybe [] <$> o .:? "toolsRemoved")
      <*> intField o "timestamp"

userFields :: KeyValue e kv => UserMessage -> [kv]
userFields m = ["role" .= ("user" :: Text), "content" .= umContent m, "timestamp" .= umTimestamp m]

instance ToJSON UserMessage where
  toJSON m = objectOf (userFields m)
  toEncoding m = encodingOf (userFields m)

instance FromJSON UserMessage where
  parseJSON = withObject "UserMessage" \o -> do
    expectTag "role" "user" o
    UserMessage <$> o .: "content" <*> intField o "timestamp"

assistantFields :: KeyValue e kv => AssistantMessage -> [kv]
assistantFields m =
  [ "role" .= ("assistant" :: Text)
  , "content" .= amContent m
  , "api" .= amApi m
  , "provider" .= amProvider m
  , "model" .= amModel m
  ]
    <> optField "responseModel" (amResponseModel m)
    <> optField "responseId" (amResponseId m)
    <> optField "providerThinkingLevel" (amProviderThinkingLevel m)
    <> optField "thinkingLevel" (amThinkingLevel m)
    <> optField "diagnostics" (amDiagnostics m)
    <> ["usage" .= amUsage m, "stopReason" .= amStopReason m]
    <> optField "deferred" (amDeferred m)
    <> optField "errorMessage" (amErrorMessage m)
    <> optField "rawStopReason" (amRawStopReason m)
    <> optField "endTurn" (amEndTurn m)
    <> ["timestamp" .= amTimestamp m]
    <> optField "durationMs" (amDurationMs m)

instance ToJSON AssistantMessage where
  toJSON m = objectOf (assistantFields m)
  toEncoding m = encodingOf (assistantFields m)

instance FromJSON AssistantMessage where
  parseJSON = withObject "AssistantMessage" \o -> do
    expectTag "role" "assistant" o
    AssistantMessage
      <$> o .: "content"
      <*> o .: "api"
      <*> o .: "provider"
      <*> o .: "model"
      <*> o .:? "responseModel"
      <*> o .:? "responseId"
      <*> o .:? "providerThinkingLevel"
      <*> o .:? "thinkingLevel"
      <*> o .:? "diagnostics"
      <*> o .: "usage"
      <*> o .: "stopReason"
      <*> o .:? "deferred"
      <*> o .:? "errorMessage"
      <*> o .:? "rawStopReason"
      <*> o .:? "endTurn"
      <*> intField o "timestamp"
      <*> optIntField o "durationMs"

toolResultFields :: KeyValue e kv => ToolResultMessage -> [kv]
toolResultFields m =
  [ "role" .= ("toolResult" :: Text)
  , "toolCallId" .= trToolCallId m
  , "toolName" .= trToolName m
  , "content" .= trContent m
  ]
    <> optField "details" (trDetails m)
    <> optField "usage" (trUsage m)
    <> optField "nestedCalls" (trNestedCalls m)
    <> ["isError" .= trIsError m, "timestamp" .= trTimestamp m]
    <> optField "durationMs" (trDurationMs m)

instance ToJSON ToolResultMessage where
  toJSON m = objectOf (toolResultFields m)
  toEncoding m = encodingOf (toolResultFields m)

instance FromJSON ToolResultMessage where
  parseJSON = withObject "ToolResultMessage" \o -> do
    expectTag "role" "toolResult" o
    ToolResultMessage
      <$> o .: "toolCallId"
      <*> o .: "toolName"
      <*> o .: "content"
      <*> optRawField o "details"
      <*> o .:? "usage"
      <*> o .:? "nestedCalls"
      <*> o .: "isError"
      <*> intField o "timestamp"
      <*> optIntField o "durationMs"

-- | 自定义角色的消息原样保存与写回。
instance ToJSON Message where
  toJSON = \case
    MSystem m -> toJSON m
    MUser m -> toJSON m
    MAssistant m -> toJSON m
    MToolResult m -> toJSON m
    MCustom _ raw -> raw
  toEncoding = \case
    MSystem m -> toEncoding m
    MUser m -> toEncoding m
    MAssistant m -> toEncoding m
    MToolResult m -> toEncoding m
    MCustom _ raw -> toEncoding raw

-- | 按 role 分派。已知角色的消息解码失败就是失败，不退化成自定义消息。
instance FromJSON Message where
  parseJSON value = flip (withObject "Message") value \o ->
    tagOf "role" o >>= \case
      "system" -> MSystem <$> parseJSON value
      "user" -> MUser <$> parseJSON value
      "assistant" -> MAssistant <$> parseJSON value
      "toolResult" -> MToolResult <$> parseJSON value
      role -> pure (MCustom role value)

-- 上下文

contextFields :: KeyValue e kv => Context -> [kv]
contextFields c =
  optField "systemPrompt" (contextSystemPrompt c)
    <> ["messages" .= contextMessages c]
    <> listField "tools" (contextTools c)

instance ToJSON Context where
  toJSON c = objectOf (contextFields c)
  toEncoding c = encodingOf (contextFields c)

instance FromJSON Context where
  parseJSON = withObject "Context" \o ->
    Context <$> o .:? "systemPrompt" <*> o .: "messages" <*> (fromMaybe [] <$> o .:? "tools")
