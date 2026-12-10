{-# OPTIONS_GHC -Wno-orphans #-}
-- 各 API 兼容性设置的 JSON 编解码。字段名与枚举拼写按上游 providers/compat-schema.ts。
--
-- 上游的兼容性对象都是开放对象（additionalProperties: true）：不认识的字段解码时忽略。
-- 所有字段都可选，Nothing 编码时省略。
--
-- 实例是孤儿实例：核心类型模块（"Baize.Compat"）只描述数据，不依赖线格式，
-- 线格式集中放在 Baize.Codec.* 里。
module Baize.Codec.Compat
  ( sessionAffinityFormatText
  , promptCacheKeyModeText
  , maxTokensFieldText
  , thinkingFormatText
  , thinkingTokenBudgetFieldText
  , cacheControlFormatText
  , chatTemplateKwargVarText
  , dataCollectionText
  , imageInputModeText
  ) where

import Baize.Codec.Common
import Baize.Codec.Schema ()
import Baize.Compat
import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (Key))
import Data.Text (Text)

-- 字符串枚举

sessionAffinityFormatText :: SessionAffinityFormat -> Text
sessionAffinityFormatText = \case
  SAFOpenAI -> "openai"
  SAFNoSession -> "openai-nosession"
  SAFOpenRouter -> "openrouter"

promptCacheKeyModeText :: PromptCacheKeyMode -> Text
promptCacheKeyModeText = \case
  PCKAuto -> "auto"
  PCKEnabled -> "enabled"
  PCKDisabled -> "disabled"

maxTokensFieldText :: MaxTokensField -> Text
maxTokensFieldText = \case
  MaxCompletionTokens -> "max_completion_tokens"
  MaxTokens -> "max_tokens"

thinkingFormatText :: ThinkingFormat -> Text
thinkingFormatText = \case
  FormatOpenAI -> "openai"
  FormatOpenRouter -> "openrouter"
  FormatDeepSeek -> "deepseek"
  FormatAntLing -> "ant-ling"
  FormatTogether -> "together"
  FormatBaseten -> "baseten"
  FormatZai -> "zai"
  FormatQwen -> "qwen"
  FormatChatTemplate -> "chat-template"
  FormatQwenChatTemplate -> "qwen-chat-template"
  FormatStringThinking -> "string-thinking"

thinkingTokenBudgetFieldText :: ThinkingTokenBudgetField -> Text
thinkingTokenBudgetFieldText = \case
  BudgetFieldTokenBudget -> "thinking_token_budget"
  BudgetFieldThinkingBudget -> "thinking_budget"
  BudgetFieldThinkingBudgetTokens -> "thinking_budget_tokens"

cacheControlFormatText :: CacheControlFormat -> Text
cacheControlFormatText CacheControlAnthropic = "anthropic"

chatTemplateKwargVarText :: ChatTemplateKwargVar -> Text
chatTemplateKwargVarText = \case
  VarThinkingEnabled -> "thinking.enabled"
  VarThinkingEffort -> "thinking.effort"
  VarThinkingBudget -> "thinking.budget"

dataCollectionText :: DataCollection -> Text
dataCollectionText DataDeny = "deny"
dataCollectionText DataAllow = "allow"

imageInputModeText :: ImageInputMode -> Text
imageInputModeText = \case
  ImageInputAssets -> "assets"
  ImageInputImages -> "images"
  ImageInputStateImageUrls -> "state-image-urls"

instance ToJSON SessionAffinityFormat where
  toJSON = enumToJSON sessionAffinityFormatText
  toEncoding = enumToEncoding sessionAffinityFormatText

instance FromJSON SessionAffinityFormat where
  parseJSON = parseEnum "sessionAffinityFormat" sessionAffinityFormatText

instance ToJSON PromptCacheKeyMode where
  toJSON = enumToJSON promptCacheKeyModeText
  toEncoding = enumToEncoding promptCacheKeyModeText

instance FromJSON PromptCacheKeyMode where
  parseJSON = parseEnum "promptCacheKeyMode" promptCacheKeyModeText

instance ToJSON MaxTokensField where
  toJSON = enumToJSON maxTokensFieldText
  toEncoding = enumToEncoding maxTokensFieldText

instance FromJSON MaxTokensField where
  parseJSON = parseEnum "maxTokensField" maxTokensFieldText

instance ToJSON ThinkingFormat where
  toJSON = enumToJSON thinkingFormatText
  toEncoding = enumToEncoding thinkingFormatText

instance FromJSON ThinkingFormat where
  parseJSON = parseEnum "thinkingFormat" thinkingFormatText

instance ToJSON ThinkingTokenBudgetField where
  toJSON = enumToJSON thinkingTokenBudgetFieldText
  toEncoding = enumToEncoding thinkingTokenBudgetFieldText

instance FromJSON ThinkingTokenBudgetField where
  parseJSON = parseEnum "thinkingTokenBudgetField" thinkingTokenBudgetFieldText

instance ToJSON CacheControlFormat where
  toJSON = enumToJSON cacheControlFormatText
  toEncoding = enumToEncoding cacheControlFormatText

instance FromJSON CacheControlFormat where
  parseJSON = parseEnum "cacheControlFormat" cacheControlFormatText

instance ToJSON ChatTemplateKwargVar where
  toJSON = enumToJSON chatTemplateKwargVarText
  toEncoding = enumToEncoding chatTemplateKwargVarText

instance FromJSON ChatTemplateKwargVar where
  parseJSON = parseEnum "$var" chatTemplateKwargVarText

instance ToJSON DataCollection where
  toJSON = enumToJSON dataCollectionText
  toEncoding = enumToEncoding dataCollectionText

instance FromJSON DataCollection where
  parseJSON = parseEnum "data_collection" dataCollectionText

instance ToJSON ImageInputMode where
  toJSON = enumToJSON imageInputModeText
  toEncoding = enumToEncoding imageInputModeText

instance FromJSON ImageInputMode where
  parseJSON = parseEnum "imageInput" imageInputModeText

-- 聊天模板参数

-- | 字面量原样书写；变量写成 {"$var": ..., "omitWhenOff"?: ...}。
kwargVarFields :: KeyValue e kv => ChatTemplateKwargVar -> Maybe Bool -> [kv]
kwargVarFields var omitWhenOff = ["$var" .= var] <> optField "omitWhenOff" omitWhenOff

instance ToJSON ChatTemplateKwargValue where
  toJSON = \case
    KwargText t -> String t
    KwargNumber n -> toJSON (JsNumber n)
    KwargBool b -> Bool b
    KwargNull -> Null
    KwargVar var omitWhenOff -> objectOf (kwargVarFields var omitWhenOff)
  toEncoding = \case
    KwargText t -> toEncoding t
    KwargNumber n -> toEncoding (JsNumber n)
    KwargBool b -> toEncoding b
    KwargNull -> toEncoding Null
    KwargVar var omitWhenOff -> encodingOf (kwargVarFields var omitWhenOff)

instance FromJSON ChatTemplateKwargValue where
  parseJSON = \case
    String t -> pure (KwargText t)
    Number n -> pure (KwargNumber (realToFrac n))
    Bool b -> pure (KwargBool b)
    Null -> pure KwargNull
    Object o -> KwargVar <$> o .: "$var" <*> o .:? "omitWhenOff"
    Array _ -> fail "聊天模板参数不能是数组"

-- OpenRouter 与 Vercel 的路由

instance ToJSON PriceValue where
  toJSON (PriceNumber n) = toJSON (JsNumber n)
  toJSON (PriceText t) = String t
  toEncoding (PriceNumber n) = toEncoding (JsNumber n)
  toEncoding (PriceText t) = toEncoding t

instance FromJSON PriceValue where
  parseJSON = \case
    Number n -> pure (PriceNumber (realToFrac n))
    String t -> pure (PriceText t)
    _ -> fail "价格应为数或字符串"

instance ToJSON Percentiles where
  toJSON (PercentileNumber n) = toJSON (JsNumber n)
  toJSON (PercentileCutoffs cutoffs) = toJSON (JsNumber <$> cutoffs)
  toEncoding (PercentileNumber n) = toEncoding (JsNumber n)
  toEncoding (PercentileCutoffs cutoffs) = toEncoding (JsNumber <$> cutoffs)

instance FromJSON Percentiles where
  parseJSON = \case
    Number n -> pure (PercentileNumber (realToFrac n))
    value@(Object _) -> PercentileCutoffs <$> parseJSON value
    _ -> fail "百分位偏好应为数或对象"

-- | partition 为 null 与缺席不同：前者是 Just Nothing。
sortFields :: KeyValue e kv => Maybe Text -> Maybe (Maybe Text) -> [kv]
sortFields by partition = optField "by" by <> optField "partition" partition

instance ToJSON OpenRouterSort where
  toJSON (SortByText t) = String t
  toJSON (SortByObject by partition) = objectOf (sortFields by partition)
  toEncoding (SortByText t) = toEncoding t
  toEncoding (SortByObject by partition) = encodingOf (sortFields by partition)

instance FromJSON OpenRouterSort where
  parseJSON = \case
    String t -> pure (SortByText t)
    Object o -> SortByObject <$> o .:? "by" <*> o .:! "partition"
    _ -> fail "sort 应为字符串或对象"

-- | 最高价格在线上是一个嵌套对象 max_price，全部缺席时省略。
maxPriceFields :: KeyValue e kv => OpenRouterRouting -> [kv]
maxPriceFields r =
  optField "prompt" (orMaxPricePrompt r)
    <> optField "completion" (orMaxPriceCompletion r)
    <> optField "image" (orMaxPriceImage r)
    <> optField "audio" (orMaxPriceAudio r)
    <> optField "request" (orMaxPriceRequest r)

hasMaxPrice :: OpenRouterRouting -> Bool
hasMaxPrice r = not (null (maxPriceFields r :: [(Key, Value)]))

routingFields :: KeyValue e kv => OpenRouterRouting -> [kv]
routingFields r =
  optField "allow_fallbacks" (orAllowFallbacks r)
    <> optField "require_parameters" (orRequireParameters r)
    <> optField "data_collection" (orDataCollection r)
    <> optField "zdr" (orZdr r)
    <> optField "enforce_distillable_text" (orEnforceDistillableText r)
    <> optField "order" (orOrder r)
    <> optField "only" (orOnly r)
    <> optField "ignore" (orIgnore r)
    <> optField "quantizations" (orQuantizations r)
    <> optField "sort" (orSort r)
    <> (if hasMaxPrice r then ["max_price" .= MaxPrice r] else [])
    <> optField "preferred_min_throughput" (orPreferredMinThroughput r)
    <> optField "preferred_max_latency" (orPreferredMaxLatency r)

-- | 只用来编码 max_price 子对象。
newtype MaxPrice = MaxPrice OpenRouterRouting

instance ToJSON MaxPrice where
  toJSON (MaxPrice r) = objectOf (maxPriceFields r)
  toEncoding (MaxPrice r) = encodingOf (maxPriceFields r)

instance ToJSON OpenRouterRouting where
  toJSON r = objectOf (routingFields r)
  toEncoding r = encodingOf (routingFields r)

instance FromJSON OpenRouterRouting where
  parseJSON = withObject "OpenRouterRouting" \o -> do
    maxPrice <- maybe (pure KeyMap.empty) (withObject "max_price" pure) (KeyMap.lookup "max_price" o) <?> Key "max_price"
    let price name = maxPrice .:? name <?> Key "max_price"
    OpenRouterRouting
      <$> o .:? "allow_fallbacks"
      <*> o .:? "require_parameters"
      <*> o .:? "data_collection"
      <*> o .:? "zdr"
      <*> o .:? "enforce_distillable_text"
      <*> o .:? "order"
      <*> o .:? "only"
      <*> o .:? "ignore"
      <*> o .:? "quantizations"
      <*> o .:? "sort"
      <*> price "prompt"
      <*> price "completion"
      <*> price "image"
      <*> price "audio"
      <*> price "request"
      <*> o .:? "preferred_min_throughput"
      <*> o .:? "preferred_max_latency"

vercelFields :: KeyValue e kv => VercelGatewayRouting -> [kv]
vercelFields r = optField "only" (vgOnly r) <> optField "order" (vgOrder r)

instance ToJSON VercelGatewayRouting where
  toJSON r = objectOf (vercelFields r)
  toEncoding r = encodingOf (vercelFields r)

instance FromJSON VercelGatewayRouting where
  parseJSON = withObject "VercelGatewayRouting" \o -> VercelGatewayRouting <$> o .:? "only" <*> o .:? "order"

-- OpenAI Chat Completions

completionsFields :: KeyValue e kv => OpenAICompletionsCompat -> [kv]
completionsFields c =
  optField "supportsStore" (ocSupportsStore c)
    <> optField "supportsDeveloperRole" (ocSupportsDeveloperRole c)
    <> optField "supportsReasoningEffort" (ocSupportsReasoningEffort c)
    <> optField "supportsUsageInStreaming" (ocSupportsUsageInStreaming c)
    <> optField "supportsFinishReason" (ocSupportsFinishReason c)
    <> optField "maxTokensField" (ocMaxTokensField c)
    <> optField "requiresToolResultName" (ocRequiresToolResultName c)
    <> optField "requiresAssistantAfterToolResult" (ocRequiresAssistantAfterToolResult c)
    <> optField "requiresNonNullAssistantContent" (ocRequiresNonNullAssistantContent c)
    <> optField "requiresToolsWithToolHistory" (ocRequiresToolsWithToolHistory c)
    <> optField "requiresThinkingAsText" (ocRequiresThinkingAsText c)
    <> optField "requiresReasoningContentOnAssistantMessages" (ocRequiresReasoningContentOnAssistantMessages c)
    <> optField "thinkingFormat" (ocThinkingFormat c)
    <> optField "chatTemplateKwargs" (ocChatTemplateKwargs c)
    <> optField "chatTemplateArgs" (ocChatTemplateArgs c)
    <> optField "openRouterRouting" (ocOpenRouterRouting c)
    <> optField "vercelGatewayRouting" (ocVercelGatewayRouting c)
    <> optField "zaiToolStream" (ocZaiToolStream c)
    <> optField "thinkingTokenBudgetField" (ocThinkingTokenBudgetField c)
    <> optField "supportsThinkingTokenBudget" (ocSupportsThinkingTokenBudget c)
    <> optField "supportsOpenAIGrammarTools" (ocSupportsOpenAIGrammarTools c)
    <> optField "supportsMidConvoSystemMessages" (ocSupportsMidConvoSystemMessages c)
    <> optField "supportsMidConvoToolAdditions" (ocSupportsMidConvoToolAdditions c)
    <> optField "supportsStrictMode" (ocSupportsStrictMode c)
    <> optField "cacheControlFormat" (ocCacheControlFormat c)
    <> optField "sendSessionAffinityHeaders" (ocSendSessionAffinityHeaders c)
    <> optField "sessionAffinityFormat" (ocSessionAffinityFormat c)
    <> optField "promptCacheKeyMode" (ocPromptCacheKeyMode c)
    <> optField "supportsLongCacheRetention" (ocSupportsLongCacheRetention c)
    <> optField "vllmPriority" (JsNumber <$> ocVllmPriority c)

instance ToJSON OpenAICompletionsCompat where
  toJSON c = objectOf (completionsFields c)
  toEncoding c = encodingOf (completionsFields c)

instance FromJSON OpenAICompletionsCompat where
  parseJSON = withObject "OpenAICompletionsCompat" \o ->
    OpenAICompletionsCompat
      <$> o .:? "supportsStore"
      <*> o .:? "supportsDeveloperRole"
      <*> o .:? "supportsReasoningEffort"
      <*> o .:? "supportsUsageInStreaming"
      <*> o .:? "supportsFinishReason"
      <*> o .:? "maxTokensField"
      <*> o .:? "requiresToolResultName"
      <*> o .:? "requiresAssistantAfterToolResult"
      <*> o .:? "requiresNonNullAssistantContent"
      <*> o .:? "requiresToolsWithToolHistory"
      <*> o .:? "requiresThinkingAsText"
      <*> o .:? "requiresReasoningContentOnAssistantMessages"
      <*> o .:? "thinkingFormat"
      <*> o .:? "chatTemplateKwargs"
      <*> o .:? "chatTemplateArgs"
      <*> o .:? "openRouterRouting"
      <*> o .:? "vercelGatewayRouting"
      <*> o .:? "zaiToolStream"
      <*> o .:? "thinkingTokenBudgetField"
      <*> o .:? "supportsThinkingTokenBudget"
      <*> o .:? "supportsOpenAIGrammarTools"
      <*> o .:? "supportsMidConvoSystemMessages"
      <*> o .:? "supportsMidConvoToolAdditions"
      <*> o .:? "supportsStrictMode"
      <*> o .:? "cacheControlFormat"
      <*> o .:? "sendSessionAffinityHeaders"
      <*> o .:? "sessionAffinityFormat"
      <*> o .:? "promptCacheKeyMode"
      <*> o .:? "supportsLongCacheRetention"
      <*> o .:? "vllmPriority"

-- OpenAI Responses

responsesFields :: KeyValue e kv => OpenAIResponsesCompat -> [kv]
responsesFields c =
  optField "supportsDeveloperRole" (orSupportsDeveloperRole c)
    <> optField "supportsMidConvoSystemMessages" (orSupportsMidConvoSystemMessages c)
    <> optField "sessionAffinityFormat" (orSessionAffinityFormat c)
    <> optField "promptCacheKeyMode" (orPromptCacheKeyMode c)
    <> optField "supportsLongCacheRetention" (orSupportsLongCacheRetention c)
    <> optField "supportsStrictMode" (orSupportsStrictMode c)
    <> optField "supportsOpenAIGrammarTools" (orSupportsOpenAIGrammarTools c)
    <> optField "supportsAdditionalTools" (orSupportsAdditionalTools c)
    <> optField "supportsToolSearch" (orSupportsToolSearch c)
    <> optField "supportsExplicitPromptCacheMode" (orSupportsExplicitPromptCacheMode c)
    <> optField "supportsMidConvoEffort" (orSupportsMidConvoEffort c)
    <> optField "supportsMaxOutputTokens" (orSupportsMaxOutputTokens c)

instance ToJSON OpenAIResponsesCompat where
  toJSON c = objectOf (responsesFields c)
  toEncoding c = encodingOf (responsesFields c)

instance FromJSON OpenAIResponsesCompat where
  parseJSON = withObject "OpenAIResponsesCompat" \o ->
    OpenAIResponsesCompat
      <$> o .:? "supportsDeveloperRole"
      <*> o .:? "supportsMidConvoSystemMessages"
      <*> o .:? "sessionAffinityFormat"
      <*> o .:? "promptCacheKeyMode"
      <*> o .:? "supportsLongCacheRetention"
      <*> o .:? "supportsStrictMode"
      <*> o .:? "supportsOpenAIGrammarTools"
      <*> o .:? "supportsAdditionalTools"
      <*> o .:? "supportsToolSearch"
      <*> o .:? "supportsExplicitPromptCacheMode"
      <*> o .:? "supportsMidConvoEffort"
      <*> o .:? "supportsMaxOutputTokens"

-- Anthropic Messages

fallbackFields :: KeyValue e kv => AnthropicAllowedFallbackModel -> [kv]
fallbackFields f = ["provider" .= afmProvider f, "model" .= afmModel f, "cost" .= afmCost f]

instance ToJSON AnthropicAllowedFallbackModel where
  toJSON f = objectOf (fallbackFields f)
  toEncoding f = encodingOf (fallbackFields f)

instance FromJSON AnthropicAllowedFallbackModel where
  parseJSON = withObject "AnthropicAllowedFallbackModel" \o ->
    AnthropicAllowedFallbackModel <$> o .: "provider" <*> o .: "model" <*> o .: "cost"

anthropicFields :: KeyValue e kv => AnthropicMessagesCompat -> [kv]
anthropicFields c =
  optField "supportsEagerToolInputStreaming" (anSupportsEagerToolInputStreaming c)
    <> optField "supportsLongCacheRetention" (anSupportsLongCacheRetention c)
    <> optField "sendSessionAffinityHeaders" (anSendSessionAffinityHeaders c)
    <> optField "sessionAffinityFormat" (anSessionAffinityFormat c)
    <> optField "supportsCacheControlOnTools" (anSupportsCacheControlOnTools c)
    <> optField "supportsTemperature" (anSupportsTemperature c)
    <> optField "forceAdaptiveThinking" (anForceAdaptiveThinking c)
    <> optField "allowEmptySignature" (anAllowEmptySignature c)
    <> optField "supportsStrictTools" (anSupportsStrictTools c)
    <> optField "supportsMidConvoEffort" (anSupportsMidConvoEffort c)
    <> optField "supportsMidConvoSystemMessages" (anSupportsMidConvoSystemMessages c)
    <> optField "supportsMidConvoToolChanges" (anSupportsMidConvoToolChanges c)
    <> optField "supportsMessageThreads" (anSupportsMessageThreads c)
    <> optField "allowedFallbackModels" (anAllowedFallbackModels c)

instance ToJSON AnthropicMessagesCompat where
  toJSON c = objectOf (anthropicFields c)
  toEncoding c = encodingOf (anthropicFields c)

-- | 上游这里的 sessionAffinityFormat 只允许 "openrouter"；Haskell 类型共用三值枚举，解码时三者都接受。
instance FromJSON AnthropicMessagesCompat where
  parseJSON = withObject "AnthropicMessagesCompat" \o ->
    AnthropicMessagesCompat
      <$> o .:? "supportsEagerToolInputStreaming"
      <*> o .:? "supportsLongCacheRetention"
      <*> o .:? "sendSessionAffinityHeaders"
      <*> o .:? "sessionAffinityFormat"
      <*> o .:? "supportsCacheControlOnTools"
      <*> o .:? "supportsTemperature"
      <*> o .:? "forceAdaptiveThinking"
      <*> o .:? "allowEmptySignature"
      <*> o .:? "supportsStrictTools"
      <*> o .:? "supportsMidConvoEffort"
      <*> o .:? "supportsMidConvoSystemMessages"
      <*> o .:? "supportsMidConvoToolChanges"
      <*> o .:? "supportsMessageThreads"
      <*> o .:? "allowedFallbackModels"

-- Bedrock、Mistral、Google 与 System One

bedrockFields :: KeyValue e kv => BedrockCompat -> [kv]
bedrockFields c =
  optField "supportsStrictMode" (bcSupportsStrictMode c)
    <> optField "supportsReasoningReplay" (bcSupportsReasoningReplay c)

instance ToJSON BedrockCompat where
  toJSON c = objectOf (bedrockFields c)
  toEncoding c = encodingOf (bedrockFields c)

instance FromJSON BedrockCompat where
  parseJSON = withObject "BedrockCompat" \o ->
    BedrockCompat <$> o .:? "supportsStrictMode" <*> o .:? "supportsReasoningReplay"

mistralFields :: KeyValue e kv => MistralConversationsCompat -> [kv]
mistralFields c =
  optField "supportsMidConvoSystemMessages" (mcSupportsMidConvoSystemMessages c)
    <> optField "supportsStrictMode" (mcSupportsStrictMode c)

instance ToJSON MistralConversationsCompat where
  toJSON c = objectOf (mistralFields c)
  toEncoding c = encodingOf (mistralFields c)

instance FromJSON MistralConversationsCompat where
  parseJSON = withObject "MistralConversationsCompat" \o ->
    MistralConversationsCompat <$> o .:? "supportsMidConvoSystemMessages" <*> o .:? "supportsStrictMode"

instance ToJSON GoogleCompat where
  toJSON c = objectOf (optField "supportsStrictMode" (gcSupportsStrictMode c))
  toEncoding c = encodingOf (optField "supportsStrictMode" (gcSupportsStrictMode c))

instance FromJSON GoogleCompat where
  parseJSON = withObject "GoogleCompat" \o -> GoogleCompat <$> o .:? "supportsStrictMode"

systemOneFields :: KeyValue e kv => SystemOneCompat -> [kv]
systemOneFields c =
  optField "imageInput" (soImageInput c)
    <> optField "sendImageOptInHeader" (soSendImageOptInHeader c)

instance ToJSON SystemOneCompat where
  toJSON c = objectOf (systemOneFields c)
  toEncoding c = encodingOf (systemOneFields c)

instance FromJSON SystemOneCompat where
  parseJSON = withObject "SystemOneCompat" \o ->
    SystemOneCompat <$> o .:? "imageInput" <*> o .:? "sendImageOptInHeader"

-- 提供商级兼容性覆盖

-- | 线上是一个扁平对象，含各 API 的全部字段。解码时每组各取自己的字段；
-- 编码时把各组的对象合并，同名字段（例如 supportsStrictMode）取先出现的一组的值。
instance ToJSON ProviderCompat where
  toJSON c =
    Object . foldr KeyMap.union KeyMap.empty $
      [ asObject (pcOpenAICompletions c)
      , asObject (pcOpenAIResponses c)
      , asObject (pcAnthropicMessages c)
      , asObject (pcBedrock c)
      , asObject (pcMistral c)
      , asObject (pcGoogle c)
      , asObject (pcSystemOne c)
      ]
    where
      asObject :: ToJSON a => a -> Object
      asObject value = case toJSON value of
        Object o -> o
        _ -> KeyMap.empty

instance FromJSON ProviderCompat where
  parseJSON value =
    ProviderCompat
      <$> parseJSON value
      <*> parseJSON value
      <*> parseJSON value
      <*> parseJSON value
      <*> parseJSON value
      <*> parseJSON value
      <*> parseJSON value
