{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE EmptyCase #-}
-- 各 API 的兼容性开关，对应上游 providers/compat-schema.ts。
--
-- 每个字段都是可选的：Nothing 表示沿用 API 自己按 URL 推断出的默认值。
-- "CompatFor" 把类型级 API 标记映射到它的兼容性类型；没有兼容性字段的 API
-- 映射到空类型 "NoCompat"，对应上游条件类型里的 never：那样的模型带不了 compat。
module Baize.Compat
  ( NoCompat
  , absurd
  , CompatFor
  , SessionAffinityFormat (..)
  , PromptCacheKeyMode (..)
  , MaxTokensField (..)
  , ThinkingFormat (..)
  , ThinkingTokenBudgetField (..)
  , CacheControlFormat (..)
  , ChatTemplateKwargValue (..)
  , ChatTemplateKwargVar (..)
  , DataCollection (..)
  , PriceValue (..)
  , Percentiles (..)
  , OpenRouterSort (..)
  , OpenRouterRouting (..)
  , VercelGatewayRouting (..)
  , OpenAICompletionsCompat (..)
  , OpenAIResponsesCompat (..)
  , AnthropicAllowedFallbackModel (..)
  , AnthropicMessagesCompat (..)
  , BedrockCompat (..)
  , MistralConversationsCompat (..)
  , GoogleCompat (..)
  , SystemOneCompat (..)
  , ImageInputMode (..)
  , ProviderCompat (..)
  , emptyProviderCompat
  , emptyOpenAICompletionsCompat
  , emptyOpenAIResponsesCompat
  , emptyAnthropicMessagesCompat
  , CompatValue (..)
  , withCompatValue
  , compatEqualsW
  , compatShowW
  ) where

import Baize.Api (ApiKind (..), ApiWitness (..))
import Data.Kind (Type)
import Baize.ModelSchema (ModelCost)
import Baize.Empty (Empty (..))
import GHC.Generics (Generic)
import Data.Map.Strict (Map)
import Data.Text (Text)

-- | 空类型：没有兼容性字段的 API。
data NoCompat deriving (Eq, Ord, Show)

-- | 空类型上的消除函数。
absurd :: NoCompat -> a
absurd x = case x of {}

-- | 类型级 API 标记对应的兼容性类型。
type family CompatFor (api :: ApiKind) :: Type where
  CompatFor 'OpenAICompletions = OpenAICompletionsCompat
  CompatFor 'OpenAIResponses = OpenAIResponsesCompat
  CompatFor 'AzureOpenAIResponses = OpenAIResponsesCompat
  CompatFor 'OpenAICodexResponses = OpenAIResponsesCompat
  CompatFor 'AnthropicMessages = AnthropicMessagesCompat
  CompatFor 'BedrockConverseStream = BedrockCompat
  CompatFor 'MistralConversations = MistralConversationsCompat
  CompatFor 'GoogleGenerativeAI = GoogleCompat
  CompatFor 'GoogleVertex = GoogleCompat
  CompatFor other = NoCompat

-- | 会话亲和请求头的格式。
data SessionAffinityFormat = SAFOpenAI | SAFNoSession | SAFOpenRouter
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | prompt_cache_key 请求字段的使用方式。
data PromptCacheKeyMode = PCKAuto | PCKEnabled | PCKDisabled
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 最大输出词元的字段名。
data MaxTokensField = MaxCompletionTokens | MaxTokens
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 推理参数的格式。
data ThinkingFormat
  = FormatOpenAI
  | FormatOpenRouter
  | FormatDeepSeek
  | FormatAntLing
  -- ^ 已弃用的别名，等价于 FormatDeepSeek。
  | FormatTogether
  | FormatBaseten
  | FormatZai
  | FormatQwen
  | FormatChatTemplate
  | FormatQwenChatTemplate
  | FormatStringThinking
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 限制推理词元的顶层请求字段。
data ThinkingTokenBudgetField = BudgetFieldTokenBudget | BudgetFieldThinkingBudget | BudgetFieldThinkingBudgetTokens
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 提示缓存标记的约定。
data CacheControlFormat = CacheControlAnthropic
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 聊天模板参数里由白泽填值的变量。
data ChatTemplateKwargVar = VarThinkingEnabled | VarThinkingEffort | VarThinkingBudget
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 聊天模板参数的一个值：字面量，或由思考设置决定的变量。
data ChatTemplateKwargValue
  = KwargText Text
  | KwargNumber Double
  | KwargBool Bool
  | KwargNull
  | KwargVar ChatTemplateKwargVar (Maybe Bool)
  deriving (Eq, Ord, Show)

-- | 数据收集设置。
data DataCollection = DataDeny | DataAllow
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 价格：数字或字符串。
data PriceValue = PriceNumber Double | PriceText Text
  deriving (Eq, Ord, Show)

-- | 吞吐或延迟的偏好：一个数（用于 p50），或各百分位的截断值。
data Percentiles = PercentileNumber Double | PercentileCutoffs (Map Text Double)
  deriving (Eq, Ord, Show)

-- | 排序策略：字符串，或带分区的对象。
data OpenRouterSort = SortByText Text | SortByObject (Maybe Text) (Maybe (Maybe Text))
  deriving (Eq, Ord, Show)

-- | OpenRouter 的提供商路由偏好，原样放进请求的 provider 字段。
data OpenRouterRouting = OpenRouterRouting
  { orAllowFallbacks :: Maybe Bool
  , orRequireParameters :: Maybe Bool
  , orDataCollection :: Maybe DataCollection
  , orZdr :: Maybe Bool
  , orEnforceDistillableText :: Maybe Bool
  , orOrder :: Maybe [Text]
  , orOnly :: Maybe [Text]
  , orIgnore :: Maybe [Text]
  , orQuantizations :: Maybe [Text]
  , orSort :: Maybe OpenRouterSort
  , orMaxPricePrompt :: Maybe PriceValue
  , orMaxPriceCompletion :: Maybe PriceValue
  , orMaxPriceImage :: Maybe PriceValue
  , orMaxPriceAudio :: Maybe PriceValue
  , orMaxPriceRequest :: Maybe PriceValue
  , orPreferredMinThroughput :: Maybe Percentiles
  , orPreferredMaxLatency :: Maybe Percentiles
  }
  deriving (Eq, Ord, Show, Generic)

-- | Vercel AI 网关的提供商路由偏好。
data VercelGatewayRouting = VercelGatewayRouting
  { vgOnly :: Maybe [Text]
  , vgOrder :: Maybe [Text]
  }
  deriving (Eq, Ord, Show, Generic)

-- | OpenAI 兼容的 Chat Completions API 的兼容性设置。
data OpenAICompletionsCompat = OpenAICompletionsCompat
  { ocSupportsStore :: Maybe Bool
  , ocSupportsDeveloperRole :: Maybe Bool
  , ocSupportsReasoningEffort :: Maybe Bool
  , ocSupportsUsageInStreaming :: Maybe Bool
  , ocSupportsFinishReason :: Maybe Bool
  , ocMaxTokensField :: Maybe MaxTokensField
  , ocRequiresToolResultName :: Maybe Bool
  , ocRequiresAssistantAfterToolResult :: Maybe Bool
  , ocRequiresNonNullAssistantContent :: Maybe Bool
  , ocRequiresToolsWithToolHistory :: Maybe Bool
  , ocRequiresThinkingAsText :: Maybe Bool
  , ocRequiresReasoningContentOnAssistantMessages :: Maybe Bool
  , ocThinkingFormat :: Maybe ThinkingFormat
  , ocChatTemplateKwargs :: Maybe (Map Text ChatTemplateKwargValue)
  , ocChatTemplateArgs :: Maybe (Map Text ChatTemplateKwargValue)
  , ocOpenRouterRouting :: Maybe OpenRouterRouting
  , ocVercelGatewayRouting :: Maybe VercelGatewayRouting
  , ocZaiToolStream :: Maybe Bool
  , ocThinkingTokenBudgetField :: Maybe ThinkingTokenBudgetField
  , ocSupportsThinkingTokenBudget :: Maybe Bool
  , ocSupportsOpenAIGrammarTools :: Maybe Bool
  , ocSupportsMidConvoSystemMessages :: Maybe Bool
  , ocSupportsMidConvoToolAdditions :: Maybe Bool
  , ocSupportsStrictMode :: Maybe Bool
  , ocCacheControlFormat :: Maybe CacheControlFormat
  , ocSendSessionAffinityHeaders :: Maybe Bool
  , ocSessionAffinityFormat :: Maybe SessionAffinityFormat
  , ocPromptCacheKeyMode :: Maybe PromptCacheKeyMode
  , ocSupportsLongCacheRetention :: Maybe Bool
  , ocVllmPriority :: Maybe Double
  }
  deriving (Eq, Ord, Show, Generic)

-- | OpenAI Responses API 的兼容性设置。
data OpenAIResponsesCompat = OpenAIResponsesCompat
  { orSupportsDeveloperRole :: Maybe Bool
  , orSupportsMidConvoSystemMessages :: Maybe Bool
  , orSessionAffinityFormat :: Maybe SessionAffinityFormat
  , orPromptCacheKeyMode :: Maybe PromptCacheKeyMode
  , orSupportsLongCacheRetention :: Maybe Bool
  , orSupportsStrictMode :: Maybe Bool
  , orSupportsOpenAIGrammarTools :: Maybe Bool
  , orSupportsAdditionalTools :: Maybe Bool
  , orSupportsToolSearch :: Maybe Bool
  , orSupportsExplicitPromptCacheMode :: Maybe Bool
  , orSupportsMidConvoEffort :: Maybe Bool
  , orSupportsMaxOutputTokens :: Maybe Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | Anthropic 服务端拒绝回复时允许回退到的模型，附本地价格元数据。
data AnthropicAllowedFallbackModel = AnthropicAllowedFallbackModel
  { afmProvider :: !Text
  , afmModel :: !Text
  , afmCost :: !ModelCost
  }
  deriving (Eq, Ord, Show, Generic)

-- | Anthropic Messages 兼容 API 的兼容性设置。
data AnthropicMessagesCompat = AnthropicMessagesCompat
  { anSupportsEagerToolInputStreaming :: Maybe Bool
  , anSupportsLongCacheRetention :: Maybe Bool
  , anSendSessionAffinityHeaders :: Maybe Bool
  , anSessionAffinityFormat :: Maybe SessionAffinityFormat
  , anSupportsCacheControlOnTools :: Maybe Bool
  , anSupportsTemperature :: Maybe Bool
  , anForceAdaptiveThinking :: Maybe Bool
  , anAllowEmptySignature :: Maybe Bool
  , anSupportsStrictTools :: Maybe Bool
  , anSupportsMidConvoEffort :: Maybe Bool
  , anSupportsMidConvoSystemMessages :: Maybe Bool
  , anSupportsMidConvoToolChanges :: Maybe Bool
  , anSupportsMessageThreads :: Maybe Bool
  , anAllowedFallbackModels :: Maybe [AnthropicAllowedFallbackModel]
  }
  deriving (Eq, Ord, Show, Generic)

-- | Amazon Bedrock 模型的兼容性设置。
data BedrockCompat = BedrockCompat
  { bcSupportsStrictMode :: Maybe Bool
  , bcSupportsReasoningReplay :: Maybe Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | Mistral 聊天 API 的兼容性设置。
data MistralConversationsCompat = MistralConversationsCompat
  { mcSupportsMidConvoSystemMessages :: Maybe Bool
  , mcSupportsStrictMode :: Maybe Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | Google Generative AI 与 Vertex API 的兼容性设置。
data GoogleCompat = GoogleCompat
  { gcSupportsStrictMode :: Maybe Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | 分类器图片的输入形式。
data ImageInputMode = ImageInputAssets | ImageInputImages | ImageInputStateImageUrls
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | System One 分类器 API 的兼容性设置。
data SystemOneCompat = SystemOneCompat
  { soImageInput :: Maybe ImageInputMode
  , soSendImageOptInHeader :: Maybe Bool
  }
  deriving (Eq, Ord, Show, Generic)

-- | models.json 里的提供商级兼容性覆盖。它不区分 API，所以是各 API 字段的并集，按 API 分组。
-- 覆盖只对带相应兼容性类型的 API 生效。
data ProviderCompat = ProviderCompat
  { pcOpenAICompletions :: OpenAICompletionsCompat
  , pcOpenAIResponses :: OpenAIResponsesCompat
  , pcAnthropicMessages :: AnthropicMessagesCompat
  , pcBedrock :: BedrockCompat
  , pcMistral :: MistralConversationsCompat
  , pcGoogle :: GoogleCompat
  , pcSystemOne :: SystemOneCompat
  }
  deriving (Eq, Ord, Show, Generic)

-- | 全部字段都是 Nothing，即全部沿用默认值。
emptyProviderCompat :: ProviderCompat
emptyProviderCompat = ProviderCompat emptyValue emptyValue emptyValue emptyValue emptyValue emptyValue emptyValue

emptyOpenAICompletionsCompat :: OpenAICompletionsCompat
emptyOpenAICompletionsCompat = emptyValue

emptyOpenAIResponsesCompat :: OpenAIResponsesCompat
emptyOpenAIResponsesCompat = emptyValue

emptyAnthropicMessagesCompat :: AnthropicMessagesCompat
emptyAnthropicMessagesCompat = emptyValue

-- | 兼容性类型的比较与显示。类型参数未知时经由 API 见证取得实例，见『withCompatValue』。
class CompatValue c where
  compatShow :: c -> String
  compatEquals :: c -> c -> Bool

instance CompatValue NoCompat where
  compatShow = absurd
  compatEquals value _ = absurd value

instance CompatValue OpenAICompletionsCompat where
  compatShow = show
  compatEquals = (==)

instance CompatValue OpenAIResponsesCompat where
  compatShow = show
  compatEquals = (==)

instance CompatValue AnthropicMessagesCompat where
  compatShow = show
  compatEquals = (==)

instance CompatValue BedrockCompat where
  compatShow = show
  compatEquals = (==)

instance CompatValue MistralConversationsCompat where
  compatShow = show
  compatEquals = (==)

instance CompatValue GoogleCompat where
  compatShow = show
  compatEquals = (==)

-- | 由 API 见证给出"该 API 的兼容性类型满足 CompatValue"。
withCompatValue :: ApiWitness api -> (CompatValue (CompatFor api) => r) -> r
withCompatValue WOpenAICompletions r = r
withCompatValue WMistralConversations r = r
withCompatValue WOpenAIResponses r = r
withCompatValue WAzureOpenAIResponses r = r
withCompatValue WOpenAICodexResponses r = r
withCompatValue WAnthropicMessages r = r
withCompatValue WBedrockConverseStream r = r
withCompatValue WGoogleGenerativeAI r = r
withCompatValue WGoogleVertex r = r
withCompatValue WGoogleInteractions r = r
withCompatValue WPiMessages r = r
withCompatValue WCustomApi r = r

-- | 两个可选的兼容性设置是否相等。
compatEqualsW :: ApiWitness api -> Maybe (CompatFor api) -> Maybe (CompatFor api) -> Bool
compatEqualsW witness (Just a) (Just b) = withCompatValue witness (compatEquals a b)
compatEqualsW _ Nothing Nothing = True
compatEqualsW _ _ _ = False

-- | 可选的兼容性设置的文本形式。
compatShowW :: ApiWitness api -> Maybe (CompatFor api) -> String
compatShowW witness (Just value) = withCompatValue witness (compatShow value)
compatShowW _ Nothing = "Nothing"
