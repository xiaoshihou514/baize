{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
-- 请求选项，对应上游 types.ts 的 ProviderRequestOptions、StreamOptions、SimpleStreamOptions
-- 与各 API 的 *Options。
--
-- 上游的选项是层层 extends 的扁平接口。这里的结构是：公共的『ProviderRequestOptions』，
-- 流式请求的『StreamOptions ext』，以及按 API 变化的专属部分 ext。
-- "ApiExtra" 把类型级 API 标记映射到它的专属选项，所以
-- @stream model context options@ 只接受模型所属 API 的选项类型。
module Baize.Options
  ( Transport (..)
  , transportText
  , ProviderEnv
  , ProviderHeaders (..)
  , ThinkingBudgets (..)
  , ToolChoice (..)
  , DeferredRequest (..)
  , DeferredWindow (..)
  , ProviderResponse (..)
  , ProviderRequestOptions (..)
  , defaultRequestOptions
  , StreamOptions (..)
  , HasRequestOptions (..)
  , streamOptions
  , mapStreamOptions
  , ApiExtra
  , emptyApiExtra
  , ApiStreamOptions
  , SimpleExtra (..)
  , simpleStreamOptions
  , SimpleStreamOptions
  , AnthropicEffort (..)
  , AnthropicThinkingDisplay (..)
  , NamedToolChoice (..)
  , AnthropicExtra (..)
  , OpenAIReasoningEffort (..)
  , FunctionToolChoice (..)
  , OpenAICompletionsExtra (..)
  , ResponsesToolChoice (..)
  , ReasoningSummary (..)
  , ServiceTier (..)
  , OpenAIResponsesExtra (..)
  , AzureOpenAIResponsesExtra (..)
  , CodexReasoningSummary (..)
  , TextVerbosity (..)
  , OpenAICodexResponsesExtra (..)
  , GoogleToolChoice (..)
  , GoogleApiThinkingLevel (..)
  , GoogleThinking (..)
  , GoogleExtra (..)
  , GoogleVertexExtra (..)
  , GoogleInteractionsExtra (..)
  , MistralToolChoice (..)
  , MistralReasoningEffort (..)
  , MistralPromptMode (..)
  , MistralExtra (..)
  , BedrockThinkingDisplay (..)
  , BedrockExtra (..)
  , PiMessagesExtra (..)
  , ImagesOptions (..)
  , ClassifierOptions (..)
  , DeferredFetchOptions (..)
  ) where

import Baize.Abort (AbortSignal)
import Baize.Api (ApiKind (..), ApiWitness (..))
import Baize.Empty (Empty (..))
import Baize.Fetch (Fetch)
import Baize.Identity (ClientIdentity)
import Baize.Json (JsonObject, JsonValue)
import Baize.ModelSchema (CacheRetention, ThinkingLevel)
import Baize.Telemetry (TelemetrySpan)
import Baize.Types (AnyModel, ProviderResponse (..))
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | 首选的传输方式。不支持多种传输的提供商忽略它。
data Transport = TransportSse | TransportWebsocket | TransportWebsocketCached | TransportAuto
  deriving (Eq, Ord, Show, Enum, Bounded)

transportText :: Transport -> Text
transportText TransportSse = "sse"
transportText TransportWebsocket = "websocket"
transportText TransportWebsocketCached = "websocket-cached"
transportText TransportAuto = "auto"

-- | 提供商作用域的环境变量覆盖，优先于进程环境。
type ProviderEnv = Map Text Text

-- | 请求头的合并结果。Nothing 表示抑制下层的同名默认请求头。合并时名字不区分大小写。
newtype ProviderHeaders = ProviderHeaders {providerHeaderEntries :: [(Text, Maybe Text)]}
  deriving (Eq, Show)

-- | 各思考等级的词元预算，只用于按词元计费的提供商。
data ThinkingBudgets = ThinkingBudgets
  { budgetMinimal :: Maybe Int
  , budgetLow :: Maybe Int
  , budgetMedium :: Maybe Int
  , budgetHigh :: Maybe Int
  }
  deriving (Eq, Ord, Show, Generic)


-- | 统一接口里的工具选择。
data ToolChoice = ToolChoiceAuto | ToolChoiceNone
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 延迟响应的等待窗口。
data DeferredWindow = Window15m | Window1h | Window24h
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 请求一个延迟的响应。
data DeferredRequest = DeferredRequest {deferredWindow :: Maybe DeferredWindow}
  deriving (Eq, Ord, Show, Generic)


-- | 所有提供商请求共有的部分：认证、HTTP 传输与生命周期回调。
data ProviderRequestOptions = ProviderRequestOptions
  { prSignal :: Maybe AbortSignal
  -- ^ 调用方的取消信号。
  , prTelemetry :: Maybe TelemetrySpan
  -- ^ 本次逻辑请求产生的遥测的父跨度。
  , prApiKey :: Maybe Text
  -- ^ 显式的 API 密钥，优先于提供商解析出的认证。
  , prFetch :: Maybe Fetch
  -- ^ 替换默认的 HTTP 客户端。
  , prEnv :: Maybe ProviderEnv
  -- ^ 提供商作用域的环境值，优先于进程环境。
  , prOnPayload :: Maybe (JsonValue -> AnyModel -> IO (Maybe JsonValue))
  -- ^ 请求体发出前的检查或替换；返回 Nothing 保持不变。
  , prOnResponse :: Maybe (ProviderResponse -> AnyModel -> IO ())
  -- ^ 每次收到 HTTP 响应后调用，包括错误响应与重试的尝试。
  , prHeaders :: Maybe ProviderHeaders
  -- ^ 附加的请求头，覆盖提供商的默认值。
  , prIdentity :: Maybe ClientIdentity
  -- ^ 请求如何标识调用方。
  , prTimeoutMs :: Maybe Int
  -- ^ HTTP 请求超时，毫秒。
  , prMaxRetries :: Maybe Int
  -- ^ 客户端重试的最多次数。
  , prMaxRetryDelayMs :: Maybe Int
  -- ^ 等待提供商要求的重试延迟的上限，默认 60000；0 表示不设限。
  }
  deriving (Generic)


-- | 全部字段都未设置的公共选项。
defaultRequestOptions :: ProviderRequestOptions
defaultRequestOptions = emptyValue

-- | 聊天模型的流式请求选项：公共部分、所有聊天 API 共有的字段，以及该 API 的专属部分。
data StreamOptions ext = StreamOptions
  { streamBase :: !ProviderRequestOptions
  , streamOnProviderStreamEvent :: Maybe (JsonValue -> AnyModel -> IO ())
  -- ^ 每个解析出的提供商流事件在归一化之前的观察者。事件数据只读。
  , streamTemperature :: Maybe Double
  , streamSamplingParams :: Maybe JsonObject
  -- ^ 原样并入请求体的采样参数，覆盖『modelSamplingParams』中的同名键。只有 OpenAI 兼容的 API 应用它。
  , streamMaxTokens :: Maybe Int
  , streamTransport :: Maybe Transport
  , streamCacheRetention :: Maybe CacheRetention
  -- ^ 提示缓存保留偏好，默认 CacheShort。
  , streamSessionId :: Maybe Text
  , streamDisableContinuation :: Maybe Bool
  -- ^ 不使用也不记录服务端的续接状态，例如缓存预热这类重放。
  , streamWebsocketConnectTimeoutMs :: Maybe Int
  , streamMetadata :: Maybe JsonObject
  -- ^ 元数据。各提供商提取自己认识的字段，忽略其余的。
  , streamExtra :: ext
  }

instance Functor StreamOptions where
  fmap f options = options {streamExtra = f (streamExtra options)}

-- | 能取出与替换公共选项的请求选项。
class HasRequestOptions o where
  requestOptions :: o -> ProviderRequestOptions
  replaceRequestOptions :: ProviderRequestOptions -> o -> o

instance HasRequestOptions (StreamOptions ext) where
  requestOptions = streamBase
  replaceRequestOptions base options = options {streamBase = base}

-- | 除了专属部分之外全部未设置的流式选项。
streamOptions :: ext -> StreamOptions ext
streamOptions extra =
  StreamOptions
    { streamBase = defaultRequestOptions
    , streamOnProviderStreamEvent = Nothing
    , streamTemperature = Nothing
    , streamSamplingParams = Nothing
    , streamMaxTokens = Nothing
    , streamTransport = Nothing
    , streamCacheRetention = Nothing
    , streamSessionId = Nothing
    , streamDisableContinuation = Nothing
    , streamWebsocketConnectTimeoutMs = Nothing
    , streamMetadata = Nothing
    , streamExtra = extra
    }

-- | 替换专属部分，例如把统一接口的选项换算成某个 API 的选项。
mapStreamOptions :: (ext -> ext') -> StreamOptions ext -> StreamOptions ext'
mapStreamOptions = fmap

-- | 类型级 API 标记对应的专属选项。
type family ApiExtra (api :: ApiKind) :: Type where
  ApiExtra 'OpenAICompletions = OpenAICompletionsExtra
  ApiExtra 'MistralConversations = MistralExtra
  ApiExtra 'OpenAIResponses = OpenAIResponsesExtra
  ApiExtra 'AzureOpenAIResponses = AzureOpenAIResponsesExtra
  ApiExtra 'OpenAICodexResponses = OpenAICodexResponsesExtra
  ApiExtra 'AnthropicMessages = AnthropicExtra
  ApiExtra 'BedrockConverseStream = BedrockExtra
  ApiExtra 'GoogleGenerativeAI = GoogleExtra
  ApiExtra 'GoogleVertex = GoogleVertexExtra
  ApiExtra 'GoogleInteractions = GoogleInteractionsExtra
  ApiExtra 'PiMessages = PiMessagesExtra
  ApiExtra 'CustomApi = JsonObject

-- | 某 API 的全部未设置的专属选项。自定义 API 的专属选项是原样并入请求体的对象。
emptyApiExtra :: ApiWitness api -> ApiExtra api
emptyApiExtra WOpenAICompletions = emptyValue
emptyApiExtra WMistralConversations = emptyValue
emptyApiExtra WOpenAIResponses = emptyValue
emptyApiExtra WAzureOpenAIResponses = emptyValue
emptyApiExtra WOpenAICodexResponses = emptyValue
emptyApiExtra WAnthropicMessages = emptyValue
emptyApiExtra WBedrockConverseStream = emptyValue
emptyApiExtra WGoogleGenerativeAI = emptyValue
emptyApiExtra WGoogleVertex = emptyValue
emptyApiExtra WGoogleInteractions = emptyValue
emptyApiExtra WPiMessages = emptyValue
emptyApiExtra WCustomApi = mempty

-- | 某个 API 的完整流式选项。
type ApiStreamOptions api = StreamOptions (ApiExtra api)

-- | 统一接口（streamSimple / completeSimple）的专属部分。
data SimpleExtra = SimpleExtra
  { seToolChoice :: Maybe ToolChoice
  -- ^ 未设置时各适配器用自己的行为。
  , seReasoning :: Maybe ThinkingLevel
  , seDeferred :: Maybe DeferredRequest
  -- ^ 请求一个带持久句柄的延迟响应。
  , seThinkingBudgets :: Maybe ThinkingBudgets
  }
  deriving (Eq, Ord, Show, Generic)


-- | 全部未设置的统一接口选项。
simpleStreamOptions :: SimpleStreamOptions
simpleStreamOptions = streamOptions emptyValue

-- | 统一接口的选项。
type SimpleStreamOptions = StreamOptions SimpleExtra

-- Anthropic Messages

-- | 自适应思考模型的努力等级。
data AnthropicEffort = EffortLow | EffortMedium | EffortHigh | EffortXhigh | EffortMax
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 思考内容的返回形式。
data AnthropicThinkingDisplay = ThinkingSummarized | ThinkingOmitted
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 带工具名的工具选择。
data NamedToolChoice = ChoiceAuto | ChoiceAny | ChoiceNone | ChoiceTool !Text
  deriving (Eq, Ord, Show)

-- | Anthropic Messages 的专属选项。
data AnthropicExtra = AnthropicExtra
  { aeThinkingEnabled :: Maybe Bool
  , aeThinkingBudgetTokens :: Maybe Int
  , aeEffort :: Maybe AnthropicEffort
  , aeThinkingDisplay :: Maybe AnthropicThinkingDisplay
  , aeInterleavedThinking :: Maybe Bool
  , aeToolChoice :: Maybe NamedToolChoice
  }
  deriving (Eq, Ord, Show, Generic)


-- OpenAI

-- | OpenAI 各 API 的推理努力等级。
data OpenAIReasoningEffort
  = OpenAIEffortNone
  | OpenAIEffortMinimal
  | OpenAIEffortLow
  | OpenAIEffortMedium
  | OpenAIEffortHigh
  | OpenAIEffortXhigh
  | OpenAIEffortMax
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 按函数名的工具选择。
data FunctionToolChoice = FunctionNone | FunctionAuto | FunctionRequired | FunctionNamed !Text
  deriving (Eq, Ord, Show)

-- | OpenAI Chat Completions 的专属选项。
data OpenAICompletionsExtra = OpenAICompletionsExtra
  { ocpToolChoice :: Maybe FunctionToolChoice
  , ocpReasoningEffort :: Maybe OpenAIReasoningEffort
  , ocpThinkingBudgets :: Maybe ThinkingBudgets
  -- ^ 用于 compat.thinkingTokenBudgetField 或 thinking.budget 变量的各等级预算。
  }
  deriving (Eq, Ord, Show, Generic)


-- | Responses API 的工具选择。
data ResponsesToolChoice
  = ResponseToolNone
  | ResponseToolAuto
  | ResponseToolRequired
  | ResponseToolFunction !Text
  -- ^ {type: "function", name}。
  | ResponseToolOf !Text (Maybe Text)
  -- ^ 内置工具：{type, name}。
  deriving (Eq, Ord, Show)

-- | 推理摘要的详细程度。
data ReasoningSummary = SummaryAuto | SummaryDetailed | SummaryConcise
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 服务层级。TierScale 与 TierFast 加在末尾，保持已有构造子的枚举顺序。
data ServiceTier = TierAuto | TierDefault | TierFlex | TierPriority | TierScale | TierFast
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | OpenAI Responses 的专属选项。
data OpenAIResponsesExtra = OpenAIResponsesExtra
  { orToolChoice :: Maybe ResponsesToolChoice
  , orReasoningEffort :: Maybe OpenAIReasoningEffort
  , orReasoningSummary :: Maybe (Maybe ReasoningSummary)
  -- ^ 外层 Nothing 表示未设置；内层 Nothing 对应 null，即不请求摘要。
  , orServiceTier :: Maybe (Maybe ServiceTier)
  }
  deriving (Eq, Ord, Show, Generic)


-- | Azure OpenAI（Responses）的专属选项。Azure 模型不带 baseUrl，每次请求解析端点。
data AzureOpenAIResponsesExtra = AzureOpenAIResponsesExtra
  { azResponses :: !OpenAIResponsesExtra
  , azApiVersion :: Maybe Text
  , azResourceName :: Maybe Text
  , azBaseUrl :: Maybe Text
  , azDeploymentName :: Maybe Text
  }
  deriving (Eq, Ord, Show, Generic)


-- | Codex 的推理摘要设置。
data CodexReasoningSummary = CodexAuto | CodexConcise | CodexDetailed | CodexOff | CodexOn
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 回答的详细程度。
data TextVerbosity = VerbosityLow | VerbosityMedium | VerbosityHigh
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | OpenAI Codex Responses 的专属选项。
data OpenAICodexResponsesExtra = OpenAICodexResponsesExtra
  { ocReasoningEffort :: Maybe OpenAIReasoningEffort
  , ocReasoningSummary :: Maybe (Maybe CodexReasoningSummary)
  , ocServiceTier :: Maybe (Maybe ServiceTier)
  , ocTextVerbosity :: Maybe TextVerbosity
  , ocToolChoice :: Maybe ResponsesToolChoice
  }
  deriving (Eq, Ord, Show, Generic)


-- Google

-- | Google 的工具选择。
data GoogleToolChoice = GoogleAuto | GoogleNone | GoogleAny
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Google API 的思考等级。
data GoogleApiThinkingLevel
  = GoogleThinkingUnspecified
  | GoogleMinimal
  | GoogleLow
  | GoogleMedium
  | GoogleHigh
  | GoogleXhigh
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Google 的思考设置。
data GoogleThinking = GoogleThinking
  { gtEnabled :: !Bool
  , gtBudgetTokens :: Maybe Int
  -- ^ -1 表示动态，0 表示关闭。
  , gtLevel :: Maybe GoogleApiThinkingLevel
  }
  deriving (Eq, Ord, Show)

-- | Google Generative AI 的专属选项。
data GoogleExtra = GoogleExtra
  { ggToolChoice :: Maybe GoogleToolChoice
  , ggThinking :: Maybe GoogleThinking
  }
  deriving (Eq, Ord, Show, Generic)


-- | Google Vertex 的专属选项。
data GoogleVertexExtra = GoogleVertexExtra
  { gvToolChoice :: Maybe GoogleToolChoice
  , gvThinking :: Maybe GoogleThinking
  , gvProject :: Maybe Text
  , gvLocation :: Maybe Text
  }
  deriving (Eq, Ord, Show, Generic)


-- | Google Interactions 的专属选项。
data GoogleInteractionsExtra = GoogleInteractionsExtra
  { giToolChoice :: Maybe GoogleToolChoice
  , giThinkingLevel :: Maybe ThinkingLevel
  -- ^ 作为 generation_config.thinking_level 发送；未设置时用模型默认值。
  }
  deriving (Eq, Ord, Show, Generic)


-- Mistral

-- | Mistral 的工具选择。
data MistralToolChoice = MistralAuto | MistralNone | MistralAny | MistralRequired | MistralFunction !Text
  deriving (Eq, Ord, Show)

-- | Mistral 的推理努力等级，即线格式的 none、low、medium、high、max。
data MistralReasoningEffort
  = MistralEffortNone
  | MistralEffortLow
  | MistralEffortMedium
  | MistralEffortHigh
  | MistralEffortMax
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Mistral Conversations 的专属选项。
data MistralExtra = MistralExtra
  { miToolChoice :: Maybe MistralToolChoice
  , miPromptMode :: Maybe MistralPromptMode
  , miReasoningEffort :: Maybe MistralReasoningEffort
  }
  deriving (Eq, Ord, Show, Generic)


-- | Mistral 的提示模式。目前只有推理模式。
data MistralPromptMode = MistralPromptReasoning
  deriving (Eq, Ord, Show, Enum, Bounded)

-- Bedrock

-- | Bedrock 上 Claude 思考内容的返回形式。
data BedrockThinkingDisplay = BedrockThinkingSummarized | BedrockThinkingOmitted
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Amazon Bedrock Converse Stream 的专属选项。
data BedrockExtra = BedrockExtra
  { beRegion :: Maybe Text
  , beProfile :: Maybe Text
  , beToolChoice :: Maybe NamedToolChoice
  , beReasoning :: Maybe ThinkingLevel
  , beThinkingBudgets :: Maybe ThinkingBudgets
  , beInterleavedThinking :: Maybe Bool
  , beThinkingDisplay :: Maybe BedrockThinkingDisplay
  , beRequestMetadata :: Maybe [(Text, Text)]
  -- ^ 附加在推理请求上的标签，用于成本分配。
  , beBearerToken :: Maybe Text
  -- ^ Bearer 令牌。设置后不做 SigV4 签名。
  }
  deriving (Eq, Ord, Show, Generic)


-- pi-messages

-- | pi-messages 的专属选项。
data PiMessagesExtra = PiMessagesExtra
  { pmReasoning :: Maybe ThinkingLevel
  , pmToolChoice :: Maybe FunctionToolChoice
  , pmDebug :: Maybe Bool
  -- ^ 向后端请求调试元数据。
  }
  deriving (Eq, Ord, Show, Generic)


-- 图像与分类

-- | 图像生成的选项。
data ImagesOptions = ImagesOptions
  { imagesBase :: !ProviderRequestOptions
  , imagesAspectRatio :: Maybe Text
  -- ^ 宽高比，例如 "1:1"、"16:9"。原样发送，可用的值取决于模型。
  , imagesSize :: Maybe Text
  -- ^ 分辨率，例如 "1K"、"2K"。原样发送。
  , imagesSessionId :: Maybe Text
  , imagesMetadata :: Maybe JsonObject
  }

instance HasRequestOptions ImagesOptions where
  requestOptions = imagesBase
  replaceRequestOptions base options = options {imagesBase = base}

-- | 分类请求的选项。
data ClassifierOptions = ClassifierOptions
  { classifierBase :: !ProviderRequestOptions
  , classifierTemperature :: Maybe Double
  -- ^ 答案 logit 在归一化之前除以的值；大于 1 使分布更平缓。必须为正。无法应用的 API 忽略它。
  , classifierSessionId :: Maybe Text
  }

instance HasRequestOptions ClassifierOptions where
  requestOptions = classifierBase
  replaceRequestOptions base options = options {classifierBase = base}

-- | 取回延迟响应的选项。
data DeferredFetchOptions = DeferredFetchOptions
  { deferredBase :: !ProviderRequestOptions
  , deferredWait :: Maybe Int
  -- ^ 提供商长轮询的最长时长，毫秒。默认 0，即只检查一次状态。
  }

instance HasRequestOptions DeferredFetchOptions where
  requestOptions = deferredBase
  replaceRequestOptions base options = options {deferredBase = base}
