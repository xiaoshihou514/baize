{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
-- 核心数据类型，对应上游 types.ts。
--
-- 与上游的对应关系：
--   * 字符串联合（停止原因、内容块的 type、角色）都是代数数据类型，穷举匹配由编译器检查；
--   * 『Model api』按 API 做类型索引（见 "Baize.Api"）；
--   * 『TranscriptContext』的构造子不导出：只有『normalizeContext』能从一个原始的
--     『Context』造出它，所以未经归一化的上下文到不了提供商代码；
--   * 内容块与消息是不可变值：流式事件的 partial 是发出那一刻的快照，可以放心保留。
module Baize.Types
  ( -- * 停止原因
    StopReason (..)
  , stopReasonText
  , stopReasonFromText
  , DoneReason (..)
  , doneReasonToStop
  , ErrorReason (..)
  , errorReasonToStop
  , ResultStopReason (..)
  , resultStopReasonText
    -- * 内容块
  , TextContent (..)
  , ThinkingContent (..)
  , ImageContent (..)
  , ToolCall (..)
  , AssistantContent (..)
  , UserContent (..)
  , UserContentBlock (..)
  , SystemContent (..)
  , contentBlockType
    -- * 用量与成本
  , Cost (..)
  , zeroCostValue
  , Usage (..)
  , zeroUsage
    -- * 工具
  , GrammarFormat (..)
  , Strictness (..)
  , ConstrainedSampling (..)
  , Tool (..)
  , ToolReference (..)
    -- * 延迟响应与嵌套调用
  , DeferredHandle (..)
  , NestedCallStatus (..)
  , NestedToolCallRecord (..)
  , NestedToolCalls (..)
  , ProviderResponse (..)
    -- * 消息
  , SystemMessage (..)
  , UserMessage (..)
  , AssistantMessage (..)
  , pendingAssistantMessage
  , ToolResultMessage (..)
  , Message (..)
  , messageRole
    -- * 上下文
  , Context (..)
  , TranscriptContext
  , createInitialSystemMessage
  , normalizeContext
  , transcriptMessages
  , deriveTranscript
    -- * 模型
  , ModelType (..)
  , ImageApi (..)
  , imageApiText
  , imageApiFromText
  , ClassifierApi (..)
  , classifierApiText
  , classifierApiFromText
  , ModelFields (..)
  , chatModelFields
  , Model (..)
  , modelFields
  , mapModelFields
  , modelCompat
  , setModelCompat
  , modelApiTag
  , modelApiText
  , modelIdOf
  , modelNameOf
  , modelProviderOf
  , modelBaseUrlOf
  , modelInputOf
  , modelCostOf
  , modelHeadersOf
  , ImageModel (..)
  , ClassifierModel (..)
  , IsModel (..)
  , SomeModel (..)
  , someModelOf
  , narrowApi
  , withSomeModel
  , AnyModel (..)
  , modelsAreEqual
    -- * 事件
  , BlockEventKind (..)
  , BlockEvent (..)
  , StreamEvent (..)
  , streamEventName
    -- * 图像与分类
  , ImagesContext (..)
  , AssistantImages (..)
  , ClassifierQuestion (..)
  , ClassifierAnswer (..)
  , ClassifierContext (..)
  , ClassifierResult (..)
  ) where

import Baize.Api (ApiKind (..), ApiWitness (..), BuiltinApi, KnownApi (..), sameApi, witnessText)
import Baize.Compat (CompatFor, SystemOneCompat, compatEqualsW, compatShowW)
import Baize.Diagnostic (AssistantMessageDiagnostic)
import Baize.Json (JsonObject, JsonValue)
import Baize.ModelSchema (ModelCost, ModelInputLimits, ModelPromptCache, ModelThinkingLevel, Modality (TextModality), ThinkingLevelMap, zeroCost)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Type.Equality ((:~:) (Refl))

-- 停止原因

-- | 回复为何结束。
data StopReason
  = StopPending
  -- ^ pending：还不知道停止原因，只出现在进行中的消息里。
  | StopStop
  -- ^ stop：模型结束了这一轮。
  | StopLength
  -- ^ length：输出达到了最大词元数。
  | StopToolUse
  -- ^ toolUse：模型调用了工具，等待工具结果。
  | StopError
  -- ^ error：生成过程中出错。
  | StopAborted
  -- ^ aborted：请求被取消。
  | StopDeferred
  -- ^ deferred：提供商稍后给出结果，见『amDeferred』。
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 停止原因的线格式。
stopReasonText :: StopReason -> Text
stopReasonText reason = case reason of
  StopPending -> "pending"
  StopStop -> "stop"
  StopLength -> "length"
  StopToolUse -> "toolUse"
  StopError -> "error"
  StopAborted -> "aborted"
  StopDeferred -> "deferred"

stopReasonFromText :: Text -> Maybe StopReason
stopReasonFromText t = find ((== t) . stopReasonText) [minBound .. maxBound]

-- | 正常结束的原因。
data DoneReason = DoneStop | DoneLength | DoneToolUse | DoneDeferred
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 正常结束原因对应的停止原因。
doneReasonToStop :: DoneReason -> StopReason
doneReasonToStop DoneStop = StopStop
doneReasonToStop DoneLength = StopLength
doneReasonToStop DoneToolUse = StopToolUse
doneReasonToStop DoneDeferred = StopDeferred

-- | 失败结束的原因：出错或被取消。
data ErrorReason = ErrorError | ErrorAborted
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 失败原因对应的停止原因。
errorReasonToStop :: ErrorReason -> StopReason
errorReasonToStop ErrorError = StopError
errorReasonToStop ErrorAborted = StopAborted

-- | 图像生成与分类的停止原因。
data ResultStopReason = ResultStop | ResultError | ResultAborted
  deriving (Eq, Ord, Show, Enum, Bounded)

resultStopReasonText :: ResultStopReason -> Text
resultStopReasonText ResultStop = "stop"
resultStopReasonText ResultError = "error"
resultStopReasonText ResultAborted = "aborted"

-- 内容块

-- | 文本块。
data TextContent = TextContent
  { txText :: Text
  -- ^ 故意不加严格标记：流式追加时这里是一个惰性的拼接，只有读到它才付代价。
  , txSignature :: Maybe Text
  -- ^ 提供商的签名，例如 OpenAI Responses 的消息元数据。
  }

deriving instance Eq TextContent

deriving instance Show TextContent

-- | 思考块。
data ThinkingContent = ThinkingContent
  { thText :: Text
  , thSignature :: Maybe Text
  -- ^ 提供商的不透明签名或可回放的推理数据。
  , thRedacted :: Bool
  -- ^ 思考内容被安全过滤屏蔽。不透明载荷存在『thSignature』里，可以回传以保持多轮连续。
  }

deriving instance Eq ThinkingContent

deriving instance Show ThinkingContent

-- | base64 编码的图片。
data ImageContent = ImageContent
  { icData :: !Text
  , icMimeType :: !Text
  -- ^ 例如 "image/jpeg"、"image/png"。
  }

deriving instance Eq ImageContent

deriving instance Show ImageContent

-- | 一次工具调用。
data ToolCall = ToolCall
  { tcId :: !Text
  , tcName :: !Text
  , tcArguments :: !JsonObject
  , tcThoughtSignature :: Maybe Text
  -- ^ Google 专用：复用思考上下文的不透明签名。
  , tcNamespace :: Maybe Text
  -- ^ OpenAI Responses 里动态加载或带命名空间的工具的命名空间。
  , tcArgumentsError :: Maybe Text
  -- ^ 模型发来的完整参数不是合法的 JSON 对象时设置。此时『tcArguments』为空对象。
  }

deriving instance Eq ToolCall

deriving instance Show ToolCall

-- | 助手消息的内容块。
data AssistantContent
  = AText !TextContent
  | AThinking !ThinkingContent
  | AToolCall !ToolCall

deriving instance Eq AssistantContent

deriving instance Show AssistantContent

-- | 用户消息或工具结果的内容：一个字符串，或者一列文本块与图片块。
data UserContent
  = UserText !Text
  | UserBlocks ![UserContentBlock]

deriving instance Eq UserContent

deriving instance Show UserContent

-- | 用户消息或工具结果里的一个块。
data UserContentBlock = UText !TextContent | UImage !ImageContent

deriving instance Eq UserContentBlock

deriving instance Show UserContentBlock

-- | 系统消息的文字：一个字符串，或若干文本块。
data SystemContent = SystemText !Text | SystemTextBlocks ![TextContent]

deriving instance Eq SystemContent

deriving instance Show SystemContent

-- | 内容块类型的线格式名称，对应上游的 block.type。
contentBlockType :: AssistantContent -> Text
contentBlockType AText {} = "text"
contentBlockType AThinking {} = "thinking"
contentBlockType AToolCall {} = "toolCall"

-- 用量与成本

-- | 一次请求的成本（美元）。
data Cost = Cost
  { costInput :: !Double
  , costOutput :: !Double
  , costCacheRead :: !Double
  , costCacheWrite :: !Double
  , costTotal :: !Double
  -- ^ 最好的可得总额：提供商支持时是它报告的计费额，否则是按目录单价的估算。
  , costTotalFromProvider :: Maybe Bool
  -- ^ 『costTotal』是提供商报告的计费额时为 True；是估算或字段缺席时为 False 或 Nothing。
  }

deriving instance Eq Cost

deriving instance Show Cost

zeroCostValue :: Cost
zeroCostValue = Cost 0 0 0 0 0 Nothing

-- | 词元用量与成本。
data Usage = Usage
  { usageInput :: !Int
  , usageOutput :: !Int
  , usageCacheRead :: !Int
  , usageCacheWrite :: !Int
  , usageCacheWrite1h :: Maybe Int
  -- ^ 『usageCacheWrite』中按 1 小时保留写入的部分。只有 Anthropic 报告这个拆分。
  , usageReasoning :: Maybe Int
  -- ^ 推理词元，是『usageOutput』的子集。提供商给出拆分时设置（可能是 0）。
  , usageImageOutput :: Maybe Int
  -- ^ 图像输出词元，同样是『usageOutput』的子集。
  , usageTotalTokens :: !Int
  , usageCost :: !Cost
  }

deriving instance Eq Usage

deriving instance Show Usage

zeroUsage :: Usage
zeroUsage = Usage 0 0 0 0 Nothing Nothing Nothing 0 zeroCostValue

-- 工具

-- | OpenAI 的语法约束变体。
data GrammarFormat = OpenAILark | OpenAIRegex
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | JSON Schema 严格模式的意愿。
data Strictness = StrictPrefer | StrictRequire
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 提供商侧约束采样的配置。
data ConstrainedSampling
  = JsonSchemaStrict !Strictness
  -- ^ 按 JSON Schema 约束采样：Prefer 在支持时使用，Require 在不支持时让请求失败。
  | GrammarConstrained ![(GrammarFormat, Text)]
  -- ^ 语法约束：各提供商编码的同一门语言。
  deriving (Eq, Show)

-- | 模型可以调用的工具。『toolParameters』是参数的 JSON Schema。
data Tool = Tool
  { toolName :: !Text
  , toolDescription :: !Text
  , toolParameters :: !JsonObject
  , toolConstrainedSampling :: Maybe ConstrainedSampling
  -- ^ Nothing 或禁用时不做约束采样。
  }

deriving instance Eq Tool

deriving instance Show Tool

-- | 按名字引用一个工具。
data ToolReference = ToolReference {refName :: !Text}

deriving instance Eq ToolReference

deriving instance Show ToolReference

-- 延迟响应与嵌套调用

-- | 提供商稍后可取回的响应句柄。
data DeferredHandle = DeferredHandle
  { deferredProvider :: !Text
  , deferredModelId :: !Text
  , deferredApi :: !Text
  , deferredId :: !Text
  -- ^ 提供商的令牌，例如响应 id 或批次 id 加行号。
  , deferredExpiresAt :: Maybe Int
  , deferredPollAfterMs :: Maybe Int
  , deferredData :: Maybe JsonValue
  -- ^ 重建最终助手消息所需的提供商数据。
  }

deriving instance Eq DeferredHandle

deriving instance Show DeferredHandle

-- | 嵌套工具调用的结局。
data NestedCallStatus = NestedOk | NestedError | NestedUnfinished
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 另一个工具在运行期间发起的工具调用，例如 codemode 脚本发起的。
data NestedToolCallRecord = NestedToolCallRecord
  { ntId :: !Text
  , ntName :: !Text
  , ntArguments :: Maybe JsonObject
  -- ^ 超过大小限制时省略，此时『ntArgumentsBytes』给出它的大小。
  , ntArgumentsBytes :: Maybe Int
  , ntStatus :: !NestedCallStatus
  , ntDurationMs :: Maybe Int
  , ntError :: Maybe Text
  -- ^ 截断后的错误文本。
  }

deriving instance Eq NestedToolCallRecord

deriving instance Show NestedToolCallRecord

-- | 一个工具发起的嵌套调用的有界记录。不记录结果。
data NestedToolCalls = NestedToolCalls
  { ntCalls :: [NestedToolCallRecord]
  , ntComplete :: !Bool
  -- ^ 调用被丢弃、参数被省略或调用未结束时为 False。
  }

deriving instance Eq NestedToolCalls

deriving instance Show NestedToolCalls

-- | 一次 HTTP 响应的状态与请求头。
data ProviderResponse = ProviderResponse
  { responseStatus :: !Int
  , responseHeaders :: [(Text, Text)]
  }

deriving instance Eq ProviderResponse

deriving instance Show ProviderResponse

-- 消息

-- | 系统消息。第一条是系统提示；后面的系统消息修改它：
-- 『smContent』追加指令，『smSections』按名字替换或删除提示的片段，工具增减改变工具集。
-- 按顺序回放每条系统消息得到当前的提示与工具。
data SystemMessage = SystemMessage
  { smContent :: !SystemContent
  , smSections :: [(Text, Maybe Text)]
  -- ^ 有名字的提示片段，按原样接在内容之后。Nothing 表示删除同名片段。
  , smToolsAdded :: [Tool]
  -- ^ 从这一点起可用的完整工具定义。
  , smToolsRemoved :: [ToolReference]
  -- ^ 从这一点起不再可用的工具。
  , smTimestamp :: !Int
  }

deriving instance Eq SystemMessage

deriving instance Show SystemMessage

-- | 用户消息。
data UserMessage = UserMessage
  { umContent :: !UserContent
  , umTimestamp :: !Int
  }

deriving instance Eq UserMessage

deriving instance Show UserMessage

-- | 助手消息：一次模型回复，包括出错的回复。
data AssistantMessage = AssistantMessage
  { amContent :: [AssistantContent]
  , amApi :: !Text
  , amProvider :: !Text
  , amModel :: !Text
  , amResponseModel :: Maybe Text
  -- ^ 提供商报告的实际模型，可能与请求的『amModel』相同。
  , amResponseId :: Maybe Text
  -- ^ 上游 API 暴露的响应或消息标识。
  , amProviderThinkingLevel :: Maybe Text
  -- ^ 这次回复实际使用的提供商原生努力等级。
  , amThinkingLevel :: Maybe ModelThinkingLevel
  -- ^ 智能体循环请求的白泽思考等级。
  , amDiagnostics :: Maybe [AssistantMessageDiagnostic]
  -- ^ 失败与恢复的、已脱敏的诊断。
  , amUsage :: !Usage
  , amStopReason :: !StopReason
  , amDeferred :: Maybe DeferredHandle
  , amErrorMessage :: Maybe Text
  , amRawStopReason :: Maybe Text
  -- ^ 提供商原始的停止原因，仅供调试。
  , amEndTurn :: Maybe Bool
  -- ^ 提供商对模型是否明确结束本轮的指示。
  , amTimestamp :: !Int
  -- ^ 请求开始的 Unix 时间戳，毫秒。
  , amDurationMs :: Maybe Int
  -- ^ 从『amTimestamp』到回复结束的毫秒数，由单调时钟测得。
  }

deriving instance Eq AssistantMessage

deriving instance Show AssistantMessage

-- | 进行中的空回复：没有内容、零用量、停止原因 pending。
pendingAssistantMessage :: Text -> Text -> Text -> Int -> AssistantMessage
pendingAssistantMessage api provider model timestamp =
  AssistantMessage
    { amContent = []
    , amApi = api
    , amProvider = provider
    , amModel = model
    , amResponseModel = Nothing
    , amResponseId = Nothing
    , amProviderThinkingLevel = Nothing
    , amThinkingLevel = Nothing
    , amDiagnostics = Nothing
    , amUsage = zeroUsage
    , amStopReason = StopPending
    , amDeferred = Nothing
    , amErrorMessage = Nothing
    , amRawStopReason = Nothing
    , amEndTurn = Nothing
    , amTimestamp = timestamp
    , amDurationMs = Nothing
    }

-- | 工具执行的结果。
data ToolResultMessage = ToolResultMessage
  { trToolCallId :: !Text
  , trToolName :: !Text
  , trContent :: [UserContentBlock]
  , trDetails :: Maybe JsonValue
  -- ^ 工具自己的结构化细节。
  , trUsage :: Maybe Usage
  -- ^ 工具执行本身的用量，不计入主上下文。
  , trNestedCalls :: Maybe NestedToolCalls
  -- ^ 这个工具对其他工具的调用。只保存在会话记录里，不发给模型。
  , trIsError :: !Bool
  , trTimestamp :: !Int
  , trDurationMs :: Maybe Int
  }

deriving instance Eq ToolResultMessage

deriving instance Show ToolResultMessage

-- | 转录里的一条消息。上游允许转录带有自定义角色：这里用『MCustom』保留它们的原始 JSON。
data Message
  = MSystem !SystemMessage
  | MUser !UserMessage
  | MAssistant !AssistantMessage
  | MToolResult !ToolResultMessage
  | MCustom !Text !JsonValue

deriving instance Eq Message

deriving instance Show Message

-- | 消息的角色名，对应上游的 role。
messageRole :: Message -> Text
messageRole MSystem {} = "system"
messageRole MUser {} = "user"
messageRole MAssistant {} = "assistant"
messageRole MToolResult {} = "toolResult"
messageRole (MCustom role _) = role

-- 上下文

-- | 公共入口接受的请求输入。『contextSystemPrompt』与『contextTools』是第一条系统消息的简写，
-- 『normalizeContext』在请求到达提供商之前把它们折进那条系统消息。
data Context = Context
  { contextSystemPrompt :: Maybe Text
  , contextMessages :: [Message]
  , contextTools :: [Tool]
  }

deriving instance Eq Context

deriving instance Show Context

-- | 归一化后交给提供商与 API 实现的请求上下文。系统提示与工具声明由转录里的系统消息承载。
-- 构造子不导出：只有『normalizeContext』能从一个原始的『Context』产生它。
newtype TranscriptContext = TranscriptContext [Message]

-- | 由一个提示和一个工具集构造开头的系统消息。两者都为空时返回 Nothing，空转录保持为空。
createInitialSystemMessage :: Maybe Text -> [Tool] -> Maybe SystemMessage
createInitialSystemMessage systemPrompt tools
  | not hasSystemPrompt && null tools = Nothing
  | otherwise =
      Just
        SystemMessage
          { smContent = SystemText (fromMaybe "" systemPrompt)
          , smSections = []
          , smToolsAdded = tools
          , smToolsRemoved = []
          , smTimestamp = 0
          }
  where
    hasSystemPrompt = maybe False (not . T.null) systemPrompt

-- | 把『Context』的 systemPrompt 与 tools 折进开头的系统消息。
-- 这是产生『TranscriptContext』的唯一入口；下游面向提供商的函数都只接受它的结果。
normalizeContext :: Context -> TranscriptContext
normalizeContext context = TranscriptContext $ case createInitialSystemMessage (contextSystemPrompt context) (contextTools context) of
  Just initial -> MSystem initial : contextMessages context
  Nothing -> contextMessages context

-- | 转录的消息。
transcriptMessages :: TranscriptContext -> [Message]
transcriptMessages (TranscriptContext messages) = messages

-- | 从一个已有的转录派生新转录。所有派生最终都源自『normalizeContext』。
deriveTranscript :: ([Message] -> [Message]) -> TranscriptContext -> TranscriptContext
deriveTranscript f (TranscriptContext messages) = TranscriptContext (f messages)

-- 模型

-- | 目录条目的用途，决定哪个操作接受它。
data ModelType = Chat | Image | Classifier
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 图像生成 API 的标识。
data ImageApi
  = OpenrouterChatImages
  | OpenrouterImages
  | PiImage
  | CustomImageApi !Text

imageApiText :: ImageApi -> Text
imageApiText OpenrouterChatImages = "openrouter-chat-images"
imageApiText OpenrouterImages = "openrouter-images"
imageApiText PiImage = "pi-image"
imageApiText (CustomImageApi name) = name

imageApiFromText :: Text -> ImageApi
imageApiFromText t
  | t == "openrouter-chat-images" = OpenrouterChatImages
  | t == "openrouter-images" = OpenrouterImages
  | t == "pi-image" = PiImage
  | otherwise = CustomImageApi t

deriving instance Eq ImageApi

deriving instance Ord ImageApi

deriving instance Show ImageApi

-- | 分类器 API 的标识。
data ClassifierApi
  = TypesafeSystemOne
  | CloudflareWorkersAISystemOne
  | LlamaCppClassify
  | OpenAIDecisions
  | PiDecision
  | CustomClassifierApi !Text

classifierApiText :: ClassifierApi -> Text
classifierApiText TypesafeSystemOne = "typesafe-system-one"
classifierApiText CloudflareWorkersAISystemOne = "cloudflare-workers-ai-system-one"
classifierApiText LlamaCppClassify = "llama-cpp-classify"
classifierApiText OpenAIDecisions = "openai-decisions"
classifierApiText PiDecision = "pi-decision"
classifierApiText (CustomClassifierApi name) = name

classifierApiFromText :: Text -> ClassifierApi
classifierApiFromText t
  | t == "typesafe-system-one" = TypesafeSystemOne
  | t == "cloudflare-workers-ai-system-one" = CloudflareWorkersAISystemOne
  | t == "llama-cpp-classify" = LlamaCppClassify
  | t == "openai-decisions" = OpenAIDecisions
  | t == "pi-decision" = PiDecision
  | otherwise = CustomClassifierApi t

deriving instance Eq ClassifierApi

deriving instance Ord ClassifierApi

deriving instance Show ClassifierApi

-- | 聊天模型里与 API 无关的字段。
data ModelFields = ModelFields
  { mfId :: !Text
  , mfName :: !Text
  , mfProvider :: !Text
  , mfBaseUrl :: !Text
  , mfInput :: [Modality]
  , mfInputLimits :: Maybe ModelInputLimits
  , mfCost :: !ModelCost
  , mfHeaders :: [(Text, Text)]
  -- ^ 每次请求都附带的请求头，例如有机器人检测的代理需要的。
  , mfRank :: Maybe Int
  -- ^ 相似模型中的排序位置，小者在前；未设置时为 0。
  , mfLabel :: Maybe Text
  -- ^ 模型列表里显示在模型旁的短注，例如 "preset"。
  , mfReasoning :: !Bool
  , mfThinkingLevelMap :: Maybe ThinkingLevelMap
  -- ^ 白泽思考等级到提供商值的映射。缺席的等级用提供商默认值；Nothing 表示不支持。
  -- @xhigh@ 与 @max@ 例外：必须有显式的字符串映射才算支持，且模型必须启用『mfReasoning』。
  , mfPromptCache :: Maybe ModelPromptCache
  -- ^ 各保留档的提示缓存寿命；提供商的缓存行为未知时不设置。
  , mfContextWindow :: !Int
  , mfMaxTokens :: !Int
  , mfSamplingParams :: Maybe JsonObject
  -- ^ 模型的默认采样参数。
  , mfSamplingParamsByThinkingLevel :: Maybe (Map ModelThinkingLevel JsonObject)
  -- ^ 按生效思考等级选取的采样参数覆盖。
  }

deriving instance Eq ModelFields

deriving instance Show ModelFields

-- | 由模型编号、提供商编号、基础网址构造聊天模型字段。名称默认为编号；仅文本输入、
-- 不启用推理、成本为零。上下文窗口和输出上限分别暂取 8192 和 1024 个词元，
-- 请用记录更新填入实际模型的限制及能力。
chatModelFields :: Text -> Text -> Text -> ModelFields
chatModelFields modelId provider baseUrl =
  ModelFields
    { mfId = modelId
    , mfName = modelId
    , mfProvider = provider
    , mfBaseUrl = baseUrl
    , mfInput = [TextModality]
    , mfInputLimits = Nothing
    , mfCost = zeroCost
    , mfHeaders = []
    , mfRank = Nothing
    , mfLabel = Nothing
    , mfReasoning = False
    , mfThinkingLevelMap = Nothing
    , mfPromptCache = Nothing
    , mfContextWindow = 8192
    , mfMaxTokens = 1024
    , mfSamplingParams = Nothing
    , mfSamplingParamsByThinkingLevel = Nothing
    }

-- | 聊天模型：可用于流式请求。类型参数是它的 API 标记，决定它接受哪种选项与兼容性设置。
--
-- 『KnownModel』只接受内置 API 的见证；
-- 『CustomModel』是自定义 API 的模型，带着它自己的 API 标识，类型参数固定为 'CustomApi。
-- 自定义标识若与内置 API 同名，分派仍走自定义表，但从线格式解码时优先识别内置 API。
data Model (api :: ApiKind) where
  KnownModel :: BuiltinApi api => !(ApiWitness api) -> !(Maybe (CompatFor api)) -> !ModelFields -> Model api
  CustomModel :: !Text -> !ModelFields -> Model 'CustomApi

instance Eq (Model api) where
  KnownModel witness compatA fieldsA == KnownModel _ compatB fieldsB =
    fieldsA == fieldsB && compatEqualsW witness compatA compatB
  CustomModel nameA fieldsA == CustomModel nameB fieldsB = nameA == nameB && fieldsA == fieldsB

instance Show (Model api) where
  show model =
    T.unpack (modelApiText model)
      <> " "
      <> T.unpack (modelProviderOf model)
      <> "/"
      <> T.unpack (modelIdOf model)
      <> " "
      <> compatShowW (modelApiTag model) (modelCompat model)

-- | 模型里与 API 无关的字段。
modelFields :: Model api -> ModelFields
modelFields (KnownModel _ _ fields) = fields
modelFields (CustomModel _ fields) = fields

-- | 修改与 API 无关的字段。API 标记与标识不变。
mapModelFields :: (ModelFields -> ModelFields) -> Model api -> Model api
mapModelFields f (KnownModel tag compat fields) = KnownModel tag compat (f fields)
mapModelFields f (CustomModel name fields) = CustomModel name (f fields)

-- | 模型的兼容性覆盖。
modelCompat :: Model api -> Maybe (CompatFor api)
modelCompat (KnownModel _ compat _) = compat
modelCompat CustomModel {} = Nothing

-- | 替换模型的兼容性覆盖。
setModelCompat :: Maybe (CompatFor api) -> Model api -> Model api
setModelCompat compat (KnownModel tag _ fields) = KnownModel tag compat fields
setModelCompat _ custom@CustomModel {} = custom

-- | 模型的 API 见证。
modelApiTag :: Model api -> ApiWitness api
modelApiTag (KnownModel tag _ _) = tag
modelApiTag CustomModel {} = WCustomApi

-- | 模型的 API 标识，对应上游的 model.api。
modelApiText :: Model api -> Text
modelApiText (KnownModel tag _ _) = witnessText tag
modelApiText (CustomModel name _) = name

modelIdOf :: Model api -> Text
modelIdOf = mfId . modelFields

modelNameOf :: Model api -> Text
modelNameOf = mfName . modelFields

modelProviderOf :: Model api -> Text
modelProviderOf = mfProvider . modelFields

modelBaseUrlOf :: Model api -> Text
modelBaseUrlOf = mfBaseUrl . modelFields

modelInputOf :: Model api -> [Modality]
modelInputOf = mfInput . modelFields

modelCostOf :: Model api -> ModelCost
modelCostOf = mfCost . modelFields

modelHeadersOf :: Model api -> [(Text, Text)]
modelHeadersOf = mfHeaders . modelFields

-- | 图像生成模型：只用于 generateImages。
data ImageModel = ImageModel
  { imgId :: !Text
  , imgName :: !Text
  , imgApi :: !ImageApi
  , imgProvider :: !Text
  , imgBaseUrl :: !Text
  , imgInput :: [Modality]
  , imgInputLimits :: Maybe ModelInputLimits
  , imgCost :: !ModelCost
  , imgHeaders :: [(Text, Text)]
  , imgRank :: Maybe Int
  , imgLabel :: Maybe Text
  , imgOutput :: [Modality]
  -- ^ 输出模态。总是含 ImageModality；含 TextModality 表示模型也能返回文本块。
  }

deriving instance Eq ImageModel

deriving instance Show ImageModel

-- | 结构化分类器模型：只用于 classify。
data ClassifierModel = ClassifierModel
  { clfId :: !Text
  , clfName :: !Text
  , clfApi :: !ClassifierApi
  , clfProvider :: !Text
  , clfBaseUrl :: !Text
  , clfInput :: [Modality]
  , clfInputLimits :: Maybe ModelInputLimits
  , clfCost :: !ModelCost
  , clfHeaders :: [(Text, Text)]
  , clfRank :: Maybe Int
  , clfLabel :: Maybe Text
  , clfContextWindow :: !Int
  , clfCompat :: Maybe SystemOneCompat
  -- ^ System One API 的兼容性覆盖。未设置时按提供商、baseUrl 与 id 自动检测。
  }

deriving instance Eq ClassifierModel

deriving instance Show ClassifierModel

-- | 三种模型共有的目录字段。
class IsModel m where
  modelInfoId :: m -> Text
  modelInfoName :: m -> Text
  modelInfoApi :: m -> Text
  modelInfoProvider :: m -> Text
  modelInfoBaseUrl :: m -> Text
  modelInfoInput :: m -> [Modality]
  modelInfoCost :: m -> ModelCost
  modelInfoHeaders :: m -> [(Text, Text)]
  modelInfoRank :: m -> Maybe Int
  modelInfoLabel :: m -> Maybe Text
  modelInfoType :: m -> ModelType
  -- | 装进『AnyModel』，用于回调等只认识任意模型的地方。
  toAnyModel :: m -> AnyModel

instance KnownApi api => IsModel (Model api) where
  modelInfoId = modelIdOf
  modelInfoName = modelNameOf
  modelInfoApi = modelApiText
  modelInfoProvider = modelProviderOf
  modelInfoBaseUrl = modelBaseUrlOf
  modelInfoInput = modelInputOf
  modelInfoCost = modelCostOf
  modelInfoHeaders = modelHeadersOf
  modelInfoRank = mfRank . modelFields
  modelInfoLabel = mfLabel . modelFields
  modelInfoType _ = Chat
  toAnyModel = AnyChat . SomeModel

instance IsModel ImageModel where
  modelInfoId = imgId
  modelInfoName = imgName
  modelInfoApi = imageApiText . imgApi
  modelInfoProvider = imgProvider
  modelInfoBaseUrl = imgBaseUrl
  modelInfoInput = imgInput
  modelInfoCost = imgCost
  modelInfoHeaders = imgHeaders
  modelInfoRank = imgRank
  modelInfoLabel = imgLabel
  modelInfoType _ = Image
  toAnyModel = AnyImage

instance IsModel ClassifierModel where
  modelInfoId = clfId
  modelInfoName = clfName
  modelInfoApi = classifierApiText . clfApi
  modelInfoProvider = clfProvider
  modelInfoBaseUrl = clfBaseUrl
  modelInfoInput = clfInput
  modelInfoCost = clfCost
  modelInfoHeaders = clfHeaders
  modelInfoRank = clfRank
  modelInfoLabel = clfLabel
  modelInfoType _ = Classifier
  toAnyModel = AnyClassifier

-- | 类型参数未知的聊天模型。动态查到的模型都是这个类型；用『narrowApi』收窄到一个具体的 API。
-- 构造子带着『KnownApi』约束，所以内置和自定义 API 的模型都能统一处理。
data SomeModel = forall api. KnownApi api => SomeModel (Model api)

instance Show SomeModel where
  show (SomeModel model) = "SomeModel " <> show model

instance IsModel SomeModel where
  modelInfoId (SomeModel m) = modelInfoId m
  modelInfoName (SomeModel m) = modelInfoName m
  modelInfoApi (SomeModel m) = modelInfoApi m
  modelInfoProvider (SomeModel m) = modelInfoProvider m
  modelInfoBaseUrl (SomeModel m) = modelInfoBaseUrl m
  modelInfoInput (SomeModel m) = modelInfoInput m
  modelInfoCost (SomeModel m) = modelInfoCost m
  modelInfoHeaders (SomeModel m) = modelInfoHeaders m
  modelInfoRank (SomeModel m) = modelInfoRank m
  modelInfoLabel (SomeModel m) = modelInfoLabel m
  modelInfoType _ = Chat
  toAnyModel = AnyChat

instance Eq SomeModel where
  SomeModel a == SomeModel b = case sameApi (modelApiTag a) (modelApiTag b) of
    Just Refl -> a == b
    Nothing -> False

-- | 把一个聊天模型隐藏它的类型参数。
someModelOf :: KnownApi api => Model api -> SomeModel
someModelOf = SomeModel

-- | 把类型参数未知的模型收窄到一个具体的 API，对应上游的 hasApi 类型守卫。
narrowApi :: forall api. KnownApi api => SomeModel -> Maybe (Model api)
narrowApi (SomeModel (model :: Model api')) = case sameApi (apiWitness @api) (modelApiTag model) of
  Just Refl -> Just model
  Nothing -> Nothing

-- | 在类型参数未知的模型上调用一个对任意 API 都适用的函数。
withSomeModel :: SomeModel -> (forall api. KnownApi api => Model api -> r) -> r
withSomeModel (SomeModel model) k = k model

-- | 三种模型里的任意一种。
data AnyModel
  = AnyChat !SomeModel
  | AnyImage !ImageModel
  | AnyClassifier !ClassifierModel

deriving instance Show AnyModel

instance IsModel AnyModel where
  modelInfoId (AnyChat m) = modelInfoId m
  modelInfoId (AnyImage m) = modelInfoId m
  modelInfoId (AnyClassifier m) = modelInfoId m
  modelInfoName (AnyChat m) = modelInfoName m
  modelInfoName (AnyImage m) = modelInfoName m
  modelInfoName (AnyClassifier m) = modelInfoName m
  modelInfoApi (AnyChat m) = modelInfoApi m
  modelInfoApi (AnyImage m) = modelInfoApi m
  modelInfoApi (AnyClassifier m) = modelInfoApi m
  modelInfoProvider (AnyChat m) = modelInfoProvider m
  modelInfoProvider (AnyImage m) = modelInfoProvider m
  modelInfoProvider (AnyClassifier m) = modelInfoProvider m
  modelInfoBaseUrl (AnyChat m) = modelInfoBaseUrl m
  modelInfoBaseUrl (AnyImage m) = modelInfoBaseUrl m
  modelInfoBaseUrl (AnyClassifier m) = modelInfoBaseUrl m
  modelInfoInput (AnyChat m) = modelInfoInput m
  modelInfoInput (AnyImage m) = modelInfoInput m
  modelInfoInput (AnyClassifier m) = modelInfoInput m
  modelInfoCost (AnyChat m) = modelInfoCost m
  modelInfoCost (AnyImage m) = modelInfoCost m
  modelInfoCost (AnyClassifier m) = modelInfoCost m
  modelInfoHeaders (AnyChat m) = modelInfoHeaders m
  modelInfoHeaders (AnyImage m) = modelInfoHeaders m
  modelInfoHeaders (AnyClassifier m) = modelInfoHeaders m
  modelInfoRank (AnyChat m) = modelInfoRank m
  modelInfoRank (AnyImage m) = modelInfoRank m
  modelInfoRank (AnyClassifier m) = modelInfoRank m
  modelInfoLabel (AnyChat m) = modelInfoLabel m
  modelInfoLabel (AnyImage m) = modelInfoLabel m
  modelInfoLabel (AnyClassifier m) = modelInfoLabel m
  modelInfoType value = case value of
    AnyChat _ -> Chat
    AnyImage _ -> Image
    AnyClassifier _ -> Classifier
  toAnyModel = id

-- | 两个模型是否相同：类型、id 与提供商都相同。
modelsAreEqual :: (IsModel a, IsModel b) => a -> b -> Bool
modelsAreEqual a b =
  modelInfoType a == modelInfoType b && modelInfoId a == modelInfoId b && modelInfoProvider a == modelInfoProvider b

-- 事件

-- | 一个内容块上的流式更新。
data BlockEventKind
  = TextStart
  | TextDelta !Text
  | TextEnd !Text
  | ThinkingStart
  | ThinkingDelta !Text
  | ThinkingEnd !Text
  | ToolcallStart
  | ToolcallDelta !Text
  -- ^ 参数原文的一段。
  | ToolcallEnd !ToolCall
  -- ^ 完整但未经 schema 校验的工具调用。
  deriving (Eq, Show)

-- | 针对某个内容块的更新，附上那一刻的消息快照。
data BlockEvent = BlockEvent
  { blockContentIndex :: !Int
  , blockKind :: !BlockEventKind
  , blockPartial :: !AssistantMessage
  }

deriving instance Eq BlockEvent

deriving instance Show BlockEvent

-- | 流上的一条事件，对应上游的 AssistantMessageEvent。
data StreamEvent
  = EvStart !AssistantMessage
  -- ^ 流开始。
  | EvBlock !BlockEvent
  -- ^ 一个内容块的更新。
  | EvDone !DoneReason !AssistantMessage
  -- ^ 正常结束。
  | EvError !ErrorReason !AssistantMessage
  -- ^ 失败结束，消息里带有已收到的部分内容。
  deriving (Eq, Show)

-- | 事件的线格式名称，对应上游的 event.type。
streamEventName :: StreamEvent -> Text
streamEventName EvStart {} = "start"
streamEventName (EvBlock block) = case blockKind block of
  TextStart -> "text_start"
  TextDelta _ -> "text_delta"
  TextEnd _ -> "text_end"
  ThinkingStart -> "thinking_start"
  ThinkingDelta _ -> "thinking_delta"
  ThinkingEnd _ -> "thinking_end"
  ToolcallStart -> "toolcall_start"
  ToolcallDelta _ -> "toolcall_delta"
  ToolcallEnd _ -> "toolcall_end"
streamEventName EvDone {} = "done"
streamEventName EvError {} = "error"

-- 图像与分类

-- | 图像生成的输入。
data ImagesContext = ImagesContext {imagesInput :: [UserContentBlock]}

deriving instance Eq ImagesContext

deriving instance Show ImagesContext

-- | 图像生成的结果。失败也用它表示：『aiStopReason』为 ResultError。
data AssistantImages = AssistantImages
  { aiApi :: !ImageApi
  , aiProvider :: !Text
  , aiModel :: !Text
  , aiOutput :: [UserContentBlock]
  , aiResponseId :: Maybe Text
  , aiUsage :: Maybe Usage
  , aiStopReason :: !ResultStopReason
  , aiErrorMessage :: Maybe Text
  , aiTimestamp :: !Int
  }

deriving instance Eq AssistantImages

deriving instance Show AssistantImages

-- | 向分类器提出的一个问题。
data ClassifierQuestion
  = ChoiceQuestion
      { -- | 给分类器的说明。
        cqInstructions :: !Text
      , -- | 选项：名称与说明。
        cqCriteria :: [(Text, Text)]
      }
  | ScoreQuestion
      { sqInstructions :: !Text
      , -- | 各分度的说明。
        sqCriteria :: [Text]
      }
  | BoolQuestion
      { -- | 给分类器的说明。
        bqInstructions :: !Text
      , -- | True 与 False 的含义。
        bqCriteria :: !(Text, Text)
      }

deriving instance Eq ClassifierQuestion

deriving instance Show ClassifierQuestion

-- | 分类器对一个问题的回答。
data ClassifierAnswer
  = ChoiceAnswer
      { -- | 选中的选项。
        caChoice :: !Text
      , -- | 各选项的概率。
        caProbabilities :: [(Text, Double)]
      , caConfidence :: !Double
      }
  | ScoreAnswer
      { saScore :: !Double
      , saConfidence :: !Double
      }
  | BoolAnswer
      { -- ^ 为 True 的概率。
        baProbability :: !Double
      }

deriving instance Eq ClassifierAnswer

deriving instance Show ClassifierAnswer

-- | 一次分类请求。
data ClassifierContext = ClassifierContext
  { ccState :: !JsonObject
  , ccImages :: [ImageContent]
  -- ^ 与状态一起判断的图片。只有『clfInput』含 ImageModality 的模型接受它们。
  , ccQuestions :: [(Text, ClassifierQuestion)]
  }

deriving instance Eq ClassifierContext

deriving instance Show ClassifierContext

-- | 一次分类请求的结果。失败也用它表示：『crStopReason』为 ResultError。
data ClassifierResult = ClassifierResult
  { crApi :: !ClassifierApi
  , crProvider :: !Text
  , crModel :: !Text
  , crAnswers :: [(Text, ClassifierAnswer)]
  , crUsage :: Maybe Usage
  -- ^ 服务报告词元数时的用量与成本。
  , crResponseId :: Maybe Text
  , crStopReason :: !ResultStopReason
  , crErrorMessage :: Maybe Text
  , crTimestamp :: !Int
  }

deriving instance Eq ClassifierResult

deriving instance Show ClassifierResult
