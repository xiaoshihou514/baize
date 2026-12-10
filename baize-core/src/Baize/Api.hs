{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- API 的类型级与值级标识。
--
-- 上游用字符串联合 `Api = KnownApi | (string & {})` 加条件类型 `ApiStreamOptions<TApi>`
-- 给每个 API 配上它自己的选项类型。这里的对应物：
--
--   * "ApiKind" 是只用于类型层的种类（提升的构造子）：类型级标记 'AnthropicMessages
--     写进 "Model" 的类型参数；
--   * "ApiWitness" 是每个标记唯一的运行时见证，GADT 的每个构造子对应一个类型；
--   * "KnownApi" 类型类由见证给出约束，让函数能对内置和自定义 API 统一处理；
--   * "BuiltinApi" 约束只允许内置 API；
--   * 运行时的 "Api" 值是「已知 API 的见证」或「自定义字符串」。
--
-- 因为 "Model api" 里的见证与类型参数一一对应，把 Anthropic 的模型交给 OpenAI
-- 的实现是类型错误，而不是运行时的流错误。
module Baize.Api
  ( ApiKind (..)
  , ApiWitness (..)
  , KnownApi (..)
  , BuiltinApi
  , Api (..)
  , SomeApi (..)
  , apiText
  , apiFromText
  , witnessText
  , sameApi
  , someApiText
  , apiToSomeApi
  , allKnownApis
  , withSomeApi
  , withWitness
  ) where

import Data.Function (on)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Type.Equality ((:~:) (Refl))

-- | API 的类型级标记。只把它的构造子提升到类型层使用。
data ApiKind
  = OpenAICompletions
  | MistralConversations
  | OpenAIResponses
  | AzureOpenAIResponses
  | OpenAICodexResponses
  | AnthropicMessages
  | BedrockConverseStream
  | GoogleGenerativeAI
  | GoogleVertex
  | GoogleInteractions
  | PiMessages
  | CustomApi

-- | 区分内置与自定义 API；自定义 API 需要另带一个名字。
type BuiltinApi api = (IsBuiltinApi api ~ 'True)

type family IsBuiltinApi (api :: ApiKind) :: Bool where
  IsBuiltinApi 'CustomApi = 'False
  IsBuiltinApi api = 'True

-- | 一个类型级 API 标记的运行时见证。每个标记只有一个见证值。
data ApiWitness (api :: ApiKind) where
  WOpenAICompletions :: ApiWitness 'OpenAICompletions
  WMistralConversations :: ApiWitness 'MistralConversations
  WOpenAIResponses :: ApiWitness 'OpenAIResponses
  WAzureOpenAIResponses :: ApiWitness 'AzureOpenAIResponses
  WOpenAICodexResponses :: ApiWitness 'OpenAICodexResponses
  WAnthropicMessages :: ApiWitness 'AnthropicMessages
  WBedrockConverseStream :: ApiWitness 'BedrockConverseStream
  WGoogleGenerativeAI :: ApiWitness 'GoogleGenerativeAI
  WGoogleVertex :: ApiWitness 'GoogleVertex
  WGoogleInteractions :: ApiWitness 'GoogleInteractions
  WPiMessages :: ApiWitness 'PiMessages
  WCustomApi :: ApiWitness 'CustomApi

-- | 由见证给出约束：拿到『ApiWitness api』就能得到『KnownApi api』。
withWitness :: ApiWitness api -> ((KnownApi api) => r) -> r
withWitness WOpenAICompletions r = r
withWitness WMistralConversations r = r
withWitness WOpenAIResponses r = r
withWitness WAzureOpenAIResponses r = r
withWitness WOpenAICodexResponses r = r
withWitness WAnthropicMessages r = r
withWitness WBedrockConverseStream r = r
withWitness WGoogleGenerativeAI r = r
withWitness WGoogleVertex r = r
withWitness WGoogleInteractions r = r
withWitness WPiMessages r = r
withWitness WCustomApi r = r

-- | 能交出 API 类型标记的见证；也包括自定义 API 共用的标记。
class KnownApi (api :: ApiKind) where
  apiWitness :: ApiWitness api

instance KnownApi 'OpenAICompletions where apiWitness = WOpenAICompletions

instance KnownApi 'MistralConversations where apiWitness = WMistralConversations

instance KnownApi 'OpenAIResponses where apiWitness = WOpenAIResponses

instance KnownApi 'AzureOpenAIResponses where apiWitness = WAzureOpenAIResponses

instance KnownApi 'OpenAICodexResponses where apiWitness = WOpenAICodexResponses

instance KnownApi 'AnthropicMessages where apiWitness = WAnthropicMessages

instance KnownApi 'BedrockConverseStream where apiWitness = WBedrockConverseStream

instance KnownApi 'GoogleGenerativeAI where apiWitness = WGoogleGenerativeAI

instance KnownApi 'GoogleVertex where apiWitness = WGoogleVertex

instance KnownApi 'GoogleInteractions where apiWitness = WGoogleInteractions

instance KnownApi 'PiMessages where apiWitness = WPiMessages

-- | 自定义 API 共用通用的选项与兼容性类型。
instance KnownApi 'CustomApi where apiWitness = WCustomApi

-- | 见证对应的 API 标识，即上游的线格式字符串。
witnessText :: ApiWitness api -> Text
witnessText WOpenAICompletions = "openai-completions"
witnessText WMistralConversations = "mistral-conversations"
witnessText WOpenAIResponses = "openai-responses"
witnessText WAzureOpenAIResponses = "azure-openai-responses"
witnessText WOpenAICodexResponses = "openai-codex-responses"
witnessText WAnthropicMessages = "anthropic-messages"
witnessText WBedrockConverseStream = "bedrock-converse-stream"
witnessText WGoogleGenerativeAI = "google-generative-ai"
witnessText WGoogleVertex = "google-vertex"
witnessText WGoogleInteractions = "google-interactions"
witnessText WPiMessages = "pi-messages"
witnessText WCustomApi = "<custom>"

-- | 两个见证指向同一个 API 时给出类型相等的证明。
sameApi :: ApiWitness a -> ApiWitness b -> Maybe (a :~: b)
sameApi WOpenAICompletions WOpenAICompletions = Just Refl
sameApi WMistralConversations WMistralConversations = Just Refl
sameApi WOpenAIResponses WOpenAIResponses = Just Refl
sameApi WAzureOpenAIResponses WAzureOpenAIResponses = Just Refl
sameApi WOpenAICodexResponses WOpenAICodexResponses = Just Refl
sameApi WAnthropicMessages WAnthropicMessages = Just Refl
sameApi WBedrockConverseStream WBedrockConverseStream = Just Refl
sameApi WGoogleGenerativeAI WGoogleGenerativeAI = Just Refl
sameApi WGoogleVertex WGoogleVertex = Just Refl
sameApi WGoogleInteractions WGoogleInteractions = Just Refl
sameApi WPiMessages WPiMessages = Just Refl
-- 两个自定义 API 的模型类型参数都是 'CustomApi；具体是哪个自定义 API 由模型里的名字区分。
sameApi WCustomApi WCustomApi = Just Refl
sameApi _ _ = Nothing

-- | 打包一个内置 API 的类型参数与证明。
data SomeApi = forall api. BuiltinApi api => SomeApi (ApiWitness api)

-- | 运行时的 API 标识：已知 API 或自定义字符串。
data Api = Known !SomeApi | Custom !Text

-- | 全部内置聊天 API，顺序与上游 KnownApi 联合一致。
allKnownApis :: [SomeApi]
allKnownApis =
  [ SomeApi WOpenAICompletions
  , SomeApi WMistralConversations
  , SomeApi WOpenAIResponses
  , SomeApi WAzureOpenAIResponses
  , SomeApi WOpenAICodexResponses
  , SomeApi WAnthropicMessages
  , SomeApi WBedrockConverseStream
  , SomeApi WGoogleGenerativeAI
  , SomeApi WGoogleVertex
  , SomeApi WGoogleInteractions
  , SomeApi WPiMessages
  ]

-- | 已知 API 的标识。
someApiText :: SomeApi -> Text
someApiText (SomeApi witness) = witnessText witness

-- | API 标识的字符串，对应上游的 model.api。
apiText :: Api -> Text
apiText (Known some) = someApiText some
apiText (Custom name) = name

-- | 从字符串还原 API 标识：已知名字归一为已知 API，其余是自定义 API。
apiFromText :: Text -> Api
apiFromText name =
  case [some | some <- allKnownApis, someApiText some == name] of
    (some : _) -> Known some
    [] -> Custom name

-- | 已知 API 的『Api』值转为见证；自定义 API 没有具体见证。
apiToSomeApi :: Api -> Maybe SomeApi
apiToSomeApi (Known some) = Just some
apiToSomeApi Custom {} = Nothing

instance Show SomeApi where show = T.unpack . someApiText

instance Show Api where show = T.unpack . apiText

instance Eq SomeApi where (==) = (==) `on` someApiText

instance Eq Api where (==) = (==) `on` apiText

instance Ord SomeApi where compare = compare `on` someApiText

instance Ord Api where compare = compare `on` apiText

-- | 回调拿到一个内置 API 的见证及其对应的约束。
withSomeApi :: SomeApi -> (forall api. (KnownApi api, BuiltinApi api) => ApiWitness api -> r) -> r
withSomeApi (SomeApi witness) f = withWitness witness (f witness)
