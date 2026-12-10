{-# LANGUAGE DataKinds #-}

-- 旧的按 API 命名的流函数，对应上游 legacy-api-aliases.ts。全部已弃用：新代码用各 API 实现的
-- chatStream/chatStreamSimple，或经 Baize.Models 的集合请求。
module Baize.LegacyApiAliases
  ( streamAnthropic
  , streamSimpleAnthropic
  , streamAzureOpenAIResponses
  , streamSimpleAzureOpenAIResponses
  , streamGoogle
  , streamSimpleGoogle
  , streamGoogleVertex
  , streamSimpleGoogleVertex
  , streamMistral
  , streamSimpleMistral
  , streamOpenAICodexResponses
  , streamSimpleOpenAICodexResponses
  , streamOpenAICompletions
  , streamSimpleOpenAICompletions
  , streamOpenAIResponses
  , streamSimpleOpenAIResponses
  ) where

import Baize.Api.AnthropicMessages (anthropicMessagesApi)
import Baize.Api.AzureOpenAIResponses (azureOpenAIResponsesApi)
import Baize.Api.GoogleGenerativeAI (googleGenerativeAIApi)
import Baize.Api.GoogleVertex (googleVertexApi)
import Baize.Api.MistralConversations (mistralConversationsApi)
import Baize.Api.OpenAICodexResponses (openAICodexResponsesApi)
import Baize.Api.OpenAICompletions (openAICompletionsApi)
import Baize.Api.OpenAIResponses (openAIResponsesApi)
import Baize.Api (ApiKind (..))
import Baize.EventStream (EventStream, StreamPhase (..))
import Baize.Options (ApiStreamOptions, SimpleStreamOptions)
import Baize.Provider (ChatApi (..))
import Baize.Types (Model, TranscriptContext)

-- | 已弃用：用『anthropicMessagesApi』的 chatStream。
streamAnthropic :: Model 'AnthropicMessages -> TranscriptContext -> ApiStreamOptions 'AnthropicMessages -> IO (EventStream 'Pending)
streamAnthropic = chatStream anthropicMessagesApi

-- | 已弃用：用『anthropicMessagesApi』的 chatStreamSimple。
streamSimpleAnthropic :: Model 'AnthropicMessages -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleAnthropic = chatStreamSimple anthropicMessagesApi

-- | 已弃用：用『azureOpenAIResponsesApi』的 chatStream。
streamAzureOpenAIResponses :: Model 'AzureOpenAIResponses -> TranscriptContext -> ApiStreamOptions 'AzureOpenAIResponses -> IO (EventStream 'Pending)
streamAzureOpenAIResponses = chatStream azureOpenAIResponsesApi

-- | 已弃用：用『azureOpenAIResponsesApi』的 chatStreamSimple。
streamSimpleAzureOpenAIResponses :: Model 'AzureOpenAIResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleAzureOpenAIResponses = chatStreamSimple azureOpenAIResponsesApi

-- | 已弃用：用『googleGenerativeAIApi』的 chatStream。
streamGoogle :: Model 'GoogleGenerativeAI -> TranscriptContext -> ApiStreamOptions 'GoogleGenerativeAI -> IO (EventStream 'Pending)
streamGoogle = chatStream googleGenerativeAIApi

-- | 已弃用：用『googleGenerativeAIApi』的 chatStreamSimple。
streamSimpleGoogle :: Model 'GoogleGenerativeAI -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleGoogle = chatStreamSimple googleGenerativeAIApi

-- | 已弃用：用『googleVertexApi』的 chatStream。
streamGoogleVertex :: Model 'GoogleVertex -> TranscriptContext -> ApiStreamOptions 'GoogleVertex -> IO (EventStream 'Pending)
streamGoogleVertex = chatStream googleVertexApi

-- | 已弃用：用『googleVertexApi』的 chatStreamSimple。
streamSimpleGoogleVertex :: Model 'GoogleVertex -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleGoogleVertex = chatStreamSimple googleVertexApi

-- | 已弃用：用『mistralConversationsApi』的 chatStream。
streamMistral :: Model 'MistralConversations -> TranscriptContext -> ApiStreamOptions 'MistralConversations -> IO (EventStream 'Pending)
streamMistral = chatStream mistralConversationsApi

-- | 已弃用：用『mistralConversationsApi』的 chatStreamSimple。
streamSimpleMistral :: Model 'MistralConversations -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleMistral = chatStreamSimple mistralConversationsApi

-- | 已弃用：用『openAICodexResponsesApi』的 chatStream。
streamOpenAICodexResponses :: Model 'OpenAICodexResponses -> TranscriptContext -> ApiStreamOptions 'OpenAICodexResponses -> IO (EventStream 'Pending)
streamOpenAICodexResponses = chatStream openAICodexResponsesApi

-- | 已弃用：用『openAICodexResponsesApi』的 chatStreamSimple。
streamSimpleOpenAICodexResponses :: Model 'OpenAICodexResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleOpenAICodexResponses = chatStreamSimple openAICodexResponsesApi

-- | 已弃用：用『openAICompletionsApi』的 chatStream。
streamOpenAICompletions :: Model 'OpenAICompletions -> TranscriptContext -> ApiStreamOptions 'OpenAICompletions -> IO (EventStream 'Pending)
streamOpenAICompletions = chatStream openAICompletionsApi

-- | 已弃用：用『openAICompletionsApi』的 chatStreamSimple。
streamSimpleOpenAICompletions :: Model 'OpenAICompletions -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleOpenAICompletions = chatStreamSimple openAICompletionsApi

-- | 已弃用：用『openAIResponsesApi』的 chatStream。
streamOpenAIResponses :: Model 'OpenAIResponses -> TranscriptContext -> ApiStreamOptions 'OpenAIResponses -> IO (EventStream 'Pending)
streamOpenAIResponses = chatStream openAIResponsesApi

-- | 已弃用：用『openAIResponsesApi』的 chatStreamSimple。
streamSimpleOpenAIResponses :: Model 'OpenAIResponses -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamSimpleOpenAIResponses = chatStreamSimple openAIResponsesApi
