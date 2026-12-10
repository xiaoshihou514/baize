{-# LANGUAGE DataKinds #-}

-- mistral-conversations 适配器的测试，移植自上游 test/mistral-http-transport、mistral-raw-stop-reason、
-- mistral-reasoning-mode 与 mistral-tool-schema 中不访问网络的用例，另加工具调用 id 与对话中途系统消息的用例。
module Baize.Test.MistralTests (tests) where

import Baize.Abort
import Baize.Api (ApiKind (MistralConversations), ApiWitness (..))
import Baize.Api.Mistral.ToolCallId (deriveMistralToolCallId, shortHash)
import Baize.Api.MistralConversations
import Baize.Compat (MistralConversationsCompat (..))
import Baize.EventStream
import Baize.Fetch
import Baize.Identity (formatUserAgent)
import Baize.Json (JsonValue)
import Baize.ModelSchema
import Baize.Options
import Baize.Retry (isRetryableAssistantError)
import Baize.Test.Support
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

-- 一个 Mistral 模型：官方端点，接受文本与图片。
mistralModel :: Text -> Bool -> Maybe ThinkingLevelMap -> Model 'MistralConversations
mistralModel modelId reasoning levels =
  KnownModel
    WMistralConversations
    Nothing
    (testFields "mistral" modelId)
      { mfBaseUrl = "https://api.mistral.ai"
      , mfInput = [TextModality, ImageModality]
      , mfReasoning = reasoning
      , mfThinkingLevelMap = levels
      , mfContextWindow = 128000
      , mfMaxTokens = 16384
      }

largeModel :: Model 'MistralConversations
largeModel = mistralModel "mistral-large-latest" True (Just (levelMap [(MTLOff, Nothing), (MTLLevel TLLow, Just "low"), (MTLLevel TLMedium, Just "medium"), (MTLLevel TLHigh, Just "high")]))

-- 思考等级映射：未列出的等级是 null（不支持）。
levelMap :: [(ModelThinkingLevel, Maybe Text)] -> ThinkingLevelMap
levelMap entries = Map.union (Map.fromList entries) (Map.fromList [(level, Nothing) | level <- modelThinkingLevels])

noneHighLevels, glm52Levels, glm53Levels :: ThinkingLevelMap
noneHighLevels = levelMap [(MTLOff, Just "none"), (MTLLevel TLHigh, Just "high")]
glm52Levels = levelMap [(MTLOff, Just "none"), (MTLLevel TLHigh, Just "high"), (MTLLevel TLMax, Just "max")]
glm53Levels = levelMap [(MTLLevel TLLow, Just "low"), (MTLLevel TLHigh, Just "high"), (MTLLevel TLMax, Just "max")]

userContext :: Text -> TranscriptContext
userContext text = normalizeContext Context {contextSystemPrompt = Nothing, contextMessages = [MUser (UserMessage (UserText text) 1)], contextTools = []}

-- 带密钥与传输的选项。
withFetch :: Text -> Fetch -> ApiStreamOptions 'MistralConversations
withFetch key fetch =
  (streamOptions (MistralExtra Nothing Nothing Nothing))
    { streamBase = defaultRequestOptions {prApiKey = Just key, prFetch = Just fetch}
    }

-- 上游测试里的 SSE 响应体：事件以 \r\n\r\n 分隔，以 [DONE] 结束。
sseResponse :: [A.Value] -> B.ByteString
sseResponse events = B.concat ["data: " <> BL.toStrict (A.encode event) <> "\r\n\r\n" | event <- events] <> "data: [DONE]\r\n\r\n"

terminalEvent :: Text -> A.Value
terminalEvent finishReason =
  A.object
    [ ("id", "mistral-response-id")
    , ("model", "mistral-large-latest")
    , ("choices", A.toJSON [A.object [("index", A.Number 0), ("finish_reason", A.String finishReason), ("delta", A.object [])]])
    , ("usage", A.object [("prompt_tokens", A.Number 1), ("completion_tokens", A.Number 1), ("total_tokens", A.Number 2)])
    ]

-- 一个 delta 组成的事件。
deltaEvent :: Maybe Text -> A.Value -> A.Value
deltaEvent finishReason delta =
  A.object
    [ ("id", "response-1")
    , ("model", "mistral-large-latest")
    , ("choices", A.toJSON [A.object [("index", A.Number 0), ("finish_reason", maybe A.Null A.String finishReason), ("delta", delta)]])
    ]

thinkingChunk :: Text -> A.Value
thinkingChunk text = A.object [("type", "thinking"), ("thinking", A.toJSON [A.object [("type", "text"), ("text", A.String text)]])]

textChunk :: Text -> A.Value
textChunk text = A.object [("type", "text"), ("text", A.String text)]

toolCallDelta :: Maybe Text -> Text -> Text -> A.Value
toolCallDelta callId name arguments =
  A.object $
    [("index", A.Number 0), ("function", A.object [("name", A.String name), ("arguments", A.String arguments)])]
      ++ maybe [] (\i -> [("id", A.String i)]) callId

-- 不区分大小写地取请求头。
header :: Text -> RecordedRequest -> Maybe Text
header name request = lookup (T.toLower name) [(T.toLower k, v) | (k, v) <- recordedHeaders request]

field :: Text -> A.Value -> Maybe A.Value
field name = \case
  A.Object object -> KeyMap.lookup (Key.fromText name) object
  _ -> Nothing

-- 运行一次请求并记录唯一的请求。
runOnce :: Model 'MistralConversations -> TranscriptContext -> (Fetch -> ApiStreamOptions 'MistralConversations) -> B.ByteString -> IO (AssistantMessage, RecordedRequest)
runOnce model context mkOptions body = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] [body]
  message <- streamMistral model context (mkOptions fetch) >>= streamResult
  requests <- readIORef recorded
  case requests of
    [request] -> pure (message, request)
    _ -> assertFailure ("期望一次请求，实际 " <> show (length requests))

-- 统一接口下钩子看到的 SDK 形式请求体。
capturePayload :: Model 'MistralConversations -> (SimpleExtra -> SimpleExtra) -> (SimpleStreamOptions -> SimpleStreamOptions) -> IO JsonValue
capturePayload model adjustExtra adjustOptions = do
  (fetch, _) <- fakeFetch 200 [] [sseResponse [terminalEvent "stop"]]
  captured <- newIORef Nothing
  let hook payload _ = writeIORef captured (Just payload) >> pure Nothing
      options =
        adjustOptions
          simpleStreamOptions
            { streamBase = defaultRequestOptions {prApiKey = Just "fake-key", prFetch = Just fetch, prOnPayload = Just hook}
            , streamExtra = adjustExtra (streamExtra simpleStreamOptions)
            }
  _ <- streamMistralSimple model (userContext "Hello") options >>= streamResult
  readIORef captured >>= maybe (assertFailure "钩子没有被调用") pure

reasoningTests :: TestTree
reasoningTests =
  testGroup
    "推理模式的选择"
    $ [ testCase "没有思考等级映射的推理模型（Magistral）用 prompt_mode" do
          payload <- capturePayload (mistralModel "magistral-medium-latest" True Nothing) (\e -> e {seReasoning = Just TLMedium}) id
          field "promptMode" payload @?= Just "reasoning"
          field "reasoningEffort" payload @?= Nothing
      , testCase "Magistral 关闭思考时不发推理控制" do
          payload <- capturePayload (mistralModel "magistral-medium-latest" True Nothing) id id
          field "promptMode" payload @?= Nothing
          field "reasoningEffort" payload @?= Nothing
      ]
      ++ concat
        [ [ testCase (T.unpack modelId <> "：开启思考时用 reasoning_effort") do
              payload <- capturePayload (mistralModel modelId True (Just levels)) (\e -> e {seReasoning = Just TLHigh}) id
              field "reasoningEffort" payload @?= Just "high"
              field "promptMode" payload @?= Nothing
          , testCase (T.unpack modelId <> "：不支持的等级钳制到支持的努力等级") do
              payload <- capturePayload (mistralModel modelId True (Just levels)) (\e -> e {seReasoning = Just TLLow}) id
              field "reasoningEffort" payload @?= Just "high"
          , testCase (T.unpack modelId <> "：关闭思考时发 reasoning_effort none") do
              payload <- capturePayload (mistralModel modelId True (Just levels)) id id
              field "reasoningEffort" payload @?= Just "none"
              field "promptMode" payload @?= Nothing
          ]
        | (modelId, levels) <- [("mistral-small-2603", noneHighLevels), ("mistral-medium-latest", noneHighLevels), ("zai-glm-5-2", glm52Levels)]
        ]
      ++ [ testCase "GLM-5.2 发送 max（#9678）" do
            payload <- capturePayload (mistralModel "zai-glm-5-2" True (Just glm52Levels)) (\e -> e {seReasoning = Just TLMax}) id
            field "reasoningEffort" payload @?= Just "max"
         ]
      ++ [ testCase ("zai-glm-5-3 发送 reasoning_effort " <> T.unpack (thinkingLevelText level)) do
            payload <- capturePayload (mistralModel "zai-glm-5-3" True (Just glm53Levels)) (\e -> e {seReasoning = Just level}) id
            field "reasoningEffort" payload @?= Just (A.String (thinkingLevelText level))
            field "promptMode" payload @?= Nothing
         | level <- [TLLow, TLHigh, TLMax]
         ]
      ++ [ testCase "zai-glm-5-3 把 medium 映射到 high" do
            payload <- capturePayload (mistralModel "zai-glm-5-3" True (Just glm53Levels)) (\e -> e {seReasoning = Just TLMedium}) id
            field "reasoningEffort" payload @?= Just "high"
         , testCase "不支持推理的模型不发推理控制（#8700）" do
            payload <- capturePayload (mistralModel "mistral-medium-2505" False Nothing) (\e -> e {seReasoning = Just TLMedium}) id
            field "reasoningEffort" payload @?= Nothing
            field "promptMode" payload @?= Nothing
         , testCase "会话 id 用作提示缓存键" do
            payload <- capturePayload (mistralModel "mistral-large-latest" False Nothing) id (\o -> o {streamSessionId = Just "session-123"})
            field "promptCacheKey" payload @?= Just "session-123"
         , testCase "缓存保留为 none 时不发提示缓存键" do
            payload <- capturePayload (mistralModel "mistral-large-latest" False Nothing) id (\o -> o {streamSessionId = Just "session-123", streamCacheRetention = Just CacheNone})
            field "promptCacheKey" payload @?= Nothing
         , testCase "统一接口的工具选择与 maxTokens 换算" do
            payload <- capturePayload (mistralModel "mistral-large-latest" False Nothing) (\e -> e {seToolChoice = Just ToolChoiceNone}) id
            field "toolChoice" payload @?= Just "none"
            field "maxTokens" payload @?= Just (A.Number 16384)
         ]

stopReasonTests :: TestTree
stopReasonTests =
  testGroup
    "原始停止原因"
    [ testCase "正常停止时保留原始的 finish_reason" do
        (message, _) <- runOnce (mistralModel "mistral-medium-latest" True Nothing) (userContext "hello") (withFetch "test") (sseResponse [terminalEvent "stop"])
        amStopReason message @?= StopStop
        amRawStopReason message @?= Just "stop"
        amErrorMessage message @?= Nothing
    , testCase "提供商以 error 停止时保留原始原因，且可重试（#10487）" do
        (message, _) <- runOnce (mistralModel "mistral-medium-latest" True Nothing) (userContext "hello") (withFetch "test") (sseResponse [terminalEvent "error"])
        amStopReason message @?= StopError
        amRawStopReason message @?= Just "error"
        amErrorMessage message @?= Just "Provider stopped with: error"
        isRetryableAssistantError message @?= True
    , testCase "未知的 finish_reason 算作提供商错误且不可重试" do
        (message, _) <- runOnce (mistralModel "mistral-medium-latest" True Nothing) (userContext "hello") (withFetch "test") (sseResponse [terminalEvent "unmapped_error"])
        amStopReason message @?= StopError
        amRawStopReason message @?= Just "unmapped_error"
        amErrorMessage message @?= Just "Provider stopped with: unmapped_error"
        isRetryableAssistantError message @?= False
    , testCase "length 与 model_length 都映射为 length" do
        forM_ ["length", "model_length"] $ \reason -> do
          (message, _) <- runOnce largeModel (userContext "hello") (withFetch "test") (sseResponse [terminalEvent reason])
          amStopReason message @?= StopLength
    , testCase "流在 finish_reason 之前结束算出错" do
        (message, _) <- runOnce largeModel (userContext "hello") (withFetch "test") (sseResponse [deltaEvent Nothing (A.object [("content", "hi")])])
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Mistral stream ended without a finish reason"
    ]

lookupTool :: Tool
lookupTool =
  Tool
    { toolName = "lookup"
    , toolDescription = "Look something up"
    , toolParameters = KeyMap.fromList [("type", "object"), ("properties", A.object [("query", A.object [("type", "string")])]), ("required", A.toJSON ["query" :: Text])]
    , toolConstrainedSampling = Nothing
    }

transportTests :: TestTree
transportTests =
  testGroup
    "HTTP 传输"
    [ testCase "SDK 形式的请求体经钩子后改写成 Mistral 的线格式" do
        let context =
              normalizeContext
                Context
                  { contextSystemPrompt = Just "Be precise"
                  , contextMessages = [MUser (UserMessage (UserBlocks [UText (TextContent "describe" Nothing), UImage (ImageContent "aGVsbG8=" "image/png")]) 1)]
                  , contextTools = [lookupTool]
                  }
        captured <- newIORef Nothing
        responded <- newIORef Nothing
        let hook payload _ = do
              writeIORef captured (Just payload)
              pure $ case payload of
                A.Object object ->
                  Just . A.Object $
                    KeyMap.union
                      ( KeyMap.fromList
                          [ ("topP", A.Number 0.9)
                          , ("randomSeed", A.Number 42)
                          , ( "responseFormat"
                            , A.object
                                [ ("type", "json_schema")
                                , ("jsonSchema", A.object [("name", "result"), ("schemaDefinition", A.object [("type", "object"), ("properties", A.object [("maxTokens", A.object [("type", "number")])])])])
                                ]
                            )
                          , ("presencePenalty", A.Number 0.1)
                          , ("frequencyPenalty", A.Number 0.2)
                          , ("parallelToolCalls", A.Bool True)
                          , ("safePrompt", A.Bool True)
                          ]
                      )
                      object
                other -> Just other
            mkOptions fetch =
              let base = withFetch "secret" fetch
               in base
                    { streamBase =
                        (streamBase base)
                          { prHeaders = Just (ProviderHeaders [("x-custom", Just "value")])
                          , prOnPayload = Just hook
                          , prOnResponse = Just (\response _ -> writeIORef responded (Just response))
                          }
                    , streamMaxTokens = Just 123
                    , streamSessionId = Just "session-1"
                    , streamExtra = MistralExtra (Just (MistralFunction "lookup")) (Just MistralPromptReasoning) (Just MistralEffortHigh)
                    }
        (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream"), ("x-request-id", "request-1")] [sseResponse [terminalEvent "stop"]]
        message <- streamMistral largeModel context (mkOptions fetch) >>= streamResult
        amStopReason message @?= StopStop
        [request] <- readIORef recorded
        recordedUrl request @?= "https://api.mistral.ai/v1/chat/completions"
        header "authorization" request @?= Just "Bearer secret"
        header "accept" request @?= Just "text/event-stream"
        header "x-affinity" request @?= Just "session-1"
        header "x-custom" request @?= Just "value"
        header "user-agent" request @?= Just (formatUserAgent Nothing)
        Just payload <- readIORef captured
        field "maxTokens" payload @?= Just (A.Number 123)
        field "promptMode" payload @?= Just "reasoning"
        field "promptCacheKey" payload @?= Just "session-1"
        readIORef responded >>= (@?= Just (ProviderResponse 200 [("content-type", "text/event-stream"), ("x-request-id", "request-1")]))
        let wire = recordedBody request
        field "max_tokens" wire @?= Just (A.Number 123)
        field "prompt_mode" wire @?= Just "reasoning"
        field "reasoning_effort" wire @?= Just "high"
        field "tool_choice" wire @?= Just (A.object [("type", "function"), ("function", A.object [("name", "lookup")])])
        field "prompt_cache_key" wire @?= Just "session-1"
        field "top_p" wire @?= Just (A.Number 0.9)
        field "random_seed" wire @?= Just (A.Number 42)
        field "presence_penalty" wire @?= Just (A.Number 0.1)
        field "frequency_penalty" wire @?= Just (A.Number 0.2)
        field "parallel_tool_calls" wire @?= Just (A.Bool True)
        field "safe_prompt" wire @?= Just (A.Bool True)
        field "response_format" wire
          @?= Just
            ( A.object
                [ ("type", "json_schema")
                , ("json_schema", A.object [("name", "result"), ("schema", A.object [("type", "object"), ("properties", A.object [("maxTokens", A.object [("type", "number")])])])])
                ]
            )
        forM_ ["maxTokens", "promptMode", "promptCacheKey"] $ \name -> field name wire @?= Nothing
        field "messages" wire
          @?= Just
            ( A.toJSON
                [ A.object [("role", "system"), ("content", "Be precise")]
                , A.object [("role", "user"), ("content", A.toJSON [A.object [("type", "text"), ("text", "describe")], A.object [("type", "image_url"), ("image_url", "data:image/png;base64,aGVsbG8=")]])]
                ]
            )
        field "tools" wire
          @?= Just (A.toJSON [A.object [("type", "function"), ("function", A.object [("name", "lookup"), ("description", "Look something up"), ("parameters", A.Object (toolParameters lookupTool)), ("strict", A.Bool False)])]])
    , testCase "回放助手的思考、工具调用与工具结果" do
        let assistant =
              (pendingAssistantMessage "mistral-conversations" "mistral" "mistral-large-latest" 1)
                { amContent = [AThinking (ThinkingContent "reason" Nothing False), AText (TextContent "answer" Nothing), AToolCall (ToolCall "abc123456" "lookup" (KeyMap.fromList [("query", "pi")]) Nothing Nothing Nothing)]
                , amStopReason = StopToolUse
                }
            result = ToolResultMessage "abc123456" "lookup" [UText (TextContent "found" Nothing), UImage (ImageContent "aGVsbG8=" "image/png")] Nothing Nothing Nothing False 2 Nothing
            context = normalizeContext Context {contextSystemPrompt = Nothing, contextMessages = [MAssistant assistant, MToolResult result], contextTools = []}
        (message, request) <- runOnce largeModel context (withFetch "test") (sseResponse [terminalEvent "stop"])
        amStopReason message @?= StopStop
        field "messages" (recordedBody request)
          @?= Just
            ( A.toJSON
                [ A.object
                    [ ("role", "assistant")
                    , ("prefix", A.Bool False)
                    , ("content", A.toJSON [thinkingChunk "reason", textChunk "answer"])
                    , ("tool_calls", A.toJSON [A.object [("id", "abc123456"), ("type", "function"), ("function", A.object [("name", "lookup"), ("arguments", "{\"query\":\"pi\"}")]), ("index", A.Number 0)]])
                    ]
                , A.object
                    [ ("role", "tool")
                    , ("tool_call_id", "abc123456")
                    , ("name", "lookup")
                    , ("content", A.toJSON [textChunk "found", A.object [("type", "image_url"), ("image_url", "data:image/png;base64,aGVsbG8=")]])
                    ]
                ]
            )
    , testCase "解析原生的思考、文本、分段的工具调用与缓存命中的用量" do
        let events =
              [ deltaEvent Nothing (A.object [("content", A.toJSON [thinkingChunk "reason"])])
              , deltaEvent Nothing (A.object [("content", A.toJSON [textChunk "answer"])])
              , deltaEvent Nothing (A.object [("tool_calls", A.toJSON [toolCallDelta (Just "abc123456") "lookup" "{\"query\":"])])
              , case deltaEvent (Just "tool_calls") (A.object [("tool_calls", A.toJSON [toolCallDelta Nothing "" "\"pi\"}"])]) of
                  A.Object object -> A.Object (KeyMap.insert "usage" (A.object [("prompt_tokens", A.Number 10), ("completion_tokens", A.Number 4), ("total_tokens", A.Number 14), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 3)])]) object)
                  other -> other
              ]
        (message, _) <- runOnce largeModel (userContext "hello") (withFetch "test") (sseResponse events)
        amStopReason message @?= StopToolUse
        amRawStopReason message @?= Just "tool_calls"
        amResponseId message @?= Just "response-1"
        amContent message
          @?= [ AThinking (ThinkingContent "reason" Nothing False)
              , AText (TextContent "answer" Nothing)
              , AToolCall (ToolCall "abc123456" "lookup" (KeyMap.fromList [("query", "pi")]) Nothing Nothing Nothing)
              ]
        let usage = amUsage message
        (usageInput usage, usageOutput usage, usageCacheRead usage, usageCacheWrite usage, usageTotalTokens usage) @?= (7, 4, 3, 0, 14)
        assertBool "成本按模型价格计算" (abs (costTotal (usageCost usage) - 15 / 1_000_000) < 1e-12)
    , testCase "忽略空的内容增量（#9674）" do
        let deltas =
              [ A.object [("content", "")]
              , A.object [("content", A.toJSON [thinkingChunk "first part,"])]
              , A.object [("content", "")]
              , A.object [("content", A.toJSON [textChunk ""])]
              , A.object [("content", A.toJSON [thinkingChunk " second part.", textChunk "Reading."])]
              , A.object [("content", ""), ("tool_calls", A.toJSON [toolCallDelta (Just "abc123456") "read" ""])]
              , A.object [("content", ""), ("tool_calls", A.toJSON [toolCallDelta Nothing "" "{\"path\":"])]
              , A.object [("content", ""), ("tool_calls", A.toJSON [toolCallDelta Nothing "" "\"a.txt\"}"])]
              , A.object [("content", "")]
              ]
            events = [deltaEvent (if i == length deltas then Just "tool_calls" else Nothing) delta | (i, delta) <- zip [1 :: Int ..] deltas]
        (message, _) <- runOnce (mistralModel "zai-glm-5-3" True (Just glm53Levels)) (userContext "hello") (withFetch "test") (sseResponse events)
        amContent message
          @?= [ AThinking (ThinkingContent "first part, second part." Nothing False)
              , AText (TextContent "Reading." Nothing)
              , AToolCall (ToolCall "abc123456" "read" (KeyMap.fromList [("path", "a.txt")]) Nothing Nothing Nothing)
              ]
    , testCase "事件顺序：块按开闭配对，工具调用在流结束时才结束" do
        let events =
              [ deltaEvent Nothing (A.object [("content", A.toJSON [thinkingChunk "t"])])
              , deltaEvent Nothing (A.object [("content", "x")])
              , deltaEvent (Just "tool_calls") (A.object [("tool_calls", A.toJSON [toolCallDelta (Just "abc123456") "read" "{}"])])
              ]
        (fetch, _) <- fakeFetch 200 [] [sseResponse events]
        open <- streamMistral largeModel (userContext "hello") (withFetch "test" fetch) >>= expectStarted
        (blocks, outcome) <- readAll open
        blockKinds blocks @?= ["thinking_start", "thinking_delta", "thinking_end", "text_start", "text_delta", "text_end", "toolcall_start", "toolcall_delta", "toolcall_end"]
        case outcome of
          StreamDone DoneToolUse _ -> pure ()
          _ -> assertFailure "期望以 toolUse 结束"
    , testCase "每个解析出的 SSE 事件在归一化之前交给观察者" do
        let events =
              [ A.object [("id", "response-1"), ("provider_metadata", A.object [("request", "test")]), ("choices", A.toJSON [A.object [("index", A.Number 0), ("finish_reason", A.Null), ("delta", A.object [("content", "hello")])]])]
              , A.object [("id", "response-1"), ("choices", A.toJSON [A.object [("index", A.Number 0), ("finish_reason", "stop"), ("delta", A.object [])]]), ("usage", A.object [("prompt_tokens", A.Number 1), ("completion_tokens", A.Number 1), ("total_tokens", A.Number 2)])]
              ]
        received <- newIORef []
        let mkOptions fetch = (withFetch "test" fetch) {streamOnProviderStreamEvent = Just (\event model -> modifyIORef' received (++ [(event, modelInfoId model)]))}
        (message, _) <- runOnce largeModel (userContext "hello") mkOptions (sseResponse events)
        readIORef received >>= (@?= [(event, "mistral-large-latest") | event <- events])
        amStopReason message @?= StopStop
        amContent message @?= [AText (TextContent "hello" Nothing)]
    , testCase "SSE 与 UTF-8 序列跨传输块拆分时也能解析" do
        let event = A.object [("id", "response-bytewise"), ("model", "mistral-large-latest"), ("choices", A.toJSON [A.object [("index", A.Number 0), ("finish_reason", "stop"), ("delta", A.object [("content", "héllo 🌍")])]]), ("usage", A.object [("prompt_tokens", A.Number 1), ("completion_tokens", A.Number 2), ("total_tokens", A.Number 3)])]
            bytes = BL.toStrict ("data: " <> A.encode event <> "\r\n\r\ndata: [DONE]\r\n\r\n")
        (fetch, _) <- fakeFetch 200 [] (map B.singleton (B.unpack bytes))
        message <- streamMistral largeModel (userContext "hello") (withFetch "test" fetch) >>= streamResult
        amStopReason message @?= StopStop
        amContent message @?= [AText (TextContent "héllo 🌍" Nothing)]
    , testCase "请求头覆盖不区分大小写，可以显式抑制亲和键" do
        let model = case largeModel of
              KnownModel witness compat fields -> KnownModel witness compat fields {mfHeaders = [("Authorization", "Bearer model-key"), ("X-Affinity", "model-affinity")]}
              other -> other
            mkOptions fetch =
              let base = withFetch "request-key" fetch
               in base
                    { streamSessionId = Just "automatic-affinity"
                    , streamBase = (streamBase base) {prHeaders = Just (ProviderHeaders [("authorization", Nothing), ("x-affinity", Nothing), ("User-Agent", Just "custom-agent")])}
                    }
        (_, request) <- runOnce model (userContext "hello") mkOptions (sseResponse [terminalEvent "stop"])
        header "authorization" request @?= Nothing
        header "x-affinity" request @?= Nothing
        header "user-agent" request @?= Just "custom-agent"
    , testCase "等待 SSE 块时可以取消" do
        controller <- newAbortController
        let fetch = Fetch $ \request ->
              pure
                HttpResponse
                  { responseStatusCode = 200
                  , responseStatusText = "OK"
                  , responseHeaderList = [("content-type", "text/event-stream")]
                  , responseReadChunk = waitAborted (requestSignal request) >> pure B.empty
                  , responseClose = pure ()
                  }
            base = withFetch "test" fetch
        stream' <- streamMistral largeModel (userContext "hello") base {streamBase = (streamBase base) {prSignal = Just (controllerSignal controller)}}
        threadDelay 20_000
        abort (controllerSignal controller)
        message <- streamResult stream'
        amStopReason message @?= StopAborted
    , testCase "请求超时只作用于等待响应头" do
        let fetch = Fetch $ \request -> waitAborted (requestSignal request) >> assertFailure "不可达"
            base = withFetch "test" fetch
        message <- streamMistral largeModel (userContext "hello") base {streamBase = (streamBase base) {prTimeoutMs = Just 5}} >>= streamResult
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Mistral response headers timed out after 5ms"
    , testCase "持续时间超过请求超时的活跃流不会被中断（#10609）" do
        let thinkingEvent = A.object [("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object [("content", A.toJSON [thinkingChunk "x"])])]])]
            chunks =
              replicate 5 ("data: " <> BL.toStrict (A.encode thinkingEvent) <> "\n\n")
                ++ ["data: " <> BL.toStrict (A.encode (terminalEvent "stop")) <> "\n\ndata: [DONE]\n\n"]
        let fetch = Fetch $ \_ -> do
              remaining <- newIORef chunks
              pure
                HttpResponse
                  { responseStatusCode = 200
                  , responseStatusText = "OK"
                  , responseHeaderList = []
                  , responseReadChunk = do
                      threadDelay 10_000
                      atomicModifyIORef' remaining $ \case
                        [] -> ([], B.empty)
                        (chunk : rest) -> (rest, chunk)
                  , responseClose = pure ()
                  }
            base = withFetch "test" fetch
        message <- streamMistral largeModel (userContext "hello") base {streamBase = (streamBase base) {prTimeoutMs = Just 20}} >>= streamResult
        amStopReason message @?= StopStop
        amContent message @?= [AThinking (ThinkingContent "xxxxx" Nothing False)]
    , testCase "错误消息保留 HTTP 状态与响应体" do
        (fetch, _) <- fakeFetch 403 [] ["{\"message\":\"blocked by gateway\"}"]
        message <- streamMistral largeModel (userContext "hello") (withFetch "test" fetch) >>= streamResult
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Mistral API error (403): {\"message\":\"blocked by gateway\"}"
    , testCase "响应体为空时用状态短语" do
        (fetch, _) <- fakeFetch 503 [] []
        message <- streamMistral largeModel (userContext "hello") (withFetch "test" fetch) >>= streamResult
        amErrorMessage message @?= Just "Mistral API error (503): Bad Request"
        isRetryableAssistantError message @?= True
    , testCase "没有密钥时以上游的消息失败，不发请求" do
        (fetch, recorded) <- fakeFetch 200 [] []
        let base = withFetch "" fetch
        message <- streamMistral largeModel (userContext "hello") base >>= streamResult
        amErrorMessage message @?= Just "No API key for provider: mistral"
        readIORef recorded >>= (@?= 0) . length
    , testCase "基础网址的末尾斜杠与查询串不影响端点" do
        mistralChatUrl "https://api.mistral.ai" @?= "https://api.mistral.ai/v1/chat/completions"
        mistralChatUrl "https://proxy.test/mistral//?x=1" @?= "https://proxy.test/mistral/v1/chat/completions"
    ]

toolSchemaTests :: TestTree
toolSchemaTests =
  testGroup
    "工具 schema"
    [ testCase "模型开启严格模式时，要求严格采样的工具以严格形式发送" do
        let model = case mistralModel "mistral-medium-latest" True (Just noneHighLevels) of
              KnownModel witness _ fields -> KnownModel witness (Just (MistralConversationsCompat Nothing (Just True))) fields
              other -> other
            tool = Tool "inspect_schema" "Inspect the schema" nestedParameters (Just (JsonSchemaStrict StrictRequire))
        wire <- toolsOf model tool
        case wire of
          [function] -> do
            field "strict" function @?= Just (A.Bool True)
            (field "parameters" function >>= field "properties" >>= field "nested" >>= field "additionalProperties") @?= Just (A.Bool False)
          other -> assertFailure ("意外的工具：" <> show other)
    , testCase "模型没有开启严格模式时不发严格工具（#12148）" do
        let tool = Tool "read" "Read a file" readParameters (Just (JsonSchemaStrict StrictPrefer))
        wire <- toolsOf (mistralModel "mistral-large-4" True Nothing) tool
        case wire of
          [function] -> do
            field "strict" function @?= Just (A.Bool False)
            (field "parameters" function >>= field "required") @?= Just (A.toJSON ["path" :: Text])
          other -> assertFailure ("意外的工具：" <> show other)
    , testCase "要求严格采样而模型不支持时以上游的消息失败" do
        let tool = Tool "read" "Read a file" readParameters (Just (JsonSchemaStrict StrictRequire))
            context = normalizeContext Context {contextSystemPrompt = Nothing, contextMessages = [MUser (UserMessage (UserText "Hi") 1)], contextTools = [tool]}
        (fetch, recorded) <- fakeFetch 200 [] []
        message <- streamMistral (mistralModel "mistral-large-4" True Nothing) context (withFetch "test" fetch) >>= streamResult
        amErrorMessage message @?= Just "Tool \"read\" requires JSON-schema constrained sampling, but strict tools are unsupported."
        readIORef recorded >>= (@?= 0) . length
    ]
  where
    nestedParameters =
      KeyMap.fromList
        [ ("type", "object")
        , ("properties", A.object [("nested", A.object [("type", "object"), ("properties", A.object [("value", A.object [("type", "string")])]), ("required", A.toJSON ["value" :: Text])])])
        , ("required", A.toJSON ["nested" :: Text])
        ]
    readParameters =
      KeyMap.fromList
        [ ("type", "object")
        , ("properties", A.object [("path", A.object [("type", "string")]), ("limit", A.object [("type", "number")])])
        , ("required", A.toJSON ["path" :: Text])
        ]
    toolsOf model tool = do
      let context = normalizeContext Context {contextSystemPrompt = Nothing, contextMessages = [MUser (UserMessage (UserText "Hi") 1)], contextTools = [tool]}
      (_, request) <- runOnce model context (withFetch "fake-key") (sseResponse [terminalEvent "stop"])
      case field "tools" (recordedBody request) of
        Just (A.Array tools) -> pure [function | Just function <- map (field "function") (foldr (:) [] tools)]
        other -> assertFailure ("没有工具：" <> show other)

toolCallIdTests :: TestTree
toolCallIdTests =
  testGroup
    "工具调用 id"
    [ testCase "shortHash 与上游逐位一致" do
        map shortHash ["", "hello", "héllo 🌍", "call_abc-123|xyz"] @?= ["k4n83c7h0j2b", "1h6qa0qrowduu", "ih6tp613o7wt8", "sgnq60ln8fyi"]
    , testCase "派生的 id：恰好 9 位字母数字时直接用，否则取哈希前缀" do
        [(deriveMistralToolCallId callId 0, deriveMistralToolCallId callId 1) | callId <- ["call_abc-123|xyz", "toolcall:0", "ab-c12-3456", "工具"]]
          @?= [("l3ctd61y7", "sf02ol1cl"), ("toolcall0", "1t6qern11"), ("abc123456", "1chtyhv15"), ("mqxt1mu0c", "1nbhjtiiy")]
    , testCase "其他模型的工具调用 id 被改写，工具结果随之改写，冲突时换下一个候选" do
        let foreign' calls =
              (pendingAssistantMessage "openai-completions" "openai" "gpt-x" 1)
                {amContent = [AToolCall (ToolCall callId "lookup" mempty Nothing Nothing Nothing) | callId <- calls], amStopReason = StopToolUse}
            result callId = MToolResult (ToolResultMessage callId "lookup" [UText (TextContent "ok" Nothing)] Nothing Nothing Nothing False 2 Nothing)
            -- "ab-c12-3456" 与 "abc123456" 都派生出 abc123456，后者只能用第二个候选。
            context =
              normalizeContext
                Context
                  { contextSystemPrompt = Nothing
                  , contextMessages = [MAssistant (foreign' ["call_abc-123|xyz", "ab-c12-3456", "abc123456"]), result "call_abc-123|xyz", result "ab-c12-3456", result "abc123456"]
                  , contextTools = []
                  }
        (_, request) <- runOnce largeModel context (withFetch "test") (sseResponse [terminalEvent "stop"])
        case field "messages" (recordedBody request) of
          Just (A.Array messages) -> do
            let list = foldr (:) [] messages
                callIds = case list of
                  (assistant : _) -> case field "tool_calls" assistant of
                    Just (A.Array calls) -> [i | Just (A.String i) <- map (field "id") (foldr (:) [] calls)]
                    _ -> []
                  [] -> []
                resultIds = [i | Just (A.String i) <- map (field "tool_call_id") list]
            callIds @?= ["l3ctd61y7", "abc123456", deriveMistralToolCallId "abc123456" 1]
            resultIds @?= callIds
          other -> assertFailure ("没有消息：" <> show other)
    , testCase "流里缺少 id 的工具调用按 index 派生 id" do
        let call = A.object [("index", A.Number 2), ("id", "null"), ("function", A.object [("name", "read"), ("arguments", A.object [("path", "a")])])]
        (message, _) <- runOnce largeModel (userContext "hello") (withFetch "test") (sseResponse [deltaEvent (Just "tool_calls") (A.object [("tool_calls", A.toJSON [call])])])
        amContent message @?= [AToolCall (ToolCall "toolcall2" "read" (KeyMap.fromList [("path", "a")]) Nothing Nothing Nothing)]
    ]

systemMessageTests :: TestTree
systemMessageTests =
  testGroup
    "对话中途的系统消息"
    [ testCase "默认折叠：只保留开头的当前系统提示" do
        request <- requestWith Nothing
        roles request @?= ["system", "user", "user"]
    , testCase "模型声明支持时原样发送，后面的系统消息渲染成更新说明" do
        request <- requestWith (Just True)
        roles request @?= ["system", "user", "system", "user"]
        case field "messages" (recordedBody request) of
          Just (A.Array messages) -> case drop 2 (foldr (:) [] messages) of
            (update : _) -> field "content" update @?= Just "Updated system prompt section \"rules\":\n\nbe terse"
            [] -> assertFailure "消息太少"
          other -> assertFailure ("没有消息：" <> show other)
    ]
  where
    requestWith supports = do
      let model = case largeModel of
            KnownModel witness _ fields -> KnownModel witness (Just (MistralConversationsCompat supports Nothing)) fields
            other -> other
          update = SystemMessage (SystemText "") [("rules", Just "be terse")] [] [] 3
          context =
            normalizeContext
              Context
                { contextSystemPrompt = Just "Be precise"
                , contextMessages = [MUser (UserMessage (UserText "one") 1), MSystem update, MUser (UserMessage (UserText "two") 4)]
                , contextTools = []
                }
      snd <$> runOnce model context (withFetch "test") (sseResponse [terminalEvent "stop"])
    roles request = case field "messages" (recordedBody request) of
      Just (A.Array messages) -> [role | Just (A.String role) <- map (field "role") (foldr (:) [] messages)]
      _ -> []

tests :: TestTree
tests =
  testGroup
    "Mistral Conversations"
    [transportTests, stopReasonTests, reasoningTests, toolSchemaTests, toolCallIdTests, systemMessageTests]
