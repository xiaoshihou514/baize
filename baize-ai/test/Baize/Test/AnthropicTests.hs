{-# LANGUAGE DataKinds #-}

-- Anthropic Messages 适配器的测试，移植自上游 test/anthropic-* 中不访问网络的用例：思考的开关与
-- 自适应思考、温度、OAuth 的工具名、严格工具、beta 特性、缓存标记、消息转换与 SSE 解析。
module Baize.Test.AnthropicTests (tests) where

import Baize.Api (ApiKind (AnthropicMessages), ApiWitness (..))
import Baize.Api.Anthropic.Request
import Baize.Api.AnthropicMessages
import Baize.Compat (AnthropicAllowedFallbackModel (..), AnthropicMessagesCompat (..), emptyAnthropicMessagesCompat)
import Baize.EventStream (streamResult)
import Baize.Fetch (Fetch)
import Baize.Json (JsonObject, jsonLookup, objectFromList)
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..), ThinkingLevel (..), zeroCost)
import Baize.Options
import Baize.Test.Support
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

-- 模型与输入

claudeModelWith :: (ModelFields -> ModelFields) -> Text -> Maybe AnthropicMessagesCompat -> Model 'AnthropicMessages
claudeModelWith adjust modelId compat =
  KnownModel
    WAnthropicMessages
    compat
    (adjust (testFields "anthropic" modelId) {mfBaseUrl = "https://api.anthropic.com", mfMaxTokens = 32000})

claudeModel :: Text -> Maybe AnthropicMessagesCompat -> Model 'AnthropicMessages
claudeModel = claudeModelWith id

withCompat :: (AnthropicMessagesCompat -> AnthropicMessagesCompat) -> Maybe AnthropicMessagesCompat
withCompat adjust = Just (adjust emptyAnthropicMessagesCompat)

emptyExtra :: AnthropicExtra
emptyExtra = emptyApiExtra WAnthropicMessages

-- 带系统提示与工具的一轮用户对话。
conversation :: [Tool] -> [Message]
conversation tools =
  transcriptMessages $
    normalizeContext
      Context
        { contextSystemPrompt = Just "You are helpful."
        , contextMessages = [MUser (UserMessage (UserText "hi") 1)]
        , contextTools = tools
        }

inputWith :: Model 'AnthropicMessages -> [Message] -> ApiStreamOptions 'AnthropicMessages -> BuildInput
inputWith model messages options =
  BuildInput
    { biModel = model
    , biCompat = anthropicCompat model
    , biMessages = messages
    , biOAuth = False
    , biOptions = options
    , biCacheControl = Nothing
    , biDisablePreferredStrict = False
    , biMessageThreads = False
    , biTimestamp = 0
    }

input :: Model 'AnthropicMessages -> [Message] -> AnthropicExtra -> BuildInput
input model messages extra = inputWith model messages (streamOptions extra)

build :: BuildInput -> IO JsonObject
build buildInput = either (assertFailure . T.unpack) (pure . bpParams) (buildParams buildInput)

-- 请求体的读取

at :: [Text] -> A.Value -> Maybe A.Value
at [] value = Just value
at (key : rest) (A.Object object) = jsonLookup key object >>= at rest
at _ _ = Nothing

field :: [Text] -> JsonObject -> Maybe A.Value
field path object = at path (A.Object object)

array :: Maybe A.Value -> [A.Value]
array (Just (A.Array values)) = toList values
array _ = []

betas :: JsonObject -> [Text]
betas params = [beta | A.String beta <- array (field ["betas"] params)]

toolNames :: JsonObject -> [Text]
toolNames params = [name | A.Object tool <- array (field ["tools"] params), Just (A.String name) <- [jsonLookup "name" tool]]

firstTool :: JsonObject -> JsonObject
firstTool params = case array (field ["tools"] params) of
  A.Object tool : _ -> tool
  _ -> mempty

pathTool :: Text -> Tool
pathTool name =
  Tool
    name
    ("The " <> name <> " tool")
    (objectFromList [("type", "object"), ("properties", A.object [("path", A.object [("type", "string")])]), ("required", A.toJSON ["path" :: Text])])
    Nothing

withSampling :: Strictness -> Tool -> Tool
withSampling strictness tool = tool {toolConstrainedSampling = Just (JsonSchemaStrict strictness)}

-- SSE

anthropicSse :: [(Text, A.Value)] -> B.ByteString
anthropicSse events = B.concat ["event: " <> TE.encodeUtf8 name <> "\ndata: " <> BL.toStrict (A.encode value) <> "\n\n" | (name, value) <- events]

event :: Text -> [(A.Key, A.Value)] -> (Text, A.Value)
event name fields = (name, A.object (("type", A.String name) : fields))

messageStart :: (Text, A.Value)
messageStart =
  event "message_start" [("message", A.object [("id", "msg_1"), ("model", "claude-test"), ("usage", A.object [("input_tokens", A.Number 10), ("output_tokens", A.Number 1)])])]

messageDelta :: Text -> [(A.Key, A.Value)] -> (Text, A.Value)
messageDelta reason details =
  event "message_delta" [("delta", A.object (("stop_reason", A.String reason) : details)), ("usage", A.object [("output_tokens", A.Number 5)])]

streamingModel :: Model 'AnthropicMessages
streamingModel = claudeModelWith (\fields -> fields {mfBaseUrl = "https://anthropic.test"}) "claude-test" Nothing

withFetch :: Fetch -> ApiStreamOptions 'AnthropicMessages
withFetch fetch = (streamOptions emptyExtra) {streamBase = defaultRequestOptions {prApiKey = Just "sk-ant-api03-test", prFetch = Just fetch}}

runStream :: [(Text, A.Value)] -> IO (AssistantMessage, [RecordedRequest])
runStream events = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] [anthropicSse events]
  message <- streamAnthropicMessages streamingModel (normalizeContext (Context Nothing [MUser (UserMessage (UserText "hi") 1)] [])) (withFetch fetch) >>= streamResult
  requests <- readIORef recorded
  pure (message, requests)

tests :: TestTree
tests =
  testGroup
    "Anthropic Messages"
    [ thinkingTests
    , temperatureTests
    , oauthTests
    , strictToolTests
    , betaAndCacheTests
    , conversionTests
    , streamTests
    ]

thinkingTests :: TestTree
thinkingTests =
  testGroup
    "思考"
    [ testCase "预算思考的模型关闭思考时发送 thinking.type=disabled" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) emptyExtra {aeThinkingEnabled = Just False})
        field ["thinking", "type"] params @?= Just "disabled"
        field ["output_config"] params @?= Nothing
    , testCase "自适应思考的模型关闭思考时同样发送 disabled" do
        let model = claudeModel "claude-opus-4-8" (withCompat (\c -> c {anForceAdaptiveThinking = Just True}))
        params <- build (input model (conversation []) emptyExtra {aeThinkingEnabled = Just False})
        field ["thinking", "type"] params @?= Just "disabled"
    , testCase "不支持 off 的模型关闭思考时不发 thinking" do
        let model = claudeModelWith (\fields -> fields {mfThinkingLevelMap = Just (Map.fromList [(MTLOff, Nothing)])}) "claude-fable-5" Nothing
        params <- build (input model (conversation []) emptyExtra {aeThinkingEnabled = Just False})
        field ["thinking"] params @?= Nothing
    , testCase "预算思考：type=enabled、给定的预算、summarized，并带交错思考 beta" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) emptyExtra {aeThinkingEnabled = Just True, aeThinkingBudgetTokens = Just 2048})
        field ["thinking", "type"] params @?= Just "enabled"
        field ["thinking", "budget_tokens"] params @?= Just (A.Number 2048)
        field ["thinking", "display"] params @?= Just "summarized"
        assertBool "交错思考 beta" ("interleaved-thinking-2025-05-14" `elem` betas params)
    , testCase "预算为 0 时退回 1024" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) emptyExtra {aeThinkingEnabled = Just True, aeThinkingBudgetTokens = Just 0})
        field ["thinking", "budget_tokens"] params @?= Just (A.Number 1024)
    , testCase "关闭交错思考时不带它的 beta" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) emptyExtra {aeThinkingEnabled = Just True, aeInterleavedThinking = Just False})
        assertBool "没有交错思考 beta" ("interleaved-thinking-2025-05-14" `notElem` betas params)
    , testCase "强制自适应思考：type=adaptive，努力等级进 output_config，不带交错思考 beta" do
        let model = claudeModel "claude-opus-4-8" (withCompat (\c -> c {anForceAdaptiveThinking = Just True}))
        params <- build (input model (conversation []) emptyExtra {aeThinkingEnabled = Just True, aeEffort = Just EffortXhigh, aeThinkingDisplay = Just ThinkingOmitted})
        field ["thinking", "type"] params @?= Just "adaptive"
        field ["thinking", "display"] params @?= Just "omitted"
        field ["output_config", "effort"] params @?= Just "xhigh"
        assertBool "没有交错思考 beta" ("interleaved-thinking-2025-05-14" `notElem` betas params)
    , testCase "思考等级换成努力等级：模型的映射优先，否则按名字" do
        let plain = claudeModel "claude-opus-4-8" Nothing
            mapped = claudeModelWith (\fields -> fields {mfThinkingLevelMap = Just (Map.fromList [(MTLLevel TLHigh, Just "max")])}) "claude-opus-4-8" Nothing
        mapThinkingLevelToEffort plain TLMinimal @?= EffortLow
        mapThinkingLevelToEffort plain TLMedium @?= EffortMedium
        mapThinkingLevelToEffort plain TLHigh @?= EffortHigh
        mapThinkingLevelToEffort mapped TLHigh @?= EffortMax
    , testCase "对话中途设定努力：自适应思考、顶层 low、末尾一个努力标记" do
        let model = claudeModel "claude-opus-5" (withCompat (\c -> c {anSupportsMidConvoEffort = Just True}))
        built <- either (assertFailure . T.unpack) pure (buildParams (input model (conversation []) emptyExtra {aeThinkingEnabled = Just True, aeEffort = Just EffortHigh}))
        let params = bpParams built
        field ["thinking", "type"] params @?= Just "adaptive"
        field ["thinking", "block_binding", "prefix_mismatch_behavior"] params @?= Just "drop_block"
        field ["output_config", "effort"] params @?= Just "low"
        bpProviderThinkingLevel built @?= Just EffortHigh
        case reverse (array (field ["messages"] params)) of
          lastMessage : _ -> do
            at ["role"] lastMessage @?= Just "system"
            at ["output_config", "effort"] lastMessage @?= Just "high"
          [] -> assertFailure "没有消息"
        assertBool "mid-conversation beta" ("mid-conversation-output-config-2026-07-01" `elem` betas params)
    ]

temperatureTests :: TestTree
temperatureTests =
  testGroup
    "温度"
    [ testCase "没有思考时发送温度" do
        params <- build (inputWith (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) (streamOptions emptyExtra) {streamTemperature = Just 0.5})
        field ["temperature"] params @?= Just (A.Number 0.5)
    , testCase "开启思考时不发温度" do
        params <- build (inputWith (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) (streamOptions emptyExtra {aeThinkingEnabled = Just True}) {streamTemperature = Just 0.5})
        field ["temperature"] params @?= Nothing
    , testCase "不支持温度的模型不发温度" do
        let model = claudeModel "claude-opus-4-8" (withCompat (\c -> c {anSupportsTemperature = Just False}))
        params <- build (inputWith model (conversation []) (streamOptions emptyExtra) {streamTemperature = Just 0.5})
        field ["temperature"] params @?= Nothing
    ]

oauthTests :: TestTree
oauthTests =
  testGroup
    "OAuth 与工具名"
    [ testCase "只差大小写的 Claude Code 工具名换成规范写法，其他名字不变" do
        let tools = map pathTool ["todowrite", "read", "find", "my_custom"]
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation tools) emptyExtra) {biOAuth = True}
        toolNames params @?= ["TodoWrite", "Read", "find", "my_custom"]
    , testCase "不用 OAuth 时工具名原样发送" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation [pathTool "todowrite"]) emptyExtra)
        toolNames params @?= ["todowrite"]
    , testCase "OAuth 的系统提示先是 Claude Code 的身份，并带 OAuth beta" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation []) emptyExtra) {biOAuth = True}
        map (at ["text"]) (array (field ["system"] params))
          @?= [Just "You are Claude Code, Anthropic's official CLI for Claude.", Just "You are helpful."]
        assertBool "claude-code beta" ("claude-code-20250219" `elem` betas params)
        assertBool "oauth beta" ("oauth-2025-04-20" `elem` betas params)
    , testCase "回复里的工具名换回当前工具的写法" do
        let tools = map pathTool ["read", "my_tool"]
        fromClaudeCodeName tools "Read" @?= "read"
        fromClaudeCodeName tools "MY_TOOL" @?= "my_tool"
        fromClaudeCodeName tools "Glob" @?= "Glob"
        toClaudeCodeName "TODOWRITE" @?= "TodoWrite"
        toClaudeCodeName "find" @?= "find"
    , testCase "工具调用 id 只留 [a-zA-Z0-9_-]，至多 64 个字符" do
        normalizeToolCallId "call|abc.def" @?= "call_abc_def"
        normalizeToolCallId (T.replicate 70 "a") @?= T.replicate 64 "a"
        normalizeToolCallId "a\x1F600\&b" @?= "a__b"
        normalizeToolCallId "toolu_01-AB" @?= "toolu_01-AB"
    ]

strictToolTests :: TestTree
strictToolTests =
  testGroup
    "严格工具"
    [ testCase "不支持严格工具时，要求严格采样的工具让构造失败" do
        case buildParams (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation [withSampling StrictRequire (pathTool "read")]) emptyExtra) of
          Left message -> assertBool (T.unpack message) ("strict tools are unsupported" `T.isInfixOf` message)
          Right _ -> assertFailure "期望构造失败"
    , testCase "支持严格工具时 prefer 的工具带 strict，并记下可以退回" do
        let model = claudeModel "claude-sonnet-4-5" (withCompat (\c -> c {anSupportsStrictTools = Just True}))
        built <- either (assertFailure . T.unpack) pure (buildParams (input model (conversation [withSampling StrictPrefer (pathTool "read")]) emptyExtra))
        jsonLookup "strict" (firstTool (bpParams built)) @?= Just (A.Bool True)
        bpHasPreferredStrictTools built @?= True
    , testCase "严格工具被拒绝过时 prefer 的工具按非严格发送" do
        let model = claudeModel "claude-sonnet-4-5" (withCompat (\c -> c {anSupportsStrictTools = Just True}))
        built <- either (assertFailure . T.unpack) pure (buildParams (input model (conversation [withSampling StrictPrefer (pathTool "read")]) emptyExtra) {biDisablePreferredStrict = True})
        jsonLookup "strict" (firstTool (bpParams built)) @?= Nothing
        bpHasPreferredStrictTools built @?= False
    , testCase "要求严格采样、但 schema 用了 Anthropic 不支持的关键字时构造失败" do
        let model = claudeModel "claude-sonnet-4-5" (withCompat (\c -> c {anSupportsStrictTools = Just True}))
            counted =
              (pathTool "count")
                { toolParameters = objectFromList [("type", "object"), ("properties", A.object [("n", A.object [("type", "integer"), ("minimum", A.Number 1)])]), ("required", A.toJSON ["n" :: Text])]
                , toolConstrainedSampling = Just (JsonSchemaStrict StrictRequire)
                }
        case buildParams (input model (conversation [counted]) emptyExtra) of
          Left message -> assertBool (T.unpack message) ("requires JSON-schema constrained sampling" `T.isInfixOf` message)
          Right _ -> assertFailure "期望构造失败"
    , testCase "非严格工具的 input_schema 去掉根上的 anyOf" do
        let tool =
              (pathTool "either")
                { toolParameters =
                    objectFromList
                      [ ("type", "object")
                      , ("properties", A.object [("a", A.object [("type", "string")])])
                      , ("anyOf", A.toJSON [A.object [("required", A.toJSON ["a" :: Text])]])
                      ]
                }
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation [tool]) emptyExtra)
        let schema = jsonLookup "input_schema" (firstTool params)
        (schema >>= at ["anyOf"]) @?= Nothing
        (schema >>= at ["required"]) @?= Just (A.toJSON ([] :: [Text]))
        (schema >>= at ["properties", "a", "type"]) @?= Just "string"
    ]

betaAndCacheTests :: TestTree
betaAndCacheTests =
  testGroup
    "beta 特性与缓存标记"
    [ testCase "默认工具带 eager_input_streaming，不需要细粒度工具流 beta" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation [pathTool "read"]) emptyExtra)
        jsonLookup "eager_input_streaming" (firstTool params) @?= Just (A.Bool True)
        assertBool "没有细粒度 beta" ("fine-grained-tool-streaming-2025-05-14" `notElem` betas params)
    , testCase "不支持 eager_input_streaming 时改用细粒度工具流 beta" do
        let model = claudeModel "claude-sonnet-4-5" (withCompat (\c -> c {anSupportsEagerToolInputStreaming = Just False}))
        params <- build (input model (conversation [pathTool "read"]) emptyExtra)
        jsonLookup "eager_input_streaming" (firstTool params) @?= Nothing
        assertBool "细粒度 beta" ("fine-grained-tool-streaming-2025-05-14" `elem` betas params)
    , testCase "模型请求头里的 anthropic-beta 取代计算出的 beta 列表" do
        let model = claudeModelWith (\fields -> fields {mfHeaders = [("Anthropic-Beta", "custom-a, custom-b, custom-a")]}) "claude-sonnet-4-5" Nothing
        params <- build (input model (conversation [pathTool "read"]) emptyExtra {aeThinkingEnabled = Just True})
        betas params @?= ["custom-a", "custom-b"]
    , testCase "允许的回退模型进入 fallbacks，并带服务端回退 beta" do
        let fallback = AnthropicAllowedFallbackModel {afmProvider = "anthropic", afmModel = "claude-haiku-4-5", afmCost = zeroCost}
            model = claudeModel "claude-opus-4-8" (withCompat (\c -> c {anAllowedFallbackModels = Just [fallback]}))
        params <- build (input model (conversation []) emptyExtra)
        field ["fallbacks"] params @?= Just (A.toJSON [A.object [("model", "claude-haiku-4-5")]])
        assertBool "回退 beta" ("server-side-fallback-2026-07-01" `elem` betas params)
    , testCase "缓存保留：short 不带 ttl，long 带 1h，不支持长保留时退回 short" do
        let compat = anthropicCompat (claudeModel "claude-sonnet-4-5" Nothing)
            noLong = anthropicCompat (claudeModel "claude-sonnet-4-5" (withCompat (\c -> c {anSupportsLongCacheRetention = Just False})))
        cacheControlFor compat CacheNone @?= Nothing
        cacheControlFor compat CacheShort @?= Just (CacheControl False)
        cacheControlFor compat CacheLong @?= Just (CacheControl True)
        cacheControlFor noLong CacheLong @?= Just (CacheControl False)
        cacheControlValue (CacheControl True) @?= A.object [("type", "ephemeral"), ("ttl", "1h")]
    , testCase "缓存标记加在系统提示、最后一个工具与最后一条用户消息上" do
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) (conversation [pathTool "read", pathTool "edit"]) emptyExtra) {biCacheControl = Just (CacheControl False)}
        let marker = Just (A.object [("type", "ephemeral")])
        map (at ["cache_control"]) (array (field ["system"] params)) @?= [marker]
        map (at ["cache_control"]) (array (field ["tools"] params)) @?= [Nothing, marker]
        case reverse (array (field ["messages"] params)) of
          lastMessage : _ -> map (at ["cache_control"]) (array (at ["content"] lastMessage)) @?= [marker]
          [] -> assertFailure "没有消息"
    , testCase "OpenRouter 默认发送会话亲和请求头，Anthropic 自己的端点使用消息线程" do
        let openRouter = claudeModelWith (\fields -> fields {mfProvider = "openrouter", mfBaseUrl = "https://openrouter.ai/api"}) "anthropic/claude-sonnet-4.5" Nothing
            direct = claudeModel "claude-sonnet-4-5" Nothing
        acSessionAffinityHeaders (anthropicCompat openRouter) @?= True
        acMessageThreads (anthropicCompat openRouter) @?= False
        acSessionAffinityHeaders (anthropicCompat direct) @?= False
        acMessageThreads (anthropicCompat direct) @?= True
    ]

conversionTests :: TestTree
conversionTests =
  testGroup
    "消息转换"
    [ testCase "连续的工具结果放进同一条用户消息，来自其他模型的工具调用 id 被规范化" do
        let call callId = AToolCall (ToolCall callId "read" (objectFromList [("path", "a.txt")]) Nothing Nothing Nothing)
            assistant =
              (pendingAssistantMessage "openai-completions" "openai" "gpt-5" 2)
                { amContent = [call "call|1", call "call|2"]
                , amStopReason = StopToolUse
                }
            result callId = MToolResult (ToolResultMessage callId "read" [UText (TextContent "ok" Nothing)] Nothing Nothing Nothing False 3 Nothing)
            messages = conversation [pathTool "read"] ++ [MAssistant assistant, result "call|1", result "call|2"]
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) messages emptyExtra)
        let wire = array (field ["messages"] params)
        map (at ["role"]) wire @?= [Just "user", Just "assistant", Just "user"]
        case wire of
          [_, assistantWire, results] -> do
            [at ["id"] item | item <- array (at ["content"] assistantWire)] @?= [Just "call_1", Just "call_2"]
            [at ["tool_use_id"] item | item <- array (at ["content"] results)] @?= [Just "call_1", Just "call_2"]
            [at ["content"] item | item <- array (at ["content"] results)] @?= [Just "ok", Just "ok"]
          _ -> assertFailure "消息结构不对"
    , testCase "空白的用户消息不发送" do
        let messages = conversation [] ++ [MUser (UserMessage (UserText "   ") 2)]
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) messages emptyExtra)
        length (array (field ["messages"] params)) @?= 1
    , testCase "签名完整的思考按 thinking 回放，被屏蔽的思考按 redacted_thinking 回放" do
        let assistant =
              (pendingAssistantMessage "anthropic-messages" "anthropic" "claude-sonnet-4-5" 2)
                { amContent =
                    [ AThinking (ThinkingContent "reasoning" (Just "sig-1") False)
                    , AThinking (ThinkingContent "[Reasoning redacted]" (Just "opaque") True)
                    , AText (TextContent "answer" Nothing)
                    ]
                , amStopReason = StopStop
                }
            messages = conversation [] ++ [MAssistant assistant, MUser (UserMessage (UserText "more") 3)]
        params <- build (input (claudeModel "claude-sonnet-4-5" Nothing) messages emptyExtra)
        case array (field ["messages"] params) of
          [_, assistantWire, _] -> do
            let blocks = array (at ["content"] assistantWire)
            map (at ["type"]) blocks @?= [Just "thinking", Just "redacted_thinking", Just "text"]
            map (at ["signature"]) (take 1 blocks) @?= [Just "sig-1"]
            map (at ["data"]) (take 2 blocks) @?= [Nothing, Just "opaque"]
          _ -> assertFailure "消息结构不对"
    ]

streamTests :: TestTree
streamTests =
  testGroup
    "SSE 解析"
    [ testCase "文本流：内容、用量、停止原因与请求" do
        (message, requests) <-
          runStream
            [ messageStart
            , ("ping", A.object [("type", "ping")])
            , event "content_block_start" [("index", A.Number 0), ("content_block", A.object [("type", "text"), ("text", "")])]
            , event "content_block_delta" [("index", A.Number 0), ("delta", A.object [("type", "text_delta"), ("text", "Hello ")])]
            , event "content_block_delta" [("index", A.Number 0), ("delta", A.object [("type", "text_delta"), ("text", "world")])]
            , event "content_block_stop" [("index", A.Number 0)]
            , messageDelta "end_turn" []
            , event "message_stop" []
            , ("proxy_stats", A.object [("type", "proxy_stats")])
            ]
        [txText t | AText t <- amContent message] @?= ["Hello world"]
        amStopReason message @?= StopStop
        amResponseId message @?= Just "msg_1"
        usageInput (amUsage message) @?= 10
        usageOutput (amUsage message) @?= 5
        case requests of
          [request] -> do
            assertBool (T.unpack (recordedUrl request)) ("https://anthropic.test/v1/messages" `T.isPrefixOf` recordedUrl request)
            lookup "x-api-key" [(T.toLower name, value) | (name, value) <- recordedHeaders request] @?= Just "sk-ant-api03-test"
            at ["model"] (recordedBody request) @?= Just "claude-test"
            at ["stream"] (recordedBody request) @?= Just (A.Bool True)
          _ -> assertFailure ("期望一次请求，实际 " <> show (length requests))
    , testCase "工具调用：分段的参数 JSON 拼成对象，停止原因 toolUse" do
        (message, _) <-
          runStream
            [ messageStart
            , event "content_block_start" [("index", A.Number 0), ("content_block", A.object [("type", "tool_use"), ("id", "toolu_1"), ("name", "read"), ("input", A.object [])])]
            , event "content_block_delta" [("index", A.Number 0), ("delta", A.object [("type", "input_json_delta"), ("partial_json", "{\"path\":")])]
            , event "content_block_delta" [("index", A.Number 0), ("delta", A.object [("type", "input_json_delta"), ("partial_json", "\"a.txt\"}")])]
            , event "content_block_stop" [("index", A.Number 0)]
            , messageDelta "tool_use" []
            , event "message_stop" []
            ]
        [(tcId call, tcName call, tcArguments call) | AToolCall call <- amContent message]
          @?= [("toolu_1", "read", objectFromList [("path", "a.txt")])]
        amStopReason message @?= StopToolUse
    , testCase "refusal 以 error 结束，并带上 stop_details 的说明" do
        (message, _) <-
          runStream
            [ messageStart
            , messageDelta "refusal" [("stop_details", A.object [("explanation", "Not allowed.")])]
            , event "message_stop" []
            ]
        amStopReason message @?= StopError
        amRawStopReason message @?= Just "refusal"
        assertBool (show (amErrorMessage message)) (maybe False ("Not allowed." `T.isInfixOf`) (amErrorMessage message))
    , testCase "没有 message_stop 就结束的流以 error 结束" do
        (message, _) <-
          runStream
            [ messageStart
            , event "content_block_start" [("index", A.Number 0), ("content_block", A.object [("type", "text"), ("text", "partial")])]
            ]
        amStopReason message @?= StopError
        assertBool (show (amErrorMessage message)) (maybe False ("message_stop" `T.isInfixOf`) (amErrorMessage message))
    , testCase "message_delta 不带用量时保留 message_start 的用量" do
        (message, _) <-
          runStream
            [ messageStart
            , event "message_delta" [("delta", A.object [("stop_reason", "end_turn")])]
            , event "message_stop" []
            ]
        usageInput (amUsage message) @?= 10
        usageOutput (amUsage message) @?= 1
    ]
