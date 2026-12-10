{-# LANGUAGE DataKinds #-}

-- OpenAI Responses 与 Azure 的测试：输入转换、流事件处理、请求体与请求头、错误消息。
-- 移植自上游 test/openai-responses-*.test.ts、azure-openai-*.test.ts、xai-responses.test.ts
-- 与 provider-error-response.test.ts 里不需要网络的用例。
module Baize.Test.OpenAIResponsesTests
  ( tests
    -- * 与 Codex 测试共用
  , j
  , at
  , atKey
  , listOf
  , userText
  , assistantFrom
  , runEvents
  , levelMap
  , tool
  , codexModelWith
  ) where

import Baize.Api (ApiKind (..), ApiWitness (..), KnownApi)
import Baize.Api.AzureOpenAIResponses
import Baize.Api.AzureOpenAIResponses.Config (resolveAzureBaseUrl)
import Baize.Api.OpenAIResponses
import Baize.Api.OpenAIResponses.Shared
import Baize.Compat (OpenAIResponsesCompat (..), PromptCacheKeyMode (..), SessionAffinityFormat (..), emptyOpenAIResponsesCompat)
import Baize.Diagnostic (AssistantMessageDiagnostic (..))
import Baize.EventStream
import Baize.Fetch
import Baize.Hash (shortHash)
import Baize.Identity (formatUserAgent)
import Baize.Json (JsonObject, objectFromList)
import Baize.ModelSchema
import Baize.Options
import Baize.Test.Support
import Baize.Types
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Foldable (toList)
import Test.Tasty
import Test.Tasty.HUnit

-- JSON 小工具

-- | 解析一段 JSON 文本；不合法时是 null（测试里的字面量都合法）。
j :: Text -> A.Value
j = fromMaybe A.Null . A.decodeStrict . TE.encodeUtf8

-- | 按键的路径取值。
at :: [Text] -> A.Value -> Maybe A.Value
at [] value = Just value
at (key : rest) (A.Object object) = KeyMap.lookup (Key.fromText key) object >>= at rest
at _ _ = Nothing

-- | 对象里的一个键。
atKey :: Text -> A.Value -> Maybe A.Value
atKey key = at [key]

-- | 数组的元素。
listOf :: Maybe A.Value -> [A.Value]
listOf = \case
  Just (A.Array values) -> toList values
  _ -> []

-- 模型

-- | 思考等级映射：键是等级名，值为 Nothing 表示不支持。
levelMap :: [(Text, Maybe Text)] -> Maybe ThinkingLevelMap
levelMap entries = Just (Map.fromList [(level, value) | (name, value) <- entries, Just level <- [modelThinkingLevelFromText name]])

-- 上游目录里 GPT-5.4 一类模型的思考等级映射。
noneOffMap :: Maybe ThinkingLevelMap
noneOffMap = levelMap [("off", Just "none"), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Just "xhigh"), ("max", Nothing)]

fieldsFor :: Text -> Text -> Text -> ModelFields
fieldsFor provider modelId baseUrl =
  (testFields provider modelId)
    { mfBaseUrl = baseUrl
    , mfInput = [TextModality, ImageModality]
    , mfCost = zeroCost
    , mfContextWindow = 400000
    , mfMaxTokens = 128000
    }

responsesModel :: Text -> Text -> Text -> Maybe OpenAIResponsesCompat -> (ModelFields -> ModelFields) -> Model 'OpenAIResponses
responsesModel provider modelId baseUrl compat adjust = KnownModel WOpenAIResponses compat (adjust (fieldsFor provider modelId baseUrl))

openAIModel :: Text -> Maybe OpenAIResponsesCompat -> (ModelFields -> ModelFields) -> Model 'OpenAIResponses
openAIModel modelId = responsesModel "openai" modelId "https://api.openai.com/v1"

-- 上游测试里手写的 gpt-5-mini。
gpt5Mini :: Model 'OpenAIResponses
gpt5Mini = openAIModel "gpt-5-mini" Nothing (\f -> f {mfInput = [TextModality]})

gpt54 :: Model 'OpenAIResponses
gpt54 =
  openAIModel
    "gpt-5.4"
    (Just emptyOpenAIResponsesCompat {orSupportsStrictMode = Just True, orSupportsOpenAIGrammarTools = Just True, orSupportsMidConvoSystemMessages = Just True})
    (\f -> f {mfThinkingLevelMap = noneOffMap, mfCost = zeroCost {mcInput = 2.5, mcOutput = 15, mcCacheRead = 0.25}})

gpt4oMini :: Model 'OpenAIResponses
gpt4oMini = openAIModel "gpt-4o-mini" (Just emptyOpenAIResponsesCompat {orSupportsStrictMode = Just True}) (\f -> f {mfReasoning = False})

-- | 一个 Codex 模型。
codexModelWith :: Text -> Maybe OpenAIResponsesCompat -> (ModelFields -> ModelFields) -> Model 'OpenAICodexResponses
codexModelWith modelId compat adjust =
  KnownModel WOpenAICodexResponses compat (adjust ((fieldsFor "openai-codex" modelId "https://chatgpt.com/backend-api") {mfInput = [TextModality]}))

azureModel :: Text -> Maybe OpenAIResponsesCompat -> (ModelFields -> ModelFields) -> Model 'AzureOpenAIResponses
azureModel modelId compat adjust = KnownModel WAzureOpenAIResponses compat (adjust (fieldsFor "azure" modelId ""))

-- 消息

-- | 一条用户文字消息。
userText :: Text -> Message
userText value = MUser (UserMessage (UserText value) 0)

-- | 一条来自给定 API、提供商与模型的助手消息。
assistantFrom :: Text -> Text -> Text -> [AssistantContent] -> StopReason -> AssistantMessage
assistantFrom api provider modelId content stopReason =
  (pendingAssistantMessage api provider modelId 0) {amContent = content, amStopReason = stopReason}

toolResult :: Text -> Text -> Text -> Message
toolResult callId name value =
  MToolResult (ToolResultMessage callId name [UText (TextContent value Nothing)] Nothing Nothing Nothing False 0 Nothing)

toolCall :: Text -> Text -> [(Text, A.Value)] -> ToolCall
toolCall callId name arguments = ToolCall callId name (objectFromList arguments) Nothing Nothing Nothing

-- | 一个参数为字符串属性的工具。
tool :: Text -> [(Text, Text)] -> [Text] -> Maybe ConstrainedSampling -> Tool
tool name properties required sampling =
  Tool
    name
    name
    ( objectFromList
        [ ("type", "object")
        , ("properties", A.Object (objectFromList [(property, A.object [("type", A.String kind)]) | (property, kind) <- properties]))
        , ("required", A.toJSON required)
        ]
    )
    sampling

contextOf :: Maybe Text -> [Message] -> [Tool] -> TranscriptContext
contextOf prompt messages tools = normalizeContext (Context prompt messages tools)

-- 流处理

-- | 把一串事件交给共用的流处理，返回结果（失败时是错误消息）、最后的回复与发出的块事件。
runEvents :: KnownApi api => Model api -> ResponsesStreamOptions -> [A.Value] -> IO (Either Text (), AssistantMessage, [BlockEvent])
runEvents model options events = do
  (sink, stream') <- newEventStream (modelApiText model) (modelProviderOf model) (modelIdOf model)
  output <- newResponsesOutput sink
  _ <- startResponsesOutput output
  remaining <- newIORef events
  let next = atomicModifyIORef' remaining $ \case
        [] -> ([], Nothing)
        (event : rest) -> (rest, Just event)
  result <- try (processResponsesStream model options output next)
  message <- responsesOutputMessage output
  emitError sink ErrorError
  emitted <- drainEvents stream'
  let blocks = [block | EvBlock block <- emitted]
  pure (either (\(e :: SomeException) -> Left (T.pack (displayException e))) Right result, message, blocks)

expectRight :: Show e => Either e a -> IO a
expectRight = either (\e -> assertFailure ("意外的失败：" <> show e)) pure

findType :: Text -> [A.Value] -> Maybe A.Value
findType kind = \case
  [] -> Nothing
  (item : rest) -> if atKey "type" item == Just (A.String kind) then Just item else findType kind rest

-- 请求

completedEvent :: A.Value
completedEvent = j "{\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"usage\":{\"input_tokens\":1,\"output_tokens\":1,\"total_tokens\":2,\"input_tokens_details\":{\"cached_tokens\":0}}}}"

responsesOptions :: Fetch -> ApiStreamOptions 'OpenAIResponses
responsesOptions fetch =
  (streamOptions (OpenAIResponsesExtra Nothing Nothing Nothing Nothing))
    { streamBase = defaultRequestOptions {prApiKey = Just "sk-test-key", prFetch = Just fetch}
    }

-- 修改公共选项。
withBase :: (ProviderRequestOptions -> ProviderRequestOptions) -> StreamOptions ext -> StreamOptions ext
withBase f options = options {streamBase = f (streamBase options)}

withExtra :: (ext -> ext) -> StreamOptions ext -> StreamOptions ext
withExtra f options = options {streamExtra = f (streamExtra options)}

-- | 用给定的模型与选项发一次请求，响应是给定的事件。返回最终消息与记下的请求。
requestWith :: Model 'OpenAIResponses -> TranscriptContext -> [A.Value] -> (ApiStreamOptions 'OpenAIResponses -> ApiStreamOptions 'OpenAIResponses) -> IO (AssistantMessage, RecordedRequest)
requestWith model context events adjust = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] [sseBody events]
  message <- streamOpenAIResponses model context (adjust (responsesOptions fetch)) >>= streamResult
  requests <- readIORef recorded
  case requests of
    [request] -> pure (message, request)
    other -> assertFailure ("期望一次请求，实际 " <> show (length other))

hiContext :: TranscriptContext
hiContext = contextOf (Just "sys") [userText "hi"] []

header :: Text -> RecordedRequest -> Maybe Text
header name request = lookup (T.toLower name) [(T.toLower key, value) | (key, value) <- recordedHeaders request]

body :: Text -> RecordedRequest -> Maybe A.Value
body key = atKey key . recordedBody

tests :: TestTree
tests =
  testGroup
    "OpenAI Responses 与 Azure"
    [ convertTests
    , streamTests
    , requestTests
    , midConvoEffortTests
    , xaiTests
    , azureTests
    ]

-- 输入转换

openAIProviders :: Set.Set Text
openAIProviders = Set.fromList ["openai", "openai-codex", "opencode"]

convertTests :: TestTree
convertTests =
  testGroup
    "输入转换"
    [ testCase "空白的工具结果文本以 (no tool output) 占位（#8720）" $
        forM_ ["", "\r\n", " \n\t"] $ \text -> do
          let assistant = assistantFrom "openai-responses" "openai" "gpt-4o-mini" [AToolCall (toolCall "tool-1" "bash" [("command", "true")])] StopToolUse
              context = contextOf Nothing [userText "Run the command", MAssistant assistant, toolResult "tool-1" "bash" text] []
          input <- expectRight (convertResponsesMessages (responsesTargetOf gpt4oMini) context openAIProviders defaultConvertOptions)
          (findType "function_call_output" input >>= atKey "output") @?= Just "(no tool output)"
    , testCase "外来的 Copilot 工具条目 id 哈希成不超过 64 字符的 fc_<哈希>" $ do
        let rawId =
              "call_4VnzVawQXPB9MgYib7CiQFEY|I9b95oN1wD/cHXKTw3PpRkL6KkCtzTJhUxMouMWYwHeTo2j3htzfSk7YPx2vifiIM4g3A8XXyOj8q4Bt6SLUG7gqY1E3ELkrkVQNHglRfUmWj84lqxJY+Puieb3VKyX0FB+83TUzn91cDMF/4gzt990IzqVrc+nIb9RRscRD070Du16q1glydVjWR0SBJsE6TbY/esOjFpqplogQqrajm1eI++f3eLi73R6q7hVusY0QbeFySVxABCjhN0lXB04caBe1rzHjYzul6MAXj7uq+0r17VLq+yrtyYhN12wkmFqHeqTyEei6EFPbMy24Nc+IbJlkP0OCg02W+gOnyBFcbi2ctvJFSOhSjt1CqBdqCnnhwUqXjbWiT0wh3DmLScRgTHmGkaI+oAcQQjfic65nxj+TnEkReA=="
            model = codexModelWith "gpt-6.1-sol" Nothing id
            assistant = assistantFrom "openai-responses" "github-copilot" "gpt-5.5" [AToolCall (toolCall rawId "edit" [("path", "src/styles/app.css")])] StopToolUse
            context = contextOf (Just "You are concise.") [userText "Use the tool.", MAssistant assistant, toolResult rawId "edit" "ok"] []
            itemPart = T.drop 1 (snd (T.breakOn "|" rawId))
        input <- expectRight (convertResponsesMessages (responsesTargetOf model) context openAIProviders defaultConvertOptions)
        let itemId = findType "function_call" input >>= atKey "id"
        itemId @?= Just (A.String ("fc_" <> shortHash itemPart))
        case itemId of
          Just (A.String value) -> assertBool "id 不超过 64 个字符" (T.length value <= 64)
          _ -> assertFailure "没有 id"
    , testCase "同一轮里多个文本块的回退消息 id 各不相同" $ do
        let model = codexModelWith "gpt-6.1-sol" Nothing id
            assistant =
              assistantFrom "anthropic-messages" "anthropic" "claude-opus-4-8" [AText (TextContent "first answer" Nothing), AText (TextContent "visible answer" Nothing)] StopStop
            context = contextOf (Just "You are concise.") [userText "hello", MAssistant assistant] []
        input <- expectRight (convertResponsesMessages (responsesTargetOf model) context openAIProviders defaultConvertOptions)
        [itemId | item <- input, atKey "type" item == Just "message", Just itemId <- [atKey "id" item]] @?= ["msg_pi_1", "msg_pi_1_1"]
    , testCase "函数调用与语法工具调用都以 completed 状态回放（#12367）" $ do
        let model = codexModelWith "gpt-6.2-sol" Nothing id
            assistant =
              assistantFrom
                "openai-codex-responses"
                "openai-codex"
                "gpt-6.2-sol"
                [AToolCall (toolCall "call_1|fc_1" "read" [("path", "calc.py")]), AToolCall (toolCall "call_2|ctc_2" "codemode" [("code", "text(1)")])]
                StopToolUse
            context = contextOf Nothing [userText "Use the tools.", MAssistant assistant, toolResult "call_1|fc_1" "read" "ok", toolResult "call_2|ctc_2" "codemode" "ok"] []
            options = defaultConvertOptions {convGrammarToolInputProperties = Map.fromList [("codemode", "code")]}
        input <- expectRight (convertResponsesMessages (responsesTargetOf model) context (Set.fromList ["openai-codex"]) options)
        assertBool "函数调用" $
          j "{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"calc.py\\\"}\",\"status\":\"completed\"}" `elem` input
        assertBool "语法工具调用" $
          j "{\"type\":\"custom_tool_call\",\"id\":\"ctc_2\",\"call_id\":\"call_2\",\"name\":\"codemode\",\"input\":\"text(1)\",\"status\":\"completed\"}" `elem` input
        (findType "custom_tool_call_output" input >>= atKey "call_id") @?= Just "call_2"
    , testCase "只在 output_item.done 上给出的函数命名空间能回放" $ do
        let events =
              [ j "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"function_call\",\"id\":\"fc_test\",\"call_id\":\"call_test\",\"name\":\"lookup\",\"arguments\":\"\"}}"
              , j "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"function_call\",\"id\":\"fc_test\",\"call_id\":\"call_test\",\"name\":\"lookup\",\"arguments\":\"{\\\"value\\\":\\\"hello\\\"}\",\"namespace\":\"dynamic_tools\"}}"
              , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_test\",\"status\":\"completed\"}}"
              ]
            model = openAIModel "gpt-5.4" Nothing (\f -> f {mfInput = [TextModality]})
        (result, message, _) <- runEvents model defaultResponsesStreamOptions events
        result @?= Right ()
        amErrorMessage message @?= Nothing
        case amContent message of
          [AToolCall call] -> do
            tcId call @?= "call_test|fc_test"
            tcArguments call @?= objectFromList [("value", "hello")]
            tcNamespace call @?= Just "dynamic_tools"
          other -> assertFailure ("意外的内容：" <> show other)
        input <- expectRight (convertResponsesMessages (responsesTargetOf model) (contextOf Nothing [MAssistant message] []) (Set.fromList ["openai"]) defaultConvertOptions)
        let replayed = findType "function_call" input
        (replayed >>= atKey "id") @?= Just "fc_test"
        (replayed >>= atKey "arguments") @?= Just "{\"value\":\"hello\"}"
        (replayed >>= atKey "namespace") @?= Just "dynamic_tools"
    , testCase "只在 output_item.done 上给出的语法工具命名空间能回放" $ do
        let events =
              [ j "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_test\",\"call_id\":\"call_test\",\"name\":\"query\",\"input\":\"\"}}"
              , j "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_test\",\"call_id\":\"call_test\",\"name\":\"query\",\"input\":\"hello\",\"namespace\":\"dynamic_tools\"}}"
              , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_test\",\"status\":\"completed\"}}"
              ]
            properties = Map.fromList [("query", "input")]
            model = openAIModel "gpt-5.4" Nothing (\f -> f {mfInput = [TextModality]})
        (result, message, _) <- runEvents model defaultResponsesStreamOptions {rsGrammarToolInputProperties = properties} events
        result @?= Right ()
        case amContent message of
          [AToolCall call] -> do
            tcId call @?= "call_test|ctc_test"
            tcArguments call @?= objectFromList [("input", "hello")]
            tcNamespace call @?= Just "dynamic_tools"
          other -> assertFailure ("意外的内容：" <> show other)
        input <-
          expectRight $
            convertResponsesMessages (responsesTargetOf model) (contextOf Nothing [MAssistant message] []) (Set.fromList ["openai"]) defaultConvertOptions {convGrammarToolInputProperties = properties}
        let replayed = findType "custom_tool_call" input
        (replayed >>= atKey "input") @?= Just "hello"
        (replayed >>= atKey "namespace") @?= Just "dynamic_tools"
    , testCase "目标无法回放加载条目时丢掉命名空间" $ do
        let content =
              [ AToolCall (toolCall "call_function|fc_test" "lookup" [("value", "hello")]) {tcNamespace = Just "dynamic_tools"}
              , AToolCall (toolCall "call_custom|ctc_test" "query" [("input", "hello")]) {tcNamespace = Just "dynamic_tools"}
              ]
            message = assistantFrom "openai-responses" "openai" "gpt-5.4" content StopToolUse
            options = defaultConvertOptions {convGrammarToolInputProperties = Map.fromList [("query", "input")]}
            targets =
              [ responsesTargetOf (openAIModel "gpt-5.2" Nothing id)
              , responsesTargetOf (responsesModel "azure" "gpt-5.4" "https://api.openai.com/v1" Nothing id)
              , responsesTargetOf (codexModelWith "gpt-5.3-codex-spark" Nothing id)
              ]
        forM_ targets $ \target -> do
          input <- expectRight (convertResponsesMessages target (contextOf Nothing [MAssistant message] []) (Set.fromList ["openai"]) options)
          let functionCall = findType "function_call" input
              customCall = findType "custom_tool_call" input
          assertBool "有函数调用" (functionCall /= Nothing)
          assertBool "有语法工具调用" (customCall /= Nothing)
          (functionCall >>= atKey "namespace") @?= Nothing
          (customCall >>= atKey "namespace") @?= Nothing
    , testCase "普通函数调用不带命名空间" $ do
        let message = assistantFrom "openai-responses" "openai" "gpt-5.4" [AToolCall (toolCall "call_test|fc_test" "lookup" [("value", "hello")])] StopToolUse
            model = openAIModel "gpt-5.4" Nothing id
        input <- expectRight (convertResponsesMessages (responsesTargetOf model) (contextOf Nothing [MAssistant message] []) (Set.fromList ["openai"]) defaultConvertOptions)
        (findType "function_call" input >>= atKey "namespace") @?= Nothing
    , testCase "Azure：保留 output_item.done 里已有的 encrypted_content" $
        azureReplay "{\"type\":\"reasoning\",\"id\":\"rs_done\",\"summary\":[],\"encrypted_content\":\"from-output-item-done\"}" "rs_done" "from-output-item-done"
    , testCase "Azure：output_item.done 省略 encrypted_content 时从 response.completed 补上（#6409）" $
        azureReplay "{\"type\":\"reasoning\",\"id\":\"rs_missing\",\"summary\":[]}" "rs_missing" "from-response-completed"
    , testCase "文本签名的第 1 版带 id 与阶段，旧签名就是 id" $ do
        encodeTextSignatureV1 "msg_1" (Just "final_answer") @?= "{\"v\":1,\"id\":\"msg_1\",\"phase\":\"final_answer\"}"
        parseTextSignature (Just "{\"v\":1,\"id\":\"msg_1\",\"phase\":\"commentary\"}") @?= Just (TextSignature "msg_1" (Just "commentary"))
        parseTextSignature (Just "{\"v\":1,\"id\":\"msg_1\",\"phase\":\"other\"}") @?= Just (TextSignature "msg_1" Nothing)
        parseTextSignature (Just "msg_legacy") @?= Just (TextSignature "msg_legacy" Nothing)
        parseTextSignature (Just "") @?= Nothing
    ]
  where
    azureReplay doneItem itemId expected = do
      let model = azureModel "gpt-5-mini" Nothing (\f -> f {mfBaseUrl = "https://example.invalid", mfInput = [TextModality]})
          completedItem = case j doneItem of
            A.Object object -> A.Object (KeyMap.insert "encrypted_content" "from-response-completed" object)
            other -> other
          events =
            [ A.object [("type", "response.output_item.added"), ("output_index", A.Number 0), ("item", A.object [("type", "reasoning"), ("id", A.String itemId), ("summary", A.toJSON ([] :: [A.Value]))])]
            , A.object [("type", "response.output_item.done"), ("output_index", A.Number 0), ("item", j doneItem)]
            , A.object [("type", "response.completed"), ("response", A.object [("id", "resp_test"), ("status", "completed"), ("output", A.toJSON [completedItem])])]
            ]
      (result, message, _) <- runEvents model defaultResponsesStreamOptions events
      result @?= Right ()
      let context = contextOf Nothing [userText "first", MAssistant message, userText "follow-up"] []
      input <- expectRight (convertResponsesMessages (responsesTargetOf model) context (Set.fromList ["azure"]) defaultConvertOptions)
      let reasoning = findType "reasoning" input
      (reasoning >>= atKey "id") @?= Just (A.String itemId)
      (reasoning >>= atKey "encrypted_content") @?= Just (A.String expected)

-- 流事件处理

streamTests :: TestTree
streamTests =
  testGroup
    "流事件处理"
    [ testCase "终止事件之前结束的流被拒绝" $ do
        (result, _, _) <- runEvents gpt5Mini defaultResponsesStreamOptions earlyEofEvents
        result @?= Left "OpenAI Responses stream ended before a terminal response event"
    , testCase "以 completed 结束但工具调用没收到 output_item.done 时被拒绝" $ do
        let events =
              [ j "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"bash\",\"arguments\":\"\"}}"
              , j "{\"type\":\"response.function_call_arguments.delta\",\"output_index\":0,\"item_id\":\"fc_1\",\"delta\":\"{\\\"command\\\":\\\"rm -rf /tmp/build\"}"
              , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_unfinished\",\"status\":\"completed\"}}"
              ]
        (result, _, _) <- runEvents gpt5Mini defaultResponsesStreamOptions events
        result @?= Left "OpenAI Responses stream completed with an unfinished tool call: bash (call_1|fc_1)"
    , testCase "缺 output_index 的并行工具调用被拒绝，而不是执行混淆的调用（#9974）" $ do
        let call n = "\"type\":\"function_call\",\"id\":\"fc_" <> n <> "\",\"call_id\":\"call_" <> n <> "\",\"name\":\"bash\""
            events =
              [ j ("{\"type\":\"response.output_item.added\",\"item\":{" <> call "a" <> ",\"arguments\":\"\"}}")
              , j "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_a\",\"delta\":\"{\\\"command\\\":\\\"echo a\\\"}\"}"
              , j ("{\"type\":\"response.output_item.added\",\"item\":{" <> call "b" <> ",\"arguments\":\"\"}}")
              , j "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_b\",\"delta\":\"{\\\"command\\\":\\\"echo b\\\"}\"}"
              , j ("{\"type\":\"response.output_item.done\",\"item\":{" <> call "a" <> ",\"arguments\":\"{\\\"command\\\":\\\"echo a\\\"}\"}}")
              , j ("{\"type\":\"response.output_item.done\",\"item\":{" <> call "b" <> ",\"arguments\":\"{\\\"command\\\":\\\"echo b\\\"}\"}}")
              , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_no_output_index\",\"status\":\"completed\"}}"
              ]
        (result, _, _) <- runEvents gpt5Mini defaultResponsesStreamOptions events
        result @?= Left "OpenAI Responses stream completed with an unfinished tool call: bash (call_a|fc_a)"
    , testCase "消息阶段：commentary 不定停止原因，final_answer 立刻定为 stop" $
        forM_
          [ (("commentary", "commentary"), [StopPending, StopPending])
          , (("final_answer", "final_answer"), [StopStop, StopStop])
          , (("commentary", "final_answer"), [StopPending, StopStop])
          ]
          $ \(phases, expected) -> do
            (result, message, blocks) <- runEvents gpt5Mini defaultResponsesStreamOptions (phasedEvents phases False)
            result @?= Right ()
            map (amStopReason . blockPartial) blocks @?= expected
            amStopReason message @?= StopStop
    , testCase "临时的 final_answer 停止原因被 incomplete 的终止原因替换" $ do
        (result, message, blocks) <- runEvents gpt5Mini defaultResponsesStreamOptions (phasedEvents ("final_answer", "final_answer") True)
        result @?= Right ()
        map (amStopReason . blockPartial) blocks @?= [StopStop, StopStop]
        amStopReason message @?= StopLength
    , testCase "completed：响应标识、stop 与扣除缓存后的用量" $ do
        (result, message, _) <-
          runEvents
            gpt5Mini
            defaultResponsesStreamOptions
            [j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_completed\",\"status\":\"completed\",\"usage\":{\"input_tokens\":20,\"output_tokens\":7,\"total_tokens\":27,\"input_tokens_details\":{\"cached_tokens\":2,\"cache_write_tokens\":3}}}}"]
        result @?= Right ()
        amResponseId message @?= Just "resp_completed"
        amStopReason message @?= StopStop
        amRawStopReason message @?= Just "completed"
        let usage = amUsage message
        (usageInput usage, usageOutput usage, usageCacheRead usage, usageCacheWrite usage, usageTotalTokens usage) @?= (15, 7, 2, 3, 27)
    , testCase "incomplete 的 max_output_tokens 是 length" $ do
        (result, message, _) <- runEvents gpt5Mini defaultResponsesStreamOptions [incompleteEvent "max_output_tokens"]
        result @?= Right ()
        amResponseId message @?= Just "resp_incomplete"
        amStopReason message @?= StopLength
        amRawStopReason message @?= Just "incomplete.max_output_tokens"
        let usage = amUsage message
        (usageInput usage, usageOutput usage, usageCacheRead usage, usageCacheWrite usage, usageTotalTokens usage) @?= (25, 12, 5, 0, 42)
    , testCase "内容过滤与未知的 incomplete 原因是不重试的错误" $
        forM_ ["content_filter", "max_time_limit"] $ \reason -> do
          (_, message, _) <- runEvents gpt5Mini defaultResponsesStreamOptions [incompleteEvent reason]
          amStopReason message @?= StopError
          amRawStopReason message @?= Just ("incomplete." <> reason)
          amErrorMessage message @?= Just ("Response incomplete: " <> reason)
    , testCase "failed 终止事件以提供商的错误失败" $ do
        (result, message, _) <-
          runEvents gpt5Mini defaultResponsesStreamOptions [j "{\"type\":\"response.failed\",\"response\":{\"id\":\"resp_failed\",\"status\":\"failed\",\"error\":{\"code\":\"server_error\",\"message\":\"boom\"}}}"]
        result @?= Left "server_error: boom"
        amRawStopReason message @?= Just "failed"
    , testCase "error 事件带错误码与消息" $ do
        (result, _, _) <- runEvents gpt5Mini defaultResponsesStreamOptions [j "{\"type\":\"error\",\"code\":\"bad\",\"message\":\"nope\"}"]
        result @?= Left "Error Code bad: nope"
    , testCase "output_item.done 时用完整参数替换部分参数" $ do
        let argumentsJson = "{\"path\":\"README.md\",\"content\":\"updated\"}"
        (result, message, blocks) <- runEvents gpt5Mini defaultResponsesStreamOptions (functionCallEvents argumentsJson)
        result @?= Right ()
        case amContent message of
          [AToolCall call] -> do
            tcArguments call @?= objectFromList [("path", "README.md"), ("content", "updated")]
            tcArgumentsError call @?= Nothing
          other -> assertFailure ("意外的内容：" <> show other)
        [call | BlockEvent {blockKind = ToolcallEnd call} <- blocks] @?= [call | AToolCall call <- amContent message]
    , testCase "畸形的最终参数标记为错误，不保留解析出的前缀（#10897）" $ do
        let argumentsJson = "{\"path\":\"README.md\",\"content\":\"updated\",\"mode\":.5}"
        (_, message, _) <- runEvents gpt5Mini defaultResponsesStreamOptions (functionCallEvents argumentsJson)
        case amContent message of
          [AToolCall call] -> do
            tcArguments call @?= KeyMap.empty
            assertBool "错误说明以收到的参数结尾" (maybe False (("Received arguments:\n" <> argumentsJson) `T.isSuffixOf`) (tcArgumentsError call))
          other -> assertFailure ("意外的内容：" <> show other)
    , testCase "记下被移除的推理条目及原因，不记 turn_boundary" $ do
        (result, message, _) <- terminalWithTransformations (Just (A.toJSON [prefixMismatch, turnBoundary, organizationMismatch])) False
        result @?= Right ()
        amStopReason message @?= StopStop
        map diagType (fromMaybe [] (amDiagnostics message)) @?= ["openai_input_transformations"]
        map diagDetails (fromMaybe [] (amDiagnostics message)) @?= [Just (transformations [prefixMismatch, organizationMismatch])]
    , testCase "incomplete 的回复也记下移除" $ do
        (_, message, _) <- terminalWithTransformations (Just (A.toJSON [prefixMismatch])) True
        amStopReason message @?= StopLength
        map diagDetails (fromMaybe [] (amDiagnostics message)) @?= [Just (transformations [prefixMismatch])]
    , testCase "保留 SDK 还不认识的原因" $ do
        let future = j "{\"type\":\"reasoning\",\"id\":\"rs_future\",\"action\":\"removed\",\"reason\":\"future_reason\"}"
        (_, message, _) <- terminalWithTransformations (Just (A.toJSON [future])) False
        map diagDetails (fromMaybe [] (amDiagnostics message)) @?= [Just (transformations [future])]
    , testCase "忽略 turn_boundary、其他变换与畸形的报告" $
        forM_
          [ Nothing
          , Just A.Null
          , Just (A.toJSON ([] :: [A.Value]))
          , Just (A.toJSON [turnBoundary, turnBoundary])
          , Just (j "{\"malformed\":true}")
          , Just (j "[null,\"rs_text\",{\"type\":\"message\",\"id\":\"msg_1\",\"action\":\"removed\",\"reason\":\"prefix_mismatch\"}]")
          , Just (j "[{\"type\":\"reasoning\",\"id\":\"rs_changed\",\"action\":\"changed\",\"reason\":\"prefix_mismatch\"}]")
          ]
          $ \report -> do
            (_, message, _) <- terminalWithTransformations report False
            amStopReason message @?= StopStop
            amDiagnostics message @?= Nothing
    , testCase "思考：摘要增量、摘要分段与最终的推理条目签名" $ do
        let events =
              [ j "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[]}}"
              , j "{\"type\":\"response.reasoning_summary_text.delta\",\"output_index\":0,\"delta\":\"plan\"}"
              , j "{\"type\":\"response.reasoning_summary_part.done\",\"output_index\":0}"
              , j "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"plan\"}],\"encrypted_content\":\"enc\"}}"
              , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"r\",\"status\":\"completed\"}}"
              ]
        (result, message, blocks) <- runEvents gpt5Mini defaultResponsesStreamOptions events
        result @?= Right ()
        blockKinds blocks @?= ["thinking_start", "thinking_delta", "thinking_delta", "thinking_end"]
        case amContent message of
          [AThinking block] -> do
            thText block @?= "plan"
            (thSignature block >>= \s -> atKey "encrypted_content" (j s)) @?= Just "enc"
          other -> assertFailure ("意外的内容：" <> show other)
    ]
  where
    earlyEofEvents =
      [ j "{\"type\":\"response.created\",\"response\":{\"id\":\"resp_early_eof\"}}"
      , j "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_early_eof\",\"summary\":[]}}"
      , j "{\"type\":\"response.reasoning_text.delta\",\"output_index\":0,\"delta\":\"partial reasoning before the stream ends\"}"
      ]
    incompleteEvent reason =
      j ("{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_incomplete\",\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"" <> reason <> "\"},\"usage\":{\"input_tokens\":30,\"output_tokens\":12,\"total_tokens\":42,\"input_tokens_details\":{\"cached_tokens\":5}}}}")
    phasedEvents (first, second) incomplete =
      [ j ("{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_phase\",\"role\":\"assistant\",\"status\":\"in_progress\",\"content\":[],\"phase\":\"" <> first <> "\"}}")
      , j ("{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_phase\",\"role\":\"assistant\",\"status\":\"completed\",\"content\":[{\"type\":\"output_text\",\"text\":\"answer\",\"annotations\":[]}],\"phase\":\"" <> second <> "\"}}")
      , if incomplete
          then j "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_phase\",\"status\":\"incomplete\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"}}}"
          else j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_phase\",\"status\":\"completed\"}}"
      ]
    functionCallEvents argumentsJson =
      [ j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_test\",\"call_id\":\"call_test\",\"name\":\"edit\",\"arguments\":\"\"}}"
      , j "{\"type\":\"response.function_call_arguments.delta\",\"delta\":\"{\\\"path\\\":\\\"README.md\\\"\"}"
      , j "{\"type\":\"response.function_call_arguments.delta\",\"delta\":\",\\\"content\\\":\\\"updated\\\"}\"}"
      , A.object [("type", "response.function_call_arguments.done"), ("arguments", A.String argumentsJson)]
      , A.object
          [ ("type", "response.output_item.done")
          , ("item", A.object [("type", "function_call"), ("id", "fc_test"), ("call_id", "call_test"), ("name", "edit"), ("arguments", A.String argumentsJson)])
          ]
      , j "{\"type\":\"response.completed\",\"sequence_number\":5,\"response\":{\"id\":\"resp_test\",\"status\":\"completed\"}}"
      ]
    prefixMismatch = j "{\"type\":\"reasoning\",\"id\":\"rs_edited\",\"action\":\"removed\",\"reason\":\"prefix_mismatch\"}"
    organizationMismatch = j "{\"type\":\"reasoning\",\"id\":\"rs_org\",\"action\":\"removed\",\"reason\":\"organization_mismatch\"}"
    turnBoundary = j "{\"type\":\"reasoning\",\"id\":\"rs_old_turn\",\"action\":\"removed\",\"reason\":\"turn_boundary\"}"
    transformations :: [A.Value] -> JsonObject
    transformations items = objectFromList [("transformations", A.toJSON items)]
    terminalWithTransformations report incomplete = do
      let response =
            objectFromList $
              [("id", "resp_transformations"), ("status", if incomplete then "incomplete" else "completed"), ("output", A.toJSON ([] :: [A.Value]))]
                ++ [("incomplete_details", j "{\"reason\":\"max_output_tokens\"}") | incomplete]
                ++ [("input_transformations", value) | Just value <- [report]]
      runEvents
        (openAIModel "gpt-6.2-sol" Nothing id)
        defaultResponsesStreamOptions
        [A.object [("type", if incomplete then "response.incomplete" else "response.completed"), ("response", A.Object response)]]

-- 请求

requestTests :: TestTree
requestTests =
  testGroup
    "请求"
    [ testCase "以 ChatGPT 登录时省略令牌共享拒绝的字段" $ do
        (_, request) <- requestWith gpt5Mini hiContext [completedEvent] (signInOptions "chatgpt-access-token")
        body "max_output_tokens" request @?= Nothing
        body "temperature" request @?= Nothing
        body "prompt_cache_retention" request @?= Nothing
    , testCase "显式提示缓存模式的模型以 ChatGPT 登录时省略 prompt_cache_options" $ do
        let model = openAIModel "gpt-5-mini" (Just emptyOpenAIResponsesCompat {orSupportsExplicitPromptCacheMode = Just True}) id
        (_, signIn) <- requestWith model hiContext [completedEvent] (signInOptions "chatgpt-access-token")
        (_, apiKey) <- requestWith model hiContext [completedEvent] (signInOptions "sk-proj-test")
        body "prompt_cache_options" signIn @?= Nothing
        body "prompt_cache_options" apiKey @?= Just (j "{\"ttl\":\"30m\"}")
    , testCase "API 密钥与其他兼容端点保留这些字段" $
        forM_ [("sk-proj-test", gpt5Mini), ("gateway-key", openAIModel "gpt-5-mini" Nothing (\f -> f {mfBaseUrl = "https://gateway.example.com/v1"}))] $ \(apiKey, model) -> do
          (_, request) <- requestWith model hiContext [completedEvent] (signInOptions apiKey)
          body "max_output_tokens" request @?= Just (A.Number 1000)
          body "temperature" request @?= Just (A.Number 0.5)
          body "prompt_cache_retention" request @?= Just "24h"
    , testCase "prompt_cache_key：默认与 enabled 发送，disabled 与 cacheRetention none 不发" $
        forM_
          [ (Nothing, Nothing, Just "session-123")
          , (Just PCKEnabled, Nothing, Just "session-123")
          , (Just PCKDisabled, Nothing, Nothing)
          , (Just PCKEnabled, Just CacheNone, Nothing)
          ]
          $ \(mode, retention, expected) -> do
            let model = responsesModel "test-proxy" "test-model" "https://proxy.example.com/v1" (Just emptyOpenAIResponsesCompat {orPromptCacheKeyMode = mode}) (\f -> f {mfReasoning = False})
            (_, request) <-
              requestWith model (contextOf Nothing [userText "hello"] []) [completedEvent] $ \o ->
                (withBase (\b -> b {prApiKey = Just "test-key"}) o) {streamSessionId = Just "session-123", streamCacheRetention = retention}
            body "prompt_cache_key" request @?= A.String <$> expected
    , testCase "请求被拒绝时附上 ChatGPT 用量的链接" $ do
        (fetch, _) <-
          fakeFetch 429 [("content-type", "application/json")] ["{\"error\":{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"Usage limit reached.\",\"type\":\"rate_limit_error\"}}"]
        message <- streamOpenAIResponses gpt5Mini hiContext (withBase (\b -> b {prApiKey = Just "test"}) (responsesOptions fetch)) >>= streamResult
        amStopReason message @?= StopError
        let text = fromMaybe "" (amErrorMessage message)
        assertBool "含错误码" ("subscription_sharing_usage_limit_exceeded" `T.isInfixOf` text)
        assertBool "含链接" ("Check your ChatGPT usage: https://chatgpt.com/settings/usage" `T.isInfixOf` text)
        assertBool "带前缀与状态" ("OpenAI API error (429): " `T.isPrefixOf` text)
    , testCase "流失败时附上 ChatGPT 用量的链接" $ do
        (fetch, _) <-
          fakeFetch
            200
            [("content-type", "text/event-stream")]
            ["event: response.failed\ndata: {\"type\":\"response.failed\",\"sequence_number\":0,\"response\":{\"id\":\"resp_failed\",\"status\":\"failed\",\"error\":{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"Usage limit reached.\"}}}\n\n"]
        message <- streamOpenAIResponses gpt5Mini hiContext (responsesOptions fetch) >>= streamResult
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "subscription_sharing_usage_limit_exceeded: Usage limit reached.\nCheck your ChatGPT usage: https://chatgpt.com/settings/usage"
    , testCase "非 JSON 的错误响应体：SDK 的消息带状态" $ do
        (fetch, _) <- fakeFetch 502 [] ["Bad gateway"]
        message <- streamOpenAIResponses gpt5Mini hiContext (responsesOptions fetch) >>= streamResult
        amErrorMessage message @?= Just "OpenAI API error (502): 502 Bad gateway"
    , testCase "Copilot 没请求推理时不发 reasoning（#2567）" $ do
        let model =
              responsesModel "github-copilot" "gpt-6-sol" "https://api.individual.githubcopilot.com" (Just emptyOpenAIResponsesCompat {orSupportsStrictMode = Just True}) $
                \f -> f {mfThinkingLevelMap = noneOffMap}
        (_, request) <- requestWith model hiContext [completedEvent] id
        body "reasoning" request @?= Nothing
        header "X-Initiator" request @?= Just "user"
        header "Openai-Intent" request @?= Just "conversation-edits"
    , testCase "转发 required 工具选择；additional_tools 条目里声明工具" $ do
        let model =
              openAIModel
                "gpt-5.6-luna"
                ( Just
                    emptyOpenAIResponsesCompat
                      { orSupportsStrictMode = Just True
                      , orSupportsOpenAIGrammarTools = Just True
                      , orSupportsAdditionalTools = Just True
                      , orSupportsToolSearch = Just True
                      , orSupportsMidConvoSystemMessages = Just True
                      , orSupportsExplicitPromptCacheMode = Just True
                      }
                )
                (\f -> f {mfThinkingLevelMap = noneOffMap})
            context = contextOf Nothing [userText "Do not call ping. Respond with text instead."] [tool "ping" [("value", "string")] ["value"] Nothing]
        (_, request) <- requestWith model context [completedEvent] (withExtra (\e -> e {orToolChoice = Just ResponseToolRequired}))
        body "tool_choice" request @?= Just "required"
        let input = listOf (body "input" request)
        length input @?= 2
        map (atKey "type") (take 1 input) @?= [Just "additional_tools"]
        (take 1 input >>= \item -> mapMaybe (atKey "name") (listOf (atKey "tools" item))) @?= ["ping"]
        body "tools" request @?= Nothing
    , testCase "Copilot 等兼容端点显式设置严格模式（#12286）" $
        forM_
          [ responsesModel "cloudflare-ai-gateway" "gpt-5.6-sol" "https://gateway.example/openai" (Just strictCompat) id
          , responsesModel "github-copilot" "gpt-5.3-codex" "https://api.individual.githubcopilot.com" (Just strictCompat) id
          ]
          $ \model -> do
            let context =
                  contextOf
                    Nothing
                    [userText "Use a tool."]
                    [ (tool "ordinary" [("path", "string")] ["path"] Nothing)
                    , tool "constrained" [("value", "string")] ["value"] (Just (JsonSchemaStrict StrictPrefer))
                    ]
            (_, request) <- requestWith model context [completedEvent] id
            [(atKey "name" t, atKey "strict" t) | t <- listOf (body "tools" request)]
              @?= [(Just "ordinary", Just (A.Bool False)), (Just "constrained", Just (A.Bool True))]
    , testCase "关闭映射为 none 的 OpenAI 模型在没请求推理时发 none" $
        forM_ ["gpt-5.4", "gpt-6-luna"] $ \modelId -> do
          (_, request) <- requestWith (openAIModel modelId (Just strictCompat) (\f -> f {mfThinkingLevelMap = noneOffMap})) hiContext [completedEvent] id
          body "reasoning" request @?= Just (j "{\"effort\":\"none\"}")
    , testCase "不支持关闭的 OpenAI 模型不发 reasoning" $ do
        let model = openAIModel "gpt-5" (Just strictCompat) (\f -> f {mfThinkingLevelMap = levelMap [("off", Nothing), ("minimal", Just "minimal")]})
        (_, request) <- requestWith model hiContext [completedEvent] id
        body "reasoning" request @?= Nothing
    , testCase "请求推理努力：发映射后的等级、摘要与加密推理" $ do
        (_, request) <- requestWith gpt54 hiContext [completedEvent] (withExtra (\e -> e {orReasoningEffort = Just OpenAIEffortHigh, orReasoningSummary = Just (Just SummaryDetailed)}))
        body "reasoning" request @?= Just (j "{\"effort\":\"high\",\"summary\":\"detailed\"}")
        body "include" request @?= Just (j "[\"reasoning.encrypted_content\"]")
    , testCase "官方 OpenAI 带会话时设置缓存亲和请求头" $ do
        (_, request) <- requestWith gpt54 hiContext [completedEvent] (\o -> o {streamSessionId = Just "session-123"})
        header "session-id" request @?= Just "session-123"
        header "session_id" request @?= Nothing
        header "x-client-request-id" request @?= Just "session-123"
    , testCase "prompt_cache_key 截到 OpenAI 的 64 个字符" $ do
        (_, request) <- requestWith gpt54 hiContext [completedEvent] (\o -> o {streamSessionId = Just (T.replicate 67 "x")})
        body "prompt_cache_key" request @?= Just (A.String (T.replicate 64 "x"))
    , testCase "代理端点同样设置缓存亲和请求头" $ do
        let model = responsesModel "opencode" "gpt-5.4" "https://proxy.example.com/v1" Nothing id
        (_, request) <- requestWith model hiContext [completedEvent] (\o -> o {streamSessionId = Just "session-123"})
        header "session-id" request @?= Just "session-123"
        header "x-client-request-id" request @?= Just "session-123"
    , testCase "OpenRouter 格式（配置或按网址检测）只发 x-session-id" $
        forM_
          [ responsesModel "proxy" "gpt-5.4" "https://proxy.example.com/v1" (Just emptyOpenAIResponsesCompat {orSessionAffinityFormat = Just SAFOpenRouter}) id
          , responsesModel "openrouter" "gpt-5.4" "https://openrouter.ai/api/v1" Nothing id
          ]
          $ \model -> do
            (_, request) <- requestWith model hiContext [completedEvent] (\o -> o {streamSessionId = Just "session-proxy"})
            header "session-id" request @?= Nothing
            header "x-client-request-id" request @?= Nothing
            header "x-session-id" request @?= Just "session-proxy"
            body "session_id" request @?= Nothing
            body "prompt_cache_key" request @?= Just "session-proxy"
    , testCase "openai-nosession 格式只发 x-client-request-id" $ do
        let model = responsesModel "opencode" "gpt-5.4" "https://opencode.ai/inference/openai/v1" (Just emptyOpenAIResponsesCompat {orSessionAffinityFormat = Just SAFNoSession}) id
        (_, request) <- requestWith model hiContext [completedEvent] (\o -> o {streamSessionId = Just "session-opencode"})
        header "session-id" request @?= Nothing
        header "x-client-request-id" request @?= Just "session-opencode"
        header "x-session-id" request @?= Nothing
        body "prompt_cache_key" request @?= Just "session-opencode"
    , testCase "显式请求头覆盖默认的缓存亲和请求头" $ do
        (_, request) <-
          requestWith gpt54 hiContext [completedEvent] $ \o ->
            (withBase (\b -> b {prHeaders = Just (ProviderHeaders [("session-id", Just "override-session"), ("x-client-request-id", Just "override-request")])}) o)
              { streamSessionId = Just "session-123"
              }
        header "session-id" request @?= Just "override-session"
        header "x-client-request-id" request @?= Just "override-request"
    , testCase "cacheRetention none 时不发缓存亲和请求头" $ do
        (_, request) <- requestWith gpt54 hiContext [completedEvent] (\o -> o {streamSessionId = Just "session-123", streamCacheRetention = Just CacheNone})
        header "session-id" request @?= Nothing
        header "x-client-request-id" request @?= Nothing
    , testCase "按请求与返回的服务层级计价（#10034）" $
        forM_
          [ ("gpt-5.4", TierPriority, "priority", 2, (2.5, 15))
          , ("gpt-5.5", TierPriority, "priority", 2.5, (5, 30))
          , ("gpt-5.5", TierFlex, "flex", 0.5, (5, 30))
          , ("gpt-6-luna", TierPriority, "fast", 2, (0.1, 0.5))
          , ("gpt-6-luna", TierFast, "fast", 2, (0.1, 0.5))
          ]
          $ \(modelId, requested, returned, multiplier, (inputPrice, outputPrice)) -> do
            let model = openAIModel modelId Nothing (\f -> f {mfCost = zeroCost {mcInput = inputPrice, mcOutput = outputPrice}})
                event =
                  A.object
                    [ ("type", "response.completed")
                    , ( "response"
                      , A.object
                          [ ("status", "completed")
                          , ("service_tier", A.String returned)
                          , ("usage", j "{\"input_tokens\":100000,\"output_tokens\":100000,\"total_tokens\":200000,\"input_tokens_details\":{\"cached_tokens\":0}}")
                          ]
                      )
                    ]
            (message, _) <- requestWith model hiContext [event] (withExtra (\e -> e {orServiceTier = Just (Just requested)}))
            let cost = usageCost (amUsage message)
                close a b = abs (a - b) < 1e-12
            assertBool "输入成本" (close (costInput cost) (inputPrice * multiplier * 0.1))
            assertBool "输出成本" (close (costOutput cost) (outputPrice * multiplier * 0.1))
            assertBool "总成本" (close (costTotal cost) ((inputPrice + outputPrice) * multiplier * 0.1))
    , testCase "默认发 max_output_tokens，模型声明不支持时不发" $ do
        (_, sent) <- requestWith gpt54 hiContext [completedEvent] (\o -> o {streamMaxTokens = Just 1024})
        body "max_output_tokens" sent @?= Just (A.Number 1024)
        let model = openAIModel "gpt-5.4" (Just strictCompat {orSupportsMaxOutputTokens = Just False}) id
        (_, omitted) <- requestWith model hiContext [completedEvent] (\o -> o {streamMaxTokens = Just 1024})
        body "max_output_tokens" omitted @?= Nothing
    , testCase "按顺序把解析出的事件交给 onProviderStreamEvent；流提前结束时以错误结束" $ do
        events <- newIORef []
        (fetch, _) <-
          fakeFetch
            200
            []
            [ sseBody
                [ j "{\"type\":\"response.created\",\"sequence_number\":0,\"response\":{\"id\":\"resp_wrapper_early_eof\"}}"
                , j "{\"type\":\"response.output_item.added\",\"sequence_number\":1,\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_wrapper_early_eof\",\"summary\":[]}}"
                , j "{\"type\":\"response.reasoning_text.delta\",\"sequence_number\":2,\"output_index\":0,\"content_index\":0,\"item_id\":\"rs_wrapper_early_eof\",\"delta\":\"partial reasoning\"}"
                ]
            ]
        let options = (responsesOptions fetch) {streamOnProviderStreamEvent = Just (\event model -> modifyIORef' events (++ [(atKey "type" event, modelInfoId model)]))}
        stream' <- streamOpenAIResponses gpt5Mini hiContext options
        first <- awaitStart stream'
        case first of
          StreamStarted _ -> pure ()
          SetupFailed message -> assertFailure ("准备阶段失败：" <> show (amErrorMessage message))
        message <- streamResult stream'
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "OpenAI Responses stream ended before a terminal response event"
        readIORef events
          >>= (@?= [(Just "response.created", "gpt-5-mini"), (Just "response.output_item.added", "gpt-5-mini"), (Just "response.reasoning_text.delta", "gpt-5-mini")])
    , testCase "每次失败的尝试都交给 onResponse（#12376）" $ do
        responses <- newIORef []
        (fetch, recorded) <- fakeFetch 429 [("content-type", "application/json"), ("retry-after", "0"), ("x-request-id", "req-1")] ["{\"error\":{\"message\":\"rate limited\",\"type\":\"rate_limit_error\",\"code\":429}}"]
        let model = responsesModel "test" "test-model" "http://127.0.0.1:9" Nothing (\f -> f {mfReasoning = False})
            options = withBase (\b -> b {prApiKey = Just "test-key", prMaxRetries = Just 1, prOnResponse = Just (\r _ -> modifyIORef' responses (++ [r]))}) (responsesOptions fetch)
        message <- streamOpenAIResponses model (contextOf Nothing [userText "hi"] []) options >>= streamResult
        amStopReason message @?= StopError
        readIORef recorded >>= (@?= 2) . length
        seen <- readIORef responses
        map responseStatus seen @?= [429, 429]
        (seen >>= \r -> [lookup "retry-after" (responseHeaders r), lookup "x-request-id" (responseHeaders r)]) @?= concat (replicate 2 [Just "0", Just "req-1"])
    , testCase "没有密钥但请求头带 authorization 时照常请求" $ do
        (_, request) <-
          requestWith gpt5Mini hiContext [completedEvent] $
            withBase (\b -> b {prApiKey = Nothing, prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer custom")])})
        header "authorization" request @?= Just "Bearer custom"
        recordedUrl request @?= "https://api.openai.com/v1/responses"
    , testCase "没有密钥也没有认证请求头时失败" $ do
        (fetch, recorded) <- fakeFetch 200 [] []
        message <- streamOpenAIResponses gpt5Mini hiContext (withBase (\b -> b {prApiKey = Nothing}) (responsesOptions fetch)) >>= streamResult
        amErrorMessage message @?= Just "No API key for provider: openai"
        readIORef recorded >>= (@?= 0) . length
    ]
  where
    strictCompat = emptyOpenAIResponsesCompat {orSupportsStrictMode = Just True}
    signInOptions apiKey o =
      (withBase (\b -> b {prApiKey = Just apiKey}) o)
        { streamMaxTokens = Just 1000
        , streamTemperature = Just 0.5
        , streamCacheRetention = Just CacheLong
        }

-- configuration_update

midConvoEffortTests :: TestTree
midConvoEffortTests =
  testGroup
    "对话中途的努力等级"
    [ testCase "reasoning.effort 保持不变，等级变化时只在末尾追加条目" $ do
        first <- runOpenAI [userText "one"] (Just OpenAIEffortHigh) "sk-test" midModel False
        second <- runOpenAI [userText "one", MAssistant (snd first), userText "two"] (Just OpenAIEffortHigh) "sk-test" midModel False
        third <- runOpenAI [userText "one", MAssistant (snd first), userText "two", MAssistant (snd second), userText "three"] (Just OpenAIEffortLow) "sk-test" midModel False
        inputOf (fst first) @?= [j "{\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"one\"}]}", update "high"]
        forM_ [first, second, third] $ \(request, _) -> at ["reasoning", "effort"] (recordedBody request) @?= Just "medium"
        take (length (inputOf (fst first))) (inputOf (fst second)) @?= inputOf (fst first)
        take (length (inputOf (fst second))) (inputOf (fst third)) @?= inputOf (fst second)
        filter isUpdate (inputOf (fst third)) @?= [update "high", update "high", update "low"]
        drop (length (inputOf (fst third)) - 1) (inputOf (fst third)) @?= [update "low"]
        map (amProviderThinkingLevel . snd) [first, second, third] @?= [Just "high", Just "high", Just "low"]
    , testCase "工具循环里改变的等级用于下一条回复" $ do
        call <- runOpenAI [userText "one"] (Just OpenAIEffortHigh) "sk-test" midModel True
        afterTool <- runOpenAI [userText "one", MAssistant (snd call), toolResult "call_1|fc_1" "lookup" "result"] (Just OpenAIEffortLow) "sk-test" midModel False
        take (length (inputOf (fst call))) (inputOf (fst afterTool)) @?= inputOf (fst call)
        let tailItems = drop (length (inputOf (fst afterTool)) - 2) (inputOf (fst afterTool))
        map (atKey "type") tailItems @?= [Just "function_call_output", Just "configuration_update"]
        (tailItems >>= maybe [] pure . atKey "call_id") @?= ["call_1"]
        drop 1 tailItems @?= [update "low"]
        amProviderThinkingLevel (snd afterTool) @?= Just "low"
    , testCase "只在这个模型记录过等级的回复之前放条目" $ do
        (_, unstamped) <- runOpenAI [userText "one"] (Just OpenAIEffortHigh) "sk-test" (midModelWith emptyOpenAIResponsesCompat) False
        let otherProvider = unstamped {amProvider = "opencode", amProviderThinkingLevel = Just "high"}
            otherModel = unstamped {amModel = "gpt-6-sol", amProviderThinkingLevel = Just "high"}
            recorded = unstamped {amProviderThinkingLevel = Just "high"}
        (request, _) <-
          runOpenAI
            [ userText "one"
            , MAssistant unstamped
            , userText "two"
            , MAssistant otherProvider
            , userText "three"
            , MAssistant otherModel
            , userText "four"
            , MAssistant recorded
            , userText "five"
            ]
            (Just OpenAIEffortLow)
            "sk-test"
            midModel
            False
        map kindOf (inputOf request)
          @?= ["user", "message", "user", "message", "user", "message", "user", "configuration_update", "message", "user", "configuration_update"]
        filter isUpdate (inputOf request) @?= [update "high", update "low"]
    , testCase "以 ChatGPT 登录、关掉兼容开关或关闭思考时以 reasoning.effort 发送等级" $
        forM_
          [ ("chatgpt-access-token", midModel, Just OpenAIEffortLow, "low")
          , ("sk-test", midModelWith emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just False}, Just OpenAIEffortLow, "low")
          , ("sk-test", midModel, Nothing, "none")
          ]
          $ \(apiKey, model, level, effort) -> do
            (_, first) <- runOpenAI [userText "one"] (Just OpenAIEffortHigh) apiKey model False
            (request, message) <- runOpenAI [userText "one", MAssistant first, userText "two"] level apiKey model False
            at ["reasoning", "effort"] (recordedBody request) @?= Just (A.String effort)
            any isUpdate (inputOf request) @?= False
            amProviderThinkingLevel message @?= Nothing
    ]
  where
    midModelWith compat =
      openAIModel "gpt-6-luna" (Just compat) $ \f ->
        f
          { mfInput = [TextModality]
          , mfThinkingLevelMap = levelMap [("off", Just "none"), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Just "xhigh"), ("max", Just "max")]
          }
    midModel = midModelWith emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just True}
    update effort = A.object [("type", "configuration_update"), ("reasoning", A.object [("effort", A.String effort)])]
    isUpdate item = atKey "type" item == Just "configuration_update"
    inputOf request = listOf (body "input" request)
    kindOf item = case (atKey "type" item, atKey "role" item) of
      (Just (A.String kind), _) -> kind
      (_, Just (A.String role)) -> role
      _ -> ""
    runOpenAI messages effort apiKey model withToolCall = do
      let item
            | withToolCall = j "{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"lookup\",\"arguments\":\"{}\",\"status\":\"completed\"}"
            | otherwise = j "{\"type\":\"message\",\"id\":\"msg_resp_1\",\"role\":\"assistant\",\"status\":\"completed\",\"content\":[{\"type\":\"output_text\",\"text\":\"answer\",\"annotations\":[]}]}"
          events =
            [ j "{\"type\":\"response.created\",\"response\":{\"id\":\"resp_1\"}}"
            , A.object [("type", "response.output_item.added"), ("output_index", A.Number 0), ("item", item)]
            , A.object [("type", "response.output_item.done"), ("output_index", A.Number 0), ("item", item)]
            , j "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"status\":\"completed\"}}"
            ]
      (message, request) <-
        requestWith model (contextOf Nothing messages []) events $ \o ->
          withExtra (\e -> e {orReasoningEffort = effort}) (withBase (\b -> b {prApiKey = Just apiKey}) o)
      assertBool ("不应出错：" <> show (amErrorMessage message)) (amStopReason message /= StopError)
      pure (request, message)

-- xAI

xaiTests :: TestTree
xaiTests =
  testGroup
    "xAI Responses"
    [ testCase "用 /responses、Bearer 认证与 xAI 兼容的请求字段" $ do
        (_, request) <-
          requestWith grok45 (contextOf (Just "You are a careful coding assistant.") [userText "hello"] []) [completedEvent] $ \o ->
            withExtra
              (\e -> e {orReasoningEffort = Just OpenAIEffortMedium})
              (withBase (\b -> b {prApiKey = Just "xai-test-token"}) o)
                { streamSessionId = Just "pi-session-123"
                , streamCacheRetention = Just CacheLong
                }
        recordedUrl request @?= "https://api.x.ai/v1/responses"
        header "authorization" request @?= Just "Bearer xai-test-token"
        header "user-agent" request @?= Just (formatUserAgent Nothing)
        header "session-id" request @?= Just "pi-session-123"
        header "session_id" request @?= Nothing
        body "model" request @?= Just "grok-4.5"
        body "store" request @?= Just (A.Bool False)
        body "stream" request @?= Just (A.Bool True)
        body "prompt_cache_key" request @?= Just "pi-session-123"
        at ["reasoning", "effort"] (recordedBody request) @?= Just "medium"
        body "include" request @?= Just (j "[\"reasoning.encrypted_content\"]")
        body "prompt_cache_retention" request @?= Nothing
        assertBool "系统提示作为 developer 条目" $
          j "{\"role\":\"developer\",\"content\":\"You are a careful coding assistant.\"}" `elem` listOf (body "input" request)
    , testCase "没有努力等级时也请求加密推理" $ do
        (_, request) <- requestWith grok45 (contextOf Nothing [userText "hello"] []) [completedEvent] id
        body "include" request @?= Just (j "[\"reasoning.encrypted_content\"]")
        body "reasoning" request @?= Nothing
    , testCase "Grok 4.7 的 xhigh 与 Grok 4.3 的 low" $ do
        (_, xhigh) <- requestWith (grok "grok-4.7" xaiMap) hiContext [completedEvent] (withExtra (\e -> e {orReasoningEffort = Just OpenAIEffortXhigh}))
        at ["reasoning", "effort"] (recordedBody xhigh) @?= Just "xhigh"
        let grok43Map = levelMap [("off", Just "none"), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Just "xhigh"), ("max", Nothing)]
        (_, low) <- requestWith (grok "grok-4.3" grok43Map) hiContext [completedEvent] (withExtra (\e -> e {orReasoningEffort = Just OpenAIEffortLow}))
        at ["reasoning", "effort"] (recordedBody low) @?= Just "low"
        body "include" low @?= Just (j "[\"reasoning.encrypted_content\"]")
    , testCase "Responses 请求默认用白泽的 User-Agent，显式请求头可以覆盖" $ do
        let openai = responsesModel "openai" "grok-4.5" "https://api.openai.com/v1" Nothing (\f -> f {mfThinkingLevelMap = xaiMap})
        (message, request) <- requestWith openai hiContext [completedEvent] (withBase (\b -> b {prApiKey = Just "test-token"}))
        amStopReason message @?= StopStop
        header "user-agent" request @?= Just (formatUserAgent Nothing)
        (_, custom) <- requestWith grok45 hiContext [completedEvent] (withBase (\b -> b {prHeaders = Just (ProviderHeaders [("User-Agent", Just "custom-agent")])}))
        header "user-agent" custom @?= Just "custom-agent"
    ]
  where
    xaiMap = levelMap [("off", Nothing), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Just "xhigh"), ("max", Nothing)]
    grok modelId levels =
      responsesModel "xai" modelId "https://api.x.ai/v1" (Just emptyOpenAIResponsesCompat {orSupportsLongCacheRetention = Just False}) (\f -> f {mfThinkingLevelMap = levels})
    grok45 = grok "grok-4.5" xaiMap

-- Azure

azureOptions :: Fetch -> ApiStreamOptions 'AzureOpenAIResponses
azureOptions fetch =
  (streamOptions (AzureOpenAIResponsesExtra (OpenAIResponsesExtra Nothing Nothing Nothing Nothing) Nothing Nothing Nothing Nothing))
    { streamBase = defaultRequestOptions {prApiKey = Just "test-api-key", prFetch = Just fetch}
    }

withAzureBaseUrl :: Text -> ApiStreamOptions 'AzureOpenAIResponses -> ApiStreamOptions 'AzureOpenAIResponses
withAzureBaseUrl url = withExtra (\e -> e {azBaseUrl = Just url})

azureRequest :: Model 'AzureOpenAIResponses -> TranscriptContext -> [A.Value] -> (ApiStreamOptions 'AzureOpenAIResponses -> ApiStreamOptions 'AzureOpenAIResponses) -> IO (AssistantMessage, [RecordedRequest])
azureRequest model context events adjust = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] [sseBody events]
  message <- streamAzureOpenAIResponses model context (adjust (azureOptions fetch)) >>= streamResult
  requests <- readIORef recorded
  pure (message, requests)

azureTests :: TestTree
azureTests =
  testGroup
    "Azure OpenAI Responses"
    [ testCase "基础网址规范化" $
        forM_
          [ ("https://marc-quicktests-resource.cognitiveservices.azure.com", "https://marc-quicktests-resource.cognitiveservices.azure.com/openai/v1")
          , ("https://marc-quicktests-resource.ai.azure.com", "https://marc-quicktests-resource.ai.azure.com/openai/v1")
          , ("https://my-resource.openai.azure.com", "https://my-resource.openai.azure.com/openai/v1")
          , ("https://my-resource.cognitiveservices.azure.com/openai", "https://my-resource.cognitiveservices.azure.com/openai/v1")
          , ("https://my-resource.cognitiveservices.azure.com/openai/v1", "https://my-resource.cognitiveservices.azure.com/openai/v1")
          , ("https://my-resource.services.ai.azure.com/openai/v1/responses", "https://my-resource.services.ai.azure.com/openai/v1")
          , ("https://my-proxy.example.com/v1", "https://my-proxy.example.com/v1")
          , ("https://my-resource.openai.azure.com/openai?api-version=2024-12-01", "https://my-resource.openai.azure.com/openai/v1")
          , ("https://my-proxy.example.com/v1?custom=true", "https://my-proxy.example.com/v1?custom=true")
          ]
          $ \(input, expected) -> do
            resolved <- resolveAzureBaseUrl "" Nothing Nothing (Just (Map.fromList [("AZURE_OPENAI_BASE_URL", input)]))
            resolved @?= expected
    , testCase "由 AZURE_OPENAI_RESOURCE_NAME 构造默认网址，请求带 api-version" $ do
        (_, requests) <- azureRequest gpt4oMiniAzure helloContext [completedEvent] (withBase (\b -> b {prEnv = Just (Map.fromList [("AZURE_OPENAI_RESOURCE_NAME", "my-resource")])}))
        map recordedUrl requests @?= ["https://my-resource.openai.azure.com/openai/v1/responses?api-version=v1"]
        map (header "api-key") requests @?= [Just "test-api-key"]
        map (body "model") requests @?= [Just "gpt-4o-mini"]
    , testCase "非法的基础网址以错误结束" $ do
        (message, requests) <- azureRequest gpt4oMiniAzure helloContext [completedEvent] (withBase (\b -> b {prEnv = Just (Map.fromList [("AZURE_OPENAI_BASE_URL", "not-a-url")])}))
        amStopReason message @?= StopError
        assertBool "错误消息" (maybe False ("Invalid Azure OpenAI base URL" `T.isInfixOf`) (amErrorMessage message))
        length requests @?= 0
    , testCase "prompt_cache_key 截到 64 个字符，store 为 false" $ do
        (_, requests) <-
          azureRequest gpt4oMiniAzure helloContext [completedEvent] $ \o ->
            (withAzureBaseUrl "https://my-resource.openai.azure.com" o) {streamSessionId = Just (T.replicate 67 "x")}
        map (body "prompt_cache_key") requests @?= [Just (A.String (T.replicate 64 "x"))]
        map (body "store") requests @?= [Just (A.Bool False)]
    , testCase "supportsStrictMode 为 false 时不发 strict" $ do
        let model = azureModel "gpt-4o-mini" (Just emptyOpenAIResponsesCompat {orSupportsStrictMode = Just False}) (\f -> f {mfReasoning = False})
            context = contextOf Nothing [userText "hello"] [tool "preferred" [("value", "string")] ["value"] (Just (JsonSchemaStrict StrictPrefer))]
        (_, requests) <- azureRequest model context [completedEvent] (withAzureBaseUrl "https://my-resource.openai.azure.com")
        [atKey "strict" t | request <- requests, t <- listOf (body "tools" request)] @?= [Nothing]
    , testCase "按顺序转发解析出的事件，再归一化回复" $ do
        seen <- newIORef []
        let events =
              [ j "{\"type\":\"response.created\",\"sequence_number\":0,\"response\":{\"id\":\"resp_azure\"}}"
              , j "{\"type\":\"response.completed\",\"sequence_number\":1,\"response\":{\"id\":\"resp_azure\",\"status\":\"completed\"}}"
              ]
        (message, _) <-
          azureRequest gpt4oMiniAzure helloContext events $ \o ->
            (withAzureBaseUrl "https://my-resource.openai.azure.com" o) {streamOnProviderStreamEvent = Just (\event model -> modifyIORef' seen (++ [(event, modelInfoId model)]))}
        readIORef seen >>= (@?= [(event, "gpt-4o-mini") | event <- events])
        amStopReason message @?= StopStop
        amResponseId message @?= Just "resp_azure"
    , testCase "默认用白泽的 User-Agent，显式请求头可以覆盖" $ do
        (_, requests) <- azureRequest gpt4oMiniAzure helloContext [completedEvent] (withAzureBaseUrl "https://my-resource.openai.azure.com")
        map (header "user-agent") requests @?= [Just (formatUserAgent Nothing)]
        (_, custom) <-
          azureRequest gpt4oMiniAzure helloContext [completedEvent] $
            withBase (\b -> b {prHeaders = Just (ProviderHeaders [("User-Agent", Just "custom-agent")])}) . withAzureBaseUrl "https://my-resource.openai.azure.com"
        map (header "user-agent") custom @?= [Just "custom-agent"]
    , testCase "转发专属的工具选择并保留工具定义" $ do
        let context = contextOf Nothing [userText "Summarize this"] [tool "read" [("path", "string")] ["path"] Nothing]
            model = azureModel "test-deployment" Nothing (\f -> f {mfBaseUrl = "http://127.0.0.1:9/openai/v1", mfReasoning = False})
        (_, requests) <- azureRequest model context [completedEvent] (withExtra (\e -> e {azResponses = (azResponses e) {orToolChoice = Just ResponseToolRequired}}))
        map (body "tool_choice") requests @?= [Just "required"]
        map (length . listOf . body "tools") requests @?= [1]
    , testCase "统一接口的工具选择换算后转发" $ do
        let context = contextOf Nothing [userText "Summarize this"] [tool "read" [("path", "string")] ["path"] Nothing]
            model = azureModel "test-deployment" Nothing (\f -> f {mfBaseUrl = "http://127.0.0.1:9/openai/v1", mfReasoning = False})
        (fetch, recorded) <- fakeFetch 200 [] [sseBody [completedEvent]]
        let options = (streamOptions (SimpleExtra (Just ToolChoiceNone) Nothing Nothing Nothing)) {streamBase = defaultRequestOptions {prApiKey = Just "test-key", prFetch = Just fetch}}
        _ <- streamAzureOpenAIResponsesSimple model context options >>= streamResult
        requests <- readIORef recorded
        map (body "tool_choice") requests @?= [Just "none"]
        map (length . listOf . body "tools") requests @?= [1]
        map recordedUrl requests @?= ["http://127.0.0.1:9/openai/v1/responses?api-version=v1"]
    , testCase "每次失败的尝试都交给 onResponse" $ do
        responses <- newIORef []
        (fetch, recorded) <- fakeFetch 429 [("retry-after", "0"), ("x-request-id", "req-1")] ["{\"error\":{\"message\":\"rate limited\",\"type\":\"rate_limit_error\",\"code\":429}}"]
        let model = azureModel "test-model" Nothing (\f -> f {mfBaseUrl = "http://127.0.0.1:9", mfReasoning = False})
            options = withBase (\b -> b {prMaxRetries = Just 1, prOnResponse = Just (\r _ -> modifyIORef' responses (++ [r]))}) (azureOptions fetch)
        message <- streamAzureOpenAIResponses model helloContext options >>= streamResult
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Azure OpenAI API error (429): {\"code\":429,\"message\":\"rate limited\",\"type\":\"rate_limit_error\"}"
        readIORef recorded >>= (@?= 2) . length
        readIORef responses >>= (@?= [429, 429]) . map responseStatus
    ]
  where
    gpt4oMiniAzure = azureModel "gpt-4o-mini" Nothing (\f -> f {mfReasoning = False})
    helloContext = contextOf Nothing [userText "hello"] []
