-- Estimate 的测试：上下文词元数的估算（上游 test/context-estimate.test.ts 与 utils/estimate.ts）。
module Baize.Test.EstimateTests (tests) where

import Baize.Api (ApiKind (..))
import Baize.Estimate
import Baize.Json (JsonObject, JsonValue, objectFromList)
import Baize.ModelSchema (zeroCost)
import Baize.Options (simpleStreamOptions, streamMaxTokens)
import Baize.SimpleOptions (buildBaseOptions)
import Baize.Types
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Estimate"
    [ upstreamTests
    , usageTests
    , messageTests
    , jsonLengthTests
    ]

-- 估算结果的四个字段，便于整体比较。
summary :: ContextUsageEstimate -> (Int, Int, Int, Maybe Int)
summary estimate =
  (estimateTokens estimate, estimateUsageTokens estimate, estimateTrailingTokens estimate, estimateLastUsageIndex estimate)

-- 只有总数的用量。
usageWithTotal :: Int -> Usage
usageWithTotal total = zeroUsage {usageInput = total, usageTotalTokens = total}

userText :: Int -> Text -> Message
userText timestamp text = MUser UserMessage {umContent = UserText text, umTimestamp = timestamp}

textBlock :: Text -> TextContent
textBlock text = TextContent {txText = text, txSignature = Nothing}

-- 内容为 "kept"、带用量的助手消息。
assistantWith :: Int -> Usage -> StopReason -> Message
assistantWith timestamp usage stopReason =
  MAssistant
    (pendingAssistantMessage "openai-responses" "openai" "test-model" timestamp)
      { amContent = [AText (textBlock "kept")]
      , amUsage = usage
      , amStopReason = stopReason
      }

assistant :: Int -> Int -> Message
assistant timestamp total = assistantWith timestamp (usageWithTotal total) StopStop

-- 只含内容块的助手消息。
assistantContent :: [AssistantContent] -> Message
assistantContent content =
  MAssistant (pendingAssistantMessage "openai-responses" "openai" "test-model" 0) {amContent = content, amStopReason = StopStop}

toolCall :: Text -> JsonObject -> AssistantContent
toolCall name arguments =
  AToolCall
    ToolCall
      { tcId = "call-1"
      , tcName = name
      , tcArguments = arguments
      , tcThoughtSignature = Nothing
      , tcNamespace = Nothing
      , tcArgumentsError = Nothing
      }

systemMessage :: Text -> [Tool] -> [ToolReference] -> Message
systemMessage prompt added removed =
  MSystem
    SystemMessage
      { smContent = SystemText prompt
      , smSections = []
      , smToolsAdded = added
      , smToolsRemoved = removed
      , smTimestamp = 0
      }

-- 上游测试里的模型：上下文窗口 10000，输出上限 8000。
testModel :: Model 'CustomApi
testModel =
  CustomModel
    "openai-responses"
    ModelFields
      { mfId = "test-model"
      , mfName = "Test Model"
      , mfProvider = "openai"
      , mfBaseUrl = "https://api.openai.com/v1"
      , mfInput = []
      , mfInputLimits = Nothing
      , mfCost = zeroCost
      , mfHeaders = []
      , mfRank = Nothing
      , mfLabel = Nothing
      , mfReasoning = False
      , mfThinkingLevelMap = Nothing
      , mfPromptCache = Nothing
      , mfContextWindow = 10_000
      , mfMaxTokens = 8_000
      , mfSamplingParams = Nothing
      , mfSamplingParamsByThinkingLevel = Nothing
      }

-- 统一接口不给 maxTokens 时，基础选项里的输出上限。
baseMaxTokens :: Context -> Maybe Int
baseMaxTokens context =
  streamMaxTokens (buildBaseOptions testModel (transcriptMessages (normalizeContext context)) Nothing simpleStreamOptions)

contextOf :: Maybe Text -> [Message] -> Context
contextOf systemPrompt messages = Context {contextSystemPrompt = systemPrompt, contextMessages = messages, contextTools = []}

upstreamTests :: TestTree
upstreamTests =
  testGroup
    "上游用例"
    [ testCase "限制输出时新文字按 3.5 个字符一个词元预留（#10497）" do
        let context = contextOf Nothing [assistant 100 2_000, userText 200 (T.replicate 3_500 "x")]
        summary (estimateContextTokens (transcriptMessages (normalizeContext context))) @?= (3_000, 2_000, 1_000, Just 0)
        baseMaxTokens context @?= Just 2_904
    , testCase "前面插入了更新的消息后，忽略过时的助手用量" do
        let context =
              contextOf
                (Just "system")
                [userText 200 "summary", assistant 100 9_500, userText 300 (T.replicate 4_000 "x")]
        summary (estimateContextTokens (transcriptMessages (normalizeContext context))) @?= (1_149, 0, 1_149, Nothing)
        baseMaxTokens context @?= Just 4_755
    , testCase "对插入的上下文作出回复后，重新使用助手用量" do
        let messages =
              [ userText 200 "summary"
              , assistant 100 9_500
              , userText 300 "new prompt"
              , assistant 400 2_000
              , userText 500 "tail"
              ]
        summary (estimateContextTokens messages) @?= (2_002, 2_000, 2, Just 3)
    ]

usageTests :: TestTree
usageTests =
  testGroup
    "助手用量"
    [ testCase "calculateContextTokens 优先用总数" do
        calculateContextTokens zeroUsage {usageInput = 1, usageOutput = 2, usageTotalTokens = 100} @?= 100
    , testCase "calculateContextTokens 在总数为 0 时把各部分相加" do
        calculateContextTokens zeroUsage {usageInput = 1, usageOutput = 2, usageCacheRead = 3, usageCacheWrite = 4} @?= 10
    , testCase "总数为 0 时用各部分之和作为用量" do
        let usage = zeroUsage {usageInput = 50, usageOutput = 10}
        summary (estimateContextTokens [assistantWith 1 usage StopStop]) @?= (60, 60, 0, Just 0)
    , testCase "取消或出错的回复不提供用量" do
        let messages =
              [ assistant 1 1_000
              , assistantWith 2 (usageWithTotal 5_000) StopAborted
              , assistantWith 3 (usageWithTotal 6_000) StopError
              ]
        -- 后两条各按内容 "kept" 估算为 2 个词元。
        summary (estimateContextTokens messages) @?= (1_004, 1_000, 4, Just 0)
    , testCase "用量为零的回复不提供用量" do
        let messages = [assistant 1 1_000, assistantWith 2 zeroUsage StopStop]
        summary (estimateContextTokens messages) @?= (1_002, 1_000, 2, Just 0)
    , testCase "时间戳与前缀中最新的相同时用量仍然适用" do
        let messages = [userText 100 "hi", assistant 100 700]
        summary (estimateContextTokens messages) @?= (700, 700, 0, Just 1)
    , testCase "没有可用的用量时全部估算" do
        let messages = [userText 1 "abcdefg", assistant 2 0]
        summary (estimateContextTokens messages) @?= (4, 0, 4, Nothing)
    , testCase "空转录估算为 0" do
        summary (estimateContextTokens []) @?= (0, 0, 0, Nothing)
    ]

messageTests :: TestTree
messageTests =
  testGroup
    "单条消息"
    [ testCase "文字按 UTF-16 码元数向上取整" do
        estimateTextTokens "" @?= 0
        estimateTextTokens "abc" @?= 1
        estimateTextTokens "abcd" @?= 2
        estimateTextTokens "abcdefg" @?= 2
        -- 表情符号占两个 UTF-16 码元。
        estimateTextTokens (T.replicate 7 "😀") @?= 4
        estimateTextTokens (T.replicate 7 "汉") @?= 2
    , testCase "图片按 4800 个字符估算" do
        let image = UImage ImageContent {icData = "AAAA", icMimeType = "image/png"}
            user = MUser UserMessage {umContent = UserBlocks [UText (textBlock "abc"), image], umTimestamp = 0}
        -- ceil((3 + 4800) / 3.5) = 1373
        estimateMessageTokens user @?= 1_373
    , testCase "工具结果与用户消息一样估算" do
        let result =
              MToolResult
                ToolResultMessage
                  { trToolCallId = "call-1"
                  , trToolName = "read"
                  , trContent = [UText (textBlock (T.replicate 35 "x")), UImage ImageContent {icData = "", icMimeType = "image/png"}]
                  , trDetails = Nothing
                  , trUsage = Nothing
                  , trNestedCalls = Nothing
                  , trIsError = False
                  , trTimestamp = 0
                  , trDurationMs = Nothing
                  }
        -- ceil((35 + 4800) / 3.5) = 1382
        estimateMessageTokens result @?= 1_382
    , testCase "助手消息把文字、思考与工具调用的字符数相加后再取整" do
        let content =
              [ AText (textBlock "hello")
              , AThinking ThinkingContent {thText = "think", thSignature = Nothing, thRedacted = False}
              , toolCall "read" (objectFromList [("path", A.String "a.txt")])
              ]
        -- 5 + 5 + 4 + len('{"path":"a.txt"}') = 30，ceil(30 / 3.5) = 9
        estimateMessageTokens (assistantContent content) @?= 9
    , testCase "系统消息计入提示、片段、新增与移除的工具" do
        let tool =
              Tool
                { toolName = "read"
                , toolDescription = "读取文件"
                , toolParameters =
                    objectFromList
                      [("type", A.String "object"), ("properties", A.object [("path", A.object [("type", A.String "string")])])]
                , toolConstrainedSampling = Nothing
                }
        -- 提示 "system"：2；工具声明 109 个字符：32；移除 '[{"name":"old"}]' 16 个字符：5。
        estimateMessageTokens (systemMessage "system" [tool] [ToolReference "old"]) @?= 39
        -- 没有工具时只有提示。
        estimateMessageTokens (systemMessage "system" [] []) @?= 2
    , testCase "系统消息的片段接在提示之后" do
        let message =
              MSystem
                SystemMessage
                  { smContent = SystemText "abc"
                  , smSections = [("a", Just "defg"), ("b", Nothing)]
                  , smToolsAdded = []
                  , smToolsRemoved = []
                  , smTimestamp = 0
                  }
        -- "abc\n\ndefg" 共 9 个字符：3 个词元。
        estimateMessageTokens message @?= 3
    , testCase "工具声明带上约束采样配置" do
        let grammarTool = Tool "r" "d" (objectFromList []) (Just (GrammarConstrained [(OpenAILark, "start: x")]))
            schemaTool = Tool "r" "d" (objectFromList []) (Just (JsonSchemaStrict StrictPrefer))
        -- 127 个字符：37；111 个字符：32。
        estimateMessageTokens (systemMessage "" [grammarTool] []) @?= 37
        estimateMessageTokens (systemMessage "" [schemaTool] []) @?= 32
    , testCase "自定义角色的消息不占词元" do
        estimateMessageTokens (MCustom "note" (A.object [("text", A.String "很长的内容")])) @?= 0
    ]

-- 断言工具调用参数按 JSON.stringify 序列化后正好是这么长：
-- 用工具名把总字符数补到 7 的倍数，再多补一个字符，两次取整的结果只有长度精确相等时才都对。
assertArgumentsLength :: String -> JsonObject -> Int -> Assertion
assertArgumentsLength label arguments expected = do
  let rounds = expected `div` 7 + 1
      padding = 7 * rounds - expected
      tokensWithName extra = estimateMessageTokens (assistantContent [toolCall (T.replicate (padding + extra) "n") arguments])
  assertEqual (label <> "（不多）") (2 * rounds) (tokensWithName 0)
  assertEqual (label <> "（不少）") (2 * rounds + 1) (tokensWithName 1)

numbers :: [JsonValue]
numbers = map A.Number [1.5e300, 1.23e-18, 0.000001, -2.5, 12345.678, 1e-7, 123e20, 1e21, 0.1]

jsonLengthTests :: TestTree
jsonLengthTests =
  testGroup
    "参数的序列化长度与 JSON.stringify 一致"
    [ testCase "字符串的转义" do
        -- JSON.stringify({s: "a\"b\\c\n\u0001\b\f\t<>&\u007f\u2028é😀/"}).length === 38
        assertArgumentsLength
          "转义"
          (objectFromList [("s", A.String "a\"b\\c\n\SOH\b\f\t<>&\DEL\x2028é😀/")])
          38
    , testCase "数字的定点与指数形式" do
        -- JSON.stringify({a:0.01,b:1e21,c:1.5,d:100,e:-0,f:1e-7,g:123456789012}).length === 68
        assertArgumentsLength
          "数字"
          ( objectFromList
              [ ("a", A.Number 0.01)
              , ("b", A.Number 1e21)
              , ("c", A.Number 1.5)
              , ("d", A.Number 100)
              , ("e", A.Number (-0))
              , ("f", A.Number 1e-7)
              , ("g", A.Number 123456789012)
              ]
          )
          68
    , testCase "数组里的各种值" do
        -- 数字依次是 1.5e+300、1.23e-18、0.000001、-2.5、12345.678、1e-7、1.23e+22、1e+21、0.1。
        assertArgumentsLength
          "数组"
          (objectFromList [("x", A.toJSON (numbers ++ [A.Null, A.Bool True, A.Bool False]))])
          89
    , testCase "嵌套的对象、空数组与非 ASCII 键" do
        -- JSON.stringify({a:{b:[1,{c:"x"}],"键":"值"},e:[]}).length === 40
        assertArgumentsLength
          "嵌套"
          ( objectFromList
              [ ("a", A.object [("b", A.toJSON [A.Number 1, A.object [("c", A.String "x")]]), ("键", A.String "值")])
              , ("e", A.toJSON ([] :: [JsonValue]))
              ]
          )
          40
    , testCase "空参数对象是两个字符" do
        assertArgumentsLength "空对象" (objectFromList []) 2
    ]
