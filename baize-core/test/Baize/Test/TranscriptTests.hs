-- Transcript 的测试，对应上游 test/system-message-replay.test.ts 与 test/transcript-tool-changes.test.ts。
--
-- transcript-tool-changes 的大部分用例断言的是各提供商的请求载荷（Anthropic、OpenAI Responses、
-- Kimi 等），属于 baize-ai；这里只移植纯函数『resolveTranscriptTools』的用例，以及那些载荷用例
-- 背后依赖的转录层结论（折叠后的系统提示、各传输的顶层工具边界）。
module Baize.Test.TranscriptTests (tests) where

import Baize.Json (JsonObject, objectFromList)
import Baize.Text (getSystemMessageText, renderSystemMessageUpdate)
import Baize.Transcript
import Baize.Types
import Data.Aeson (Value (..))
import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Transcript"
    [ replayTests
    , toolChangeTests
    , extraTests
    ]

-- 构造工具与消息的小工具

-- | 参数为空对象模式的工具，描述默认为『名字 tool』，同上游测试里的 tool()。
tool :: Text -> Tool
tool name = toolWith name (name <> " tool")

toolWith :: Text -> Text -> Tool
toolWith name description = Tool name description emptyObjectSchema Nothing

emptyObjectSchema :: JsonObject
emptyObjectSchema = objectFromList [("type", String "object"), ("properties", Object mempty)]

-- | 只有文字内容的系统消息。
system :: Text -> Int -> SystemMessage
system content timestamp =
  SystemMessage
    { smContent = SystemText content
    , smSections = []
    , smToolsAdded = []
    , smToolsRemoved = []
    , smTimestamp = timestamp
    }

user :: Text -> Int -> Message
user content timestamp = MUser (UserMessage (UserText content) timestamp)

assistantText :: Text -> Int -> Message
assistantText content timestamp =
  MAssistant
    (pendingAssistantMessage "anthropic-messages" "anthropic" "claude" timestamp)
      { amContent = [AText (TextContent content Nothing)]
      , amStopReason = StopStop
      }

roles :: [Message] -> [Text]
roles = map messageRole

normalized :: [Message] -> TranscriptContext
normalized messages = normalizeContext (Context Nothing messages [])

-- | 断言转录的工具解析结果，按字段比较（TranscriptTools 没有 Eq 实例）。
assertTools :: String -> TranscriptTools -> [Tool] -> Int -> Assertion
assertTools label result expectedTools expectedFolded = do
  assertEqual (label <> "：顶层工具") expectedTools (requestTools result)
  assertEqual (label <> "：已吸收的系统消息数") expectedFolded (foldedSystemMessages result)

-- system-message-replay.test.ts

-- 上游测试共用的转录：开头的提示带两个片段与一个工具，之后追加一条指令，最后修补片段并替换工具。
replayTranscript :: TranscriptContext
replayTranscript =
  normalized
    [ MSystem
        (system "base" 10)
          { smSections = [("a", Just "<a>1</a>"), ("b", Just "<b>1</b>")]
          , smToolsAdded = [tool "first"]
          }
    , user "hello" 11
    , MSystem (system "also do this" 12)
    , assistantText "ok" 13
    , MSystem updateMessage
    ]

updateMessage :: SystemMessage
updateMessage =
  (system "" 14)
    { smSections = [("a", Just "<a>2</a>"), ("b", Nothing), ("c", Just "<c>1</c>")]
    , smToolsRemoved = [ToolReference "first"]
    , smToolsAdded = [tool "second"]
    }

replayTests :: TestTree
replayTests =
  testGroup
    "系统消息回放"
    [ testCase "把内容、片段与工具回放成一条开头的系统消息" do
        let messages = transcriptMessages replayTranscript
        getCurrentSystemMessage messages
          @?= Just
            SystemMessage
              { smContent = SystemText "base\n\nalso do this"
              , smSections = [("a", Just "<a>2</a>"), ("c", Just "<c>1</c>")]
              , smToolsAdded = [tool "second"]
              , smToolsRemoved = []
              , smTimestamp = 10
              }
        getCurrentSystemPrompt messages @?= "base\n\nalso do this\n\n<a>2</a>\n\n<c>1</c>"
    , testCase "折叠后只在回放出的开头之后保留非系统消息，且折叠是幂等的" do
        let collapsed = collapseSystemMessages replayTranscript
        roles (transcriptMessages collapsed) @?= ["system", "user", "assistant"]
        transcriptMessages (collapseSystemMessages collapsed) @?= transcriptMessages collapsed
    , testCase "没有系统消息的转录回放为空" do
        let context = normalized [user "hi" 1]
        getCurrentSystemMessage (transcriptMessages context) @?= Nothing
        getCurrentSystemPrompt (transcriptMessages context) @?= ""
        transcriptMessages (collapseSystemMessages context) @?= transcriptMessages context
    , testCase "没有开头消息的转录里，迟来的完整修补回放为提示" do
        let context =
              normalized
                [ user "old session" 1
                , MSystem (system "" 2) {smSections = [("preamble", Just "You are pi.")], smToolsAdded = [tool "x"]}
                ]
        getCurrentSystemPrompt (transcriptMessages context) @?= "You are pi."
        case transcriptMessages (collapseSystemMessages context) of
          MSystem headMessage : _ -> smToolsAdded headMessage @?= [tool "x"]
          other -> assertFailure ("折叠后的第一条应是系统消息，实际是 " <> show (roles other))
    , testCase "渲染完整的提示与带框的更新" do
        case transcriptMessages replayTranscript of
          MSystem leading : _ -> getSystemMessageText leading @?= "base\n\n<a>1</a>\n\n<b>1</b>"
          _ -> assertFailure "转录应以系统消息开头"
        renderSystemMessageUpdate updateMessage
          @?= "Updated system prompt section \"a\":\n\n<a>2</a>\n\n\
              \Removed system prompt section \"b\".\n\n\
              \Updated system prompt section \"c\":\n\n<c>1</c>"
    , testCase "把旧式的提示与工具字段归一化成开头的系统消息" do
        let messages = [user "hi" 1]
        transcriptMessages (normalizeContext (Context Nothing messages [])) @?= messages
        transcriptMessages (normalizeContext (Context (Just "") messages [])) @?= messages
        transcriptMessages (normalizeContext (Context (Just "be brief") messages [tool "a"]))
          @?= MSystem (system "be brief" 0) {smToolsAdded = [tool "a"]} : messages
    , testCase "比较工具声明只看声明给模型的字段" do
        -- 上游在比较前去掉可执行字段与值为 undefined 的字段；Haskell 的工具是纯数据，没有这些字段。
        assertBool "同一声明应相等" (declarationsEqual (tool "a") (tool "a"))
        assertBool "描述不同应不等" (not (declarationsEqual (tool "a") (toolWith "a" "changed")))
        assertBool
          "约束采样设置不同应不等"
          (not (declarationsEqual (tool "a") (tool "a") {toolConstrainedSampling = Just (JsonSchemaStrict StrictPrefer)}))
    , testCase "定义变了的工具算作先移除后加入" do
        let changes = getToolStateChanges [tool "a", tool "b"] [toolWith "b" "changed", tool "c"]
        toolsAdded changes @?= [toolWith "b" "changed", tool "c"]
        toolsRemoved changes @?= [ToolReference "a", ToolReference "b"]
        let unchanged = getToolStateChanges [tool "a"] [tool "a"]
        toolsAdded unchanged @?= []
        toolsRemoved unchanged @?= []
    , testCase "检测非增量的工具历史与重定义" do
        let messages = transcriptMessages replayTranscript
        hasNonAdditiveToolChanges messages @?= True
        hasToolRedefinitions messages @?= False
        let additive =
              [ MSystem (system "" 1) {smToolsAdded = [tool "a"]}
              , MSystem (system "" 2) {smToolsAdded = [tool "b"]}
              ]
        hasNonAdditiveToolChanges additive @?= False
        let redeclared =
              [ MSystem (system "" 1) {smToolsAdded = [tool "a"]}
              , MSystem (system "" 2) {smToolsAdded = [toolWith "a" "changed"]}
              ]
        hasNonAdditiveToolChanges redeclared @?= True
        hasToolRedefinitions redeclared @?= True
    ]

-- transcript-tool-changes.test.ts

baseTool, lateTool, dropTool :: Tool
baseTool = tool "base_tool"
lateTool = tool "late_tool"
dropTool = tool "drop_tool"

-- 上游的 context：开头的提示带两个片段，之后的更新替换 rules、删除 docs，并把 base_tool 换成 late_tool。
changeContext :: [Message]
changeContext =
  [ MSystem
      (system "base prompt" 0)
        { smSections = [("rules", Just "<rules>\nold rules\n</rules>"), ("docs", Just "<docs>\nread docs\n</docs>")]
        , smToolsAdded = [baseTool]
        }
  , user "before" 1
  , MSystem
      (system "updated guidance" 2)
        { smSections = [("rules", Just "<rules>\nnew rules\n</rules>"), ("docs", Nothing)]
        , smToolsRemoved = [ToolReference "base_tool"]
        , smToolsAdded = [lateTool]
        }
  ]

-- 上游的 additionContext：之后的更新只新增工具。
additionContext :: [Message]
additionContext =
  [ MSystem (system "base prompt" 0) {smToolsAdded = [baseTool]}
  , user "before" 1
  , MSystem (system "updated guidance" 2) {smToolsAdded = [lateTool]}
  ]

-- 上游 captureToolHistory 每一步之后的转录：最初的工具、移除 drop_tool、随后两次加载。
toolHistorySteps :: [[Message]]
toolHistorySteps = drop 1 (scanl (++) initial steps)
  where
    initial = [MSystem (system "base prompt" 0) {smToolsAdded = [baseTool, dropTool]}]
    steps =
      [ [user "first" 1]
      , [MSystem (system "" 2) {smToolsRemoved = [ToolReference "drop_tool"]}, user "after removal" 3]
      , [MSystem (system "" 4) {smToolsAdded = [lateTool]}, user "after first load" 5]
      , [MSystem (system "" 6) {smToolsAdded = [tool "later_tool"]}, user "after second load" 7]
      ]

toolChangeTests :: TestTree
toolChangeTests =
  testGroup
    "转录工具变化"
    [ testCase "按传输解析顶层工具的边界" do
        -- #10940：移除与重声明只把边界移动一次，单纯的新增留在原处。
        let messages =
              [ MSystem (system "base prompt" 0) {smToolsAdded = [baseTool, dropTool]}
              , MSystem (system "" 1) {smToolsRemoved = [ToolReference "drop_tool"]}
              , MSystem (system "" 2) {smToolsAdded = [dropTool]}
              , MSystem (system "" 3) {smToolsAdded = [lateTool {toolDescription = "x"}]}
              , MSystem (system "" 4) {smToolsAdded = [lateTool {toolDescription = "y"}]}
              ]
        assertTools "前两条，additions" (resolveTranscriptTools (take 2 messages) ToolSupportAdditions) [baseTool] 2
        -- Kimi K3 会忽略被移除后又被声明的工具，所以重新加入的 drop_tool 移动了边界；其后新增的 late_tool 不动。
        assertTools "前四条，additions" (resolveTranscriptTools (take 4 messages) ToolSupportAdditions) [baseTool, dropTool] 3
        -- late_tool 的重定义把边界移到它所在的消息。
        assertTools
          "全部，additions"
          (resolveTranscriptTools messages ToolSupportAdditions)
          [baseTool, dropTool, lateTool {toolDescription = "y"}]
          5
        assertTools "全部，changes" (resolveTranscriptTools messages ToolSupportChanges) [] 0
        assertTools
          "全部，none"
          (resolveTranscriptTools messages ToolSupportNone)
          [baseTool, dropTool, lateTool {toolDescription = "y"}]
          5
    , testCase "没有原生支持时把更新折进开头的系统提示" do
        -- 上游 Anthropic、OpenAI Responses 与 OpenAI 兼容三个『folds ... without native support』用例的转录层部分。
        let collapsed = transcriptMessages (resolveTranscript False (normalized changeContext))
        getCurrentSystemPrompt collapsed @?= "base prompt\n\nupdated guidance\n\n<rules>\nnew rules\n</rules>"
        getCurrentTools collapsed @?= [lateTool]
        roles collapsed @?= ["system", "user"]
        -- 原生支持对话中途系统消息时原样保留。
        transcriptMessages (resolveTranscript True (normalized changeContext)) @?= changeContext
    , testCase "只做新增的传输在移除之后的每次加载里保持顶层工具不变" do
        -- #10940：Kimi 工具消息与合成的工具搜索都无法移除工具，移除只改写一次前缀。
        let additions = map (`resolveTranscriptTools` ToolSupportAdditions) toolHistorySteps
        case additions of
          beforeRemoval : afterRemoval -> do
            assertTools "移除之前" beforeRemoval [baseTool, dropTool] 1
            mapM_ (\result -> assertTools "移除之后" result [baseTool] 2) afterRemoval
          [] -> assertFailure "应有四步"
        -- 每一步都在系统消息里就地声明工具的传输从不使用顶层列表。
        mapM_
          (\messages -> assertTools "changes" (resolveTranscriptTools messages ToolSupportChanges) [] 0)
          toolHistorySteps
        case reverse toolHistorySteps of
          lastStep : _ -> getCurrentTools lastStep @?= [baseTool, lateTool, tool "later_tool"]
          [] -> assertFailure "应有四步"
    , testCase "只有新增时新工具留在原处，不支持变化的传输把它们放进顶层" do
        -- 对应 Kimi 的锚定新增用例与 Kimi Coding Highspeed、Kimi K2 的顶层工具用例。
        assertTools "additions" (resolveTranscriptTools additionContext ToolSupportAdditions) [baseTool] 1
        assertTools "none" (resolveTranscriptTools additionContext ToolSupportNone) [baseTool, lateTool] 2
        -- 对应 OpenAI additional_tools 的用例：顶层不声明任何工具。
        assertTools "changes" (resolveTranscriptTools additionContext ToolSupportChanges) [] 0
        hasNonAdditiveToolChanges additionContext @?= False
    , testCase "被移除的工具再次声明后重新可用" do
        let messages =
              [ MSystem (system "base prompt" 0) {smToolsAdded = [baseTool, dropTool]}
              , MSystem (system "" 1) {smToolsRemoved = [ToolReference "drop_tool"]}
              , MSystem (system "" 2) {smToolsAdded = [dropTool]}
              , user "go" 3
              ]
        getCurrentTools messages @?= [baseTool, dropTool]
        hasNonAdditiveToolChanges messages @?= True
    , testCase "同名重定义替换旧定义，并算作非增量变化" do
        let redefined = baseTool {toolDescription = "changed"}
            messages =
              [ MSystem (system "base prompt" 0) {smToolsAdded = [baseTool]}
              , user "before" 1
              , MSystem (system "" 2) {smToolsRemoved = [ToolReference "base_tool"], smToolsAdded = [redefined]}
              ]
        getCurrentTools messages @?= [redefined]
        getDeclaredTools messages @?= [redefined]
        hasNonAdditiveToolChanges messages @?= True
        assertTools "additions" (resolveTranscriptTools messages ToolSupportAdditions) [redefined] 2
    ]

-- 上游没有直接覆盖、但实现里有明确语义的情形。

extraTests :: TestTree
extraTests =
  testGroup
    "补充用例"
    [ testCase "同一条系统消息里两次声明同名而定义不同的工具也算重定义" do
        -- 上游逐个工具登记声明，同一条消息里的第二次声明会与第一次比较。
        let messages = [MSystem (system "" 1) {smToolsAdded = [tool "a", toolWith "a" "changed"]}]
        hasToolRedefinitions messages @?= True
        hasNonAdditiveToolChanges messages @?= True
        let same = [MSystem (system "" 1) {smToolsAdded = [tool "a"]}, MSystem (system "" 2) {smToolsAdded = [tool "a"]}]
        hasToolRedefinitions same @?= False
        -- 定义相同的重声明仍然不是只做新增的传输能回放的。
        hasNonAdditiveToolChanges same @?= True
    , testCase "同一条消息里先移除后加入；移除后再加入的工具排到末尾" do
        let messages =
              [ MSystem (system "" 1) {smToolsAdded = [tool "a", tool "b"]}
              , MSystem (system "" 2) {smToolsRemoved = [ToolReference "a"], smToolsAdded = [toolWith "a" "new"]}
              ]
        getCurrentTools messages @?= [tool "b", toolWith "a" "new"]
        -- 原位替换保持首次声明的位置。
        getCurrentTools [MSystem (system "" 1) {smToolsAdded = [tool "a", tool "b", toolWith "a" "new"]}]
          @?= [toolWith "a" "new", tool "b"]
    , testCase "已声明的工具按首次声明的顺序，后来的同名声明替换前一次" do
        let messages =
              [ MSystem (system "" 1) {smToolsAdded = [tool "a", tool "b"]}
              , MSystem (system "" 2) {smToolsRemoved = [ToolReference "a", ToolReference "b"]}
              , MSystem (system "" 3) {smToolsAdded = [toolWith "a" "again"]}
              ]
        getDeclaredTools messages @?= [toolWith "a" "again", tool "b"]
        getCurrentTools messages @?= [toolWith "a" "again"]
    , testCase "片段被删除后再设置会排到末尾" do
        let messages =
              [ MSystem (system "p" 1) {smSections = [("a", Just "A1"), ("b", Just "B1")]}
              , MSystem (system "" 2) {smSections = [("a", Nothing)]}
              , MSystem (system "" 3) {smSections = [("a", Just "A2"), ("b", Just "B2")]}
              ]
        getCurrentSystemPrompt messages @?= "p\n\nB2\n\nA2"
    , testCase "文本块形式的系统内容用换行连接" do
        let message = (system "" 5) {smContent = SystemTextBlocks [TextContent "one" Nothing, TextContent "two" Nothing]}
        getCurrentSystemPrompt [MSystem message, MSystem (system "three" 6)] @?= "one\ntwo\n\nthree"
    , testCase "只有工具、没有提示的系统消息也会回放" do
        let messages = [MSystem (system "" 7) {smToolsAdded = [tool "a"]}]
        fmap smToolsAdded (getCurrentSystemMessage messages) @?= Just [tool "a"]
        fmap smTimestamp (getCurrentSystemMessage messages) @?= Just 7
        getCurrentSystemPrompt messages @?= ""
        transcriptMessages (normalizeContext (Context Nothing [] [tool "a"]))
          @?= [MSystem (system "" 0) {smToolsAdded = [tool "a"]}]
    , testCase "开头的系统消息可以单独取出或去掉" do
        let leading = system "base" 0
            messages = [MSystem leading, user "hi" 1, MSystem (system "later" 2)]
        getInitialSystemMessage messages @?= Just leading
        withoutInitialSystemMessage messages @?= drop 1 messages
        getInitialSystemMessage (drop 1 messages) @?= Nothing
        withoutInitialSystemMessage (drop 1 messages) @?= drop 1 messages
        systemMessagesOf messages @?= [leading, system "later" 2]
    , testCase "自定义角色的消息在折叠时原样保留" do
        let custom = MCustom "note" (String "memo")
            context = normalized [MSystem (system "base" 0), custom, MSystem (system "more" 1), user "hi" 2]
        roles (transcriptMessages (collapseSystemMessages context)) @?= ["system", "note", "user"]
        getCurrentSystemPrompt (transcriptMessages context) @?= "base\n\nmore"
    , testCase "ToolSupportAdditions 在没有开头系统消息时不吸收任何消息" do
        let messages = [user "hi" 0, MSystem (system "" 1) {smToolsAdded = [tool "a"]}]
        assertTools "additions" (resolveTranscriptTools messages ToolSupportAdditions) [] 0
        assertTools "none" (resolveTranscriptTools messages ToolSupportNone) [tool "a"] 1
    ]
