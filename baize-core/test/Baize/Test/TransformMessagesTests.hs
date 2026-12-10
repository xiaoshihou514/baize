-- TransformMessages 的测试，对应上游 test/transform-messages-cross-model-thinking.test.ts、
-- test/transform-messages-copilot-openai-to-anthropic.test.ts，并补上孤立工具调用的合成结果、
-- 出错与取消消息的丢弃、图片降级与出错工具结果的图片拆分。
module Baize.Test.TransformMessagesTests (tests) where

import Baize.Json (JsonObject, objectFromList)
import Baize.ModelSchema (Modality (..))
import Baize.TransformMessages
import Baize.Types
import Data.Aeson (Value (..))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: TestTree
tests =
  testGroup
    "TransformMessages"
    [ crossModelThinkingTests
    , copilotTests
    , orphanToolCallTests
    , failedAssistantTests
    , sameModelTests
    , imageTests
    , splitErrorImageTests
    , propertyTests
    ]

-- 目标模型与构造消息的小工具

-- | 一个请求目标：输入模态、提供商、API、模型 id。
data Target = Target
  { targetInput :: [Modality]
  , targetProvider :: Text
  , targetApi :: Text
  , targetModel :: Text
  }

-- | 以固定的合成时间戳调用『transformMessages』。
transformFor :: Target -> Maybe (Text -> Text) -> [Message] -> [Message]
transformFor target normalize =
  transformMessages
    (targetInput target)
    (targetProvider target)
    (targetApi target)
    (targetModel target)
    normalize
    syntheticTimestamp

syntheticTimestamp :: Int
syntheticTimestamp = 999

-- 上游 cross-model-thinking 用例的目标：sference 上的 Kimi K3。
kimi :: Target
kimi = Target [TextModality, ImageModality] "sference" "openai-completions" "moonshotai/Kimi-K3"

-- 上游 copilot 用例的目标：GitHub Copilot 上的 Claude Sonnet 4.6。
copilotClaude :: Target
copilotClaude = Target [TextModality, ImageModality] "github-copilot" "anthropic-messages" "claude-sonnet-4.6"

-- | 与 anthropic.ts 一致的工具调用 id 归一化：非 [a-zA-Z0-9_-] 的字符换成下划线，最多 64 个字符。
anthropicNormalizeToolCallId :: Text -> Text
anthropicNormalizeToolCallId = T.take 64 . T.map (\c -> if allowed c then c else '_')
  where
    allowed c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

assistantFrom :: Text -> Text -> Text -> [AssistantContent] -> StopReason -> AssistantMessage
assistantFrom api provider model content stopReason =
  (pendingAssistantMessage api provider model 0) {amContent = content, amStopReason = stopReason}

-- | 某个目标模型自己产生的助手消息。
assistantOf :: Target -> [AssistantContent] -> StopReason -> Message
assistantOf target content stopReason =
  MAssistant (assistantFrom (targetApi target) (targetProvider target) (targetModel target) content stopReason)

-- | 别的模型产生的助手消息。
foreignAssistant :: [AssistantContent] -> StopReason -> Message
foreignAssistant content stopReason = MAssistant (assistantFrom "openai-responses" "github-copilot" "gpt-5" content stopReason)

userText :: Text -> Message
userText content = MUser (UserMessage (UserText content) 0)

userBlocks :: [UserContentBlock] -> Message
userBlocks blocks = MUser (UserMessage (UserBlocks blocks) 0)

textBlock :: Text -> AssistantContent
textBlock value = AText (TextContent value Nothing)

thinking :: Text -> Maybe Text -> AssistantContent
thinking value signature = AThinking (ThinkingContent value signature False)

arguments :: [(Text, Text)] -> JsonObject
arguments = objectFromList . map (fmap String)

call :: Text -> Text -> [(Text, Text)] -> ToolCall
call callId name args = ToolCall callId name (arguments args) Nothing Nothing Nothing

toolCallBlock :: Text -> Text -> [(Text, Text)] -> AssistantContent
toolCallBlock callId name args = AToolCall (call callId name args)

toolResultMessage :: Text -> Text -> [UserContentBlock] -> Bool -> ToolResultMessage
toolResultMessage callId name content isError =
  ToolResultMessage
    { trToolCallId = callId
    , trToolName = name
    , trContent = content
    , trDetails = Nothing
    , trUsage = Nothing
    , trNestedCalls = Nothing
    , trIsError = isError
    , trTimestamp = 0
    , trDurationMs = Nothing
    }

toolResult :: Text -> Text -> Text -> Message
toolResult callId name output = MToolResult (toolResultMessage callId name [plain output] False)

-- | 上游给孤立调用补的结果。
synthetic :: Text -> Text -> Message
synthetic callId name =
  MToolResult
    (toolResultMessage callId name [plain "No result provided"] True) {trTimestamp = syntheticTimestamp}

systemText :: Text -> Message
systemText content = MSystem (SystemMessage (SystemText content) [] [] [] 0)

plain :: Text -> UserContentBlock
plain value = UText (TextContent value Nothing)

image :: Text -> UserContentBlock
image payload = UImage (ImageContent payload "image/png")

assistantContents :: [Message] -> [[AssistantContent]]
assistantContents messages = [amContent message | MAssistant message <- messages]

-- transform-messages-cross-model-thinking.test.ts

crossModelThinkingTests :: TestTree
crossModelThinkingTests =
  testGroup
    "其他模型的思考"
    [ testCase "不把另一个模型可读的思考当成文字发出" do
        -- 上游 #10995。
        let glm =
              MAssistant
                ( assistantFrom
                    "openai-completions"
                    "sference"
                    "zai-org/GLM-5.3"
                    [ thinking "The user asks about ECONNRESET. Candidates: proxy, IPv6, TLS." (Just "reasoning_content")
                    , textBlock "Let me check the TLS versions."
                    , toolCallBlock "call_1" "bash" [("command", "curl -v")]
                    ]
                    StopToolUse
                )
            messages = [userText "Why does curl work but node fails?", glm, toolResult "call_1" "bash" "TLSv1.2"]
        assistantContents (transformFor kimi Nothing messages)
          @?= [[textBlock "Let me check the TLS versions.", toolCallBlock "call_1" "bash" [("command", "curl -v")]]]
    , testCase "模型交替时只保留目标模型的思考" do
        let signed value = thinking value (Just "reasoning_content")
            replyFrom model content = MAssistant (assistantFrom "openai-completions" "sference" model content StopStop)
            messages =
              [ userText "1"
              , replyFrom "moonshotai/Kimi-K3" [signed "kimi 1", textBlock "a"]
              , userText "2"
              , replyFrom "zai-org/GLM-5.3" [signed "glm 1", textBlock "b"]
              , userText "3"
              , replyFrom "moonshotai/Kimi-K3" [signed "kimi 2", textBlock "c"]
              , userText "4"
              , replyFrom "zai-org/GLM-5.3" [signed "glm 2", textBlock "d"]
              , userText "hi"
              ]
        assistantContents (transformFor kimi Nothing messages)
          @?= [ [signed "kimi 1", textBlock "a"]
              , [textBlock "b"]
              , [signed "kimi 2", textBlock "c"]
              , [textBlock "d"]
              ]
    ]

-- transform-messages-copilot-openai-to-anthropic.test.ts

copilotTests :: TestTree
copilotTests =
  testGroup
    "Copilot 会话从 OpenAI 迁到 Anthropic"
    [ testCase "跨模型迁移时去掉工具调用的思考签名" do
        let signedCall =
              (call "call_123" "bash" [("command", "ls")])
                { tcThoughtSignature = Just "{\"type\":\"reasoning.encrypted\",\"id\":\"call_123\",\"data\":\"encrypted\"}"
                }
            messages =
              [ userText "run a command"
              , foreignAssistant [AToolCall signedCall] StopToolUse
              , toolResult "call_123" "bash" "output"
              ]
        assistantContents (transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages)
          @?= [[AToolCall signedCall {tcThoughtSignature = Nothing}]]
    , testCase "给末尾孤立的工具调用补合成结果，id 按目标归一化" do
        let messages =
              [ userText "read the file"
              , foreignAssistant [toolCallBlock "call_123|fc_123" "read" [("path", "README.md")]] StopToolUse
              ]
            result = transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages
        drop 2 result @?= [synthetic "call_123_fc_123" "read"]
    , testCase "只给仍缺结果的末尾工具调用补合成结果" do
        let messages =
              [ userText "run commands"
              , foreignAssistant
                  [ toolCallBlock "call_1|fc_1" "read" [("path", "README.md")]
                  , toolCallBlock "call_2|fc_2" "bash" [("command", "pwd")]
                  ]
                  StopToolUse
              , toolResult "call_1|fc_1" "read" "done"
              ]
            result = transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages
            errorResults = [message | message@(MToolResult r) <- result, trIsError r]
        errorResults @?= [synthetic "call_2_fc_2" "bash"]
        -- 真实的结果随调用一起改用归一化的 id。
        [trToolCallId r | MToolResult r <- result] @?= ["call_1_fc_1", "call_2_fc_2"]
    ]

-- 孤立工具调用的合成结果

orphanToolCallTests :: TestTree
orphanToolCallTests =
  testGroup
    "孤立工具调用的合成结果"
    [ testCase "新的用户消息打断工具流程时，在它之前补合成结果" do
        let messages =
              [ userText "go"
              , assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
              , userText "never mind"
              ]
        transformFor kimi Nothing messages @?= take 2 messages ++ [synthetic "c1" "read", userText "never mind"]
    , testCase "下一条助手消息之前补上一条的孤立调用" do
        let first = assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
            second = assistantOf kimi [textBlock "done"] StopStop
        transformFor kimi Nothing [userText "go", first, second]
          @?= [userText "go", first, synthetic "c1" "read", second]
    , testCase "每个调用都有结果时不补，结果原样保留" do
        let messages =
              [ userText "go"
              , assistantOf kimi [toolCallBlock "c1" "read" [], toolCallBlock "c2" "bash" []] StopToolUse
              , toolResult "c2" "bash" "two"
              , toolResult "c1" "read" "one"
              , assistantOf kimi [textBlock "done"] StopStop
              ]
        transformFor kimi Nothing messages @?= messages
    , testCase "夹在工具调用与结果之间的系统消息移到结算之后" do
        let assistant = assistantOf kimi [toolCallBlock "c1" "read" [], toolCallBlock "c2" "bash" []] StopToolUse
            messages =
              [ userText "go"
              , assistant
              , systemText "update"
              , toolResult "c1" "read" "one"
              , userText "next"
              ]
        transformFor kimi Nothing messages
          @?= [ userText "go"
              , assistant
              , toolResult "c1" "read" "one"
              , synthetic "c2" "bash"
              , systemText "update"
              , userText "next"
              ]
    , testCase "全部调用已有结果后到来的系统消息不越过先前被扣住的系统消息" do
        -- 缺陷回归：收到结果后曾把调用移出待结算列表，于是 B 直接输出，排到了被扣住的 A 前面。
        let assistant = assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
            messages =
              [ userText "go"
              , assistant
              , systemText "A"
              , toolResult "c1" "read" "one"
              , systemText "B"
              , userText "next"
              ]
        transformFor kimi Nothing messages
          @?= [userText "go", assistant, toolResult "c1" "read" "one", systemText "A", systemText "B", userText "next"]
    , testCase "没有待结算的调用时系统消息原地保留" do
        let messages = [userText "go", systemText "update", assistantOf kimi [textBlock "ok"] StopStop, systemText "later"]
        transformFor kimi Nothing messages @?= messages
    , testCase "对话以被扣住的系统消息结束时，先补结果再放出它" do
        let assistant = assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
        transformFor kimi Nothing [userText "go", assistant, systemText "update"]
          @?= [userText "go", assistant, synthetic "c1" "read", systemText "update"]
    , testCase "自定义角色的消息原样通过，不打断工具流程" do
        let assistant = assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
            note = MCustom "note" (String "memo")
        transformFor kimi Nothing [userText "go", assistant, note, toolResult "c1" "read" "one"]
          @?= [userText "go", assistant, note, toolResult "c1" "read" "one"]
    , testCase "工具结果的 id 按归一化映射改写，没有映射的结果不变" do
        let messages =
              [ userText "go"
              , foreignAssistant [toolCallBlock "a|b" "read" [], toolCallBlock "plain_id" "bash" []] StopToolUse
              , toolResult "a|b" "read" "one"
              , toolResult "plain_id" "bash" "two"
              , toolResult "x|y" "ghost" "three"
              ]
            result = transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages
        [trToolCallId r | MToolResult r <- result] @?= ["a_b", "plain_id", "x|y"]
    ]

-- 出错与取消的助手消息

failedAssistantTests :: TestTree
failedAssistantTests =
  testGroup
    "出错与取消的助手消息"
    [ testCase "出错和被取消的助手消息整条丢弃，它们的工具调用不补结果" do
        let failed reason = assistantOf kimi [thinking "half" (Just "sig"), toolCallBlock "c1" "read" []] reason
        mapM_
          ( \reason ->
              transformFor kimi Nothing [userText "go", failed reason, userText "retry"]
                @?= [userText "go", userText "retry"]
          )
          [StopError, StopAborted]
    , testCase "丢弃之前先结算上一条助手消息的孤立调用" do
        let first = assistantOf kimi [toolCallBlock "c1" "read" []] StopToolUse
            aborted = assistantOf kimi [toolCallBlock "c2" "bash" []] StopAborted
        transformFor kimi Nothing [userText "go", first, aborted]
          @?= [userText "go", first, synthetic "c1" "read"]
    , testCase "其他停止原因的助手消息照常回放" do
        mapM_
          ( \reason -> do
              let reply = assistantOf kimi [textBlock "partial"] reason
              transformFor kimi Nothing [userText "go", reply] @?= [userText "go", reply]
          )
          [StopStop, StopLength, StopToolUse, StopDeferred]
    ]

-- 同模型与跨模型的块取舍

sameModelTests :: TestTree
sameModelTests =
  testGroup
    "块的取舍"
    [ testCase "同模型保留签名、带签名的空思考与屏蔽的思考，丢掉空白思考" do
        let content =
              [ thinking "visible" Nothing
              , thinking "" (Just "encrypted")
              , AThinking (ThinkingContent "" Nothing True)
              , thinking "  \n\t" Nothing
              , thinking "" (Just "")
              , AText (TextContent "answer" (Just "text-signature"))
              , AToolCall (call "c1" "read" []) {tcThoughtSignature = Just "thought"}
              ]
            result = transformFor kimi Nothing [assistantOf kimi content StopStop]
        assistantContents result
          @?= [ [ thinking "visible" Nothing
                , thinking "" (Just "encrypted")
                , AThinking (ThinkingContent "" Nothing True)
                , AText (TextContent "answer" (Just "text-signature"))
                , AToolCall (call "c1" "read" []) {tcThoughtSignature = Just "thought"}
                ]
              ]
    , testCase "同模型不归一化工具调用 id" do
        let messages =
              [ assistantOf copilotClaude [toolCallBlock "call|1" "read" []] StopToolUse
              , toolResult "call|1" "read" "one"
              ]
        transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages @?= messages
    , testCase "跨模型丢掉全部思考与文本签名" do
        let content =
              [ AThinking (ThinkingContent "" (Just "encrypted") True)
              , AText (TextContent "answer" (Just "text-signature"))
              ]
        assistantContents (transformFor copilotClaude Nothing [foreignAssistant content StopStop])
          @?= [[textBlock "answer"]]
    , testCase "提供商、API、模型 id 任一不同都算另一个模型" do
        let content = [thinking "mine" (Just "sig")]
            variants =
              [ assistantFrom "other-api" (targetProvider kimi) (targetModel kimi) content StopStop
              , assistantFrom (targetApi kimi) "other-provider" (targetModel kimi) content StopStop
              , assistantFrom (targetApi kimi) (targetProvider kimi) "other-model" content StopStop
              ]
        mapM_ (\message -> assistantContents (transformFor kimi Nothing [MAssistant message]) @?= [[]]) variants
    , testCase "归一化函数不改变 id 时，调用与结果都不变" do
        let messages = [foreignAssistant [toolCallBlock "safe_id" "read" []] StopToolUse, toolResult "safe_id" "read" "one"]
        transformFor copilotClaude (Just anthropicNormalizeToolCallId) messages @?= messages
    ]

-- 图片降级

textOnly :: Target
textOnly = Target [TextModality] "sference" "openai-completions" "text-only"

imageTests :: TestTree
imageTests =
  testGroup
    "图片降级"
    [ testCase "不支持图片的模型：用户消息与工具结果里的图片换成占位文字，连续的图片合成一条" do
        let messages =
              [ userBlocks [plain "look", image "1", image "2", plain "and", image "3"]
              , assistantOf textOnly [toolCallBlock "c1" "screenshot" []] StopToolUse
              , MToolResult (toolResultMessage "c1" "screenshot" [image "4", image "5", plain "caption"] False)
              ]
        transformFor textOnly Nothing messages
          @?= [ userBlocks
                  [ plain "look"
                  , plain "(image omitted: model does not support images)"
                  , plain "and"
                  , plain "(image omitted: model does not support images)"
                  ]
              , assistantOf textOnly [toolCallBlock "c1" "screenshot" []] StopToolUse
              , MToolResult
                  ( toolResultMessage
                      "c1"
                      "screenshot"
                      [plain "(tool image omitted: model does not support images)", plain "caption"]
                      False
                  )
              ]
    , testCase "已有占位文字后面的图片不再重复占位" do
        let placeholder = plain "(image omitted: model does not support images)"
        transformFor textOnly Nothing [userBlocks [placeholder, image "1", plain "x"]]
          @?= [userBlocks [placeholder, plain "x"]]
    , testCase "支持图片的模型原样保留；字符串内容的用户消息不变" do
        let messages = [userBlocks [plain "look", image "1"], userText "plain text"]
        transformFor kimi Nothing messages @?= messages
        transformFor textOnly Nothing [userText "plain text"] @?= [userText "plain text"]
    ]

-- 出错工具结果里的图片拆分

splitErrorImageTests :: TestTree
splitErrorImageTests =
  testGroup
    "出错工具结果里的图片拆分"
    [ testCase "不是错误或没有图片的结果不需要拆分" do
        assertBool "非错误结果" (isNothingSplit (toolResultMessage "c1" "shot" [image "1"] False))
        assertBool "没有图片的错误结果" (isNothingSplit (toolResultMessage "c1" "shot" [plain "failed"] True))
    , testCase "拆出图片与说明，图片的位置换成占位文字" do
        case splitErrorToolResultImages (toolResultMessage "c1" "shot" [plain "failed", image "1", image "2", plain "end", image "3"] True) of
          Nothing -> assertFailure "应当拆分"
          Just split -> do
            splitContent split
              @?= [ plain "failed"
                  , plain "(image attached after the tool results)"
                  , plain "end"
                  , plain "(image attached after the tool results)"
                  ]
            splitCaption split @?= "Images from the error result of tool call c1 (shot):"
            splitImages split @?= [ImageContent "1" "image/png", ImageContent "2" "image/png", ImageContent "3" "image/png"]
    ]
  where
    isNothingSplit message = case splitErrorToolResultImages message of
      Nothing -> True
      Just _ -> False

-- 性质测试

-- | 随机对话：用户消息、助手消息（各种停止原因，带若干工具调用）、工具结果、系统消息与自定义消息。
-- 工具调用 id 全局唯一；工具结果引用已发出的某个 id，或者一个不存在的 id。
-- 真实消息的时间戳从 0 递增，与合成结果的时间戳区分开。
genConversation :: Gen [Message]
genConversation = do
  size <- choose (0, 30 :: Int)
  go size (0 :: Int) [] []
  where
    go 0 _ _ acc = pure (reverse acc)
    go remaining counter issued acc = do
      let timestamp = length acc
      kind <- frequency [(2, pure 'u'), (3, pure 'a'), (4, pure 'r'), (2, pure 's'), (1, pure 'c')]
      case kind of
        'u' -> go (remaining - 1) counter issued (MUser (UserMessage (UserText "u") timestamp) : acc)
        'a' -> do
          callCount <- choose (0, 3)
          reason <- elements [StopStop, StopToolUse, StopLength, StopError, StopAborted]
          let ids = [T.pack ("call-" <> show n) | n <- [counter .. counter + callCount - 1]]
              content = textBlock "t" : [toolCallBlock callId "tool" [] | callId <- ids]
              message = (assistantFrom (targetApi kimi) (targetProvider kimi) (targetModel kimi) content reason) {amTimestamp = timestamp}
          go (remaining - 1) (counter + callCount) (issued ++ ids) (MAssistant message : acc)
        'r' -> do
          callId <- if null issued then pure "ghost" else frequency [(5, elements issued), (1, pure "ghost")]
          let message = MToolResult (toolResultMessage callId "tool" [plain "r"] False) {trTimestamp = timestamp}
          go (remaining - 1) counter issued (message : acc)
        's' -> go (remaining - 1) counter issued (MSystem (SystemMessage (SystemText "s") [] [] [] timestamp) : acc)
        _ -> go (remaining - 1) counter issued (MCustom "note" (Number (fromIntegral timestamp)) : acc)

isSynthetic :: Message -> Bool
isSynthetic (MToolResult result) = trTimestamp result == syntheticTimestamp && trIsError result
isSynthetic _ = False

isSystem :: Message -> Bool
isSystem MSystem {} = True
isSystem _ = False

isDropped :: Message -> Bool
isDropped (MAssistant message) = amStopReason message `elem` [StopError, StopAborted]
isDropped _ = False

-- | 沿输出检查工具调用的结算：每条保留的助手消息的每个调用，在下一条助手或用户消息之前都有结果；
-- 合成结果只给当前助手消息里还没有结果的调用。返回发现的第一个问题。
checkSettlement :: [Message] -> Either String ()
checkSettlement = go Set.empty Set.empty
  where
    go calls answered [] = settled calls answered
    go calls answered (message : rest) = case message of
      MAssistant assistant -> do
        settled calls answered
        go (Set.fromList [tcId c | AToolCall c <- amContent assistant]) Set.empty rest
      MUser _ -> settled calls answered *> go Set.empty Set.empty rest
      MToolResult result
        | isSynthetic message ->
            if trToolCallId result `Set.member` calls && not (trToolCallId result `Set.member` answered)
              then go calls (Set.insert (trToolCallId result) answered) rest
              else Left ("多余的合成结果：" <> show (trToolCallId result))
        | otherwise -> go calls (Set.insert (trToolCallId result) answered) rest
      _ -> go calls answered rest
    settled calls answered
      | calls `Set.isSubsetOf` answered = Right ()
      | otherwise = Left ("未结算的调用：" <> show (Set.toList (calls `Set.difference` answered)))

-- | 用于降级性质的随机内容块：普通文字、恰好是占位的文字、图片。
genBlocks :: Gen [UserContentBlock]
genBlocks =
  listOf
    ( frequency
        [ (3, plain <$> elements ["a", "b", "c"])
        , (1, pure (plain userPlaceholder))
        , (3, image <$> elements ["1", "2"])
        ]
    )

userPlaceholder :: Text
userPlaceholder = "(image omitted: model does not support images)"

imageRuns :: [UserContentBlock] -> Int
imageRuns blocks = snd (foldl' step (False, 0) blocks)
  where
    step (_, runs) UText {} = (False, runs)
    step (inRun, runs) UImage {} = (True, if inRun then runs else runs + 1)

propertyTests :: TestTree
propertyTests =
  testGroup
    "性质"
    [ testProperty "合成结果恰好补齐每条保留的助手消息的工具调用" $
        forAll genConversation \messages ->
          let result = transformFor kimi Nothing messages
           in counterexample (show result) (checkSettlement result === Right ())
    , testProperty "系统消息的相对顺序不变" $
        forAll genConversation \messages ->
          filter isSystem (transformFor kimi Nothing messages) === filter isSystem messages
    , testProperty "去掉合成结果与系统消息后，输出就是去掉出错与取消消息的输入" $
        forAll genConversation \messages ->
          filter (\m -> not (isSynthetic m || isSystem m)) (transformFor kimi Nothing messages)
            === filter (\m -> not (isDropped m || isSystem m)) messages
    , testProperty "降级后没有图片，非占位的文字按原顺序保留" $
        forAll genBlocks \blocks ->
          case transformFor textOnly Nothing [userBlocks blocks] of
            [MUser UserMessage {umContent = UserBlocks output}] ->
              let texts content = [txText t | UText t <- content]
                  others = filter (/= userPlaceholder) . texts
                  placeholders = length . filter (== userPlaceholder) . texts
               in conjoin
                    [ counterexample "仍有图片" (null [() | UImage _ <- output])
                    , others output === others blocks
                    , counterexample "占位过多" (placeholders output <= placeholders blocks + imageRuns blocks)
                    ]
            other -> counterexample ("意外的输出：" <> show other) False
    , testProperty "支持图片的模型不改动用户消息里的块" $
        forAll genBlocks \blocks ->
          transformFor kimi Nothing [userBlocks blocks] === [userBlocks blocks]
    ]
