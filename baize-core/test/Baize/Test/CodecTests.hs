{-# LANGUAGE GADTs #-}
-- Codec 的测试：pi.dev 模型目录的解码与往返，消息的上游 JSON 样本与编码、解码往返。
module Baize.Test.CodecTests (tests) where

import Baize.Api (ApiKind (..), ApiWitness (..), allKnownApis, someApiText, withSomeApi)
import Baize.Codec
import Baize.Compat
import Baize.Diagnostic (AssistantMessageDiagnostic (..), DiagnosticCode (..), DiagnosticErrorInfo (..))
import Baize.Json (JsonObject, objectFromList)
import Baize.ModelSchema
import Baize.Types
import Control.Monad (forM_)
import Data.Aeson (FromJSON, ToJSON (..), Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Codec"
    [ catalogTests
    , modelTests
    , messageSampleTests
    , messagePropertyTests
    , compatTests
    ]

-- 小工具

-- | 解析一段 JSON 文本。测试样本写成文本字面量，含中文，所以经由 UTF-8 编码。
parseValue :: Text -> Value
parseValue text = either (error . ("样本不是合法的 JSON：" <>)) id (A.eitherDecodeStrict (TE.encodeUtf8 text))

decodeText :: FromJSON a => Text -> Either String a
decodeText = A.eitherDecodeStrict . TE.encodeUtf8

-- | 按值解码，失败时让用例失败。
decodeOrFail :: FromJSON a => Value -> IO a
decodeOrFail value = case A.fromJSON value of
  A.Success a -> pure a
  A.Error err -> assertFailure ("解码失败：" <> err)

-- | 『toEncoding』写出的文本读回来应当与『toJSON』的值相同。
encodingAgrees :: ToJSON a => a -> Bool
encodingAgrees value = A.decode (A.encode value) == Just (toJSON value)

-- | 值解码再编码，回到同一个值。
assertReencodes :: (FromJSON a, ToJSON a) => Value -> IO a
assertReencodes value = do
  decoded <- decodeOrFail value
  toJSON decoded @?= value
  assertBool "toEncoding 与 toJSON 一致" (encodingAgrees decoded)
  pure decoded

objectKeys :: Value -> [Text]
objectKeys (Object o) = map Key.toText (KeyMap.keys o)
objectKeys _ = []

-- 模型目录

catalogPath :: FilePath
catalogPath = "../baize-ai/data/models.json"

loadCatalog :: IO [(Text, [AnyModel])]
loadCatalog = do
  bytes <- B.readFile catalogPath
  either (assertFailure . ("目录解码失败：" <>)) pure (decodeModelCatalog bytes)

findModel :: Text -> Text -> [(Text, [AnyModel])] -> IO AnyModel
findModel provider mid catalog =
  case lookup provider catalog >>= find ((== mid) . modelInfoId) of
    Just model -> pure model
    Nothing -> assertFailure ("目录里没有 " <> T.unpack provider <> "/" <> T.unpack mid)

chatOf :: AnyModel -> IO SomeModel
chatOf (AnyChat model) = pure model
chatOf other = assertFailure ("不是聊天模型：" <> show other)

-- | 去掉目录里 Haskell 模型没有的字段，得到编码结果应当等于的值。
stripIgnored :: Value -> Value
stripIgnored (Object o) =
  Object
    . adjustKey dropPerImage "cost"
    . adjustKey dropForeignCompat "compat"
    . foldr (KeyMap.delete . Key.fromText) o
    $ ["enabled", "free", "lab", "providers"]
  where
    dropPerImage (Object cost) = Object (KeyMap.delete "perImage" cost)
    dropPerImage other = other
    -- openai-responses 的目录条目偶有 supportsReasoningEffort，它只属于 Chat Completions 的兼容性。
    dropForeignCompat (Object compat)
      | KeyMap.lookup "api" o /= Just (String "openai-completions") = Object (KeyMap.delete "supportsReasoningEffort" compat)
    dropForeignCompat other = other
stripIgnored other = other

adjustKey :: (Value -> Value) -> A.Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustKey f name o = maybe o (\value -> KeyMap.insert name (f value) o) (KeyMap.lookup name o)

catalogTests :: TestTree
catalogTests =
  testGroup
    "模型目录"
    [ testCase "全部条目都能解码，提供商保持文件顺序" do
        catalog <- loadCatalog
        length catalog @?= 44
        sum (map (length . snd) catalog) @?= 1893
        take 1 (map fst catalog) @?= ["amazon-bedrock"]
        take 1 (reverse (map fst catalog)) @?= ["zai-coding-cn"]
    , testCase "各类型的数量" do
        models <- concatMap snd <$> loadCatalog
        let count kind = length (filter ((== kind) . modelInfoType) models)
        (count Chat, count Classifier, count Image) @?= (1703, 104, 86)
    , testCase "每个条目编码后等于原文去掉忽略的字段" do
        bytes <- B.readFile catalogPath
        catalog <- either (assertFailure . ("目录解码失败：" <>)) pure (decodeModelCatalog bytes)
        raw <- either (assertFailure . ("目录不是合法的 JSON：" <>)) pure (A.eitherDecodeStrict bytes)
        let entries provider = case KeyMap.lookup (Key.fromText provider) raw of
              Just (Array items) -> V.toList items
              _ -> []
            mismatches =
              [ (provider, modelInfoId model, toJSON model, stripIgnored original)
              | (provider, models) <- catalog
              , (model, original) <- zip models (entries provider)
              , toJSON model /= stripIgnored original
              ]
        assertBool ("不一致的条目：" <> show (take 3 mismatches)) (null mismatches)
        assertBool "toEncoding 与 toJSON 一致" (all encodingAgrees (concatMap snd catalog))
    , testCase "整份目录编码再解码不变" do
        catalog <- loadCatalog
        let encoded = encodeModelCatalog catalog
        reread <- either (assertFailure . ("再次解码失败：" <>)) pure (decodeModelCatalog (BL.toStrict encoded))
        map fst reread @?= map fst catalog
        encodeModelCatalog reread @?= encoded
    , testCase "提供商按文件顺序而不是键的顺序" do
        let text = "{\"zeta\": [], \"alpha\": [], \"mid\": []}"
        map fst <$> decodeModelCatalog (TE.encodeUtf8 text) @?= Right ["zeta", "alpha", "mid"]
        BL.toStrict (encodeModelCatalog [("zeta", []), ("alpha", [])]) @?= "{\"zeta\":[],\"alpha\":[]}"
    , testCase "坏条目让整份目录失败，错误带着位置" do
        let text = "{\"p\": [{\"type\": \"chat\", \"id\": \"m\"}]}"
        case decodeModelCatalog (TE.encodeUtf8 text) of
          Left err -> assertBool ("错误信息应含位置：" <> err) ("p[0]" `T.isInfixOf` T.pack err)
          Right _ -> assertFailure "应当失败"
    , testCase "anthropic/claude-sonnet-4-6 的关键字段" do
        some <- loadCatalog >>= findModel "anthropic" "claude-sonnet-4-6" >>= chatOf
        model <- maybe (assertFailure "应为 anthropic-messages 模型") pure (narrowApi @'AnthropicMessages some)
        let fields = modelFields model
        mfContextWindow fields @?= 1_000_000
        mfMaxTokens fields @?= 128_000
        mfReasoning fields @?= True
        mfInput fields @?= [TextModality, ImageModality]
        (anForceAdaptiveThinking =<< modelCompat model) @?= Just True
        (anSupportsStrictTools =<< modelCompat model) @?= Just True
        mfThinkingLevelMap fields @?= Just (M.fromList [(MTLLevel TLMax, Just "max")])
        mfPromptCache fields @?= Just (ModelPromptCache (Just 300) (Just 3600))
        (maxRequestBytes =<< mfInputLimits fields) @?= Just 33_554_432
        mfCost fields @?= ModelCost 3 15 0.3 3.75 Nothing Nothing
    , testCase "价格档" do
        model <- loadCatalog >>= findModel "anthropic" "claude-haiku-5-5"
        mcTiers (modelInfoCost model) @?= Just [ModelCostTier 100_000 (ModelCost 0.5 2.5 0.05 0.625 Nothing Nothing)]
    , testCase "Chat Completions 的兼容性与聊天模板变量" do
        some <- loadCatalog >>= findModel "baseten" "zai-org/GLM-5.2" >>= chatOf
        compat <- maybe (assertFailure "应有 compat") pure (narrowApi @'OpenAICompletions some >>= modelCompat)
        ocThinkingFormat compat @?= Just FormatBaseten
        ocMaxTokensField compat @?= Just MaxTokens
        ocSupportsStore compat @?= Just False
        ocChatTemplateArgs compat @?= Just (M.fromList [("enable_thinking", KwargVar VarThinkingEnabled Nothing)])
    , testCase "Anthropic 的回退模型" do
        some <- loadCatalog >>= findModel "anthropic" "claude-fable-5" >>= chatOf
        fallbacks <- maybe (assertFailure "应有回退模型") pure (narrowApi @'AnthropicMessages some >>= modelCompat >>= anAllowedFallbackModels)
        map afmModel fallbacks @?= ["claude-opus-4-8", "claude-opus-5"]
        map afmCost (take 1 fallbacks) @?= [ModelCost 5 25 0.5 6.25 Nothing Nothing]
    , testCase "思考等级映射里的 null 表示不支持" do
        some <- loadCatalog >>= findModel "radius" "balanced" >>= chatOf
        modelApiTextOf some @?= "pi-messages"
        let levels = withSomeModel some (mfThinkingLevelMap . modelFields)
        (M.lookup MTLOff =<< levels) @?= Just Nothing
        (M.lookup (MTLLevel TLLow) =<< levels) @?= Just (Just "low")
        (M.lookup (MTLLevel TLMax) =<< levels) @?= Just Nothing
    , testCase "图像模型与分类器模型" do
        catalog <- loadCatalog
        image <- findModel "radius" "flux-3-1-image" catalog
        case image of
          AnyImage m -> do
            imgApi m @?= PiImage
            imgOutput m @?= [ImageModality]
            mcImageOutput (imgCost m) @?= Just 1.8
          other -> assertFailure ("应为图像模型：" <> show other)
        classifier <- findModel "baseten" "decision-models/baseten-bison-latest" catalog
        case classifier of
          AnyClassifier m -> do
            clfApi m @?= TypesafeSystemOne
            clfContextWindow m @?= 135_168
            clfCompat m @?= Just (SystemOneCompat (Just ImageInputStateImageUrls) (Just False))
          other -> assertFailure ("应为分类器模型：" <> show other)
    , testCase "请求头" do
        catalog <- loadCatalog
        let withHeaders = filter (not . null . modelInfoHeaders) (concatMap snd catalog)
        length withHeaders @?= 47
        assertBool "github-copilot 的模型带 User-Agent" $
          any (\m -> modelInfoProvider m == "github-copilot" && any ((== "User-Agent") . fst) (modelInfoHeaders m)) withHeaders
    ]
  where
    modelApiTextOf some = withSomeModel some modelApiText

-- 单个模型

modelTests :: TestTree
modelTests =
  testGroup
    "模型条目"
    [ testCase "没有 type 的条目是聊天模型" do
        model <- decodeOrFail @AnyModel (parseValue (chatJson "openai-completions" ""))
        modelInfoType model @?= Chat
        toJSON model @?= parseValue (chatJson "openai-completions" ",\"type\":\"chat\"")
    , testCase "自定义 API 造 CustomModel，compat 被丢弃" do
        model <- decodeOrFail @SomeModel (parseValue (chatJson "my-api" ",\"compat\":{\"supportsStore\":true}"))
        let fields = withSomeModel model modelFields
            custom = CustomModel "my-api" fields
        A.eitherDecode (A.encode custom) @?= Right model
        A.eitherDecode (A.encode model) @?= Right custom
        narrowApi @'CustomApi model @?= Just custom
        narrowApi @'OpenAICompletions model @?= Nothing
        assertBool "自定义 API 按名称区分" (model /= SomeModel (CustomModel "other-api" fields))
        assertBool "编码结果没有 compat" ("compat" `notElem` objectKeys (toJSON model))
    , testCase "动态取得的每种内置 API 都能构造模型并往返" do
        seed <- decodeOrFail @SomeModel (parseValue (chatJson "openai-completions" ""))
        let fields = withSomeModel seed modelFields
        forM_ allKnownApis \someApi -> do
          let model = withSomeApi someApi \apiTag -> SomeModel (KnownModel apiTag Nothing fields)
          modelInfoApi model @?= someApiText someApi
          A.eitherDecode (A.encode model) @?= Right model
    , testCase "隐藏 API 类型后仍按兼容性设置的结构比较" do
        seed <- decodeOrFail @(Model 'OpenAICompletions) (parseValue (chatJson "openai-completions" ""))
        let withPriority priority = setModelCompat (Just emptyOpenAICompletionsCompat {ocVllmPriority = Just priority}) seed
            zero = SomeModel (withPriority 0.0)
            negativeZero = SomeModel (withPriority (-0.0))
        -- 正零和负零的显示文本不同，但数值相等。
        zero @?= negativeZero
        assertBool "实际不同的兼容性不相等" (zero /= SomeModel (withPriority 1.0))
    , testCase "自定义标识与内置 API 同名时，解码优先选内置 API" do
        model <- decodeOrFail @SomeModel (parseValue (chatJson "openai-completions" ""))
        let fields = withSomeModel model modelFields
            custom = SomeModel (CustomModel "openai-completions" fields)
            other = SomeModel (KnownModel WOpenAIResponses Nothing fields)
        assertBool "同名的内置模型和自定义模型不相等" (custom /= model)
        assertBool "见证不同的内置模型不相等" (other /= model)
        A.eitherDecode (A.encode custom) @?= Right model
        assertBool "碰撞的名字不能从线格式解码为自定义 API" (isError (A.fromJSON @(Model 'CustomApi) (toJSON custom)))
    , testCase "没有兼容性类型的 API 忽略 compat" do
        model <- decodeOrFail @SomeModel (parseValue (chatJson "pi-messages" ",\"compat\":{\"x\":1}"))
        withSomeModel model modelApiText @?= "pi-messages"
        assertBool "编码结果没有 compat" ("compat" `notElem` objectKeys (toJSON model))
    , testCase "按 API 收窄的解码" do
        let value = parseValue (chatJson "anthropic-messages" ",\"compat\":{\"supportsTemperature\":false}")
        model <- decodeOrFail @(Model 'AnthropicMessages) value
        (anSupportsTemperature =<< modelCompat model) @?= Just False
        assertBool "api 不符时失败" (isError (A.fromJSON @(Model 'OpenAIResponses) value))
    , testCase "兼容性字段的枚举拼写错误时失败" do
        let value = parseValue (chatJson "openai-completions" ",\"compat\":{\"thinkingFormat\":\"bogus\"}")
        assertBool "应当失败" (isError (A.fromJSON @AnyModel value))
    , testCase "采样参数、排序与标注" do
        let extra =
              ",\"rank\":2,\"label\":\"preset\",\"samplingParams\":{\"top_p\":0.9},"
                <> "\"samplingParamsByThinkingLevel\":{\"off\":{\"temperature\":0.7}},\"headers\":{\"X-B\":\"2\",\"X-A\":\"1\"}"
        model <- decodeOrFail @SomeModel (parseValue (chatJson "openai-completions" extra))
        let fields = withSomeModel model modelFields
        mfRank fields @?= Just 2
        mfLabel fields @?= Just "preset"
        mfSamplingParams fields @?= Just (objectFromList [("top_p", Number 0.9)])
        mfSamplingParamsByThinkingLevel fields @?= Just (M.fromList [(MTLOff, objectFromList [("temperature", Number 0.7)])])
        mfHeaders fields @?= [("X-A", "1"), ("X-B", "2")]
    ]
  where
    isError = \case
      A.Error _ -> True
      A.Success _ -> False

-- | 一个最小的聊天模型条目，extra 接在最后一个字段之后。
chatJson :: Text -> Text -> Text
chatJson api extra =
  "{\"id\":\"m\",\"name\":\"M\",\"api\":\""
    <> api
    <> "\",\"provider\":\"p\",\"baseUrl\":\"https://example.com\",\"reasoning\":false,\"input\":[\"text\"],"
    <> "\"cost\":{\"input\":1,\"output\":2,\"cacheRead\":0,\"cacheWrite\":0},\"contextWindow\":8192,\"maxTokens\":1024"
    <> extra
    <> "}"

-- 消息：上游样本

zeroCostJson :: Text
zeroCostJson = "{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0,\"totalTokens\":0,\"cost\":{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0,\"total\":0}}"

messageSampleTests :: TestTree
messageSampleTests =
  testGroup
    "消息样本"
    [ testCase "助手消息：思考、文本、工具调用与用量" do
        let upstream =
              parseValue $
                "{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"想一想\",\"thinkingSignature\":\"sig\"},"
                  <> "{\"type\":\"text\",\"text\":\"好的\"},{\"type\":\"toolCall\",\"id\":\"call_1\",\"name\":\"read\",\"arguments\":{\"path\":\"a.txt\"}}],"
                  <> "\"api\":\"anthropic-messages\",\"provider\":\"anthropic\",\"model\":\"claude-sonnet-4-6\",\"responseId\":\"msg_1\",\"thinkingLevel\":\"high\","
                  <> "\"usage\":{\"input\":10,\"output\":20,\"cacheRead\":0,\"cacheWrite\":5,\"cacheWrite1h\":5,\"totalTokens\":35,"
                  <> "\"cost\":{\"input\":0.00003,\"output\":0.0003,\"cacheRead\":0,\"cacheWrite\":0.00001875,\"total\":0.00034875}},"
                  <> "\"stopReason\":\"toolUse\",\"timestamp\":1765000000000,\"durationMs\":1234}"
        message <- assertReencodes @Message upstream
        message
          @?= MAssistant
            (pendingAssistantMessage "anthropic-messages" "anthropic" "claude-sonnet-4-6" 1_765_000_000_000)
              { amContent =
                  [ AThinking (ThinkingContent "想一想" (Just "sig") False)
                  , AText (TextContent "好的" Nothing)
                  , AToolCall (ToolCall "call_1" "read" (objectFromList [("path", String "a.txt")]) Nothing Nothing Nothing)
                  ]
              , amResponseId = Just "msg_1"
              , amThinkingLevel = Just (MTLLevel TLHigh)
              , amUsage = Usage 10 20 0 5 (Just 5) Nothing Nothing 35 (Cost 0.00003 0.0003 0 0.00001875 0.00034875 Nothing)
              , amStopReason = StopToolUse
              , amDurationMs = Just 1234
              }
    , testCase "助手消息：诊断、延迟句柄与错误" do
        let upstream =
              parseValue $
                "{\"role\":\"assistant\",\"content\":[],\"api\":\"openai-responses\",\"provider\":\"openai\",\"model\":\"gpt-5\","
                  <> "\"diagnostics\":[{\"type\":\"retry\",\"timestamp\":5,\"error\":{\"name\":\"Error\",\"message\":\"boom\",\"code\":\"ECONNRESET\"},\"details\":{\"attempt\":1}}],"
                  <> "\"usage\":"
                  <> zeroCostJson
                  <> ",\"stopReason\":\"deferred\","
                  <> "\"deferred\":{\"provider\":\"openai\",\"modelId\":\"gpt-5\",\"api\":\"openai-responses\",\"id\":\"resp_1\",\"pollAfterMs\":1000,\"data\":{\"k\":[1,2]}},"
                  <> "\"errorMessage\":\"x\",\"rawStopReason\":\"incomplete\",\"endTurn\":false,\"timestamp\":6}"
        message <- assertReencodes @Message upstream
        case message of
          MAssistant m -> do
            amDiagnostics m
              @?= Just
                [ AssistantMessageDiagnostic "retry" 5 (Just (DiagnosticErrorInfo (Just "Error") "boom" Nothing (Just (CodeText "ECONNRESET")))) (Just (objectFromList [("attempt", Number 1)]))
                ]
            fmap deferredPollAfterMs (amDeferred m) @?= Just (Just 1000)
            amStopReason m @?= StopDeferred
            amEndTurn m @?= Just False
          other -> assertFailure ("应为助手消息：" <> show other)
    , testCase "用户消息：字符串与内容块" do
        message <- assertReencodes @Message (parseValue "{\"role\":\"user\",\"content\":\"你好\",\"timestamp\":1}")
        message @?= MUser (UserMessage (UserText "你好") 1)
        blocks <-
          assertReencodes @Message $
            parseValue
              "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"看图\"},{\"type\":\"image\",\"data\":\"aGVsbG8=\",\"mimeType\":\"image/png\"}],\"timestamp\":2}"
        blocks @?= MUser (UserMessage (UserBlocks [UText (TextContent "看图" Nothing), UImage (ImageContent "aGVsbG8=" "image/png")]) 2)
    , testCase "工具结果：details 为 null 与嵌套调用" do
        let upstream =
              parseValue $
                "{\"role\":\"toolResult\",\"toolCallId\":\"call_1\",\"toolName\":\"read\",\"content\":[{\"type\":\"text\",\"text\":\"内容\"}],"
                  <> "\"details\":null,\"nestedCalls\":{\"calls\":[{\"id\":\"n1\",\"name\":\"grep\",\"argumentsBytes\":2048,\"status\":\"unfinished\"}],\"complete\":false},"
                  <> "\"isError\":false,\"timestamp\":2}"
        message <- assertReencodes @Message upstream
        message
          @?= MToolResult
            ToolResultMessage
              { trToolCallId = "call_1"
              , trToolName = "read"
              , trContent = [UText (TextContent "内容" Nothing)]
              , trDetails = Just Null
              , trUsage = Nothing
              , trNestedCalls = Just (NestedToolCalls [NestedToolCallRecord "n1" "grep" Nothing (Just 2048) NestedUnfinished Nothing Nothing] False)
              , trIsError = False
              , trTimestamp = 2
              , trDurationMs = Nothing
              }
    , testCase "系统消息：片段、增减工具与约束采样" do
        let upstream =
              parseValue $
                "{\"role\":\"system\",\"content\":[{\"type\":\"text\",\"text\":\"你是助手\"}],\"sections\":{\"a-rules\":\"规则\",\"b-old\":null},"
                  <> "\"toolsAdded\":[{\"name\":\"edit\",\"description\":\"编辑\",\"parameters\":{\"type\":\"object\"},"
                  <> "\"constrainedSampling\":{\"type\":\"grammar\",\"variants\":{\"openai_lark\":\"start: x\"}}},"
                  <> "{\"name\":\"write\",\"description\":\"写\",\"parameters\":{},\"constrainedSampling\":{\"type\":\"json_schema\",\"strict\":\"require\"}}],"
                  <> "\"toolsRemoved\":[{\"name\":\"read\"}],\"timestamp\":3}"
        message <- assertReencodes @Message upstream
        message
          @?= MSystem
            SystemMessage
              { smContent = SystemTextBlocks [TextContent "你是助手" Nothing]
              , smSections = [("a-rules", Just "规则"), ("b-old", Nothing)]
              , smToolsAdded =
                  [ Tool "edit" "编辑" (objectFromList [("type", String "object")]) (Just (GrammarConstrained [(OpenAILark, "start: x")]))
                  , Tool "write" "写" mempty (Just (JsonSchemaStrict StrictRequire))
                  ]
              , smToolsRemoved = [ToolReference "read"]
              , smTimestamp = 3
              }
    , testCase "自定义角色原样保留并写回" do
        let upstream = parseValue "{\"role\":\"bashExecution\",\"command\":\"ls\",\"output\":\"a\\nb\",\"timestamp\":4}"
        message <- assertReencodes @Message upstream
        message @?= MCustom "bashExecution" upstream
    , testCase "已知角色解码失败不退化成自定义消息" do
        assertBool "应当失败" (either (const True) (const False) (decodeText @Message "{\"role\":\"user\",\"timestamp\":1}"))
    , testCase "上下文：constrainedSampling 为 false 读作 Nothing" do
        context <-
          decodeOrFail @Context $
            parseValue
              "{\"systemPrompt\":\"sys\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\",\"timestamp\":1}],\"tools\":[{\"name\":\"t\",\"description\":\"d\",\"parameters\":{},\"constrainedSampling\":false}]}"
        context @?= Context (Just "sys") [MUser (UserMessage (UserText "hi") 1)] [Tool "t" "d" mempty Nothing]
        toJSON context
          @?= parseValue "{\"systemPrompt\":\"sys\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\",\"timestamp\":1}],\"tools\":[{\"name\":\"t\",\"description\":\"d\",\"parameters\":{}}]}"
        decodeText "{\"messages\":[]}" @?= Right (Context Nothing [] [])
    , testCase "可选字段缺席而不是 null" do
        let value = toJSON (MAssistant (pendingAssistantMessage "openai-responses" "openai" "gpt-5" 7))
        objectKeys value @?= ["api", "content", "model", "provider", "role", "stopReason", "timestamp", "usage"]
        assertBool "没有 null" (not (hasNull value))
    , testCase "编码按上游的属性顺序书写" do
        A.encode (TextContent "a" (Just "s")) @?= "{\"type\":\"text\",\"text\":\"a\",\"textSignature\":\"s\"}"
        A.encode (MUser (UserMessage (UserText "hi") 1)) @?= "{\"role\":\"user\",\"content\":\"hi\",\"timestamp\":1}"
    , testCase "整数字段读到带小数的数时四舍五入" do
        decodeText "{\"role\":\"user\",\"content\":\"hi\",\"timestamp\":1500.6}" @?= Right (MUser (UserMessage (UserText "hi") 1501))
    , testCase "价格的整数值写成整数" do
        A.encode zeroCostValue @?= "{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0,\"total\":0}"
        A.encode (Cost 0.5 3 0 0 3.5 (Just True)) @?= "{\"input\":0.5,\"output\":3,\"cacheRead\":0,\"cacheWrite\":0,\"total\":3.5,\"totalFromProvider\":true}"
    ]
  where
    hasNull = \case
      Null -> True
      Object o -> any hasNull (KeyMap.elems o)
      Array a -> any hasNull (V.toList a)
      _ -> False

-- 消息：往返性质

messagePropertyTests :: TestTree
messagePropertyTests =
  testGroup
    "消息往返"
    [ testProperty "系统消息 编码→解码 不变" (forAll (MSystem <$> genSystemMessage) roundTrips)
    , testProperty "用户消息 编码→解码 不变" (forAll (MUser <$> genUserMessage) roundTrips)
    , testProperty "助手消息 编码→解码 不变" (forAll (MAssistant <$> genAssistantMessage) roundTrips)
    , testProperty "工具结果 编码→解码 不变" (forAll (MToolResult <$> genToolResult) roundTrips)
    , testProperty "自定义消息 编码→解码 不变" (forAll genCustomMessage roundTrips)
    , testProperty "上下文 编码→解码 不变" (forAll genContext roundTrips)
    , testProperty "toEncoding 与 toJSON 一致" (forAll genMessage encodingAgrees)
    ]

roundTrips :: (Eq a, Show a, ToJSON a, FromJSON a) => a -> Property
roundTrips value = A.eitherDecode (A.encode value) === Right value

genText :: Gen Text
genText = T.pack <$> listOf (elements "ab z中文\"\\\n\t😀/")

genKey :: Gen Text
genKey = T.pack <$> listOf1 (elements "abcxyz_-")

genMaybe :: Gen a -> Gen (Maybe a)
genMaybe gen = oneof [pure Nothing, Just <$> gen]

genNat :: Gen Int
genNat = getNonNegative <$> arbitrary

genLeaf :: Gen Value
genLeaf = oneof [String <$> genText, Number . fromIntegral <$> (arbitrary :: Gen Int), Bool <$> arbitrary, pure Null]

genObject :: Gen JsonObject
genObject = objectFromList <$> resize 4 (listOf ((,) <$> genKey <*> genLeaf))

genValue :: Gen Value
genValue = oneof [genLeaf, Object <$> genObject, Array . V.fromList <$> resize 3 (listOf genLeaf)]

genDouble :: Gen Double
genDouble = oneof [fromIntegral <$> (arbitrary :: Gen Int), arbitrary]

genTextContent :: Gen TextContent
genTextContent = TextContent <$> genText <*> genMaybe genText

genImage :: Gen ImageContent
genImage = ImageContent <$> genText <*> genText

genUserBlock :: Gen UserContentBlock
genUserBlock = oneof [UText <$> genTextContent, UImage <$> genImage]

genTool :: Gen Tool
genTool = Tool <$> genText <*> genText <*> genObject <*> genMaybe genConstrained
  where
    genConstrained =
      oneof
        [ JsonSchemaStrict <$> elements [minBound .. maxBound]
        , GrammarConstrained <$> sublistOf [(OpenAILark, "start: a"), (OpenAIRegex, "a+")]
        ]

genSystemMessage :: Gen SystemMessage
genSystemMessage =
  SystemMessage
    <$> oneof [SystemText <$> genText, SystemTextBlocks <$> resize 3 (listOf genTextContent)]
    -- 解码按键的字典序读出片段，所以生成的片段键唯一且有序。
    <*> (M.toList . M.fromList <$> resize 3 (listOf ((,) <$> genKey <*> genMaybe genText)))
    <*> resize 2 (listOf genTool)
    <*> resize 2 (listOf (ToolReference <$> genText))
    <*> genNat

genUserMessage :: Gen UserMessage
genUserMessage = UserMessage <$> oneof [UserText <$> genText, UserBlocks <$> resize 3 (listOf genUserBlock)] <*> genNat

genUsage :: Gen Usage
genUsage =
  Usage
    <$> genNat
    <*> genNat
    <*> genNat
    <*> genNat
    <*> genMaybe genNat
    <*> genMaybe genNat
    <*> genMaybe genNat
    <*> genNat
    <*> (Cost <$> genDouble <*> genDouble <*> genDouble <*> genDouble <*> genDouble <*> genMaybe arbitrary)

genAssistantContent :: Gen AssistantContent
genAssistantContent =
  oneof
    [ AText <$> genTextContent
    , AThinking <$> (ThinkingContent <$> genText <*> genMaybe genText <*> arbitrary)
    , AToolCall <$> (ToolCall <$> genText <*> genText <*> genObject <*> genMaybe genText <*> genMaybe genText <*> genMaybe genText)
    ]

genDiagnostic :: Gen AssistantMessageDiagnostic
genDiagnostic =
  AssistantMessageDiagnostic
    <$> genText
    <*> genNat
    <*> genMaybe
      ( DiagnosticErrorInfo
          <$> genMaybe genText
          <*> genText
          <*> genMaybe genText
          <*> genMaybe (oneof [CodeText <$> genText, CodeNumber <$> genDouble])
      )
    <*> genMaybe genObject

genDeferred :: Gen DeferredHandle
genDeferred =
  DeferredHandle <$> genText <*> genText <*> genText <*> genText <*> genMaybe genNat <*> genMaybe genNat <*> genMaybe genValue

genAssistantMessage :: Gen AssistantMessage
genAssistantMessage =
  AssistantMessage
    <$> resize 4 (listOf genAssistantContent)
    <*> genText
    <*> genText
    <*> genText
    <*> genMaybe genText
    <*> genMaybe genText
    <*> genMaybe genText
    <*> genMaybe (elements modelThinkingLevels)
    <*> genMaybe (resize 2 (listOf genDiagnostic))
    <*> genUsage
    <*> elements [minBound .. maxBound]
    <*> genMaybe genDeferred
    <*> genMaybe genText
    <*> genMaybe genText
    <*> genMaybe arbitrary
    <*> genNat
    <*> genMaybe genNat

genToolResult :: Gen ToolResultMessage
genToolResult =
  ToolResultMessage
    <$> genText
    <*> genText
    <*> resize 3 (listOf genUserBlock)
    <*> genMaybe genValue
    <*> genMaybe genUsage
    <*> genMaybe (NestedToolCalls <$> resize 3 (listOf genNested) <*> arbitrary)
    <*> arbitrary
    <*> genNat
    <*> genMaybe genNat
  where
    genNested =
      NestedToolCallRecord
        <$> genText
        <*> genText
        <*> genMaybe genObject
        <*> genMaybe genNat
        <*> elements [minBound .. maxBound]
        <*> genMaybe genNat
        <*> genMaybe genText

-- | 角色不是已知角色的消息；原始 JSON 里带着它的 role。
genCustomMessage :: Gen Message
genCustomMessage = do
  role <- (<> "Custom") <$> genKey
  body <- genObject
  pure (MCustom role (Object (KeyMap.insert "role" (String role) body)))

genMessage :: Gen Message
genMessage =
  oneof
    [ MSystem <$> genSystemMessage
    , MUser <$> genUserMessage
    , MAssistant <$> genAssistantMessage
    , MToolResult <$> genToolResult
    , genCustomMessage
    ]

genContext :: Gen Context
genContext = Context <$> genMaybe genText <*> resize 4 (listOf genMessage) <*> resize 2 (listOf genTool)

-- 兼容性设置

compatTests :: TestTree
compatTests =
  testGroup
    "兼容性设置"
    [ testCase "OpenRouter 路由：max_price 嵌套、sort 对象的 partition 为 null" do
        let upstream =
              parseValue
                "{\"allow_fallbacks\":false,\"data_collection\":\"deny\",\"order\":[\"a\",\"b\"],\"sort\":{\"by\":\"price\",\"partition\":null},\"max_price\":{\"prompt\":1,\"completion\":\"2\"},\"preferred_min_throughput\":{\"p50\":10,\"p90\":5},\"preferred_max_latency\":3}"
        routing <- assertReencodes @OpenRouterRouting upstream
        orAllowFallbacks routing @?= Just False
        orDataCollection routing @?= Just DataDeny
        orSort routing @?= Just (SortByObject (Just "price") (Just Nothing))
        orMaxPricePrompt routing @?= Just (PriceNumber 1)
        orMaxPriceCompletion routing @?= Just (PriceText "2")
        orPreferredMinThroughput routing @?= Just (PercentileCutoffs (M.fromList [("p50", 10), ("p90", 5)]))
        orPreferredMaxLatency routing @?= Just (PercentileNumber 3)
    , testCase "聊天模板参数的各种值" do
        compat <-
          assertReencodes @OpenAICompletionsCompat $
            parseValue
              "{\"thinkingFormat\":\"chat-template\",\"chatTemplateKwargs\":{\"a\":\"x\",\"b\":1.5,\"c\":true,\"d\":null,\"e\":{\"$var\":\"thinking.effort\",\"omitWhenOff\":true}},\"thinkingTokenBudgetField\":\"thinking_budget_tokens\",\"sessionAffinityFormat\":\"openai-nosession\",\"promptCacheKeyMode\":\"disabled\",\"cacheControlFormat\":\"anthropic\",\"vllmPriority\":-1}"
        ocChatTemplateKwargs compat
          @?= Just
            ( M.fromList
                [ ("a", KwargText "x")
                , ("b", KwargNumber 1.5)
                , ("c", KwargBool True)
                , ("d", KwargNull)
                , ("e", KwargVar VarThinkingEffort (Just True))
                ]
            )
        ocThinkingTokenBudgetField compat @?= Just BudgetFieldThinkingBudgetTokens
        ocSessionAffinityFormat compat @?= Just SAFNoSession
        ocVllmPriority compat @?= Just (-1)
    , testCase "不认识的兼容性字段被忽略" do
        compat <- decodeOrFail @OpenAIResponsesCompat (parseValue "{\"supportsToolSearch\":true,\"futureFlag\":1}")
        compat @?= emptyOpenAIResponsesCompat {orSupportsToolSearch = Just True}
        toJSON compat @?= parseValue "{\"supportsToolSearch\":true}"
    , testCase "提供商级覆盖：一个扁平对象分到各 API" do
        compat <- decodeOrFail @ProviderCompat (parseValue "{\"supportsStrictMode\":true,\"forceAdaptiveThinking\":true,\"imageInput\":\"assets\"}")
        ocSupportsStrictMode (pcOpenAICompletions compat) @?= Just True
        bcSupportsStrictMode (pcBedrock compat) @?= Just True
        anForceAdaptiveThinking (pcAnthropicMessages compat) @?= Just True
        soImageInput (pcSystemOne compat) @?= Just ImageInputAssets
        assertBool "Responses 组不会多出字段" (isNothing (orSupportsMaxOutputTokens (pcOpenAIResponses compat)))
        toJSON compat @?= parseValue "{\"supportsStrictMode\":true,\"forceAdaptiveThinking\":true,\"imageInput\":\"assets\"}"
    , testProperty "OpenRouter 路由 编码→解码 不变" (forAll genRouting roundTrips)
    , testProperty "Anthropic 兼容性 编码→解码 不变" (forAll genAnthropicCompat roundTrips)
    , testCase "枚举拼写与上游一致" do
        map thinkingFormatText [minBound .. maxBound]
          @?= ["openai", "openrouter", "deepseek", "ant-ling", "together", "baseten", "zai", "qwen", "chat-template", "qwen-chat-template", "string-thinking"]
        map sessionAffinityFormatText [minBound .. maxBound] @?= ["openai", "openai-nosession", "openrouter"]
        map imageInputModeText [minBound .. maxBound] @?= ["assets", "images", "state-image-urls"]
        mapMaybe (A.decode . A.encode) [minBound .. maxBound :: StopReason] @?= ([minBound .. maxBound] :: [StopReason])
    ]

genRouting :: Gen OpenRouterRouting
genRouting =
  OpenRouterRouting
    <$> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe (elements [minBound .. maxBound])
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe names
    <*> genMaybe names
    <*> genMaybe names
    <*> genMaybe names
    <*> genMaybe (oneof [SortByText <$> genText, SortByObject <$> genMaybe genText <*> genMaybe (genMaybe genText)])
    <*> genMaybe price
    <*> genMaybe price
    <*> genMaybe price
    <*> genMaybe price
    <*> genMaybe price
    <*> genMaybe percentiles
    <*> genMaybe percentiles
  where
    names = resize 3 (listOf genText)
    price = oneof [PriceNumber <$> genDouble, PriceText <$> genText]
    percentiles =
      oneof
        [ PercentileNumber <$> genDouble
        , PercentileCutoffs . M.fromList <$> sublistOf [("p50", 1), ("p75", 2.5), ("p90", 3), ("p99", 40)]
        ]

genAnthropicCompat :: Gen AnthropicMessagesCompat
genAnthropicCompat =
  AnthropicMessagesCompat
    <$> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe (elements [minBound .. maxBound])
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe arbitrary
    <*> genMaybe (resize 3 (listOf fallback))
  where
    fallback = AnthropicAllowedFallbackModel <$> genText <*> genText <*> cost
    cost = ModelCost <$> genDouble <*> genDouble <*> genDouble <*> genDouble <*> genMaybe genDouble <*> genMaybe (resize 2 (listOf tier))
    tier = ModelCostTier <$> genDouble <*> (ModelCost <$> genDouble <*> genDouble <*> genDouble <*> genDouble <*> pure Nothing <*> pure Nothing)
