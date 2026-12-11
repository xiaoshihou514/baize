{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QuasiQuotes #-}

-- Google 系 API（Generative AI、Vertex、Interactions 与共享模块）的测试，移植自上游 test/google-*.test.ts
-- 里不访问网络的用例。HTTP 由测试里的假传输回放。
module Baize.Test.GoogleTests (tests) where

import Baize.Abort (AbortController (..), abort, newAbortController, waitAborted)
import Baize.Api (ApiKind (..), ApiWitness (..))
import Baize.Api.Google.InteractionsErrors
import Baize.Api.Google.Shared
import Baize.Api.Google.VertexCredentials
import Baize.Api.GoogleGenerativeAI
import Baize.Api.GoogleInteractions
import Baize.Api.GoogleVertex
import Baize.Compat (GoogleCompat (..))
import Baize.Errors (ProviderFailure (..))
import Baize.EventStream
import Baize.Fetch
import Baize.Identity (formatUserAgent)
import Baize.Json (objectFromList)
import Baize.ModelSchema
import Baize.Options
import Baize.Retry (isRetryableAssistantError)
import Baize.Test.Support (sseBody, testFields)
import Baize.Types
import Control.Concurrent (threadDelay)
import Control.Exception (throwIO)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.QQ.Simple (aesonQQ)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Environment (lookupEnv)
import System.IO (hClose, openTempFile)
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Google 系 API"
    [ convertToolsTests
    , constHandlingTests
    , unsignedToolCallTests
    , imageRoutingTests
    , signedEmptyBlockTests
    , thinkingSignatureTests
    , thinkingLevelMapTests
    , stopReasonTests
    , streamErrorTests
    , retryTests
    , requestShapeTests
    , vertexResolutionTests
    , vertexCredentialTests
    , interactionsStreamTests
    , interactionsReplayTests
    , interactionsErrorTests
    ]

-- 模型

googleFields :: Text -> ModelFields
googleFields modelId =
  (testFields "test-google" modelId)
    { mfBaseUrl = "https://example.invalid/v1beta"
    , mfContextWindow = 128000
    , mfMaxTokens = 4096
    , mfCost = zeroCost
    }

googleModel :: Text -> Model 'GoogleGenerativeAI
googleModel modelId = KnownModel WGoogleGenerativeAI Nothing (googleFields modelId)

googleModelWith :: Text -> Maybe GoogleCompat -> Maybe ThinkingLevelMap -> Model 'GoogleGenerativeAI
googleModelWith modelId compat levels = KnownModel WGoogleGenerativeAI compat (googleFields modelId) {mfThinkingLevelMap = levels}

vertexModelWith :: Text -> Maybe GoogleCompat -> Maybe ThinkingLevelMap -> Model 'GoogleVertex
vertexModelWith modelId compat levels =
  KnownModel WGoogleVertex compat (googleFields modelId) {mfProvider = "test-vertex", mfBaseUrl = "https://example.invalid/v1", mfThinkingLevelMap = levels}

-- 目录里的 google-vertex/gemini-3-flash-preview：baseUrl 是带 {location} 的占位。
catalogVertexModel :: Model 'GoogleVertex
catalogVertexModel =
  KnownModel
    WGoogleVertex
    Nothing
    (testFields "google-vertex" "gemini-3-flash-preview")
      { mfBaseUrl = "https://{location}-aiplatform.googleapis.com"
      , mfThinkingLevelMap = Just (levelMap [("off", Nothing), ("minimal", Just "minimal"), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Nothing), ("max", Nothing)])
      }

-- 上游测试里的 Google 模型：baseUrl 指向测试主机，不推理。
plainModel :: Model 'GoogleGenerativeAI
plainModel = KnownModel WGoogleGenerativeAI Nothing (testFields "test-provider" "test-model") {mfBaseUrl = "https://upstream.test/v1", mfReasoning = False}

plainVertexModel :: Model 'GoogleVertex
plainVertexModel = KnownModel WGoogleVertex Nothing (testFields "test-provider" "test-model") {mfBaseUrl = "https://upstream.test/v1", mfReasoning = False}

interactionsModel :: Model 'GoogleInteractions
interactionsModel =
  KnownModel
    WGoogleInteractions
    Nothing
    (testFields "google-ai-ultra" "gemini-4-hydrogen")
      { mfBaseUrl = "https://generativelanguage.googleapis.com/v1beta"
      , mfInput = [TextModality, ImageModality]
      , mfCost = zeroCost
      , mfThinkingLevelMap = Just (levelMap [("off", Nothing), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Just "xhigh"), ("max", Nothing)])
      }

levelMap :: [(Text, Maybe Text)] -> ThinkingLevelMap
levelMap entries = Map.fromList [(level, value) | (name, value) <- entries, Just level <- [modelThinkingLevelFromText name]]

-- 消息

userText :: Text -> Message
userText text = MUser (UserMessage (UserText text) 0)

assistantFrom :: Text -> Text -> Text -> [AssistantContent] -> Message
assistantFrom api provider modelId content =
  MAssistant (pendingAssistantMessage api provider modelId 0) {amContent = content, amStopReason = StopToolUse}

assistantOf :: Model api -> [AssistantContent] -> Message
assistantOf model = assistantFrom (modelApiText model) (modelProviderOf model) (modelIdOf model)

toolCall :: Text -> Text -> [(Text, A.Value)] -> AssistantContent
toolCall identifier name arguments = AToolCall (ToolCall identifier name (objectFromList arguments) Nothing Nothing Nothing)

toolResult :: Text -> Text -> [UserContentBlock] -> Message
toolResult callId name content =
  MToolResult
    ToolResultMessage
      { trToolCallId = callId
      , trToolName = name
      , trContent = content
      , trDetails = Nothing
      , trUsage = Nothing
      , trNestedCalls = Nothing
      , trIsError = False
      , trTimestamp = 0
      , trDurationMs = Nothing
      }

textBlock :: Text -> UserContentBlock
textBlock text = UText (TextContent text Nothing)

transcript :: [Message] -> TranscriptContext
transcript messages = normalizeContext (Context Nothing messages [])

helloContext :: TranscriptContext
helloContext = transcript [userText "hello"]

tool :: [(Text, A.Value)] -> Tool
tool parameters = Tool "test_tool" "A test tool" (objectFromList parameters) Nothing

toolWith :: A.Value -> Tool
toolWith = \case
  A.Object parameters -> Tool "test_tool" "A test tool" parameters Nothing
  _ -> Tool "test_tool" "A test tool" mempty Nothing

-- JSON 辅助

at :: [Text] -> A.Value -> Maybe A.Value
at [] value = Just value
at (name : rest) (A.Object object) = KeyMap.lookup (Key.fromText name) object >>= at rest
at _ _ = Nothing

-- 唯一一份 functionDeclaration。
firstDeclaration :: [Tool] -> Bool -> Maybe A.Value
firstDeclaration tools useParameters = case convertTools tools useParameters True of
  Right (Just [A.Object wrapper]) -> case KeyMap.lookup "functionDeclarations" wrapper of
    Just (A.Array declarations) -> foldr (const . Just) Nothing declarations
    _ -> Nothing
  _ -> Nothing

-- 假传输

-- 由状态、响应头与响应体块组成的响应。
respond :: Int -> [(Text, Text)] -> [B.ByteString] -> IO HttpResponse
respond status headers chunks = do
  remaining <- newIORef chunks
  pure
    HttpResponse
      { responseStatusCode = status
      , responseStatusText = if status == 200 then "OK" else "Error"
      , responseHeaderList = headers
      , responseReadChunk = atomicModifyIORef' remaining $ \case
          [] -> ([], B.empty)
          (chunk : rest) -> (rest, chunk)
      , responseClose = pure ()
      }

-- 按请求序号与请求本身决定响应的传输，并记下每个请求。
scriptedFetch :: (Int -> HttpRequest -> IO HttpResponse) -> IO (Fetch, IORef [HttpRequest])
scriptedFetch handler = do
  recorded <- newIORef []
  let fetch = Fetch $ \request -> do
        index <- atomicModifyIORef' recorded (\requests -> (requests ++ [request], length requests))
        handler index request
  pure (fetch, recorded)

-- 每次都返回同样内容的传输。
constantFetch :: Int -> [(Text, Text)] -> [B.ByteString] -> IO (Fetch, IORef [HttpRequest])
constantFetch status headers chunks = scriptedFetch (\_ _ -> respond status headers chunks)

sseHeaders :: [(Text, Text)]
sseHeaders = [("content-type", "text/event-stream")]

requestBodyJson :: HttpRequest -> A.Value
requestBodyJson = fromMaybe A.Null . A.decodeStrict . requestBody

headerOf :: Text -> HttpRequest -> Maybe Text
headerOf name request = lookup (T.toLower name) [(T.toLower key, value) | (key, value) <- requestHeaders request]

-- 选项

withBase :: (ProviderRequestOptions -> ProviderRequestOptions) -> StreamOptions ext -> StreamOptions ext
withBase f options = options {streamBase = f (streamBase options)}

googleOptions :: StreamOptions GoogleExtra
googleOptions = streamOptions (GoogleExtra Nothing Nothing)

vertexOptions :: StreamOptions GoogleVertexExtra
vertexOptions = streamOptions (GoogleVertexExtra Nothing Nothing Nothing Nothing)

interactionsOptions :: StreamOptions GoogleInteractionsExtra
interactionsOptions =
  withBase (\base -> base {prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer token")])}) (streamOptions (GoogleInteractionsExtra Nothing Nothing))

simpleWith :: Maybe ThinkingLevel -> Maybe ThinkingBudgets -> SimpleStreamOptions
simpleWith reasoning budgets = simpleStreamOptions {streamExtra = SimpleExtra Nothing reasoning Nothing budgets}

-- 截获 onPayload 收到的参数，然后让请求失败。
capturePayload :: (TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)) -> TranscriptContext -> SimpleStreamOptions -> IO A.Value
capturePayload run context options = do
  captured <- newIORef A.Null
  let hook payload _ = writeIORef captured payload >> throwIO (ProviderFailure "payload captured")
  result <- run context (withBase (\base -> base {prApiKey = Just "test", prOnPayload = Just hook}) options) >>= streamResult
  assertBool "请求在 onPayload 处失败" (maybe False ("payload captured" `T.isInfixOf`) (amErrorMessage result))
  readIORef captured

thinkingConfigOf :: A.Value -> Maybe A.Value
thinkingConfigOf = at ["config", "thinkingConfig"]

-- 两个适配器的截获函数，用于两边都跑的用例。
data Adapter = Adapter
  { adapterName :: Text
  , captureWith :: Text -> Maybe GoogleCompat -> Maybe ThinkingLevelMap -> SimpleStreamOptions -> TranscriptContext -> IO A.Value
  }

adapters :: [Adapter]
adapters =
  [ Adapter "Google Generative AI" (\i c l o ctx -> capturePayload (streamGoogleGenerativeAISimple (googleModelWith i c l)) ctx o)
  , Adapter "Google Vertex" (\i c l o ctx -> capturePayload (streamGoogleVertexSimple (vertexModelWith i c l)) ctx o)
  ]

-- 工具转换

convertToolsTests :: TestTree
convertToolsTests =
  testGroup
    "工具转换"
    [ testCase "useParameters 时去掉 JSON Schema 的元声明" do
        let parameters =
              [aesonQQ|{
                "$schema": "http://json-schema.org/draft-07/schema#", "$id": "urn:bash-tool", "$comment": "A bash tool",
                "$defs": {"commandDef": {"type": "string"}}, "definitions": {"legacyDef": {"type": "number"}},
                "type": "object", "properties": {"command": {"type": "string"}}, "required": ["command"]
              }|]
        (firstDeclaration [toolWith parameters] True >>= at ["parameters"])
          @?= Just [aesonQQ|{"type": "object", "properties": {"command": {"type": "string"}}, "required": ["command"]}|]
    , testCase "递归去掉嵌套的元声明" do
        let parameters =
              [aesonQQ|{"$schema": "x", "type": "object", "properties": {"deep": {"$schema": "x", "$id": "urn:nested", "type": "string"}}}|]
        (firstDeclaration [toolWith parameters] True >>= at ["parameters"])
          @?= Just [aesonQQ|{"type": "object", "properties": {"deep": {"type": "string"}}}|]
    , testCase "去掉元声明时保留 $ref" do
        let parameters = [aesonQQ|{"$schema": "x", "type": "object", "properties": {"refProp": {"$ref": "#/$defs/someDef", "type": "string"}}}|]
        (firstDeclaration [toolWith parameters] True >>= at ["parameters"])
          @?= Just [aesonQQ|{"type": "object", "properties": {"refProp": {"$ref": "#/$defs/someDef", "type": "string"}}}|]
    , testCase "parametersJsonSchema 保留 $schema" do
        let parameters = [aesonQQ|{"$schema": "http://json-schema.org/draft-07/schema#", "type": "object", "properties": {"command": {"type": "string"}}, "required": ["command"]}|]
        (firstDeclaration [toolWith parameters] False >>= at ["parametersJsonSchema"]) @?= Just parameters
    , testCase "没有 $schema 的工具原样转换" do
        let parameters = [aesonQQ|{"type": "object", "properties": {"path": {"type": "string"}}, "required": ["path"]}|]
        (firstDeclaration [toolWith parameters] True >>= at ["parameters"]) @?= Just parameters
        (firstDeclaration [toolWith parameters] True >>= at ["name"]) @?= Just "test_tool"
        (firstDeclaration [toolWith parameters] True >>= at ["description"]) @?= Just "A test tool"
    , testCase "Gemini 3 上严格工具用 VALIDATED 模式" do
        let strictTool = (tool [("type", "object"), ("properties", A.object [])]) {toolConstrainedSampling = Just (JsonSchemaStrict StrictRequire)}
        supportsGoogleStrictToolSampling (googleModel "gemini-3.1-pro-preview") @?= True
        supportsGoogleStrictToolSampling (googleModel "gemini-2.5-pro") @?= False
        resolveGoogleFunctionCallingMode [strictTool] Nothing True @?= Right (Just ModeValidated)
        case resolveGoogleFunctionCallingMode [strictTool] Nothing False of
          Left message -> assertBool (T.unpack message) ("Tool \"test_tool\" requires JSON-schema constrained sampling" `T.isPrefixOf` message)
          Right mode -> assertFailure ("应当失败，得到 " <> show mode)
    , testCase "识别带前缀的 Gemini 3+ id，compat.supportsStrictMode 覆盖检测（#12321）" do
        supportsGoogleStrictToolSampling (googleModel "randomprefix-gemini-4-argon") @?= True
        supportsGoogleStrictToolSampling (googleModel "vendor-gemini-2.5-pro") @?= False
        supportsGoogleStrictToolSampling (googleModel "argon-latest") @?= False
        supportsGoogleStrictToolSampling (googleModelWith "argon-latest" (Just (GoogleCompat (Just True))) Nothing) @?= True
        supportsGoogleStrictToolSampling (googleModelWith "gemini-3.1-pro-preview" (Just (GoogleCompat (Just False))) Nothing) @?= False
    , testCase "带前缀的 Gemini 3+ id 与 compat.supportsStrictMode 发送 VALIDATED（#12321）" do
        let preferTool = (tool [("type", "object"), ("properties", A.object [])]) {toolConstrainedSampling = Just (JsonSchemaStrict StrictPrefer)}
            context = normalizeContext (Context Nothing [userText "Hi"] [preferTool])
            modeOf payload = at ["config", "toolConfig", "functionCallingConfig", "mode"] payload
        mapM_
          ( \adapter -> do
              validated <- captureWith adapter "randomprefix-gemini-4-argon" Nothing Nothing simpleStreamOptions context
              modeOf validated @?= Just "VALIDATED"
              plain <- captureWith adapter "argon-latest" Nothing Nothing simpleStreamOptions context
              modeOf plain @?= Nothing
              overridden <- captureWith adapter "argon-latest" (Just (GoogleCompat (Just True))) Nothing simpleStreamOptions context
              modeOf overridden @?= Just "VALIDATED"
          )
          adapters
    , testCase "没有工具时为 Nothing" do
        convertTools [] False True @?= Right Nothing
        convertTools [] True True @?= Right Nothing
    ]

constHandlingTests :: TestTree
constHandlingTests =
  testGroup
    "const 改写（#11308）"
    ( [ testCase ("保留 " <> T.unpack key <> " 下的字面数据") do
          let literal = [aesonQQ|{"const": "literal-data", "properties": {"nested": {"const": 1}}}|]
              value = if key `elem` ["enum", "examples"] then A.toJSON [literal] else literal
              parameters = A.object [("type", "object"), ("properties", A.object [("value", A.object [("type", "object"), (Key.fromText key, value)])])]
          (firstDeclaration [toolWith parameters] False >>= at ["parametersJsonSchema"]) @?= Just parameters
      | key <- ["default", "examples", "enum", "const", "x-custom"]
      ]
        ++ [ testCase ("改写 " <> T.unpack key <> " 里的 schema 时保留名字") do
               let parameters = A.object [("type", "object"), (Key.fromText key, [aesonQQ|{"__proto__": {"const": "x"}, "const": {"const": "y"}, "properties": {"const": "z"}}|])]
                   expected = A.object [("type", "object"), (Key.fromText key, [aesonQQ|{"__proto__": {"enum": ["x"]}, "const": {"enum": ["y"]}, "properties": {"enum": ["z"]}}|])]
               (firstDeclaration [toolWith parameters] False >>= at ["parametersJsonSchema"]) @?= Just expected
           | key <- ["properties", "patternProperties", "$defs", "definitions", "dependentSchemas", "dependencies"]
           ]
        ++ [ testCase "只改写承载 schema 的关键字" do
               let parameters =
                     [aesonQQ|{
                       "type": "object", "additionalProperties": {"const": "x"}, "unevaluatedProperties": false,
                       "propertyNames": {"const": "name"},
                       "allOf": [{"if": {"const": "x"}, "then": {"const": "y"}, "else": {"not": {"const": "z"}}}],
                       "properties": {"list": {"type": "array", "items": [{"const": 1}], "prefixItems": [{"const": 2}],
                         "additionalItems": {"const": 3}, "contains": {"const": 4}, "unevaluatedItems": {"const": 5}}},
                       "dependencies": {"list": ["other"]}
                     }|]
               (firstDeclaration [toolWith parameters] False >>= at ["parametersJsonSchema"])
                 @?= Just
                   [aesonQQ|{
                     "type": "object", "additionalProperties": {"enum": ["x"]}, "unevaluatedProperties": false,
                     "propertyNames": {"enum": ["name"]},
                     "allOf": [{"if": {"enum": ["x"]}, "then": {"enum": ["y"]}, "else": {"not": {"enum": ["z"]}}}],
                     "properties": {"list": {"type": "array", "items": [{"enum": [1]}], "prefixItems": [{"enum": [2]}],
                       "additionalItems": {"enum": [3]}, "contains": {"enum": [4]}, "unevaluatedItems": {"enum": [5]}}},
                     "dependencies": {"list": ["other"]}
                   }|]
           , testCase "字符串与数字的 const 改成单值 enum" do
               let parameters =
                     [aesonQQ|{
                       "type": "object",
                       "properties": {
                         "origin": {"type": "string", "const": "zq-src-7"},
                         "mode": {"anyOf": [{"type": "string", "const": "a"}, {"type": "string", "const": "b"}]},
                         "level": {"oneOf": [{"const": 1}, {"const": 2}]},
                         "flag": {"type": "boolean", "const": true},
                         "list": {"type": "array", "items": {"const": "x"}},
                         "const": {"type": "string"}
                       },
                       "required": ["origin"]
                     }|]
               (firstDeclaration [toolWith parameters] False >>= at ["parametersJsonSchema"])
                 @?= Just
                   [aesonQQ|{
                     "type": "object",
                     "properties": {
                       "origin": {"type": "string", "enum": ["zq-src-7"]},
                       "mode": {"anyOf": [{"type": "string", "enum": ["a"]}, {"type": "string", "enum": ["b"]}]},
                       "level": {"oneOf": [{"enum": [1]}, {"enum": [2]}]},
                       "flag": {"type": "boolean", "const": true},
                       "list": {"type": "array", "items": {"enum": ["x"]}},
                       "const": {"type": "string"}
                     },
                     "required": ["origin"]
                   }|]
           ]
    )

-- 消息转换

gemini3Context :: Model api -> Text -> Text -> Maybe Text -> TranscriptContext
gemini3Context model provider modelId signature =
  transcript
    [ userText "Hi"
    , assistantFrom (modelApiText model) provider modelId
        [ AToolCall (ToolCall "call_1" "bash" (objectFromList [("command", "echo hi")]) signature Nothing Nothing)
        , toolCall "call_2" "bash" [("command", "ls -la")]
        ]
    , toolResult "call_1" "bash" [textBlock "hi"]
    , toolResult "call_2" "bash" [textBlock "files"]
    ]

functionCallParts :: [GoogleContent] -> [GoogleFunctionCall]
functionCallParts contents = [call | content <- contents, FunctionCallPart call <- contentParts content]

functionResponseParts :: [GoogleContent] -> [GoogleFunctionResponse]
functionResponseParts contents = [response | content <- contents, FunctionResponsePart response <- contentParts content]

modelTurn :: [GoogleContent] -> Maybe GoogleContent
modelTurn contents = case [content | content <- contents, contentRole content == RoleModel] of
  (content : _) -> Just content
  [] -> Nothing

mentions :: Text -> [GoogleContent] -> Bool
mentions needle contents = needle `T.isInfixOf` TE.decodeUtf8 (BL.toStrict (A.encode (map contentValue contents)))

unsignedToolCallTests :: TestTree
unsignedToolCallTests =
  testGroup
    "Gemini 3 未签名的工具调用"
    [ testCase "保留工具调用 id（generative-ai、3.6-flash 与 vertex 的历史）" do
        let check :: Model api -> IO ()
            check model = do
              let contents = convertMessages model (gemini3Context model (modelProviderOf model) (modelIdOf model) Nothing) 0
              map callId (functionCallParts contents) @?= [Just "call_1", Just "call_2"]
              map responseId (functionResponseParts contents) @?= [Just "call_1", Just "call_2"]
        check (googleModel "gemini-3-pro-preview")
        check (googleModel "gemini-3.6-flash")
        check (vertexModelWith "gemini-3-pro-preview" Nothing Nothing)
    , testCase "Google Gen AI 的未签名调用不加 skip_thought_signature_validator" do
        let model = googleModel "gemini-3-pro-preview"
            contents = convertMessages model (gemini3Context model (modelProviderOf model) "other-model" Nothing) 0
        map callThoughtSignature (functionCallParts contents) @?= [Nothing, Nothing]
        assertBool "没有哨兵值" (not (mentions "skip_thought_signature_validator" contents))
        assertBool "没有 Historical context 文字" (not (mentions "Historical context" contents))
    , testCase "Vertex 的未签名调用不加 skip_thought_signature_validator" do
        let model = vertexModelWith "gemini-3-pro-preview" Nothing Nothing
            contents = convertMessages model (gemini3Context model (modelProviderOf model) (modelIdOf model) Nothing) 0
        map callThoughtSignature (functionCallParts contents) @?= [Nothing, Nothing]
        assertBool "没有哨兵值" (not (mentions "skip_thought_signature_validator" contents))
    , testCase "同一提供商与模型时保留合法的 thoughtSignature" do
        let model = googleModel "gemini-3-pro-preview"
            contents = convertMessages model (gemini3Context model (modelProviderOf model) (modelIdOf model) (Just "AAAAAAAAAAAAAAAAAAAAAA==")) 0
        map callThoughtSignature (functionCallParts contents) @?= [Just "AAAAAAAAAAAAAAAAAAAAAA==", Nothing]
    , testCase "保留 URL 安全的 base64 签名（#12637）" do
        let model = googleModel "gemini-3-pro-preview"
            contents = convertMessages model (gemini3Context model (modelProviderOf model) (modelIdOf model) (Just "AY89a18tFAnVDb0ig_7rIyoV")) 0
        map callThoughtSignature (functionCallParts contents) @?= [Just "AY89a18tFAnVDb0ig_7rIyoV", Nothing]
    , testCase "不是 Gemini 3 的模型不带 id 也不带签名" do
        let model = googleModel "gemini-2.5-flash"
            contents = convertMessages model (gemini3Context model (modelProviderOf model) "other-model" Nothing) 0
        map callId (functionCallParts contents) @?= [Nothing, Nothing]
        map callThoughtSignature (functionCallParts contents) @?= [Nothing, Nothing]
        map responseId (functionResponseParts contents) @?= [Nothing, Nothing]
    , testCase "requiresToolCallId 的判定" do
        map requiresToolCallId ["gemini-2.5-flash", "gemini-3.6-flash", "randomprefix-gemini-4-argon", "vendor-gemini-2.5-flash", "claude-sonnet-4-5", "gpt-oss-120b"]
          @?= [False, True, True, False, True, True]
    ]

imageContext :: Model api -> [Message]
imageContext model =
  [ userText "read the files"
  , assistantOf model [toolCall "call_a" "read" [("path", "a.txt")], toolCall "call_img" "read" [("path", "image.png")], toolCall "call_b" "read" [("path", "b.txt")]]
  , toolResult "call_a" "read" [textBlock "alpha text"]
  , toolResult "call_img" "read" [UImage (ImageContent "abc" "image/png")]
  , toolResult "call_b" "read" [textBlock "beta text"]
  ]

imageModel :: Text -> Model 'GoogleGenerativeAI
imageModel modelId = KnownModel WGoogleGenerativeAI Nothing (googleFields modelId) {mfProvider = "google", mfInput = [TextModality, ImageModality]}

imageRoutingTests :: TestTree
imageRoutingTests =
  testGroup
    "工具结果图片的路由"
    [ testCase "Gemini 2.x 保留单独的图片用户轮" do
        let model = imageModel "gemini-2.5-flash"
            contents = convertMessages model (transcript (imageContext model)) 0
        length contents @?= 5
        case contents of
          [_, _, results, images, lastResult] -> do
            assertBool "第三轮全是函数结果" (all isResponse (contentParts results))
            take 1 (contentParts images) @?= [TextPart (GoogleText "Tool result image:" False Nothing)]
            drop 1 (contentParts images) @?= [InlineDataPart (InlineData "image/png" "abc")]
            assertBool "最后一轮是函数结果" (all isResponse (contentParts lastResult))
          _ -> assertFailure "轮数不对"
    , testCase "Gemini 3 把图片放进函数结果" do
        let model = imageModel "gemini-3-pro-preview"
            contents = convertMessages model (transcript (imageContext model)) 0
        length contents @?= 3
        case drop 2 contents of
          [results] -> do
            length (contentParts results) @?= 3
            [responseParts response | FunctionResponsePart response <- drop 1 (take 2 (contentParts results))] @?= [[InlineData "image/png" "abc"]]
          _ -> assertFailure "轮数不对"
    , testCase "带前缀的 Gemini 3+ id 也放进函数结果（#12321）" do
        let model = imageModel "randomprefix-gemini-4-argon"
            contents = convertMessages model (transcript (imageContext model)) 0
        length contents @?= 3
        map responseParts (functionResponseParts contents) @?= [[], [InlineData "image/png" "abc"], []]
    , testCase "只有空白的工具结果文字算作没有文字（#8720）" do
        let model = imageModel "gemini-3-pro-preview"
            adjust = \case
              MToolResult message
                | trToolCallId message == "call_a" -> MToolResult message {trContent = [textBlock "\r\n"]}
                | trToolCallId message == "call_img" -> MToolResult message {trContent = textBlock " \n" : trContent message}
              other -> other
            contents = convertMessages model (transcript (map adjust (imageContext model))) 0
        map responseValue (functionResponseParts contents)
          @?= [FunctionOutput "", FunctionOutput "(see attached image)", FunctionOutput "beta text"]
    ]
  where
    isResponse = \case
      FunctionResponsePart {} -> True
      _ -> False

validSignature :: Text
validSignature = "AAAAAAAAAAAAAAAAAAAAAA=="

signedEmptyBlockTests :: TestTree
signedEmptyBlockTests =
  testGroup
    "带签名的空块"
    [ testCase "保留带签名的空思考块，让签名回传" do
        let model = (googleModel "gemini-3-pro-preview") `withProvider` "google"
            parts = turnParts model (assistantOf model [AThinking (ThinkingContent "" (Just validSignature) False), toolCall "call_1" "bash" [("command", "ls")]])
        [thought | TextPart (GoogleText _ thought (Just signature)) <- parts, signature == validSignature] @?= [True]
    , testCase "带签名的空文本块同样保留" do
        let model = (googleModel "gemini-3-pro-preview") `withProvider` "google"
            parts = turnParts model (assistantOf model [AText (TextContent "" (Just validSignature)), toolCall "call_1" "bash" [("command", "ls")]])
        length [() | TextPart (GoogleText _ _ (Just signature)) <- parts, signature == validSignature] @?= 1
    , testCase "没有签名的空块仍然丢掉" do
        let model = (googleModel "gemini-3-pro-preview") `withProvider` "google"
            parts = turnParts model (assistantOf model [AThinking (ThinkingContent "" Nothing False), AText (TextContent "   " Nothing), toolCall "call_1" "bash" [("command", "ls")]])
        map isCall parts @?= [True]
    , testCase "来自其他提供商或模型的带签名空块仍然丢掉（签名不可用）" do
        let model = (googleModel "gemini-3-pro-preview") `withProvider` "google"
            message =
              assistantFrom (modelApiText model) "google" "other-model"
                [AThinking (ThinkingContent "" (Just validSignature) False), AText (TextContent "" (Just validSignature)), toolCall "call_1" "bash" [("command", "ls")]]
            contents = convertMessages model (transcript [userText "Hi", message]) 0
        map isCall (maybe [] contentParts (modelTurn contents)) @?= [True]
        assertBool "签名不出现" (not (mentions validSignature contents))
    ]
  where
    withProvider model provider = mapModelFields (\fields -> fields {mfProvider = provider}) model
    turnParts model message = maybe [] contentParts (modelTurn (convertMessages model (transcript [userText "Hi", message]) 0))
    isCall = \case
      FunctionCallPart {} -> True
      _ -> False

thinkingSignatureTests :: TestTree
thinkingSignatureTests =
  testGroup
    "思考签名"
    [ testCase "thought 为 true 是思考" do
        isThinkingPart (objectFromList [("thought", A.Bool True)]) @?= True
        isThinkingPart (objectFromList [("thought", A.Bool True), ("thoughtSignature", "opaque-signature")]) @?= True
    , testCase "只有 thoughtSignature 不算思考" do
        isThinkingPart (objectFromList [("thoughtSignature", "opaque-signature")]) @?= False
        isThinkingPart (objectFromList [("thought", A.Bool False), ("thoughtSignature", "opaque-signature")]) @?= False
        isThinkingPart (objectFromList []) @?= False
        isThinkingPart (objectFromList [("thought", A.Bool False), ("thoughtSignature", "")]) @?= False
    , testCase "后续增量省略签名时保留已有的签名" do
        let first = retainThoughtSignature Nothing (Just "sig-1")
            second = retainThoughtSignature first Nothing
            third = retainThoughtSignature second (Just "")
        (first, second, third) @?= (Just "sig-1", Just "sig-1", Just "sig-1")
    , testCase "新的非空签名替换旧签名" do
        retainThoughtSignature (Just "sig-1") (Just "sig-2") @?= Just "sig-2"
    ]

-- 思考等级

thinkingLevelMapTests :: TestTree
thinkingLevelMapTests =
  testGroup
    "思考等级映射"
    ( [ testCase "穷举解析支持的等级与映射值" do
          let plain = googleModelWith "gemini-3.7-flash" Nothing (Just Map.empty)
          mapM_ (\(level, expected) -> resolveGoogleThinkingLevel plain level @?= Right expected) $
            zip [TLMinimal, TLLow, TLMedium, TLHigh, TLXhigh] [ResolvedMinimal ..]
          mapM_
            ( \(mapped, expected) -> do
                let model = googleModelWith "gemini-3.7-flash" Nothing (Just (levelMap [("high", Just mapped), ("xhigh", Just mapped), ("max", Just mapped)]))
                mapM_ (\level -> resolveGoogleThinkingLevel model level @?= Right expected) [TLHigh, TLXhigh, TLMax]
            )
            ( zip ["minimal", "low", "medium", "high", "xhigh"] [ResolvedMinimal ..]
                ++ zip ["MINIMAL", "LOW", "MEDIUM", "HIGH", "XHIGH"] [ResolvedMinimal ..]
            )
          resolveGoogleThinkingLevel (googleModelWith "gemini-3.7-flash" Nothing (Just (levelMap [("xhigh", Just "extreme")]))) TLXhigh
            @?= Left "Unsupported Google thinking level mapping for test-google/gemini-3.7-flash: xhigh -> extreme"
          resolveGoogleThinkingLevel plain TLMax
            @?= Left "Unsupported Google thinking level mapping for test-google/gemini-3.7-flash: max -> undefined"
      ]
        ++ concat
          [ [ testCase (T.unpack (adapterName adapter) <> "：没有请求推理时用最低的支持等级（#9455）") do
                payload <- captureWith adapter "gemini-3.8-flash" Nothing (Just gemini3Levels) simpleStreamOptions helloContext
                thinkingConfigOf payload @?= Just [aesonQQ|{"thinkingLevel": "LOW"}|]
            , testCase (T.unpack (adapterName adapter) <> "：Gemini 3.1 Pro 保留原生的 medium") do
                payload <- captureWith adapter "gemini-3.1-pro-preview" Nothing (Just gemini3Levels) (simpleWith (Just TLMedium) Nothing) helloContext
                thinkingConfigOf payload @?= Just [aesonQQ|{"includeThoughts": true, "thinkingLevel": "MEDIUM"}|]
            , testCase (T.unpack (adapterName adapter) <> "：没有请求推理时关闭 Gemini 2.5 的思考") do
                payload <- captureWith adapter "gemini-2.5-flash" Nothing (Just Map.empty) simpleStreamOptions helloContext
                thinkingConfigOf payload @?= Just [aesonQQ|{"thinkingBudget": 0}|]
            , testCase (T.unpack (adapterName adapter) <> "：Gemini 4 用思考等级（#10890）") do
                payload <- captureWith adapter "gemini-4-argon" Nothing (Just Map.empty) (simpleWith (Just TLMedium) Nothing) helloContext
                thinkingConfigOf payload @?= Just [aesonQQ|{"includeThoughts": true, "thinkingLevel": "MEDIUM"}|]
            , testCase (T.unpack (adapterName adapter) <> "：支持 xhigh 的 Gemini 4 发送 XHIGH（#12184）") do
                let levels = Map.insert (MTLLevel TLXhigh) (Just "xhigh") gemini3Levels
                payload <- captureWith adapter "gemini-4-hydrogen" Nothing (Just levels) (simpleWith (Just TLXhigh) Nothing) helloContext
                thinkingConfigOf payload @?= Just [aesonQQ|{"includeThoughts": true, "thinkingLevel": "XHIGH"}|]
            ]
          | adapter <- adapters
          ]
        ++ [ testCase ("Google Generative AI 把 " <> show reasoning <> " 映射到支持的等级") do
               payload <- captureGoogle "gemini-3.7-flash" [("xhigh", Just "high"), ("max", Just "high")] (Just reasoning) Nothing
               thinkingConfigOf payload @?= Just [aesonQQ|{"includeThoughts": true, "thinkingLevel": "HIGH"}|]
           | reasoning <- [TLXhigh, TLMax]
           ]
        ++ [ testCase "大写的提供商值也按标准等级处理" do
               payload <- captureGoogle "gemini-3.7-flash" [("high", Just "LOW")] (Just TLHigh) Nothing
               (thinkingConfigOf payload >>= at ["thinkingLevel"]) @?= Just "LOW"
           , testCase "词元预算按映射后的等级选取" do
               payload <- captureGoogle "gemini-2.5-flash" [("xhigh", Just "high")] (Just TLXhigh) (Just (ThinkingBudgets Nothing Nothing Nothing (Just 1234)))
               (thinkingConfigOf payload >>= at ["thinkingBudget"]) @?= Just (A.Number 1234)
           , testCase "xhigh 用 high 的词元预算" do
               payload <- captureGoogle "gemini-2.5-flash" [("xhigh", Just "xhigh")] (Just TLXhigh) (Just (ThinkingBudgets Nothing Nothing Nothing (Just 1234)))
               (thinkingConfigOf payload >>= at ["thinkingBudget"]) @?= Just (A.Number 1234)
           , testCase "Vertex 映射扩展等级" do
               payload <- captureVertex "gemini-3.7-flash" [("xhigh", Just "high")] (Just TLXhigh) Nothing
               thinkingConfigOf payload @?= Just [aesonQQ|{"includeThoughts": true, "thinkingLevel": "HIGH"}|]
           , testCase "Vertex 上 xhigh 用 high 的词元预算" do
               payload <- captureVertex "gemini-2.5-pro" [("xhigh", Just "xhigh")] (Just TLXhigh) Nothing
               (thinkingConfigOf payload >>= at ["thinkingBudget"]) @?= Just (A.Number 32768)
           , testCase "Vertex 上 Gemini 2.5 Flash-Lite 的词元预算" do
               payload <- captureVertex "gemini-2.5-flash-lite" [] (Just TLMinimal) Nothing
               (thinkingConfigOf payload >>= at ["thinkingBudget"]) @?= Just (A.Number 512)
           , testCase "Vertex 的词元预算按映射后的等级选取" do
               payload <- captureVertex "gemini-2.5-flash" [("max", Just "high")] (Just TLMax) (Just (ThinkingBudgets Nothing Nothing Nothing (Just 4321)))
               (thinkingConfigOf payload >>= at ["thinkingBudget"]) @?= Just (A.Number 4321)
           , testCase "映射不合法时请求失败并说明原因" do
               result <- streamGoogleGenerativeAISimple (googleModelWith "gemini-3.7-flash" Nothing (Just (levelMap [("high", Just "extreme")]))) helloContext (withBase (\b -> b {prApiKey = Just "k"}) (simpleWith (Just TLHigh) Nothing)) >>= streamResult
               amErrorMessage result @?= Just "Unsupported Google thinking level mapping for test-google/gemini-3.7-flash: high -> extreme"
           ]
    )
  where
    gemini3Levels = levelMap [("off", Nothing), ("minimal", Nothing), ("low", Just "low"), ("medium", Just "medium"), ("high", Just "high"), ("xhigh", Nothing), ("max", Nothing)]
    captureGoogle modelId levels reasoning budgets =
      capturePayload (streamGoogleGenerativeAISimple (googleModelWith modelId Nothing (Just (levelMap levels)))) helloContext (simpleWith reasoning budgets)
    captureVertex modelId levels reasoning budgets =
      capturePayload (streamGoogleVertexSimple (vertexModelWith modelId Nothing (Just (levelMap levels)))) helloContext (simpleWith reasoning budgets)

-- 停止原因

-- 一个 generateContent 块。
finishChunk :: Text -> Bool -> A.Value
finishChunk reason withCall =
  A.object
    [ ("responseId", "google-response-id")
    , ( "candidates"
      , A.toJSON
          [ A.object $
              [("finishReason", A.String reason)]
                ++ [("content", [aesonQQ|{"parts": [{"functionCall": {"id": "call-1", "name": "echo", "args": {"value": "truncated"}}}]}|]) | withCall]
          ]
      )
    , ("usageMetadata", [aesonQQ|{"promptTokenCount": 1, "candidatesTokenCount": 0, "totalTokenCount": 1}|])
    ]

-- 用给定的 SSE 块跑两个适配器，返回最终消息。
runBoth :: [A.Value] -> IO [(Text, AssistantMessage)]
runBoth chunks = do
  (fetch, _) <- constantFetch 200 sseHeaders [sseBody chunks]
  google <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "test-api-key", prFetch = Just fetch}) googleOptions) >>= streamResult
  vertex <- streamGoogleVertex plainVertexModel helloContext (withBase (\b -> b {prApiKey = Just "test-api-key", prFetch = Just fetch}) vertexOptions) >>= streamResult
  pure [("Google Generative AI", google), ("Google Vertex", vertex)]

stopReasonTests :: TestTree
stopReasonTests =
  testGroup
    "停止原因"
    [ testCase "CONTINUATION 与 MAX_TOKENS 一样映射为 length（#12097）" do
        mapStopReason "CONTINUATION" @?= Right StopLength
        mapStopReason "MAX_TOKENS" @?= Right StopLength
        mapStopReason "STOP" @?= Right StopStop
        mapStopReason "SAFETY" @?= Right StopError
        mapStopReason "SOMETHING_NEW" @?= Left "Unhandled stop reason: SOMETHING_NEW"
    , testCase "CONTINUATION 以 length 结束本轮，不发续接请求（#12097）" do
        let chunk = [aesonQQ|{"candidates": [{"content": {"role": "model", "parts": [{"text": "partial"}]}, "finishReason": "CONTINUATION", "continuationToken": "token-1"}]}|]
        (fetch, recorded) <- constantFetch 200 sseHeaders [sseBody [chunk]]
        google <- streamGoogleGenerativeAISimple plainModel helloContext (withBase (\b -> b {prApiKey = Just "test-key", prFetch = Just fetch}) simpleStreamOptions) >>= streamResult
        vertex <- streamGoogleVertexSimple plainVertexModel helloContext (withBase (\b -> b {prApiKey = Just "test-key", prFetch = Just fetch}) simpleStreamOptions) >>= streamResult
        requests <- readIORef recorded
        length requests @?= 2
        (amStopReason google, amStopReason vertex) @?= (StopLength, StopLength)
    , testCase "保留 Gemini 原始的停止原因（MALFORMED_FUNCTION_CALL 与 SAFETY）" do
        results <- runBoth [finishChunk "MALFORMED_FUNCTION_CALL" False]
        mapM_
          ( \(_, message) -> do
              amStopReason message @?= StopError
              amRawStopReason message @?= Just "MALFORMED_FUNCTION_CALL"
              amErrorMessage message @?= Just "Provider stopped with: MALFORMED_FUNCTION_CALL"
              isRetryableAssistantError message @?= False
          )
          results
        safety <- runBoth [finishChunk "SAFETY" False]
        map (amErrorMessage . snd) safety @?= [Just "Provider stopped with: SAFETY", Just "Provider stopped with: SAFETY"]
    , testCase "MALFORMED_RESPONSE 是可重试的错误（#12622）" do
        results <- runBoth [finishChunk "MALFORMED_RESPONSE" False]
        mapM_
          ( \(name, message) -> do
              amStopReason message @?= StopError
              amRawStopReason message @?= Just "MALFORMED_RESPONSE"
              amErrorMessage message @?= Just "Provider stopped with: MALFORMED_RESPONSE"
              assertBool (T.unpack name) (isRetryableAssistantError message)
          )
          results
    , testCase "MAX_TOKENS 带工具调用仍是 length" do
        results <- runBoth [finishChunk "MAX_TOKENS" True]
        mapM_
          ( \(_, message) -> do
              amStopReason message @?= StopLength
              amRawStopReason message @?= Just "MAX_TOKENS"
              assertBool "有工具调用" (or [True | AToolCall _ <- amContent message])
          )
          results
    , testCase "STOP 带工具调用映射为 toolUse" do
        results <- runBoth [finishChunk "STOP" True]
        mapM_
          ( \(_, message) -> do
              amStopReason message @?= StopToolUse
              amRawStopReason message @?= Just "STOP"
              [tcArguments call | AToolCall call <- amContent message] @?= [objectFromList [("value", "truncated")]]
          )
          results
    , testCase "按顺序把每个块交给 onProviderStreamEvent，再归一化" do
        let chunks =
              [ [aesonQQ|{"responseId": "resp_google", "candidates": [{"content": {"parts": [{"text": "hello"}]}}]}|]
              , [aesonQQ|{"candidates": [{"finishReason": "STOP"}], "usageMetadata": {"promptTokenCount": 2, "candidatesTokenCount": 1, "totalTokenCount": 3}}|]
              ]
        (fetch, _) <- constantFetch 200 sseHeaders [sseBody chunks]
        received <- newIORef []
        let observe event model = modifyIORef' received (++ [(event, modelInfoId model)])
            withObserver :: StreamOptions ext -> StreamOptions ext
            withObserver options = (withBase (\b -> b {prApiKey = Just "test-api-key", prFetch = Just fetch}) options) {streamOnProviderStreamEvent = Just observe}
        google <- streamGoogleGenerativeAI plainModel helloContext (withObserver googleOptions) >>= streamResult
        vertex <- streamGoogleVertex plainVertexModel helloContext (withObserver vertexOptions) >>= streamResult
        events <- readIORef received
        events @?= [(chunk, "test-model") | chunk <- chunks ++ chunks]
        mapM_
          ( \message -> do
              amStopReason message @?= StopStop
              amResponseId message @?= Just "resp_google"
              amContent message @?= [AText (TextContent "hello" Nothing)]
              usageTotalTokens (amUsage message) @?= 3
          )
          [google, vertex]
    , testCase "流式的思考、文本与工具调用：签名、块事件与用量" do
        let chunks =
              [ [aesonQQ|{"candidates": [{"content": {"parts": [{"text": "Let me", "thought": true, "thoughtSignature": "c2ln"}]}}]}|]
              , [aesonQQ|{"candidates": [{"content": {"parts": [{"text": " think", "thought": true}]}}]}|]
              , [aesonQQ|{"candidates": [{"content": {"parts": [{"text": "Answer", "thoughtSignature": "dGV4dA=="}]}}]}|]
              , [aesonQQ|{"candidates": [{"content": {"parts": [{"functionCall": {"name": "bash", "args": {"command": "ls"}}, "thoughtSignature": "Y2FsbA=="}]}, "finishReason": "STOP"}],
                  "usageMetadata": {"promptTokenCount": 100, "cachedContentTokenCount": 40, "candidatesTokenCount": 10, "thoughtsTokenCount": 5, "totalTokenCount": 115}}|]
              ]
        (fetch, _) <- constantFetch 200 sseHeaders [sseBody chunks]
        let model = mapModelFields (\f -> f {mfCost = zeroCost {mcInput = 1, mcOutput = 2, mcCacheRead = 0.5}}) plainModel
        stream <- streamGoogleGenerativeAI model helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch}) googleOptions)
        events <- drainEvents stream
        map streamEventName events
          @?= ["start", "thinking_start", "thinking_delta", "thinking_delta", "thinking_end", "text_start", "text_delta", "text_end", "toolcall_start", "toolcall_delta", "toolcall_end", "done"]
        message <- streamResult stream
        case amContent message of
          [AThinking thinking, AText text, AToolCall call] -> do
            (thText thinking, thSignature thinking) @?= ("Let me think", Just "c2ln")
            (txText text, txSignature text) @?= ("Answer", Just "dGV4dA==")
            (tcName call, tcThoughtSignature call) @?= ("bash", Just "Y2FsbA==")
            assertBool "生成的 id 以工具名开头" ("bash_" `T.isPrefixOf` tcId call)
          other -> assertFailure ("内容不对：" <> show other)
        amStopReason message @?= StopToolUse
        let usage = amUsage message
        (usageInput usage, usageOutput usage, usageCacheRead usage, usageReasoning usage, usageTotalTokens usage) @?= (60, 15, 40, Just 5, 115)
        costTotal (usageCost usage) @?= (60 * 1 + 15 * 2 + 40 * 0.5) / 1000000
    ]

-- 流错误

streamErrorTests :: TestTree
streamErrorTests =
  testGroup
    "流错误"
    [ testCase "区分被拦截的提示与空的流（#12330）" do
        let ratings = [aesonQQ|[{"category": "HARM_CATEGORY_SEXUALLY_EXPLICIT", "probability": "HIGH"}]|]
            googleFeedback = A.object [("blockReason", "PROHIBITED_CONTENT"), ("safetyRatings", ratings)]
            vertexFeedback = A.object [("blockReason", "PROHIBITED_CONTENT"), ("blockReasonMessage", "Blocked by policy"), ("safetyRatings", ratings)]
        (blockedGoogleFetch, _) <- constantFetch 200 sseHeaders [sseBody [A.object [("promptFeedback", googleFeedback)]]]
        (blockedVertexFetch, _) <- constantFetch 200 sseHeaders [sseBody [A.object [("promptFeedback", vertexFeedback)]]]
        (emptyFetch, _) <- constantFetch 200 sseHeaders [""]
        let googleRun fetch = streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "test-key", prFetch = Just fetch}) googleOptions) >>= streamResult
            vertexRun fetch = streamGoogleVertex plainVertexModel helloContext (withBase (\b -> b {prApiKey = Just "test-key", prFetch = Just fetch}) vertexOptions) >>= streamResult
        blockedGoogle <- googleRun blockedGoogleFetch
        amStopReason blockedGoogle @?= StopError
        amErrorMessage blockedGoogle @?= Just "Google prompt blocked: PROHIBITED_CONTENT. Safety rating: HARM_CATEGORY_SEXUALLY_EXPLICIT (HIGH)"
        isRetryableAssistantError blockedGoogle @?= False
        emptyGoogle <- googleRun emptyFetch
        amErrorMessage emptyGoogle @?= Just "Google stream ended without a finish reason after receiving 0 chunks"
        isRetryableAssistantError emptyGoogle @?= True
        blockedVertex <- vertexRun blockedVertexFetch
        amErrorMessage blockedVertex
          @?= Just "Google Vertex prompt blocked: PROHIBITED_CONTENT. Blocked by policy. Safety rating: HARM_CATEGORY_SEXUALLY_EXPLICIT (HIGH)"
        isRetryableAssistantError blockedVertex @?= False
        emptyVertex <- vertexRun emptyFetch
        amErrorMessage emptyVertex @?= Just "Google Vertex stream ended without a finish reason after receiving 0 chunks"
        isRetryableAssistantError emptyVertex @?= True
    , testCase "多个安全评级用复数形式，没有类别的评级被跳过" do
        formatGooglePromptBlockError "Google" (objectFromList [("safetyRatings", [aesonQQ|[{"category": "A"}, {"probability": "LOW"}, {"category": "B", "probability": "MEDIUM"}]|])])
          @?= "Google prompt blocked: unknown reason. Safety ratings: A, B (MEDIUM)"
    , testCase "HTTP 错误按 SDK 的格式给出消息" do
        (jsonFetch, _) <- constantFetch 400 [("content-type", "application/json; charset=UTF-8")] ["{\n  \"error\": {\n    \"code\": 400,\n    \"message\": \"The input token count (1196265) exceeds the maximum number of tokens allowed (1048575).\",\n    \"status\": \"INVALID_ARGUMENT\"\n  }\n}\n"]
        jsonResult <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just jsonFetch}) googleOptions) >>= streamResult
        amErrorMessage jsonResult
          @?= Just "{\"error\":{\"code\":400,\"message\":\"The input token count (1196265) exceeds the maximum number of tokens allowed (1048575).\",\"status\":\"INVALID_ARGUMENT\"}}"
        (textFetch, _) <- constantFetch 502 [("content-type", "text/html")] ["Bad gateway"]
        textResult <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just textFetch}) googleOptions) >>= streamResult
        amErrorMessage textResult @?= Just "{\"error\":{\"message\":\"Bad gateway\",\"code\":502,\"status\":\"Error\"}}"
    , testCase "流里带 HTTP 错误码的 error 对象结束请求" do
        (fetch, _) <- constantFetch 200 sseHeaders [sseBody [[aesonQQ|{"error": {"code": 503, "message": "overloaded", "status": "UNAVAILABLE"}}|]]]
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch}) googleOptions) >>= streamResult
        amStopReason result @?= StopError
        assertBool "消息以 got status 开头" (maybe False ("got status: UNAVAILABLE. " `T.isPrefixOf`) (amErrorMessage result))
    , testCase "没有 API 密钥时失败" do
        result <- streamGoogleGenerativeAISimple plainModel helloContext simpleStreamOptions >>= streamResult
        amErrorMessage result @?= Just "No API key for provider: test-provider"
    , testCase "已取消的信号在发请求之前结束为 aborted" do
        (fetch, recorded) <- constantFetch 200 sseHeaders [""]
        controller <- newAbortController
        abort (controllerSignal controller)
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prSignal = Just (controllerSignal controller)}) googleOptions) >>= streamResult
        amStopReason result @?= StopAborted
        amErrorMessage result @?= Just "Request aborted"
        requests <- readIORef recorded
        length requests @?= 0
    ]

-- 重试

retryTests :: TestTree
retryTests =
  testGroup
    "请求重试"
    [ testCase "可重试的状态在 maxRetries 内重试" do
        (fetch, recorded) <- scriptedFetch $ \index _ ->
          if index == 0 then respond 429 [] ["busy"] else respond 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prMaxRetries = Just 1}) googleOptions) >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        length requests @?= 2
    , testCase "未设置 maxRetries 时不重试" do
        (fetch, recorded) <- constantFetch 429 [] ["busy"]
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch}) googleOptions) >>= streamResult
        amStopReason result @?= StopError
        requests <- readIORef recorded
        length requests @?= 1
    , testCase "不可重试的状态不重试" do
        (fetch, recorded) <- constantFetch 400 [] ["bad"]
        _ <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prMaxRetries = Just 2}) googleOptions) >>= streamResult
        requests <- readIORef recorded
        length requests @?= 1
    , testCase "失败的状态交给 onResponse（#12376）" do
        (fetch, _) <- constantFetch 429 [] ["busy"]
        responses <- newIORef []
        let onResponse response _ = modifyIORef' responses (++ [responseStatus response])
        _ <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prOnResponse = Just onResponse}) googleOptions) >>= streamResult
        statuses <- readIORef responses
        statuses @?= [429]
    , testCase "429 的 RetryInfo 超过上限时不重试，保留配额错误与延迟" do
        let body = "{\"error\":{\"code\":429,\"message\":\"daily quota exhausted\",\"details\":[{\"@type\":\"type.googleapis.com/google.rpc.RetryInfo\",\"retryDelay\":\"79200.25s\"}]}}"
        (fetch, recorded) <- constantFetch 429 [("content-type", "application/json")] [body]
        let options = withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prMaxRetries = Just 2, prMaxRetryDelayMs = Just 1000}) googleOptions
        result <- timeout 5_000_000 (streamGoogleGenerativeAI plainModel helloContext options >>= streamResult)
        case result of
          Nothing -> assertFailure "请求不应等到配额重置"
          Just message -> do
            amStopReason message @?= StopError
            let err = fromMaybe "" (amErrorMessage message)
            assertBool "错误注明延迟及上限" ("79201s retry delay (max: 1s)" `T.isInfixOf` err)
            assertBool "保留 Google 错误" ("daily quota exhausted" `T.isInfixOf` err)
        requests <- readIORef recorded
        length requests @?= 1
    , testCase "429 的 RetryInfo 在上限内时仍重试" do
        let body = "{\"error\":{\"details\":[{\"@type\":\"type.googleapis.com/google.rpc.RetryInfo\",\"retryDelay\":\"0.001s\"}]}}"
        (fetch, recorded) <- scriptedFetch $ \index _ ->
          if index == 0 then respond 429 [("content-type", "application/json")] [body] else respond 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prMaxRetries = Just 1, prMaxRetryDelayMs = Just 1}) googleOptions) >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        length requests @?= 2
    , testCase "重试忽略 retry-after（SDK 的错误不带响应头）" do
        (fetch, recorded) <- scriptedFetch $ \index _ ->
          if index == 0 then respond 503 [("retry-after", "3600")] ["down"] else respond 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        result <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prMaxRetries = Just 1}) googleOptions) >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        length requests @?= 2
    ]

-- 请求的形状

requestShapeTests :: TestTree
requestShapeTests =
  testGroup
    "REST 请求"
    [ testCase "Generative AI：网址、请求头与请求体" do
        (fetch, recorded) <- constantFetch 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        let lsTool = Tool "ls" "List files" (objectFromList [("type", "object"), ("properties", A.object [])]) Nothing
            context = normalizeContext (Context (Just "Be brief.") [userText "Hi"] [lsTool])
            model = googleModel "gemini-3-pro-preview"
            options =
              (withBase (\b -> b {prApiKey = Just "AIza-test", prFetch = Just fetch}) googleOptions)
                { streamTemperature = Just 0.5
                , streamMaxTokens = Just 1000
                , streamExtra = GoogleExtra (Just GoogleAny) (Just (GoogleThinking True Nothing (Just GoogleHigh)))
                }
        result <- streamGoogleGenerativeAI model context options >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        case requests of
          [request] -> do
            requestUrl request @?= "https://example.invalid/v1beta/models/gemini-3-pro-preview:streamGenerateContent?alt=sse"
            requestMethod request @?= "POST"
            headerOf "x-goog-api-key" request @?= Just "AIza-test"
            headerOf "content-type" request @?= Just "application/json"
            headerOf "user-agent" request @?= Just (formatUserAgent Nothing)
            requestBodyJson request
              @?= [aesonQQ|{
                    "contents": [{"role": "user", "parts": [{"text": "Hi"}]}],
                    "systemInstruction": {"role": "user", "parts": [{"text": "Be brief."}]},
                    "tools": [{"functionDeclarations": [{"name": "ls", "description": "List files", "parametersJsonSchema": {"type": "object", "properties": {}}}]}],
                    "toolConfig": {"functionCallingConfig": {"mode": "ANY"}},
                    "generationConfig": {"temperature": 0.5, "maxOutputTokens": 1000, "thinkingConfig": {"includeThoughts": true, "thinkingLevel": "HIGH"}}
                  }|]
          _ -> assertFailure "应当只有一个请求"
    , testCase "默认使用 pi 的 User-Agent，显式请求头覆盖它" do
        (fetch, recorded) <- constantFetch 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        _ <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch}) googleOptions) >>= streamResult
        _ <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prHeaders = Just (ProviderHeaders [("User-Agent", Just "custom-agent")])}) googleOptions) >>= streamResult
        requests <- readIORef recorded
        map (headerOf "user-agent") requests @?= [Just (formatUserAgent Nothing), Just "custom-agent"]
    , testCase "onPayload 替换的参数照样翻译成 REST 请求" do
        (fetch, recorded) <- constantFetch 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        let hook _ _ = pure (Just [aesonQQ|{"model": "models/gemini-custom", "contents": [], "config": {"topK": 3, "safetySettings": [], "abortSignal": {}}}|])
        _ <- streamGoogleGenerativeAI plainModel helloContext (withBase (\b -> b {prApiKey = Just "k", prFetch = Just fetch, prOnPayload = Just hook}) googleOptions) >>= streamResult
        requests <- readIORef recorded
        map requestUrl requests @?= ["https://upstream.test/v1/models/gemini-custom:streamGenerateContent?alt=sse"]
        map requestBodyJson requests @?= [[aesonQQ|{"contents": [], "safetySettings": [], "generationConfig": {"topK": 3}}|]]
    , testCase "minifyJsonText 只去掉字符串之外的空白" do
        minifyJsonText "{ \"a\" : \"x y\\\" z\" ,\n \"b\": [1, 2] }" @?= "{\"a\":\"x y\\\" z\",\"b\":[1,2]}"
    ]

-- Vertex 的认证与网址

vertexResolutionTests :: TestTree
vertexResolutionTests =
  testGroup
    "Vertex 的密钥与网址"
    [ testCase "占位与 ADC 标记的密钥不算 API 密钥" do
        resolveVertexApiKey (Just "<authenticated>") @?= Nothing
        resolveVertexApiKey (Just "gcp-vertex-credentials") @?= Nothing
        resolveVertexApiKey (Just "  ") @?= Nothing
        resolveVertexApiKey Nothing @?= Nothing
        resolveVertexApiKey (Just "AIzaSyExampleRealisticLookingApiKey123456") @?= Just "AIzaSyExampleRealisticLookingApiKey123456"
    , testCase "真实的 API 密钥走快速模式端点" do
        (fetch, recorded) <- constantFetch 200 sseHeaders [sseBody [finishChunk "STOP" False]]
        result <- streamGoogleVertex catalogVertexModel helloContext (withBase (\b -> b {prApiKey = Just "AIzaSyExampleRealisticLookingApiKey123456", prFetch = Just fetch}) vertexOptions) >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        map requestUrl requests @?= ["https://aiplatform.googleapis.com/v1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"]
        map (headerOf "x-goog-api-key") requests @?= [Just "AIzaSyExampleRealisticLookingApiKey123456"]
    , testCase "ADC 时网址带项目与区域；生成的 {location} 占位不当作自定义端点" do
        vertexUrl "https://{location}-aiplatform.googleapis.com" (VertexProjectEndpoint "test-project" "us-central1") "gemini-3-flash-preview"
          @?= Right "https://us-central1-aiplatform.googleapis.com/v1/projects/test-project/locations/us-central1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
        vertexUrl "https://{location}-aiplatform.googleapis.com" (VertexProjectEndpoint "p" "global") "gemini-3-flash-preview"
          @?= Right "https://aiplatform.googleapis.com/v1/projects/p/locations/global/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
    , testCase "自定义端点用于 ADC 与 API 密钥，不加项目路径" do
        vertexUrl "https://proxy.example.com" (VertexProjectEndpoint "test-project" "us-central1") "gemini-3-flash-preview"
          @?= Right "https://proxy.example.com/v1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
        vertexUrl "https://proxy.example.com" VertexApiKeyEndpoint "gemini-3-flash-preview"
          @?= Right "https://proxy.example.com/v1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
    , testCase "自定义端点已带版本时不再追加" do
        vertexUrl "https://proxy.example.com/v1/projects/test-project/locations/global" (VertexProjectEndpoint "test-project" "us-central1") "gemini-3-flash-preview"
          @?= Right "https://proxy.example.com/v1/projects/test-project/locations/global/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
    , testCase "带发布者的模型名按 SDK 的规则展开" do
        vertexUrl "" VertexApiKeyEndpoint "anthropic/claude-x"
          @?= Right "https://aiplatform.googleapis.com/v1/publishers/anthropic/models/claude-x:streamGenerateContent?alt=sse"
        vertexUrl "" VertexApiKeyEndpoint "a?b" @?= Left "invalid model parameter"
    , testCase "ADC 缺少项目或区域时失败" do
        (fetch, _) <- constantFetch 200 sseHeaders [""]
        let isolated = Map.fromList [("GOOGLE_CLOUD_PROJECT", ""), ("GCLOUD_PROJECT", ""), ("GOOGLE_CLOUD_LOCATION", "")]
        noProject <- streamGoogleVertex catalogVertexModel helloContext (withBase (\b -> b {prApiKey = Just "<authenticated>", prFetch = Just fetch, prEnv = Just isolated}) vertexOptions) >>= streamResult
        projectFromEnv <- lookupEnv "GOOGLE_CLOUD_PROJECT"
        when' (isNothing projectFromEnv) $
          amErrorMessage noProject @?= Just "Vertex AI requires a project ID. Set GOOGLE_CLOUD_PROJECT/GCLOUD_PROJECT or pass project in options."
        noLocation <-
          streamGoogleVertex catalogVertexModel helloContext ((withBase (\b -> b {prFetch = Just fetch, prEnv = Just isolated}) vertexOptions) {streamExtra = GoogleVertexExtra Nothing Nothing (Just "p") Nothing}) >>= streamResult
        locationFromEnv <- lookupEnv "GOOGLE_CLOUD_LOCATION"
        when' (isNothing locationFromEnv) $
          amErrorMessage noLocation @?= Just "Vertex AI requires a location. Set GOOGLE_CLOUD_LOCATION or pass location in options."
    ]
  where
    when' condition action = if condition then action else pure ()

-- Vertex 的应用默认凭据

-- 由 openssl 生成的测试用 RSA 私钥（PKCS#8）。
testPrivateKey :: Text
testPrivateKey =
  T.unlines
    [ "-----BEGIN PRIVATE KEY-----"
    , "MIICdgIBADANBgkqhkiG9w0BAQEFAASCAmAwggJcAgEAAoGBANIb2OVxUefiBA8q"
    , "uoOGZyHovD5OkCWQpuLbw8PqDyKII6ize2/O/lmS/P8K6IZe95praFfTZzOgliwX"
    , "fZeSnJstwxsTWcwRLP+a6EIgkIEWIzVD0h7SXk2h0DoImUohppdD24hZU6mZHnam"
    , "NA8HqWuRz5sc5m8bPmnuFgTshDgXAgMBAAECgYB/RFDoAfEb5SKSUU5ytqmnt4K2"
    , "tv3HU0xTI8z70b3jK9V1rWn6esZEWa2XivL32XRfe+nTMQFVG1N7V6tCcZMbroaX"
    , "xrJr5eci8wf3+NVXxWc/8SLe0cW3QgQQWUcuY60+lx7eOnW4I2Gwrgsl5YwpkcwS"
    , "4waGK8ZUXGxK/pgloQJBAPTgFXPNSbPMX1kPW/SXdWq3GHHMbJp/dT/c/JsOnMDs"
    , "fy6bZV1CaGmP60oRCq34A8nUu3V4y5k6FWPttnuH7ocCQQDbp20bJxc9ph0CVuqD"
    , "W/KcbBJYUHbkIPPEI2XJ/tYJ69uuRBF2A/dVOB3SSzGXTGjBVWD8LSlt4WBoO3aX"
    , "tb3xAkAa8n3p3HF748WqW1JXPEOjlrqN610YM2aHvJ3fwl/lqyDj1B33gVNUKo5N"
    , "/Eockup3z31BlCVzmzy3XnVyaqcJAkEA1HptDKsPzE74GN9DE7bKRY41YMDVgXBu"
    , "3fjv6ipdmlNRuo2V5neHtiQGlPqwCg+b9glFPCvju6scuzdqTO89wQJAHS/BIW9y"
    , "zavXyIkuH0N4biQinFE4TwLJ5omALChPgenuyo8T0GbGsagciN/aJXKpq8OlxPT0"
    , "5om7eYsVKm9nMQ=="
    , "-----END PRIVATE KEY-----"
    ]

-- openssl dgst -sha256 -sign 对同一签名输入给出的 JWT。
expectedAssertion :: Text
expectedAssertion =
  "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6ImtleS0xIn0.eyJpc3MiOiJzYUB0ZXN0LXByb2plY3QuaWFtLmdzZXJ2aWNlYWNjb3VudC5jb20iLCJzY29wZSI6Imh0dHBzOi8vd3d3Lmdvb2dsZWFwaXMuY29tL2F1dGgvY2xvdWQtcGxhdGZvcm0iLCJhdWQiOiJodHRwczovL29hdXRoMi5nb29nbGVhcGlzLmNvbS90b2tlbiIsImV4cCI6MTcwMDAwMzYwMCwiaWF0IjoxNzAwMDAwMDAwfQ.gvNvJOmHVVL-0Wdhu313YQO2cPOGwpMd5U4H3yAJ9Xlhxr5XuiZI_8FphHThkIgccWaThPaedZN1vtGKfoR9pp27IUUR7C0bgReEeHX30pKaLdkojWf1xGEN1JRDxDTIETnP_KmqOSLa_UzVPDeBkGjI_jr_Wy3m47DY_FLfaQc"

-- 把凭据写进临时文件，返回路径。
writeCredentials :: A.Value -> IO Text
writeCredentials value = do
  directory <- fromMaybe "/tmp" <$> lookupEnv "TMPDIR"
  (path, handle) <- openTempFile directory "baize-adc.json"
  hClose handle
  TIO.writeFile path (TE.decodeUtf8 (BL.toStrict (A.encode value)))
  pure (T.pack path)

-- ADC 的传输：令牌端点返回令牌，其余请求返回一个完整的回复。
adcFetch :: Text -> IO (Fetch, IORef [HttpRequest])
adcFetch token = scriptedFetch $ \_ request ->
  if requestUrl request == googleTokenUrl
    then respond 200 [("content-type", "application/json")] [TE.encodeUtf8 ("{\"access_token\":\"" <> token <> "\",\"expires_in\":3599,\"token_type\":\"Bearer\"}")]
    else respond 200 sseHeaders [sseBody [finishChunk "STOP" False]]

adcOptions :: Fetch -> Text -> StreamOptions GoogleVertexExtra
adcOptions fetch credentialsPath =
  withBase
    ( \b ->
        b
          { prApiKey = Just "<authenticated>"
          , prFetch = Just fetch
          , prEnv = Just (Map.fromList [("GOOGLE_APPLICATION_CREDENTIALS", credentialsPath), ("GOOGLE_CLOUD_PROJECT", "test-project"), ("GOOGLE_CLOUD_LOCATION", "us-central1")])
          }
    )
    vertexOptions

vertexCredentialTests :: TestTree
vertexCredentialTests =
  testGroup
    "Vertex 的应用默认凭据"
    [ testCase "服务账号的 JWT 断言与 openssl 的签名一致" do
        case parseRsaPrivateKeyPem testPrivateKey of
          Left err -> assertFailure (T.unpack err)
          Right key ->
            serviceAccountAssertion key (Just "key-1") "sa@test-project.iam.gserviceaccount.com" googleTokenUrl 1700000000 @?= Right expectedAssertion
    , testCase "服务账号：签名断言换取令牌，请求带 Bearer 令牌与项目网址，令牌被缓存" do
        path <-
          writeCredentials
            ( A.object
                [ ("type", "service_account")
                , ("client_email", "sa-cache@test-project.iam.gserviceaccount.com")
                , ("private_key_id", "key-1")
                , ("private_key", A.String testPrivateKey)
                , ("token_uri", A.String googleTokenUrl)
                ]
            )
        (fetch, recorded) <- adcFetch "ya29.service"
        first <- streamGoogleVertex catalogVertexModel helloContext (adcOptions fetch path) >>= streamResult
        second <- streamGoogleVertex catalogVertexModel helloContext (adcOptions fetch path) >>= streamResult
        (amStopReason first, amStopReason second) @?= (StopStop, StopStop)
        requests <- readIORef recorded
        map requestUrl requests
          @?= [ googleTokenUrl
              , "https://us-central1-aiplatform.googleapis.com/v1/projects/test-project/locations/us-central1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
              , "https://us-central1-aiplatform.googleapis.com/v1/projects/test-project/locations/us-central1/publishers/google/models/gemini-3-flash-preview:streamGenerateContent?alt=sse"
              ]
        case requests of
          (tokenRequest : apiRequests) -> do
            let form = TE.decodeUtf8 (requestBody tokenRequest)
            assertBool (T.unpack form) ("grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer" `T.isInfixOf` form)
            assertBool (T.unpack form) ("&assertion=eyJ" `T.isInfixOf` form)
            map (headerOf "authorization") apiRequests @?= [Just "Bearer ya29.service", Just "Bearer ya29.service"]
            map (headerOf "x-goog-api-key") apiRequests @?= [Nothing, Nothing]
          [] -> assertFailure "没有请求"
    , testCase "authorized_user：刷新令牌换取访问令牌，带计费项目请求头" do
        path <-
          writeCredentials
            ( A.object
                [ ("type", "authorized_user")
                , ("client_id", "client-1")
                , ("client_secret", "secret-1")
                , ("refresh_token", "rt-unique-1")
                , ("quota_project_id", "billing-project")
                ]
            )
        (fetch, recorded) <- adcFetch "ya29.user"
        result <- streamGoogleVertex catalogVertexModel helloContext (adcOptions fetch path) >>= streamResult
        amStopReason result @?= StopStop
        requests <- readIORef recorded
        case requests of
          [tokenRequest, apiRequest] -> do
            let form = TE.decodeUtf8 (requestBody tokenRequest)
            assertBool (T.unpack form) ("grant_type=refresh_token" `T.isInfixOf` form && "refresh_token=rt-unique-1" `T.isInfixOf` form)
            headerOf "content-type" tokenRequest @?= Just "application/x-www-form-urlencoded"
            headerOf "authorization" apiRequest @?= Just "Bearer ya29.user"
            headerOf "x-goog-user-project" apiRequest @?= Just "billing-project"
          _ -> assertFailure ("请求数不对：" <> show (length requests))
    , testCase "令牌请求失败时说明原因" do
        path <- writeCredentials (A.object [("type", "authorized_user"), ("client_id", "c"), ("client_secret", "s"), ("refresh_token", "rt-unique-2")])
        (fetch, _) <- constantFetch 400 [("content-type", "application/json")] ["{\"error\":\"invalid_grant\",\"error_description\":\"Token has been expired or revoked.\"}"]
        result <- streamGoogleVertex catalogVertexModel helloContext (adcOptions fetch path) >>= streamResult
        amErrorMessage result @?= Just "Google credentials token request failed with status 400: invalid_grant: Token has been expired or revoked."
    , testCase "凭据文件不存在时失败" do
        (fetch, _) <- constantFetch 200 sseHeaders [""]
        result <- streamGoogleVertex catalogVertexModel helloContext (adcOptions fetch "/nonexistent/baize-adc.json") >>= streamResult
        assertBool "说明凭据文件" (maybe False ("GOOGLE_APPLICATION_CREDENTIALS" `T.isInfixOf`) (amErrorMessage result))
    ]

-- Interactions

frame :: A.Value -> B.ByteString
frame value = TE.encodeUtf8 ("event: " <> eventType <> "\ndata: ") <> BL.toStrict (A.encode value) <> "\n\n"
  where
    eventType = case at ["event_type"] value of
      Just (A.String name) -> name
      _ -> "message"

recordedTurn :: [A.Value]
recordedTurn =
  [ [aesonQQ|{"event_type": "step.start", "index": 0, "step": {"type": "thought"}}|]
  , [aesonQQ|{"event_type": "step.delta", "index": 0, "delta": {"type": "thought_summary", "content": {"type": "text", "text": "Need the file."}}}|]
  , [aesonQQ|{"event_type": "step.delta", "index": 0, "delta": {"type": "thought_signature", "signature": "c2ln"}}|]
  , [aesonQQ|{"event_type": "step.stop", "index": 0}|]
  , [aesonQQ|{"event_type": "step.start", "index": 1, "step": {"type": "model_output"}}|]
  , [aesonQQ|{"event_type": "step.delta", "index": 1, "delta": {"type": "text", "text": "Reading it."}}|]
  , [aesonQQ|{"event_type": "step.stop", "index": 1}|]
  , [aesonQQ|{"event_type": "step.start", "index": 2, "step": {"type": "function_call", "id": "call_1", "name": "read_file", "arguments": {}}}|]
  , [aesonQQ|{"event_type": "step.delta", "index": 2, "delta": {"type": "arguments_delta", "arguments": "{\"path\":"}}|]
  , [aesonQQ|{"event_type": "step.delta", "index": 2, "delta": {"type": "arguments_delta", "arguments": "\"a.py\"}"}}|]
  , [aesonQQ|{"event_type": "step.stop", "index": 2}|]
  , [aesonQQ|{"event_type": "interaction.completed", "interaction": {"status": "requires_action", "usage": {"total_tokens": 184, "total_input_tokens": 114, "total_cached_tokens": 10, "total_output_tokens": 26, "total_thought_tokens": 44}}}|]
  ]

interactionsStreamTests :: TestTree
interactionsStreamTests =
  testGroup
    "Interactions 的流"
    [ testCase "思考、文本与函数调用步骤组成一条消息" do
        (fetch, _) <- constantFetch 200 sseHeaders [B.concat (map frame recordedTurn) <> "event: done\ndata: [DONE]\n\n"]
        message <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch}) interactionsOptions) >>= streamResult
        amContent message
          @?= [ AThinking (ThinkingContent "Need the file." (Just "c2ln") False)
              , AText (TextContent "Reading it." Nothing)
              , AToolCall (ToolCall "call_1" "read_file" (objectFromList [("path", "a.py")]) Nothing Nothing Nothing)
              ]
        amStopReason message @?= StopToolUse
        amRawStopReason message @?= Just "requires_action"
        let usage = amUsage message
        (usageInput usage, usageCacheRead usage, usageOutput usage, usageReasoning usage, usageTotalTokens usage) @?= (104, 10, 70, Just 44, 184)
    , testCase "在 interaction.completed 之前关闭的流是错误" do
        (fetch, _) <-
          constantFetch 200 sseHeaders [B.concat (map frame (take 1 recordedTurn ++ [[aesonQQ|{"event_type": "step.start", "index": 1, "step": {"type": "model_output"}}|], [aesonQQ|{"event_type": "step.delta", "index": 1, "delta": {"type": "text", "text": "Partial"}}|]]))]
        message <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch, prMaxRetries = Just 0}) interactionsOptions) >>= streamResult
        amStopReason message @?= StopError
        assertBool "说明流提前结束" (maybe False ("Google stream ended before interaction.completed" `T.isInfixOf`) (amErrorMessage message))
    , testCase "没有 Authorization 请求头时失败" do
        message <- streamGoogleInteractions interactionsModel helloContext (streamOptions (GoogleInteractionsExtra Nothing Nothing)) >>= streamResult
        amErrorMessage message @?= Just "No credentials for provider: google-ai-ultra"
    , testCase "无状态请求：支持的思考等级，不发采样设置" do
        (fetch, recorded) <- constantFetch 500 [] [""]
        let readFile' = Tool "read_file" "Read a file" (objectFromList [("type", "object"), ("properties", [aesonQQ|{"path": {"type": "string"}}|]), ("required", A.toJSON ["path" :: Text])]) Nothing
            context = normalizeContext (Context (Just "Be brief.") [userText "Hi"] [readFile'])
            options =
              (withBase (\b -> b {prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer token")]), prFetch = Just fetch, prMaxRetries = Just 0}) simpleStreamOptions)
                { streamTemperature = Just 0.5
                , streamExtra = SimpleExtra Nothing (Just TLMinimal) Nothing Nothing
                }
        _ <- streamGoogleInteractionsSimple interactionsModel context options >>= streamResult
        requests <- readIORef recorded
        case requests of
          [request] -> do
            requestUrl request @?= "https://generativelanguage.googleapis.com/v1beta/interactions:createPerUserQuota"
            headerOf "authorization" request @?= Just "Bearer token"
            headerOf "accept" request @?= Just "text/event-stream"
            let body = requestBodyJson request
            at ["model"] body @?= Just "gemini-4-hydrogen"
            at ["store"] body @?= Just (A.Bool False)
            at ["stream"] body @?= Just (A.Bool True)
            at ["system_instruction"] body @?= Just "Be brief."
            at ["tools"] body
              @?= Just [aesonQQ|[{"type": "function", "name": "read_file", "description": "Read a file", "parameters": {"type": "object", "properties": {"path": {"type": "string"}}, "required": ["path"]}}]|]
            -- Gemini 4 不接受 minimal（400），发送最接近的支持等级。
            at ["generation_config", "thinking_level"] body @?= Just "low"
            at ["generation_config", "thinking_summaries"] body @?= Just "auto"
            at ["generation_config", "temperature"] body @?= Nothing
            at ["input"] body @?= Just [aesonQQ|[{"type": "user_input", "content": [{"type": "text", "text": "Hi"}]}]|]
          _ -> assertFailure "应当只有一个请求"
    , testCase "超时只覆盖等待响应头，不覆盖长的流" do
        let fetch = Fetch $ \_ -> do
              remaining <- newIORef [(0 :: Int, frame [aesonQQ|{"event_type": "step.start", "index": 0, "step": {"type": "model_output"}}|]), (100, frame [aesonQQ|{"event_type": "step.delta", "index": 0, "delta": {"type": "text", "text": "Hello"}}|] <> frame [aesonQQ|{"event_type": "step.stop", "index": 0}|] <> frame [aesonQQ|{"event_type": "interaction.completed", "interaction": {"status": "completed"}}|])]
              pure
                HttpResponse
                  { responseStatusCode = 200
                  , responseStatusText = "OK"
                  , responseHeaderList = []
                  , responseReadChunk =
                      atomicModifyIORef' remaining (\case [] -> ([], Nothing); (x : rest) -> (rest, Just x)) >>= \case
                        Nothing -> pure B.empty
                        Just (delayMs, chunk) -> threadDelay (delayMs * 1000) >> pure chunk
                  , responseClose = pure ()
                  }
        message <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch, prTimeoutMs = Just 20}) interactionsOptions) >>= streamResult
        amStopReason message @?= StopStop
        amContent message @?= [AText (TextContent "Hello" Nothing)]
    , testCase "响应头没有按时到达时失败" do
        let fetch = Fetch $ \request -> waitAborted (requestSignal request) >> respond 200 [] []
        message <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch, prTimeoutMs = Just 20, prMaxRetries = Just 0}) interactionsOptions) >>= streamResult
        amStopReason message @?= StopError
        assertBool "说明超时" (maybe False ("Google response headers timed out after 20ms" `T.isInfixOf`) (amErrorMessage message))
    , testCase "流里的 error 事件结束请求" do
        (fetch, _) <- constantFetch 200 sseHeaders [frame [aesonQQ|{"event_type": "error", "error": {"message": "Backend exploded"}}|]]
        message <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch}) interactionsOptions) >>= streamResult
        amErrorMessage message @?= Just "Backend exploded"
    ]

-- 截获发出的步骤。
sentSteps :: [Message] -> IO (Maybe A.Value)
sentSteps history = do
  (fetch, recorded) <- constantFetch 500 [] [""]
  _ <- streamGoogleInteractions interactionsModel (transcript history) (withBase (\b -> b {prFetch = Just fetch}) interactionsOptions) >>= streamResult
  requests <- readIORef recorded
  pure $ case requests of
    (request : _) -> at ["input"] (requestBodyJson request)
    [] -> Nothing

replayHistory :: Text -> Text -> Text -> [Message]
replayHistory api provider modelId =
  [ userText "Read a.py"
  , assistantFrom api provider modelId [AThinking (ThinkingContent "Read the file first." (Just "c2lnbmF0dXJl") False), toolCall "call_1" "read_file" [("path", "a.py")]]
  , toolResult "call_1" "read_file" [textBlock "x = 1"]
  ]

interactionsReplayTests :: TestTree
interactionsReplayTests =
  testGroup
    "Interactions 的历史回放"
    [ testCase "在函数调用之前回放模型自己的签名思考" do
        steps <- sentSteps (replayHistory "google-interactions" "google-ai-ultra" "gemini-4-hydrogen")
        steps
          @?= Just
            [aesonQQ|[
              {"type": "user_input", "content": [{"type": "text", "text": "Read a.py"}]},
              {"type": "thought", "signature": "c2lnbmF0dXJl", "summary": [{"type": "text", "text": "Read the file first."}]},
              {"type": "function_call", "id": "call_1", "name": "read_file", "arguments": {"path": "a.py"}},
              {"type": "function_result", "call_id": "call_1", "name": "read_file", "result": "x = 1"}
            ]|]
    , testCase "其他模型的函数调用用 Google 的跳过哨兵标记" do
        steps <- sentSteps (replayHistory "anthropic-messages" "anthropic" "claude-opus-5-5")
        (steps >>= \case A.Array items -> Just (take 2 (drop 1 (foldr (:) [] items))); _ -> Nothing)
          @?= Just
            [ [aesonQQ|{"type": "thought", "signature": "skip_thought_signature_validator"}|]
            , [aesonQQ|{"type": "function_call", "id": "call_1", "name": "read_file", "arguments": {"path": "a.py"}}|]
            ]
    , testCase "出错的工具结果与图片结果" do
        let history =
              [ userText "Look"
              , assistantFrom "google-interactions" "google-ai-ultra" "gemini-4-hydrogen" [toolCall "c1" "shot" []]
              , MToolResult
                  ToolResultMessage
                    { trToolCallId = "c1"
                    , trToolName = "shot"
                    , trContent = [textBlock "partial", UImage (ImageContent "abc" "image/png")]
                    , trDetails = Nothing
                    , trUsage = Nothing
                    , trNestedCalls = Nothing
                    , trIsError = True
                    , trTimestamp = 0
                    , trDurationMs = Nothing
                    }
              ]
        steps <- sentSteps history
        (steps >>= \case A.Array items -> Just (drop 3 (foldr (:) [] items)); _ -> Nothing)
          @?= Just
            [ [aesonQQ|{"type": "function_result", "call_id": "c1", "name": "shot", "is_error": true,
                        "result": [{"type": "text", "text": "partial"}, {"type": "image", "mime_type": "image/png", "data": "abc"}]}|]
            ]
    ]

-- Interactions 的错误分类

allowanceMessage :: Text
allowanceMessage =
  "You've reached your monthly Google AI Ultra allowance in third-party apps. Switch to a Gemini API key (https://aistudio.google.com/apikey) or wait for it to reset."

allowanceBody :: Text
allowanceBody = encodeText (A.object [("error", A.object [("code", "too_many_requests"), ("message", A.String allowanceMessage)])])

learnMore :: Text
learnMore = "Learn more: https://ai.dev/connect"

allowanceHint :: Text
allowanceHint = "Use a Gemini API key until then. " <> learnMore

encodeText :: A.Value -> Text
encodeText = TE.decodeUtf8 . BL.toStrict . A.encode

quotaBody :: Text -> Text -> Text
quotaBody quotaId quotaValue =
  encodeText
    ( A.object
        [ ( "error"
          , A.object
              [ ("message", "Resource exhausted.")
              , ("details", A.toJSON [A.object [("@type", "type.googleapis.com/google.rpc.QuotaFailure"), ("violations", A.toJSON [A.object [("quotaId", A.String quotaId), ("quotaValue", A.String quotaValue)]])]])
              ]
          )
        ]
    )

zeroLimitBody :: Text
zeroLimitBody = encodeText [aesonQQ|{"error": {"message": "Rate limit exceeded for model gemini-4-argon (limit: 0 tokens per day)"}}|]

messageBody :: Text -> Text
messageBody message = encodeText (A.object [("error", A.object [("message", A.String message)])])

classify :: Int -> Text -> [(Text, Text)] -> GoogleInteractionsError
classify status body headers = classifyGoogleInteractionsError status headers body "gemini-4-hydrogen"

notOnPlanHint :: Text
notOnPlanHint = "gemini-4-hydrogen is not available on the Google AI Ultra plan. Choose another model."

interactionsErrorTests :: TestTree
interactionsErrorTests =
  testGroup
    "Interactions 的错误"
    [ testCase "保留 Google 的额度文字，只补上重置时间（Retry-After 至少 5 分钟）与指南" do
        classify 429 allowanceBody [("retry-after", "1050000")] @?= GoogleInteractionsError ("429 " <> allowanceMessage <> " Resets in 12d 3h. " <> learnMore) True
        classify 429 allowanceBody [("retry-after", "30")] @?= GoogleInteractionsError ("429 " <> allowanceMessage <> " " <> learnMore) True
    , testCase "Google 的文字没说明时由配额违例、清洗过的文字或长的 Retry-After 说明额度" do
        let reached = "Monthly Google AI Ultra allowance reached"
        gieMessage (classify 429 (quotaBody "GenerateTokensPer30DaysPerUser" "1000000") []) @?= "429 Resource exhausted. " <> reached <> ". " <> allowanceHint
        assertBool "清洗过的文字" (reached `T.isInfixOf` gieMessage (classify 429 (messageBody "Rate limit exceeded (usage per month)") []))
        classify 429 (messageBody "Too many requests.") [("retry-after", "19104")]
          @?= GoogleInteractionsError ("429 Too many requests. " <> reached <> " (resets in 5h 19m). " <> allowanceHint) True
    , testCase "额度为 0 表示计划不含这个模型" do
        classify 429 (quotaBody "GenerateRequestsPerMinutePerUserPerModel" "0") [] @?= GoogleInteractionsError ("429 Resource exhausted. " <> notOnPlanHint) True
        classify 429 zeroLimitBody [] @?= GoogleInteractionsError ("429 Rate limit exceeded for model gemini-4-argon (limit: 0 tokens per day) " <> notOnPlanHint) True
        classify 429 (messageBody "Quota exceeded. Please upgrade your tier.") [] @?= GoogleInteractionsError ("429 Quota exceeded. Please upgrade your tier. " <> notOnPlanHint) True
    , testCase "每分钟的 429 交给共享的重试规则" do
        classify 429 (messageBody "Too many requests.") [] @?= GoogleInteractionsError "429 Too many requests." False
        gieFinal (classify 429 (messageBody "Too many requests.") [("retry-after", "30")]) @?= False
    , testCase "说明计划外的模型" do
        let classify400 message = gieMessage (classifyGoogleInteractionsError 400 [] (encodeText (A.object [("error", A.object [("message", A.String message), ("code", "invalid_request")])])) "gemini-4-argon")
            hint = "gemini-4-argon is not available on the Google AI Ultra plan. Choose another model."
        classify400 "Model gemini-4-argon is not supported for per-user quota requests." @?= "400 Model gemini-4-argon is not supported for per-user quota requests. " <> hint
        classify400 "Model gemini-4-argon isn't supported for this request." @?= "400 Model gemini-4-argon isn't supported for this request. " <> hint
    , testCase "JSON 数组形式的 401 请重新登录" do
        let body = encodeText [aesonQQ|[{"error": {"code": 401, "message": "Request had invalid authentication credentials.", "status": "UNAUTHENTICATED"}}]|]
        gieMessage (classify 401 body []) @?= "401 Request had invalid authentication credentials. Run /login to sign in again."
    , testCase "区分范围不足、服务停用与没有计划" do
        let errorInfo reason =
              encodeText (A.toJSON [A.object [("error", A.object [("code", A.Number 403), ("message", "Permission denied."), ("details", A.toJSON [A.object [("@type", "type.googleapis.com/google.rpc.ErrorInfo"), ("reason", A.String reason)]])])]])
        gieMessage (classify 403 (errorInfo "ACCESS_TOKEN_SCOPE_INSUFFICIENT") []) @?= "403 Permission denied. Run /login to sign in again."
        gieMessage (classify 403 (messageBody "Request had insufficient authentication scopes.") []) @?= "403 Request had insufficient authentication scopes. Run /login to sign in again."
        gieMessage (classify 403 (errorInfo "SERVICE_DISABLED") []) @?= "403 Permission denied. The Google AI Ultra plan is currently unavailable in Pi."
        gieMessage (classify 403 (messageBody "Permission denied.") [])
          @?= "403 Permission denied. Your Google account does not have an eligible Google AI Ultra plan. Upgrade at https://ai.dev/ultra, or use a Gemini API key."
    , testCase "从 SSE 的 error 帧读出消息" do
        let body = "event: error\ndata: {\"error\":{\"message\":\"Function call is missing a thought_signature.\",\"code\":\"invalid_request\"},\"event_type\":\"error\"}\n\n"
        classify 400 body [] @?= GoogleInteractionsError "400 Function call is missing a thought_signature." False
    , testCase "读不出消息时用原文" do
        gieMessage (classify 500 "  upstream exploded \n" []) @?= "500 upstream exploded"
    , testCase "月度额度在请求层面与智能体层面都不重试" do
        (result, calls) <- runResponses [(429, [], allowanceBody), (429, [], allowanceBody)]
        calls @?= 1
        amStopReason result @?= StopError
        assertBool "带 Google 的文字" (maybe False (allowanceMessage `T.isInfixOf`) (amErrorMessage result))
        isRetryableAssistantError result @?= False
    , testCase "计划不含的模型在两个层面都不重试" do
        (result, calls) <- runResponses [(429, [], zeroLimitBody), (429, [], zeroLimitBody)]
        calls @?= 1
        assertBool "说明计划不含" (maybe False ("is not available on the Google AI Ultra plan" `T.isInfixOf`) (amErrorMessage result))
        isRetryableAssistantError result @?= False
    , testCase "每分钟的 429 重试后流出回答" do
        let events =
              [ [aesonQQ|{"event_type": "step.start", "index": 0, "step": {"type": "model_output"}}|]
              , [aesonQQ|{"event_type": "step.delta", "index": 0, "delta": {"type": "text", "text": "hello"}}|]
              , [aesonQQ|{"event_type": "step.stop", "index": 0}|]
              , [aesonQQ|{"event_type": "interaction.completed", "interaction": {"id": "i1", "status": "completed"}}|]
              ]
        (result, calls) <- runResponses [(429, [("retry-after", "0")], messageBody "Too many requests."), (200, [], TE.decodeUtf8 (B.concat (map frame events)))]
        calls @?= 2
        amStopReason result @?= StopStop
        amContent result @?= [AText (TextContent "hello" Nothing)]
        amResponseId result @?= Just "i1"
    , testCase "最终的 429 消息带状态码与分类后的文字" do
        (result, calls) <- runResponses (replicate 3 (429, [("retry-after", "0")], messageBody "Too many requests."))
        calls @?= 3
        amErrorMessage result @?= Just "429 Too many requests."
        isRetryableAssistantError result @?= True
    ]
  where
    runResponses responses = do
      (fetch, recorded) <- scriptedFetch $ \index _ -> case drop index responses of
        ((status, headers, body) : _) -> respond status headers [TE.encodeUtf8 body]
        [] -> respond 500 [] []
      result <- streamGoogleInteractions interactionsModel helloContext (withBase (\b -> b {prFetch = Just fetch, prMaxRetries = Just 2}) interactionsOptions) >>= streamResult
      calls <- length <$> readIORef recorded
      pure (result, calls)
