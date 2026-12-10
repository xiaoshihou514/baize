{-# LANGUAGE DataKinds #-}

-- Amazon Bedrock Converse Stream 的测试：事件流编解码、SigV4 签名、配置解析、请求体与响应的归一化。
-- 移植自上游 test/bedrock-*.test.ts 中不需要网络的用例。上游用替身替换 AWS SDK；这里用假的传输
-- 回放二进制事件流，并检查实际发出的请求。
module Baize.Test.BedrockTests (tests) where

import Baize.Abort (abort, controllerSignal, neverAborts, newAbortController)
import Baize.Api (ApiKind (BedrockConverseStream), ApiWitness (WBedrockConverseStream))
import Baize.Api.Bedrock.Config
import Baize.Api.Bedrock.EventStream
import Baize.Api.Bedrock.Request (decodeRedactedContent, normalizeToolCallId)
import Baize.Api.Bedrock.SigV4
import Baize.Api.BedrockConverseStream
import Baize.Catalog (builtinChatModelsOf)
import Baize.Compat (BedrockCompat (..))
import Baize.Diagnostic (AssistantMessageDiagnostic (..), DiagnosticErrorInfo (..))
import Baize.Empty (Empty (..))
import Baize.Errors (failWith)
import Baize.EventStream (collectEvents, streamResult)
import Baize.Fetch
import Baize.ModelSchema
import Baize.Options
import Baize.SessionResources (cleanupSessionResources)
import Baize.Test.Support (RecordedRequest (..), testFields)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Control.Exception (SomeException, displayException, try)
import Data.Foldable (toList)
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO (hClose, openTempFile)
import Text.Printf (printf)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Amazon Bedrock Converse Stream"
    [ eventStreamTests
    , sigV4Tests
    , configTests
    , requestTests
    , thinkingPayloadTests
    , responseTests
    , errorTests
    , strictToolFallbackTests
    , simpleTests
    , catalogTests
    ]

-- 辅助

-- 测试用的环境：一组固定的变量，不读进程环境。
fakeAmbient :: [(Text, Text)] -> AmbientEnv
fakeAmbient pairs = AmbientEnv (\name -> pure (lookup name pairs))

-- 默认的测试环境：环境变量里有访问密钥，没有区域与档案，主目录不存在。
testAmbient :: AmbientEnv
testAmbient = fakeAmbient [("AWS_ACCESS_KEY_ID", "AKIDEXAMPLE"), ("AWS_SECRET_ACCESS_KEY", "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY"), ("HOME", "/nonexistent-baize-home")]

-- 一个 Bedrock 模型。
bedrockModel :: Text -> Text -> Bool -> [(ModelThinkingLevel, Maybe Text)] -> Maybe BedrockCompat -> Model 'BedrockConverseStream
bedrockModel modelId name reasoning levels compat =
  KnownModel
    WBedrockConverseStream
    compat
    (testFields "amazon-bedrock" modelId)
      { mfName = name
      , mfBaseUrl = "https://bedrock-runtime.us-east-1.amazonaws.com"
      , mfReasoning = reasoning
      , mfThinkingLevelMap = if null levels then Nothing else Just (Map.fromList levels)
      , mfInput = [TextModality, ImageModality]
      , mfContextWindow = 200000
      , mfMaxTokens = 64000
      , mfCost = zeroCost {mcInput = 3, mcOutput = 15, mcCacheRead = 0.3, mcCacheWrite = 3.75}
      }

strictCompat :: Maybe BedrockCompat
strictCompat = Just (BedrockCompat (Just True) Nothing)

-- 目录里的模型（只保留测试关心的字段）。
opus48, sonnet45, sonnet45Eu, opus46, sonnet46, fable5, sonnet5, opus5, opus55, gpt6Sol, gpt6Luna, gpt56Sol, gptOss, kimi31Global, kimi31Us, kimiK3, glm53Global, glm53Us, novaLite :: Model 'BedrockConverseStream
opus48 = bedrockModel "us.anthropic.claude-opus-4-8" "Claude Opus 4.8 (US)" True [(MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max")] strictCompat
sonnet45 = bedrockModel "us.anthropic.claude-sonnet-4-5-20250929-v1:0" "Claude Sonnet 4.5 (US)" True [] strictCompat
sonnet45Eu = mapModelFields (\f -> f {mfBaseUrl = "https://bedrock-runtime.eu-central-1.amazonaws.com"}) (bedrockModel "eu.anthropic.claude-sonnet-4-5-20250929-v1:0" "Claude Sonnet 4.5 (EU)" True [] strictCompat)
opus46 = bedrockModel "global.anthropic.claude-opus-4-6-v1" "Claude Opus 4.6 (Global)" True [(MTLLevel TLMax, Just "max")] strictCompat
sonnet46 = bedrockModel "global.anthropic.claude-sonnet-4-6" "Claude Sonnet 4.6 (Global)" True [(MTLLevel TLMax, Just "max")] strictCompat
fable5 = bedrockModel "global.anthropic.claude-fable-5" "Claude Fable 5 (Global)" True [(MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max"), (MTLOff, Nothing)] strictCompat
sonnet5 = bedrockModel "global.anthropic.claude-sonnet-5" "Claude Sonnet 5 (Global)" True [(MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max")] strictCompat
opus5 = bedrockModel "global.anthropic.claude-opus-5" "Claude Opus 5 (Global)" True [(MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max")] strictCompat
opus55 = bedrockModel "global.anthropic.claude-opus-5-5" "Claude Opus 5.5 (Global)" True [(MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max"), (MTLOff, Nothing)] strictCompat
gpt6Sol = bedrockModel "global.openai.gpt-6-sol" "GPT-6 Sol (Global)" True [(MTLLevel TLXhigh, Just "xhigh")] strictCompat
gpt6Luna = bedrockModel "us.openai.gpt-6-luna" "GPT-6 Luna (US)" True [(MTLLevel TLXhigh, Just "xhigh")] strictCompat
gpt56Sol = bedrockModel "global.openai.gpt-5.6-sol" "GPT-5.6 Sol (Global)" True [(MTLLevel TLXhigh, Just "xhigh")] strictCompat
gptOss = bedrockModel "openai.gpt-oss-120b-1:0" "gpt-oss-120b" True [] strictCompat
kimiLevels :: [(ModelThinkingLevel, Maybe Text)]
kimiLevels = [(MTLOff, Just "none"), (MTLLevel TLMinimal, Nothing), (MTLLevel TLLow, Just "low"), (MTLLevel TLMedium, Just "medium"), (MTLLevel TLHigh, Just "high"), (MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max")]
kimi31Global = bedrockModel "global.moonshotai.kimi-k3.1" "Kimi K3.1 Pro Highspeed (Global)" True kimiLevels (Just (BedrockCompat (Just True) (Just False)))
kimi31Us = bedrockModel "us.moonshotai.kimi-k3.1" "Kimi K3.1 Pro Highspeed (US)" True kimiLevels (Just (BedrockCompat (Just True) (Just False)))
kimiK3 = bedrockModel "global.moonshotai.kimi-k3" "Kimi K3 (Global)" True [] (Just (BedrockCompat (Just True) (Just False)))
glmLevels :: [(ModelThinkingLevel, Maybe Text)]
glmLevels = [(MTLOff, Nothing), (MTLLevel TLMinimal, Nothing), (MTLLevel TLLow, Just "low"), (MTLLevel TLMedium, Just "medium"), (MTLLevel TLHigh, Just "high"), (MTLLevel TLXhigh, Just "xhigh"), (MTLLevel TLMax, Just "max")]
glm53Global = bedrockModel "global.zai.glm-5.3" "GLM-5.3 (Global)" True glmLevels strictCompat
glm53Us = bedrockModel "us.zai.glm-5.3" "GLM-5.3 (US)" True glmLevels strictCompat
novaLite = bedrockModel "amazon.nova-lite-v1:0" "Nova Lite" False [] Nothing

withId :: Text -> Text -> Model 'BedrockConverseStream -> Model 'BedrockConverseStream
withId modelId name = mapModelFields (\f -> f {mfId = modelId, mfName = name})

withReasoning :: Model 'BedrockConverseStream -> Model 'BedrockConverseStream
withReasoning = mapModelFields (\f -> f {mfReasoning = True})

-- 一条事件消息。
eventMessage :: Text -> A.Value -> B.ByteString
eventMessage eventType payload =
  encodeMessage
    [(":event-type", HeaderString eventType), (":content-type", HeaderString "application/json"), (":message-type", HeaderString "event")]
    (BL.toStrict (A.encode payload))

-- 若干事件消息连成的响应体。
events :: [(Text, A.Value)] -> B.ByteString
events = B.concat . map (uncurry eventMessage)

start :: (Text, A.Value)
start = ("messageStart", A.object [("role", "assistant"), ("p", "abc")])

stopWith :: Text -> (Text, A.Value)
stopWith reason = ("messageStop", A.object [("stopReason", A.String reason)])

textDelta :: Int -> Text -> (Text, A.Value)
textDelta index text = ("contentBlockDelta", A.object [("contentBlockIndex", A.toJSON index), ("delta", A.object [("text", A.String text)])])

blockStop :: Int -> (Text, A.Value)
blockStop index = ("contentBlockStop", A.object [("contentBlockIndex", A.toJSON index)])

redactedDelta :: Int -> Text -> (Text, A.Value)
redactedDelta index payload =
  ("contentBlockDelta", A.object [("contentBlockIndex", A.toJSON index), ("delta", A.object [("reasoningContent", A.object [("redactedContent", A.String payload)])])])

-- 假传输的一次响应：状态、响应头与响应体。
data FakeResponse = FakeResponse Int [(Text, Text)] B.ByteString

ok :: B.ByteString -> FakeResponse
ok = FakeResponse 200 [("content-type", "application/vnd.amazon.eventstream"), ("x-amzn-requestid", "req-1")]

okStop :: FakeResponse
okStop = ok (events [start, stopWith "end_turn"])

-- 按顺序回放响应的假传输，最后一个响应重复使用。响应体按 7 字节的块交出，检验跨块的解码。
scriptedFetch :: [FakeResponse] -> IO (Fetch, IORef [RecordedRequest])
scriptedFetch responses = do
  recorded <- newIORef []
  remaining <- newIORef responses
  let fetch = Fetch $ \request -> do
        let body = fromMaybe A.Null (A.decodeStrict (requestBody request))
        modifyIORef' recorded (++ [RecordedRequest (requestMethod request) (requestUrl request) (requestHeaders request) body])
        FakeResponse status headers payload <- atomicModifyIORef' remaining $ \case
          [only] -> ([only], only)
          next : rest -> (rest, next)
          [] -> ([], FakeResponse 500 [] "")
        chunks <- newIORef (chunksOf 7 payload)
        pure
          HttpResponse
            { responseStatusCode = status
            , responseStatusText = ""
            , responseHeaderList = headers
            , responseReadChunk = atomicModifyIORef' chunks $ \case
                [] -> ([], B.empty)
                chunk : rest -> (rest, chunk)
            , responseClose = pure ()
            }
  pure (fetch, recorded)
  where
    chunksOf n bytes
      | B.null bytes = []
      | otherwise = B.take n bytes : chunksOf n (B.drop n bytes)

type BedrockOptions = ApiStreamOptions 'BedrockConverseStream

baseOptions :: Fetch -> BedrockOptions
baseOptions fetch =
  (streamOptions (emptyValue :: BedrockExtra))
    { streamBase = defaultRequestOptions {prFetch = Just fetch, prMaxRetries = Just 0}
    , streamCacheRetention = Just CacheNone
    }

withExtra :: (BedrockExtra -> BedrockExtra) -> BedrockOptions -> BedrockOptions
withExtra f options = options {streamExtra = f (streamExtra options)}

withBase :: (ProviderRequestOptions -> ProviderRequestOptions) -> BedrockOptions -> BedrockOptions
withBase f options = options {streamBase = f (streamBase options)}

-- 运行一次请求，返回最终消息与发出的请求。
runIn :: AmbientEnv -> Model 'BedrockConverseStream -> Context -> (BedrockOptions -> BedrockOptions) -> [FakeResponse] -> IO (AssistantMessage, [RecordedRequest])
runIn ambient model context adjust responses = do
  (fetch, recorded) <- scriptedFetch responses
  message <- streamBedrockWith ambient model (normalizeContext context) (adjust (baseOptions fetch)) >>= streamResult
  requests <- readIORef recorded
  pure (message, requests)

run :: Model 'BedrockConverseStream -> Context -> (BedrockOptions -> BedrockOptions) -> [FakeResponse] -> IO (AssistantMessage, [RecordedRequest])
run = runIn testAmbient

-- 发出的唯一请求体。
payloadOf :: Model 'BedrockConverseStream -> Context -> (BedrockOptions -> BedrockOptions) -> IO A.Value
payloadOf model context adjust = do
  (message, requests) <- run model context adjust [okStop]
  case requests of
    [request] -> pure (recordedBody request)
    _ -> assertFailure ("期望一个请求，消息：" <> show (amErrorMessage message))

userContext :: Text -> Context
userContext text = Context Nothing [MUser (UserMessage (UserText text) 1)] []

contextOf :: [Message] -> Context
contextOf messages = Context Nothing messages []

-- JSON 导航：取对象的键或数组的下标，缺席时为 Null。
key :: Text -> A.Value -> A.Value
key name = \case
  A.Object object -> fromMaybe A.Null (KeyMap.lookup (Key.fromText name) object)
  _ -> A.Null

nth :: Int -> A.Value -> A.Value
nth index = \case
  A.Array values -> case drop index (toList values) of
    value : _ -> value
    [] -> A.Null
  _ -> A.Null

hasKey :: Text -> A.Value -> Bool
hasKey name = \case
  A.Object object -> KeyMap.member (Key.fromText name) object
  _ -> False

arrayLength :: A.Value -> Int
arrayLength = \case
  A.Array values -> length values
  _ -> -1

emptyUsage :: Usage
emptyUsage = zeroUsage

assistant :: Text -> [AssistantContent] -> StopReason -> Message
assistant modelId content stopReason =
  MAssistant (pendingAssistantMessage "bedrock-converse-stream" "amazon-bedrock" modelId 1) {amContent = content, amStopReason = stopReason, amUsage = emptyUsage}

toolResult :: Text -> Text -> [UserContentBlock] -> Bool -> Message
toolResult callId name content isError = MToolResult (ToolResultMessage callId name content Nothing Nothing Nothing isError 1 Nothing)

textBlock :: Text -> UserContentBlock
textBlock text = UText (TextContent text Nothing)

pngBlock :: Text -> UserContentBlock
pngBlock payload = UImage (ImageContent payload "image/png")

call :: Text -> Text -> [(Text, A.Value)] -> AssistantContent
call callId name arguments = AToolCall (ToolCall callId name (KeyMap.fromList [(Key.fromText k, v) | (k, v) <- arguments]) Nothing Nothing Nothing)

diagnosticDetails :: Text -> AssistantMessage -> Maybe A.Value
diagnosticDetails kind message = case [diagnostic | diagnostic <- fromMaybe [] (amDiagnostics message), diagType diagnostic == kind] of
  diagnostic : _ -> A.Object <$> diagDetails diagnostic
  [] -> Nothing

-- 事件流编解码

eventStreamTests :: TestTree
eventStreamTests =
  testGroup
    "事件流编解码"
    [ testCase "CRC32 与 zlib 一致" do
        crc32 "123456789" @?= 0xCBF43926
        crc32 "" @?= 0
    , testCase "解码 AWS 测试向量：空消息" do
        decodeMessage (hex "000000100000000005c248eb7d98c8ff") @?= Right (EventMessage [] "")
    , testCase "解码 AWS 测试向量：无头的负载" do
        decodeMessage (hex "0000001d00000000fd528c5a7b27666f6f273a27626172277dc3653936") @?= Right (EventMessage [] "{'foo':'bar'}")
    , testCase "解码 AWS 测试向量：int32 头" do
        decodeMessage (hex "0000002d0000001041c424b80a6576656e742d74797065040000a00c7b27666f6f273a27626172277d36f480a0")
          @?= Right (EventMessage [("event-type", HeaderInt 0xA00C)] "{'foo':'bar'}")
    , testCase "编码与解码互逆，覆盖全部头类型" do
        let headers =
              [ ("true", HeaderBool True)
              , ("false", HeaderBool False)
              , ("byte", HeaderByte (-3))
              , ("short", HeaderShort (-300))
              , ("int", HeaderInt (-70000))
              , ("long", HeaderLong 1234567890123)
              , ("bytes", HeaderBytes "\0\1\2")
              , ("string", HeaderString "值")
              , ("timestamp", HeaderTimestamp 1700000000000)
              , ("uuid", HeaderUuid (B.replicate 16 7))
              ]
        decodeMessage (encodeMessage headers "payload") @?= Right (EventMessage headers "payload")
        encodeMessage [] "{'foo':'bar'}" @?= hex "0000001d00000000fd528c5a7b27666f6f273a27626172277dc3653936"
    , testCase "前导 CRC 不符时以 SDK 的措辞拒绝" do
        let bytes = hex "0000001d00000000fd528c5b7b27666f6f273a27626172277dc3653936"
        decodeMessage bytes @?= Left "The prelude checksum specified in the message (4250045531) does not match the calculated CRC32 checksum (4250045530)"
    , testCase "消息 CRC 不符时以 SDK 的措辞拒绝" do
        let bytes = hex "0000001d00000000fd528c5a7b27666f6f273a27626172277ec3653936"
        case decodeMessage bytes of
          Left message -> assertBool (T.unpack message) ("The message checksum (" `T.isPrefixOf` message && "did not match the expected value of 3278190902" `T.isSuffixOf` message)
          Right _ -> assertFailure "期望校验失败"
    , testCase "跨块到达的消息逐条解码，残缺的结尾算出错" do
        let stream = encodeMessage [("a", HeaderString "1")] "x" <> encodeMessage [("a", HeaderString "2")] "y"
        chunks <- newIORef (map B.singleton (B.unpack stream))
        seen <- newIORef []
        let next = atomicModifyIORef' chunks (\case [] -> ([], B.empty); c : rest -> (rest, c))
        forEachEventMessage next (\message -> modifyIORef' seen (++ [messagePayload message]) >> pure True)
        readIORef seen >>= (@?= ["x", "y"])
        truncated <- newIORef [B.take 10 stream]
        let nextTruncated = atomicModifyIORef' truncated (\case [] -> ([], B.empty); c : rest -> (rest, c))
        result <- tryText (forEachEventMessage nextTruncated (\_ -> pure True))
        result @?= Left "Truncated event message received."
    ]

hex :: String -> B.ByteString
hex = B.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = fromMaybe 0 (lookup c (zip "0123456789abcdef" [0 :: Int ..]))

-- 运行一个动作，失败时给出异常的展示文本。
tryText :: IO () -> IO (Either Text ())
tryText action = either (Left . T.pack . displayException) Right <$> (try action :: IO (Either SomeException ()))

-- SigV4

sigV4Tests :: TestTree
sigV4Tests =
  testGroup
    "SigV4 签名"
    [ testCase "签名密钥：AWS 文档的派生示例" do
        hexText (signingKey secret "20120215" "us-east-1" "iam") @?= "f4780e2d9f65fa895f9c67b32ce1baf0b0d8a43505a000a1a9e090d414db404d"
        hexText (signingKey secret "20150830" "us-east-1" "iam") @?= "c4afb1cc5771d871763a393e44b703571b55cc28424d1a5e86da6ed3c154a4b9"
    , testCase "测试套件 get-vanilla：规范请求、待签字符串与 Authorization" $ withTime \time -> do
        let request = SigningRequest "GET" "/" [] [("Host", "example.amazonaws.com"), ("X-Amz-Date", "20150830T123600Z")] ""
            params = SigningParams credentials "us-east-1" "service" time
        canonicalRequest request
          @?= "GET\n/\n\nhost:example.amazonaws.com\nx-amz-date:20150830T123600Z\n\nhost;x-amz-date\ne3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        stringToSign params request
          @?= "AWS4-HMAC-SHA256\n20150830T123600Z\n20150830/us-east-1/service/aws4_request\nbb579772317eb040ac9ed261061d46c1f17a8133879d6129b6e1c25292927e63"
        lookup "authorization" (signRequest params request {srHeaders = [("Host", "example.amazonaws.com")]})
          @?= Just "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/service/aws4_request, SignedHeaders=host;x-amz-date, Signature=5fa00fa31553b73ebf1942676e86291e8372ff2a2260956d9b8aae1d763fbf31"
    , testCase "测试套件 post-vanilla" $ withTime \time -> do
        let request = SigningRequest "POST" "/" [] [("Host", "example.amazonaws.com")] ""
        lookup "authorization" (signRequest (SigningParams credentials "us-east-1" "service" time) request)
          @?= Just "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/service/aws4_request, SignedHeaders=host;x-amz-date, Signature=5da7c1a2acd57cee7505fc6676e4e544621c30862966e37dddb68e92efbe5d6b"
    , testCase "AWS 文档的 IAM ListUsers 示例：查询串与内容类型" $ withTime \time -> do
        let request =
              SigningRequest
                "GET"
                "/"
                [("Version", "2010-05-08"), ("Action", "ListUsers")]
                [("Content-Type", "application/x-www-form-urlencoded; charset=utf-8"), ("Host", "iam.amazonaws.com")]
                ""
            params = SigningParams credentials "us-east-1" "iam" time
            signed = signRequest params request
        sha256Hex (encodeText (canonicalRequest request {srHeaders = srHeaders request ++ [("X-Amz-Date", "20150830T123600Z")]}))
          @?= "f536975d06c0309214f805bb90ccff089219ecd68b2577efef23edd43b7e1a59"
        lookup "authorization" signed
          @?= Just "AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/us-east-1/iam/aws4_request, SignedHeaders=content-type;host;x-amz-date, Signature=5d672d79c15b13162d9279b0855cfba6789a8edb4c82c400e06b5924a6f2b5d7"
    , testCase "规范路径把已编码的模型 id 再编码一次，user-agent 不签，会话令牌参与签名" $ withTime \time -> do
        canonicalPath "/model/us.anthropic.claude-opus-4-8%3A0/converse-stream" @?= "/model/us.anthropic.claude-opus-4-8%253A0/converse-stream"
        uriEncode "arn:aws:bedrock:us-west-2:1:application-inference-profile/abc" @?= "arn%3Aaws%3Abedrock%3Aus-west-2%3A1%3Aapplication-inference-profile%2Fabc"
        let request = SigningRequest "POST" "/" [] [("host", "h"), ("user-agent", "pi"), ("x-amz-content-sha256", "abc")] ""
            signed = signRequest (SigningParams credentials {awsSessionToken = Just "token"} "us-east-1" "bedrock" time) request
        lookup "x-amz-security-token" signed @?= Just "token"
        assertBool "SignedHeaders" (maybe False ("SignedHeaders=host;x-amz-content-sha256;x-amz-date;x-amz-security-token," `T.isInfixOf`) (lookup "authorization" signed))
    ]
  where
    secret = "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY"
    credentials = AwsCredentials "AKIDEXAMPLE" secret Nothing
    withTime k = maybe (assertFailure "无法解析时间") k (parseAmzDate "20150830T123600Z")
    hexText bytes = T.pack (concatMap (\b -> printf "%02x" b :: String) (B.unpack bytes))
    encodeText = BC.pack . T.unpack

-- 配置解析

configTests :: TestTree
configTests =
  testGroup
    "端点、区域与凭据"
    [ testCase "配置了 AWS_REGION 时不钉住标准端点" do
        config <- resolve [("AWS_REGION", "us-east-2")] opus48 Nothing Nothing Nothing Nothing
        (ccRegion config, ccEndpoint config) @?= (Just "us-east-2", Nothing)
    , testCase "没有区域与档案时从内置的 EU 端点推出区域" do
        config <- resolve [] sonnet45Eu Nothing Nothing Nothing Nothing
        (ccEndpoint config, ccRegion config) @?= (Just "https://bedrock-runtime.eu-central-1.amazonaws.com", Just "eu-central-1")
    , testCase "显式档案、作用域档案与环境档案缺少区域时的处理" do
        explicit <- resolve [] sonnet45Eu Nothing Nothing (Just "bedrock-profile") Nothing
        (ccProfile explicit, ccEndpoint explicit, ccRegion explicit) @?= (Just "bedrock-profile", Just "https://bedrock-runtime.eu-central-1.amazonaws.com", Just "eu-central-1")
        scoped <- resolveScoped [] [("AWS_PROFILE", "scoped-bedrock-profile")] sonnet45Eu
        (ccProfile scoped, ccEndpoint scoped, ccRegion scoped) @?= (Just "scoped-bedrock-profile", Just "https://bedrock-runtime.eu-central-1.amazonaws.com", Just "eu-central-1")
        ambient <- resolve [("AWS_PROFILE", "ambient-bedrock-profile")] sonnet45Eu Nothing Nothing Nothing Nothing
        (ccProfile ambient, ccEndpoint ambient, ccRegion ambient) @?= (Just "ambient-bedrock-profile", Nothing, Nothing)
    , testCase "自定义端点原样使用" do
        let model = mapModelFields (\f -> f {mfBaseUrl = "https://bedrock-vpc.example.com"}) opus48
        config <- resolve [("AWS_REGION", "us-west-2")] model Nothing Nothing Nothing Nothing
        (ccEndpoint config, ccRegion config) @?= (Just "https://bedrock-vpc.example.com", Just "us-west-2")
    , testCase "推理配置 ARN 里的区域优先于 AWS_REGION，包括 GovCloud" do
        a <- resolve [("AWS_REGION", "us-east-1")] (withId "arn:aws:bedrock:us-west-2:123456789012:application-inference-profile/abc123" "x" opus48) Nothing Nothing Nothing Nothing
        ccRegion a @?= Just "us-west-2"
        b <- resolve [("AWS_REGION", "us-east-1")] (withId "arn:aws-us-gov:bedrock:us-gov-west-1:123456789012:application-inference-profile/abc123" "x" opus48) Nothing Nothing Nothing Nothing
        ccRegion b @?= Just "us-gov-west-1"
    , testCase "自定义模型 id 保留环境档案的认证，不用 Bearer" do
        config <- resolve [("AWS_PROFILE", "bedrock-profile")] (withId "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/example" "x" opus48) Nothing Nothing Nothing Nothing
        (ccProfile config, ccBearerToken config) @?= (Just "bedrock-profile", Nothing)
    , testCase "通用的 API 密钥当作 Bedrock 的 Bearer 令牌" do
        config <- resolve [] opus48 Nothing Nothing Nothing (Just "bedrock-api-key")
        ccBearerToken config @?= Just "bedrock-api-key"
        fromEnv <- resolve [("AWS_BEARER_TOKEN_BEDROCK", "env-token")] opus48 Nothing Nothing Nothing Nothing
        ccBearerToken fromEnv @?= Just "env-token"
    , testCase "显式与作用域档案优先于环境里的访问密钥" do
        explicit <- resolve keys opus48 Nothing Nothing (Just "explicit-profile") Nothing
        (ccProfile explicit, ccCredentials explicit) @?= (Just "explicit-profile", Nothing)
        scoped <- resolveScoped keys [("AWS_PROFILE", "scoped-profile")] opus48
        (ccProfile scoped, ccCredentials scoped) @?= (Just "scoped-profile", Nothing)
    , testCase "没有档案时用环境里的访问密钥；只有环境档案时也用它们" do
        plain <- resolve keys opus48 Nothing Nothing Nothing Nothing
        (ccProfile plain, ccCredentials plain) @?= (Nothing, Just (AwsCredentials "AKIAEXAMPLE" "secretexample" Nothing))
        ambient <- resolve (("AWS_PROFILE", "ambient-profile") : keys) opus48 Nothing Nothing Nothing Nothing
        (ccProfile ambient, ccCredentials ambient) @?= (Just "ambient-profile", Just (AwsCredentials "AKIAEXAMPLE" "secretexample" Nothing))
    , testCase "跳过认证时用假凭据且不用 Bearer" do
        config <- resolve [("AWS_BEDROCK_SKIP_AUTH", "1"), ("AWS_BEARER_TOKEN_BEDROCK", "t")] opus48 Nothing Nothing Nothing Nothing
        (ccCredentials config, ccBearerToken config) @?= (Just dummyCredentials, Nothing)
    , testCase "档案文件：静态密钥、config 里的区域、credential_process 与不支持的来源" do
        credentialsFile <- writeTemp "[work]\naws_access_key_id = AKIDWORK\naws_secret_access_key = secretwork\naws_session_token = tokenwork\n"
        configFile <-
          writeTemp
            "# comment\n[profile work]\nregion = eu-west-3\n[profile proc]\ncredential_process = printf '{\"Version\":1,\"AccessKeyId\":\"AKIDPROC\",\"SecretAccessKey\":\"secretproc\"}'\n[profile role]\nrole_arn = arn:aws:iam::1:role/x\nsource_profile = work\n"
        let ambient = fakeAmbient [("AWS_SHARED_CREDENTIALS_FILE", T.pack credentialsFile), ("AWS_CONFIG_FILE", T.pack configFile), ("AWS_PROFILE", "work")]
            fetch = Fetch (\_ -> failWith "不应请求网络")
        config <- resolveClientConfig ambient "us.anthropic.claude-opus-4-8" "https://bedrock-runtime.us-east-1.amazonaws.com" Nothing Nothing Nothing Nothing Nothing
        ccRegion config @?= Nothing
        resolveRegion ambient Nothing config >>= (@?= "eu-west-3")
        resolveCredentials ambient Nothing fetch neverAborts config >>= (@?= AwsCredentials "AKIDWORK" "secretwork" (Just "tokenwork"))
        resolveCredentials ambient Nothing fetch neverAborts config {ccProfile = Just "proc"} >>= (@?= AwsCredentials "AKIDPROC" "secretproc" Nothing)
        role <- tryText (() <$ resolveCredentials ambient Nothing fetch neverAborts config {ccProfile = Just "role"})
        assertBool (show role) (either ("uses role_arn" `T.isInfixOf`) (const False) role)
        missing <- tryText (() <$ resolveCredentials ambient Nothing fetch neverAborts config {ccProfile = Just "absent"})
        missing @?= Left "Could not load credentials from any providers"
        noRegion <- tryText (() <$ resolveRegion ambient Nothing config {ccProfile = Just "absent"})
        noRegion @?= Left "Region is missing"
    , testCase "容器凭据端点" do
        (fetch, recorded) <- scriptedFetch [FakeResponse 200 [] "{\"AccessKeyId\":\"AKIDECS\",\"SecretAccessKey\":\"s\",\"Token\":\"t\"}"]
        let ambient = fakeAmbient [("AWS_CONTAINER_CREDENTIALS_RELATIVE_URI", "/v2/credentials/x"), ("AWS_CONTAINER_AUTHORIZATION_TOKEN", "auth"), ("HOME", "/nonexistent-baize-home")]
        config <- resolveClientConfig ambient "m" "https://bedrock-runtime.us-east-1.amazonaws.com" Nothing Nothing Nothing Nothing Nothing
        resolveCredentials ambient Nothing fetch neverAborts config >>= (@?= AwsCredentials "AKIDECS" "s" (Just "t"))
        requests <- readIORef recorded
        map recordedUrl requests @?= ["http://169.254.170.2/v2/credentials/x"]
        map (lookup "authorization" . recordedHeaders) requests @?= [Just "auth"]
    , testCase "标准端点与 ARN 的区域识别" do
        standardEndpointRegion "https://bedrock-runtime-fips.us-gov-west-1.amazonaws.com" @?= Just "us-gov-west-1"
        standardEndpointRegion "https://bedrock-runtime.cn-north-1.amazonaws.com.cn" @?= Just "cn-north-1"
        standardEndpointRegion "https://bedrock-vpc.example.com" @?= Nothing
        arnRegion "arn:aws:bedrock:eu-west-1:1:inference-profile/x" @?= Just "eu-west-1"
        arnRegion "us.anthropic.claude" @?= Nothing
        runtimeEndpoint "cn-north-1" @?= "https://bedrock-runtime.cn-north-1.amazonaws.com.cn"
    ]
  where
    keys = [("AWS_ACCESS_KEY_ID", "AKIAEXAMPLE"), ("AWS_SECRET_ACCESS_KEY", "secretexample")]
    resolve ambientPairs model region env profile apiKey =
      resolveClientConfig (fakeAmbient ambientPairs) (modelIdOf model) (modelBaseUrlOf model) env region profile Nothing apiKey
    resolveScoped ambientPairs scoped model =
      resolve ambientPairs model Nothing (Just (Map.fromList scoped)) Nothing Nothing

writeTemp :: Text -> IO FilePath
writeTemp content = do
  (path, handle) <- openTempFile "/tmp" "baize-bedrock.ini"
  hClose handle
  TIO.writeFile path content
  pure path

-- 请求

requestTests :: TestTree
requestTests =
  testGroup
    "请求"
    [ testCase "SigV4 签名的请求：网址、请求头与请求体" do
        (message, requests) <- run (withId "us.anthropic.claude-opus-4-8:0" "Claude Opus 4.8" opus48) (Context (Just "be brief") [MUser (UserMessage (UserText "hi") 1)] []) (\o -> o {streamMaxTokens = Just 100, streamTemperature = Just 0.5}) [okStop]
        amStopReason message @?= StopStop
        case requests of
          [request] -> do
            recordedMethod request @?= "POST"
            recordedUrl request @?= "https://bedrock-runtime.us-east-1.amazonaws.com/model/us.anthropic.claude-opus-4-8%3A0/converse-stream"
            let header name = lookup name (recordedHeaders request)
            header "host" @?= Just "bedrock-runtime.us-east-1.amazonaws.com"
            header "content-type" @?= Just "application/json"
            header "user-agent" @?= Just "pi/1.9.0"
            assertBool "x-amz-date" (maybe False ((== 16) . T.length) (header "x-amz-date"))
            assertBool "x-amz-content-sha256" (maybe False ((== 64) . T.length) (header "x-amz-content-sha256"))
            assertBool "authorization" (maybe False ("AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/" `T.isPrefixOf`) (header "authorization"))
            assertBool "签名的请求头" (maybe False ("/us-east-1/bedrock/aws4_request, SignedHeaders=content-type;host;x-amz-content-sha256;x-amz-date," `T.isInfixOf`) (header "authorization"))
            let body = recordedBody request
            hasKey "modelId" body @?= False
            key "system" body @?= A.toJSON [A.object [("text", "be brief")]]
            key "messages" body @?= A.toJSON [A.object [("role", "user"), ("content", A.toJSON [A.object [("text", "hi")]])]]
            key "inferenceConfig" body @?= A.object [("maxTokens", A.Number 100), ("temperature", A.Number 0.5)]
            hasKey "toolConfig" body @?= False
          _ -> assertFailure "期望一个请求"
    , testCase "Bearer 令牌跳过签名；requestMetadata 原样发送" do
        (_, requests) <- run opus48 (userContext "hi") (withExtra (\e -> e {beBearerToken = Just "tok", beRequestMetadata = Just [("team", "a")]})) [okStop]
        case requests of
          [request] -> do
            lookup "authorization" (recordedHeaders request) @?= Just "Bearer tok"
            lookup "x-amz-date" (recordedHeaders request) @?= Nothing
            key "requestMetadata" (recordedBody request) @?= A.object [("team", "a")]
          _ -> assertFailure "期望一个请求"
    , testCase "Claude 默认用模型的输出上限；跳过认证时仍以假凭据签名" do
        (_, requests) <- runIn (fakeAmbient [("AWS_BEDROCK_SKIP_AUTH", "1")]) opus48 (userContext "hi") id [okStop]
        case requests of
          [request] -> do
            key "inferenceConfig" (recordedBody request) @?= A.object [("maxTokens", A.Number 64000)]
            assertBool "dummy" (maybe False ("Credential=dummy-access-key/" `T.isInfixOf`) (lookup "authorization" (recordedHeaders request)))
          _ -> assertFailure "期望一个请求"
    , testCase "自定义请求头：注入允许的，不区分大小写地跳过保留的" do
        let headers = ProviderHeaders [("authorization", Just "evil"), ("x-amz-date", Just "evil"), ("x-allowed", Just "ok"), ("Authorization", Just "evil2"), ("X-Amz-Date", Just "evil2"), ("HOST", Just "evil3"), ("x-custom", Just "v")]
        (_, requests) <- run opus48 (userContext "hi") (withBase (\b -> b {prHeaders = Just headers})) [okStop]
        case requests of
          [request] -> do
            let names = map (T.toLower . fst) (recordedHeaders request)
            lookup "x-allowed" (recordedHeaders request) @?= Just "ok"
            lookup "x-custom" (recordedHeaders request) @?= Just "v"
            lookup "host" (recordedHeaders request) @?= Just "bedrock-runtime.us-east-1.amazonaws.com"
            assertBool "authorization 是签名" (maybe False ("AWS4-HMAC-SHA256" `T.isPrefixOf`) (lookup "authorization" (recordedHeaders request)))
            length (filter (== "authorization") names) @?= 1
            length (filter (== "x-amz-date") names) @?= 1
            length (filter (== "host") names) @?= 1
          _ -> assertFailure "期望一个请求"
    , testCase "统一接口把请求头一路传下去" do
        (fetch, recorded) <- scriptedFetch [okStop]
        let options = simpleStreamOptions {streamBase = defaultRequestOptions {prFetch = Just fetch, prApiKey = Just "bedrock-api-key", prHeaders = Just (ProviderHeaders [("x-custom", Just "v")])}}
        _ <- streamBedrockSimple opus48 (normalizeContext (userContext "hi")) options >>= streamResult
        requests <- readIORef recorded
        map (lookup "x-custom" . recordedHeaders) requests @?= [Just "v"]
    , testCase "原生严格工具取决于模型能力" do
        let tool strictness = Tool "lookup" "Look up a value" (schemaObject [("value", A.object [("type", "string")])] ["value"]) (Just (JsonSchemaStrict strictness))
        body <- payloadOf sonnet45 (Context Nothing [MUser (UserMessage (UserText "Use the tool") 1)] [tool StrictRequire]) id
        key "strict" (key "toolSpec" (nth 0 (key "tools" (key "toolConfig" body)))) @?= A.Bool True
        novaBody <- payloadOf novaLite (Context Nothing [MUser (UserMessage (UserText "Use the tool") 1)] [tool StrictPrefer]) id
        hasKey "strict" (key "toolSpec" (nth 0 (key "tools" (key "toolConfig" novaBody)))) @?= False
    , testCase "工具选择：any、指名的工具与 none" do
        let tools = [Tool "lookup" "d" (schemaObject [] []) Nothing]
            ctx = Context Nothing [MUser (UserMessage (UserText "x") 1)] tools
        anyBody <- payloadOf novaLite ctx (withExtra (\e -> e {beToolChoice = Just ChoiceAny}))
        key "toolChoice" (key "toolConfig" anyBody) @?= A.object [("any", A.object [])]
        named <- payloadOf novaLite ctx (withExtra (\e -> e {beToolChoice = Just (ChoiceTool "lookup")}))
        key "toolChoice" (key "toolConfig" named) @?= A.object [("tool", A.object [("name", "lookup")])]
        none <- payloadOf novaLite ctx (withExtra (\e -> e {beToolChoice = Just ChoiceNone}))
        hasKey "toolConfig" none @?= False
    , testCase "空白的用户字符串与只含空白文本的用户块换成占位文字" do
        body <- payloadOf sonnet45 (userContext "   ") id
        key "content" (nth 0 (key "messages" body)) @?= A.toJSON [A.object [("text", "<empty>")]]
        blocks <- payloadOf sonnet45 (contextOf [MUser (UserMessage (UserBlocks [textBlock "", textBlock "hello"]) 1)]) id
        key "content" (nth 0 (key "messages" blocks)) @?= A.toJSON [A.object [("text", "hello")]]
    , testCase "空白的工具结果换成占位文字" do
        body <- payloadOf sonnet45 (contextOf [toolResult "tool-1" "tool" [textBlock ""] False]) id
        key "content" (key "toolResult" (nth 0 (key "content" (nth 0 (key "messages" body))))) @?= A.toJSON [A.object [("text", "<empty>")]]
    , testCase "Claude：错误工具结果的图片移到全部工具结果之后（#10794）" do
        let messages =
              [ assistant (modelIdOf sonnet45) [call "call-1" "codemode" [], call "call-2" "read" []] StopToolUse
              , toolResult "call-1" "codemode" [textBlock "Script failed", pngBlock "AAAA", textBlock "Script error"] True
              , toolResult "call-2" "read" [pngBlock "BBBB"] False
              ]
        body <- payloadOf sonnet45 (contextOf messages) id
        let content = key "content" (nth 1 (key "messages" body))
            png payload = A.object [("image", A.object [("format", "png"), ("source", A.object [("bytes", payload)])])]
        arrayLength content @?= 4
        key "toolResult" (nth 0 content)
          @?= A.object
            [ ("toolUseId", "call-1")
            , ("content", A.toJSON [A.object [("text", "Script failed")], A.object [("text", "(image attached after the tool results)")], A.object [("text", "Script error")]])
            , ("status", "error")
            ]
        key "status" (key "toolResult" (nth 1 content)) @?= "success"
        key "content" (key "toolResult" (nth 1 content)) @?= A.toJSON [png "BBBB"]
        nth 2 content @?= A.object [("text", "Images from the error result of tool call call-1 (codemode):")]
        nth 3 content @?= png "AAAA"
    , testCase "非 Claude 模型的错误工具结果保留图片" do
        body <- payloadOf novaLite (contextOf [toolResult "call-1" "codemode" [textBlock "Script failed", pngBlock "AAAA"] True]) id
        key "content" (nth 0 (key "messages" body))
          @?= A.toJSON
            [ A.object
                [ ( "toolResult"
                  , A.object
                      [ ("toolUseId", "call-1")
                      , ("content", A.toJSON [A.object [("text", "Script failed")], A.object [("image", A.object [("format", "png"), ("source", A.object [("bytes", "AAAA")])])]])
                      , ("status", "error")
                      ]
                  )
                ]
            ]
    , testCase "只含空白文本的助手消息被跳过；未知图片类型让请求失败" do
        body <- payloadOf sonnet45 (contextOf [assistant (modelIdOf sonnet45) [AText (TextContent "  " Nothing)] StopStop]) id
        arrayLength (key "messages" body) @?= 0
        (message, requests) <- run sonnet45 (contextOf [MUser (UserMessage (UserBlocks [UImage (ImageContent "AAAA" "image/bmp")]) 1)]) id [okStop]
        (amStopReason message, amErrorMessage message, length requests) @?= (StopError, Just "Unknown image type: image/bmp", 0)
    , testCase "只在回放的输入里去掉空属性名" do
        let edits = A.toJSON [A.object [("oldText", "first"), ("newText", "updated first")], A.object [("oldText", "second"), ("newText", "updated second"), ("", "")]]
            messages =
              [ assistant (modelIdOf sonnet45) [call "tool-1" "edit" [("path", "/workspace/foobar/file.js"), ("edits", edits)]] StopToolUse
              , toolResult "tool-1" "edit" [textBlock "done"] False
              , MUser (UserMessage (UserText "Continue") 1)
              ]
        body <- payloadOf sonnet45 (contextOf messages) id
        key "input" (key "toolUse" (nth 0 (key "content" (nth 0 (key "messages" body)))))
          @?= A.object [("path", "/workspace/foobar/file.js"), ("edits", A.toJSON [A.object [("oldText", "first"), ("newText", "updated first")], A.object [("oldText", "second"), ("newText", "updated second")]])]
    , testCase "默认回放先前的推理；Kimi K3 丢弃它" do
        let reasoningNova = withReasoning novaLite
        body <- payloadOf reasoningNova (contextOf (toolTurn reasoningNova)) id
        key "content" (nth 1 (key "messages" body))
          @?= A.toJSON
            [ A.object [("reasoningContent", A.object [("reasoningText", A.object [("text", "I should read it.")])])]
            , A.object [("toolUse", A.object [("toolUseId", "tool-1"), ("name", "read"), ("input", A.object [("path", "a.txt")])])]
            ]
        mapM_
          ( \model -> do
              kimiBody <- payloadOf model (contextOf (toolTurn model)) id
              key "content" (nth 1 (key "messages" kimiBody))
                @?= A.toJSON [A.object [("toolUse", A.object [("toolUseId", "tool-1"), ("name", "read"), ("input", A.object [("path", "a.txt")])])]]
          )
          [kimiK3, kimi31Us]
    , testCase "Claude 回放带签名的思考；缺签名时退成文本" do
        let messages signature =
              [ MUser (UserMessage (UserText "q") 1)
              , assistant (modelIdOf sonnet45) [AThinking (ThinkingContent "thought" signature False), AText (TextContent "answer" Nothing)] StopStop
              , MUser (UserMessage (UserText "again") 1)
              ]
        signed <- payloadOf sonnet45 (contextOf (messages (Just "sig"))) id
        nth 0 (key "content" (nth 1 (key "messages" signed))) @?= A.object [("reasoningContent", A.object [("reasoningText", A.object [("text", "thought"), ("signature", "sig")])])]
        unsigned <- payloadOf sonnet45 (contextOf (messages (Just " "))) id
        nth 0 (key "content" (nth 1 (key "messages" unsigned))) @?= A.object [("text", "thought")]
    , testCase "被屏蔽的推理作为 redactedContent 回放，位于对应的 toolUse 之前" do
        let gpt = gpt56Terra
            redacted = AThinking (ThinkingContent "" (Just redactedBase64) True)
        body <- payloadOf gpt (contextOf [MUser (UserMessage (UserText "hello") 1), assistant (modelIdOf gpt) [redacted, AText (TextContent "done" Nothing)] StopStop, MUser (UserMessage (UserText "continue") 1)]) id
        key "content" (nth 1 (key "messages" body)) @?= A.toJSON [A.object [("reasoningContent", A.object [("redactedContent", A.String redactedBase64)])], A.object [("text", "done")]]
        withTool <- payloadOf gpt (contextOf [MUser (UserMessage (UserText "read the file") 1), assistant (modelIdOf gpt) [redacted, call "tool-1" "read" [("path", "/tmp/a.txt")]] StopToolUse, toolResult "tool-1" "read" [textBlock "file body"] False]) id
        key "content" (nth 1 (key "messages" withTool))
          @?= A.toJSON
            [ A.object [("reasoningContent", A.object [("redactedContent", A.String redactedBase64)])]
            , A.object [("toolUse", A.object [("toolUseId", "tool-1"), ("name", "read"), ("input", A.object [("path", "/tmp/a.txt")])])]
            ]
    , testCase "加密推理载荷的解码宽容空白与缺失的填充，拒绝非 base64" do
        decodeRedactedContent (Just "AQI") @?= Just "AQI="
        decodeRedactedContent (Just " AQ ID ") @?= Just "AQID"
        decodeRedactedContent (Just "not base64!") @?= Nothing
        decodeRedactedContent (Just "") @?= Nothing
        normalizeToolCallId "call:1/ä" @?= "call_1__"
        T.length (normalizeToolCallId (T.replicate 80 "a")) @?= 64
    , testCase "缓存点：系统提示与最后一条用户消息，长保留带 1 小时 TTL" do
        body <- payloadOf opus48 (Context (Just "You are helpful.") [MUser (UserMessage (UserText "Hello") 1)] []) (\o -> o {streamCacheRetention = Just CacheLong})
        key "system" body @?= A.toJSON [A.object [("text", "You are helpful.")], A.object [("cachePoint", A.object [("type", "default"), ("ttl", "1h")])]]
        nth 1 (key "content" (nth 0 (key "messages" body))) @?= A.object [("cachePoint", A.object [("type", "default"), ("ttl", "1h")])]
        short <- payloadOf opus48 (userContext "Hello") (\o -> o {streamCacheRetention = Nothing})
        nth 1 (key "content" (nth 0 (key "messages" short))) @?= A.object [("cachePoint", A.object [("type", "default")])]
        nova <- payloadOf novaLite (userContext "Hello") (\o -> o {streamCacheRetention = Nothing})
        arrayLength (key "content" (nth 0 (key "messages" nova))) @?= 1
        forced <- fmap recordedBody . head' . snd =<< runIn (fakeAmbient [("AWS_BEDROCK_FORCE_CACHE", "1"), ("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "b")]) (withId "arn:aws:bedrock:us-east-1:1:application-inference-profile/p" "" novaLite) (userContext "Hello") (\o -> o {streamCacheRetention = Nothing}) [okStop]
        arrayLength (key "content" (nth 0 (key "messages" forced))) @?= 2
    , testCase "应用推理配置：模型名能识别 Claude 时加缓存点" do
        let model = withId "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/my-profile" "Claude Sonnet 4.6" opus46
        body <- payloadOf model (Context (Just "You are helpful.") [MUser (UserMessage (UserText "Hello") 1)] []) (\o -> o {streamCacheRetention = Nothing})
        arrayLength (key "system" body) @?= 2
        hasKey "cachePoint" (nth 1 (key "content" (nth 0 (key "messages" body)))) @?= True
    ]
  where
    toolTurn model =
      [ MUser (UserMessage (UserText "Read the file") 1)
      , assistant (modelIdOf model) [AThinking (ThinkingContent "I should read it." Nothing False), call "tool-1" "read" [("path", "a.txt")]] StopToolUse
      , toolResult "tool-1" "read" [textBlock "hello"] False
      ]

schemaObject :: [(Text, A.Value)] -> [Text] -> KeyMap.KeyMap A.Value
schemaObject properties required =
  KeyMap.fromList [("type", "object"), ("properties", A.object [(Key.fromText k, v) | (k, v) <- properties]), ("required", A.toJSON required)]

redactedBase64 :: Text
redactedBase64 = "cnNuXzVaVnJpZjRKMGJYSXFtV2RsZWRqN1FJRmVOaWtSUWJF"

gpt56Terra :: Model 'BedrockConverseStream
gpt56Terra =
  mapModelFields (\f -> f {mfBaseUrl = "https://bedrock-runtime.ap-northeast-1.amazonaws.com", mfInput = [TextModality]}) (bedrockModel "global.openai.gpt-5.6-terra" "GPT-5.6 Terra (Global)" True [] Nothing)

head' :: [a] -> IO a
head' = \case
  x : _ -> pure x
  [] -> assertFailure "列表为空"

-- 思考设置

thinkingPayloadTests :: TestTree
thinkingPayloadTests =
  testGroup
    "思考载荷"
    [ testCase "Claude Opus 4.8 用自适应思考与块绑定" do
        fields <- fieldsFor (withId "global.anthropic.claude-opus-4-8-v1" "Claude Opus 4.8 (Global)" opus46) TLHigh
        key "thinking" fields @?= adaptiveWithBinding
        key "output_config" fields @?= A.object [("effort", "high")]
        key "anthropic_beta" fields @?= A.toJSON [bindingBeta]
    , testCase "xhigh 在原生支持的模型上映射为 effort=xhigh" do
        mapM_
          ( \model -> do
              fields <- fieldsFor model TLXhigh
              key "thinking" fields @?= adaptiveWithBinding
              key "output_config" fields @?= A.object [("effort", "xhigh")]
          )
          [withId "global.anthropic.claude-opus-4-8-v1" "Claude Opus 4.8 (Global)" opus46, opus5, fable5]
    , testCase "Claude 5 系列用自适应思考与块绑定（#10324）" do
        mapM_
          ( \model -> do
              fields <- fieldsFor model TLHigh
              key "thinking" fields @?= adaptiveWithBinding
              key "output_config" fields @?= A.object [("effort", "high")]
              key "anthropic_beta" fields @?= A.toJSON [bindingBeta]
          )
          [fable5, sonnet5, opus5, opus55]
    , testCase "4.6 模型不发块绑定" do
        mapM_
          ( \model -> do
              fields <- fieldsFor model TLHigh
              key "thinking" fields @?= A.object [("type", "adaptive"), ("display", "summarized")]
              hasKey "anthropic_beta" fields @?= False
          )
          [opus46, sonnet46]
    , testCase "GovCloud 模型 id 的预算思考不带 display" do
        fields <- fieldsFor (withId "us-gov.anthropic.claude-sonnet-4-5-20250929-v1:0" "Claude Sonnet 4.5 (GovCloud)" sonnet45) TLHigh
        key "thinking" fields @?= A.object [("type", "enabled"), ("budget_tokens", A.Number 16384)]
        key "anthropic_beta" fields @?= A.toJSON ["interleaved-thinking-2025-05-14" :: Text]
    , testCase "GovCloud 区域的自适应思考不带 display 与块绑定" do
        fields <- fieldsWith (withId "global.anthropic.claude-opus-4-8-v1" "Claude Opus 4.8 (Global)" opus46) (\e -> e {beReasoning = Just TLHigh, beRegion = Just "us-gov-west-1"})
        key "thinking" fields @?= A.object [("type", "adaptive")]
        key "output_config" fields @?= A.object [("effort", "high")]
        hasKey "anthropic_beta" fields @?= False
    , testCase "thinkingDisplay、自定义预算与关闭交错思考" do
        fields <- fieldsWith sonnet45 (\e -> e {beReasoning = Just TLMedium, beThinkingDisplay = Just BedrockThinkingOmitted, beThinkingBudgets = Just (ThinkingBudgets Nothing Nothing (Just 5000) Nothing), beInterleavedThinking = Just False})
        fields @?= A.object [("thinking", A.object [("type", "enabled"), ("budget_tokens", A.Number 5000), ("display", "omitted")])]
    , testCase "GPT-6 与 GPT-5.6 发送 reasoning.effort（#9331）" do
        mapM_
          ( \(level, effort) -> mapM_ (\model -> fieldsFor model level >>= (@?= A.object [("reasoning", A.object [("effort", effort)])])) [gpt6Sol, gpt6Luna, gpt56Sol]
          )
          [(TLMinimal, "low"), (TLLow, "low"), (TLMedium, "medium"), (TLHigh, "high"), (TLXhigh, "xhigh"), (TLMax, "max")]
    , testCase "只有模型名能识别 GPT 时也发送 reasoning.effort" do
        fields <- fieldsFor (withId "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/my-profile" "GPT-6 Sol" gpt6Sol) TLMedium
        fields @?= A.object [("reasoning", A.object [("effort", "medium")])]
    , testCase "gpt-oss 用扁平的 reasoning_effort，钳制到 high" do
        fieldsFor gptOss TLMinimal >>= (@?= A.object [("reasoning_effort", "low")])
        fieldsFor gptOss TLMedium >>= (@?= A.object [("reasoning_effort", "medium")])
        fieldsFor gptOss TLXhigh >>= (@?= A.object [("reasoning_effort", "high")])
    , testCase "关闭推理时 GPT 不发推理字段" do
        body <- payloadOf gpt6Sol (userContext "Hello") id
        hasKey "additionalModelRequestFields" body @?= False
    , testCase "Kimi 与 GLM 发送扁平的 reasoning_effort（#12462）" do
        mapM_
          (\level -> mapM_ (\model -> fieldsFor model level >>= (@?= A.object [("reasoning_effort", A.String (thinkingLevelText level))])) [kimi31Global, glm53Global])
          [TLLow, TLMedium, TLHigh, TLXhigh, TLMax]
    , testCase "关闭推理：Kimi 发送 none，GLM 不发，没有映射时不发" do
        kimi <- payloadOf kimi31Us (userContext "Hello") id
        key "additionalModelRequestFields" kimi @?= A.object [("reasoning_effort", "none")]
        glm <- payloadOf glm53Us (userContext "Hello") id
        hasKey "additionalModelRequestFields" glm @?= False
        noMap <- payloadOf (mapModelFields (\f -> f {mfThinkingLevelMap = Nothing}) kimi31Global) (userContext "Hello") (withExtra (\e -> e {beReasoning = Just TLMedium}))
        hasKey "additionalModelRequestFields" noMap @?= False
    , testCase "应用推理配置：按模型名选择自适应或预算思考" do
        adaptive <- fieldsFor (withId "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/my-profile" "Claude Opus 4.6" opus46) TLHigh
        key "thinking" adaptive @?= A.object [("type", "adaptive"), ("display", "summarized")]
        key "output_config" adaptive @?= A.object [("effort", "high")]
        budget <- fieldsFor (withId "arn:aws:bedrock:us-east-1:123456789012:application-inference-profile/my-profile" "Claude Sonnet 4.5" sonnet45) TLHigh
        key "type" (key "thinking" budget) @?= "enabled"
        key "anthropic_beta" budget @?= A.toJSON ["interleaved-thinking-2025-05-14" :: Text]
    ]
  where
    bindingBeta = "thinking-binding-controls-2026-08-01" :: Text
    adaptiveWithBinding = A.object [("type", "adaptive"), ("display", "summarized"), ("block_binding", A.object [("prefix_mismatch_behavior", "drop_block")])]
    fieldsFor model level = fieldsWith model (\e -> e {beReasoning = Just level})
    fieldsWith model f = key "additionalModelRequestFields" <$> payloadOf model (userContext "Hello") (withExtra f)

-- 响应

responseTests :: TestTree
responseTests =
  testGroup
    "响应"
    [ testCase "文本回复：事件顺序与最终消息；提供商事件按序交给观察者" do
        observed <- newIORef []
        (fetch, _) <- scriptedFetch [ok (events [start, textDelta 0 "hel", textDelta 0 "lo", blockStop 0, stopWith "end_turn", ("metadata", A.object [("usage", A.object [("inputTokens", A.Number 1), ("outputTokens", A.Number 1), ("totalTokens", A.Number 2)])])])]
        let options = (baseOptions fetch) {streamOnProviderStreamEvent = Just (\event _ -> modifyIORef' observed (++ [event]))}
        stream <- streamBedrockWith testAmbient opus48 (normalizeContext (userContext "hello")) options
        kinds <- newIORef []
        result <- collect stream kinds
        amStopReason result @?= StopStop
        amContent result @?= [AText (TextContent "hello" Nothing)]
        usageTotalTokens (amUsage result) @?= 2
        readIORef kinds >>= (@?= ["start", "text_start", "text_delta", "text_delta", "text_end", "done"])
        events' <- readIORef observed
        map (\case A.Object o -> map Key.toText (KeyMap.keys o); _ -> []) events' @?= [["messageStart"], ["contentBlockDelta"], ["contentBlockDelta"], ["contentBlockStop"], ["messageStop"], ["metadata"]]
        head' events' >>= (@?= A.object [("messageStart", A.object [("role", "assistant")])])
    , testCase "流异常先交给观察者再报告" do
        observed <- newIORef []
        (fetch, _) <- scriptedFetch [ok (events [start] <> exceptionMessage "internalServerException" "bedrock stream failed")]
        let options = (baseOptions fetch) {streamOnProviderStreamEvent = Just (\event _ -> modifyIORef' observed (++ [event]))}
        result <- streamBedrockWith testAmbient opus48 (normalizeContext (userContext "hello")) options >>= streamResult
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "Internal server error: bedrock stream failed"
        readIORef observed >>= (@?= [A.object [("messageStart", A.object [("role", "assistant")])], A.object [("internalServerException", A.object [("message", "bedrock stream failed")])]])
    , testCase "保留原始停止原因" do
        (stopped, _) <- run opus48 (userContext "hello") id [ok (events [start, stopWith "end_turn"])]
        (amStopReason stopped, amRawStopReason stopped, amErrorMessage stopped) @?= (StopStop, Just "end_turn", Nothing)
        (guarded, _) <- run opus48 (userContext "hello") id [ok (events [start, stopWith "guardrail_intervened"])]
        (amStopReason guarded, amRawStopReason guarded, amErrorMessage guarded) @?= (StopError, Just "guardrail_intervened", Just "Provider stopped with: guardrail_intervened")
        (length', _) <- run opus48 (userContext "hello") id [ok (events [start, stopWith "model_context_window_exceeded"])]
        amStopReason length' @?= StopLength
    , testCase "流式工具参数保留空属性名" do
        let input :: Text
            input = "{\"path\":\"/workspace/foobar/file.js\",\"edits\":[{\"oldText\":\"first\",\"newText\":\"updated first\"},{\"oldText\":\"second\",\"newText\":\"updated second\",\"\":\"\"}]}"
        (message, _) <-
          run sonnet45 (userContext "Use the tool") id
            [ ok . events $
                [ start
                , ("contentBlockStart", A.object [("contentBlockIndex", A.Number 0), ("start", A.object [("toolUse", A.object [("toolUseId", "tool-1"), ("name", "edit")])])])
                , ("contentBlockDelta", A.object [("contentBlockIndex", A.Number 0), ("delta", A.object [("toolUse", A.object [("input", A.String input)])])])
                , blockStop 0
                , stopWith "tool_use"
                ]
            ]
        amStopReason message @?= StopToolUse
        case amContent message of
          [AToolCall toolCall] -> do
            (tcId toolCall, tcName toolCall) @?= ("tool-1", "edit")
            A.Object (tcArguments toolCall) @?= fromMaybe A.Null (A.decodeStrict (BC.pack (T.unpack input)))
          other -> assertFailure (show other)
    , testCase "流式状态不进入部分消息，工具调用以完整参数结束（#9265）" do
        let arguments = A.object [("path", "/src/file.ts"), ("content", A.String (T.replicate 200 "const x = \"v\"; // \\ done\n"))]
            text = T.pack (BC.unpack (BL.toStrict (A.encode arguments)))
            pieces = T.chunksOf 32 text
        stream <-
          (\(fetch, _) -> streamBedrockWith testAmbient (bedrockModel "global.anthropic.claude-test" "Claude Test" False [] Nothing) (normalizeContext (userContext "write")) (baseOptions fetch))
            =<< scriptedFetch
              [ ok . events $
                  [start, redactedDelta 0 "AQI=", redactedDelta 0 "Aw==", blockStop 0, ("contentBlockStart", A.object [("contentBlockIndex", A.Number 1), ("start", A.object [("toolUse", A.object [("toolUseId", "tool_1"), ("name", "write")])])])]
                    ++ [("contentBlockDelta", A.object [("contentBlockIndex", A.Number 1), ("delta", A.object [("toolUse", A.object [("input", A.String piece)])])]) | piece <- pieces]
                    ++ [blockStop 1, stopWith "tool_use"]
              ]
        shown <- newIORef (0 :: Int)
        partialsOk <- newIORef True
        message <-
          collectEvents stream $ \case
            EvBlock BlockEvent {blockKind = ToolcallDelta _, blockPartial = partial} -> case reverse (amContent partial) of
              AToolCall toolCall : _ | Just (A.String partialContent) <- KeyMap.lookup "content" (tcArguments toolCall) -> do
                previous <- readIORef shown
                let full = case arguments of A.Object o -> KeyMap.lookup "content" o; _ -> Nothing
                    prefix = maybe False (\case A.String f -> partialContent `T.isPrefixOf` f; _ -> False) full
                unless' (prefix && T.length partialContent >= previous) (writeIORef partialsOk False)
                writeIORef shown (T.length partialContent)
              _ -> pure ()
            _ -> pure ()
        readIORef partialsOk >>= assertBool "部分参数单调增长且是最终内容的前缀"
        amStopReason message @?= StopToolUse
        amContent message
          @?= [ AThinking (ThinkingContent "[Reasoning redacted]" (Just "AQID") True)
              , AToolCall (ToolCall "tool_1" "write" (case arguments of A.Object o -> o; _ -> KeyMap.empty) Nothing Nothing Nothing)
              ]
    , testCase "加密推理：不让流失败，保留载荷，思考在回答之前" do
        (message, _) <- run gpt56Terra (userContext "hello") id [ok (events [start, redactedDelta 0 redactedBase64, blockStop 0, textDelta 1 "done", blockStop 1, stopWith "end_turn"])]
        amStopReason message @?= StopStop
        amContent message @?= [AThinking (ThinkingContent "[Reasoning redacted]" (Just redactedBase64) True), AText (TextContent "done" Nothing)]
    , testCase "没有 contentBlockStop 时也编码加密推理" do
        (message, _) <- run gpt56Terra (userContext "hello") id [ok (events [start, redactedDelta 0 redactedBase64, stopWith "end_turn"])]
        amContent message @?= [AThinking (ThinkingContent "[Reasoning redacted]" (Just redactedBase64) True)]
    , testCase "跨片段的加密推理拼接起来，占位文字只出现一次" do
        (message, _) <- run gpt56Terra (userContext "hello") id [ok (events [start, redactedDelta 0 "cnNuXzVaVg==", redactedDelta 0 "cmlmNEowYlhJcW1XZGxlZGo3UUlGZU5pa1JRYkU=", blockStop 0, stopWith "end_turn"])]
        amContent message @?= [AThinking (ThinkingContent "[Reasoning redacted]" (Just redactedBase64) True)]
    , testCase "Claude 的思考与签名" do
        let reasoningDelta fields = ("contentBlockDelta", A.object [("contentBlockIndex", A.Number 0), ("delta", A.object [("reasoningContent", A.object fields)])])
        (message, _) <- run sonnet45 (userContext "hello") id [ok (events [start, reasoningDelta [("text", "thin")], reasoningDelta [("text", "king")], reasoningDelta [("signature", "sig")], blockStop 0, textDelta 1 "answer", stopWith "end_turn"])]
        amContent message @?= [AThinking (ThinkingContent "thinking" (Just "sig") False), AText (TextContent "answer" Nothing)]
    , testCase "1 小时缓存写入按两倍输入价计费，缓存写入总数不变（#9457）" do
        let usage =
              A.object
                [ ("inputTokens", A.Number 100)
                , ("outputTokens", A.Number 5)
                , ("totalTokens", A.Number 1000105)
                , ("cacheWriteInputTokens", A.Number 1000000)
                , ("cacheDetails", A.toJSON [A.object [("ttl", "1h"), ("inputTokens", A.Number 150000)], A.object [("ttl", "5m"), ("inputTokens", A.Number 600000)], A.object [("ttl", "1h"), ("inputTokens", A.Number 250000)]])
                ]
        (message, _) <- run opus48 (userContext "hi") id [ok (events [start, ("metadata", A.object [("usage", usage)]), stopWith "end_turn"])]
        usageCacheWrite (amUsage message) @?= 1000000
        usageCacheWrite1h (amUsage message) @?= Just 400000
        let expected = (600000 * 3.75 + 400000 * 3 * 2) / 1000000 :: Double
        assertBool "缓存写入成本" (abs (costCacheWrite (usageCost (amUsage message)) - expected) < 1e-9)
    , testCase "流在停止原因之前结束算出错" do
        (message, _) <- run opus48 (userContext "hi") id [ok (events [start, textDelta 0 "x"])]
        (amStopReason message, amErrorMessage message) @?= (StopError, Just "Bedrock stream ended without a stop reason")
        amContent message @?= [AText (TextContent "x" Nothing)]
    , testCase "onResponse 收到原始响应头，空的事件流算出错" do
        responses <- newIORef []
        (message, _) <-
          run opus48 (userContext "hello") (withBase (\b -> b {prOnResponse = Just (\response _ -> modifyIORef' responses (++ [response]))}))
            [FakeResponse 200 [("content-type", "application/vnd.amazon.eventstream"), ("x-bifrost-provider", "bedrock"), ("x-amzn-requestid", "req-123")] ""]
        amStopReason message @?= StopError
        seen <- readIORef responses
        map responseStatus seen @?= [200]
        map (lookup "x-amzn-requestid" . responseHeaders) seen @?= [Just "req-123"]
        map (lookup "x-bifrost-provider" . responseHeaders) seen @?= [Just "bedrock"]
    , testCase "用户角色的 messageStart 被拒绝" do
        (message, _) <- run opus48 (userContext "hi") id [ok (events [("messageStart", A.object [("role", "user")])])]
        amErrorMessage message @?= Just "Unexpected assistant message start but got user message start instead"
    ]
  where
    collect stream kinds = collectEvents stream (\event -> modifyIORef' kinds (++ [streamEventName event]))
    unless' condition action = if condition then pure () else action

exceptionMessage :: Text -> Text -> B.ByteString
exceptionMessage exceptionType message =
  encodeMessage
    [(":exception-type", HeaderString exceptionType), (":content-type", HeaderString "application/json"), (":message-type", HeaderString "exception")]
    (BL.toStrict (A.encode (A.object [("message", A.String message)])))

-- 错误

errorTests :: TestTree
errorTests =
  testGroup
    "错误与诊断"
    [ testCase "非 2xx：记录状态、错误码与请求 id，错误消息带可读前缀" do
        (message, _) <- run opus48 (userContext "hello") id [validation "The provided model identifier is invalid." requestId]
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Validation error: The provided model identifier is invalid."
        diagnosticDetails "bedrock_response_failure" message @?= Just (A.object [("status", A.Number 400), ("errorCode", "ValidationException"), ("requestId", A.String requestId)])
        case amDiagnostics message of
          Just [diagnostic] -> diagError diagnostic @?= Nothing
          other -> assertFailure (show other)
    , testCase "流中途有模型的异常：带可读前缀，记录错误码与流的请求 id" do
        (message, _) <- run opus48 (userContext "hello") id [streamFailure (exceptionMessage "throttlingException" "Too many requests, please wait.")]
        amErrorMessage message @?= Just "Throttling error: Too many requests, please wait."
        diagnosticDetails "bedrock_response_failure" message @?= Just (A.object [("errorCode", "ThrottlingException"), ("requestId", A.String requestId)])
    , testCase "流中途没有模型的错误：记录错误码" do
        let unmodeled = encodeMessage [(":message-type", HeaderString "error"), (":error-code", HeaderString "ModelStreamErrorException"), (":error-message", HeaderString "Model stream terminated unexpectedly.")] ""
        (message, _) <- run opus48 (userContext "hello") id [streamFailure unmodeled]
        amErrorMessage message @?= Just "Model stream terminated unexpectedly."
        diagnosticDetails "bedrock_response_failure" message @?= Just (A.object [("errorCode", "ModelStreamErrorException"), ("requestId", A.String requestId)])
    , testCase "传输失败的名字不算提供商错误码；没有元数据时不记诊断" do
        let fetchFailure = Fetch (\_ -> failWith "socket hang up")
        message <- streamBedrockWith testAmbient opus48 (normalizeContext (userContext "hello")) (baseOptions fetchFailure) >>= streamResult
        (amStopReason message, amErrorMessage message) @?= (StopError, Just "socket hang up")
        diagnosticDetails "bedrock_response_failure" message @?= Nothing
        (corrupt, _) <- run opus48 (userContext "hello") id [streamFailure (B.take 20 (eventMessage "messageStop" (A.object [])) <> "garbage-garbage-garbage")]
        diagnosticDetails "bedrock_response_failure" corrupt @?= Just (A.object [("requestId", A.String requestId)])
    , testCase "取消的请求不记诊断" do
        controller <- newAbortController
        abort (controllerSignal controller)
        (message, _) <- run opus48 (userContext "hello") (withBase (\b -> b {prSignal = Just (controllerSignal controller)})) [validation "x" requestId]
        amStopReason message @?= StopAborted
        diagnosticDetails "bedrock_response_failure" message @?= Nothing
    , testCase "丢弃超过长度上限的响应头值" do
        (message, _) <- run opus48 (userContext "hello") id [FakeResponse 400 [("x-amzn-errortype", T.replicate 5000 "E" <> "Exception"), ("x-amzn-requestid", T.replicate 5000 "R")] "{\"message\":\"m\"}"]
        diagnosticDetails "bedrock_response_failure" message @?= Just (A.object [("status", A.Number 400)])
    , testCase "没有错误码的响应：不把 Unknown 当错误码，消息带状态与响应体" do
        (message, _) <- run opus48 (userContext "hello") id [FakeResponse 403 [("x-amzn-requestid", requestId)] "<html>Forbidden</html>"]
        amErrorMessage message @?= Just "Unknown: 403: <html>Forbidden</html>"
        diagnosticDetails "bedrock_response_failure" message @?= Just (A.object [("status", A.Number 403), ("requestId", A.String requestId)])
    , testCase "数据保留模式的错误附上文档链接" do
        (message, _) <- run opus48 (userContext "hello") id [validation "data retention mode 'default' is not available for this model" requestId]
        amErrorMessage message
          @?= Just "Validation error: data retention mode 'default' is not available for this model See https://docs.aws.amazon.com/bedrock/latest/userguide/data-retention.html for supported data retention modes."
    , testCase "错误码的规整与 SDK 相同" do
        (message, _) <- run opus48 (userContext "hello") id [FakeResponse 429 [("x-amzn-errortype", "aws.protocoljson#ThrottlingException:http://internal")] "{\"Message\":\"slow down\"}"]
        amErrorMessage message @?= Just "Throttling error: slow down"
    ]
  where
    requestId = "11111111-2222-3333-4444-555555555555"
    validation text rid = FakeResponse 400 [("x-amzn-errortype", "ValidationException:http://internal.amazon.com/coral/com.amazon.bedrock/"), ("x-amzn-requestid", rid)] (BL.toStrict (A.encode (A.object [("message", A.String text)])))
    streamFailure tailBytes = FakeResponse 200 [("x-amzn-requestid", requestId)] (events [start] <> tailBytes)

-- 严格工具回退

strictToolFallbackTests :: TestTree
strictToolFallbackTests =
  testGroup
    "严格工具超限回退（#11416）"
    [ testCase "超限被拒后把 prefer 的工具改为非严格重试，require 的保持严格" do
        calls <- newIORef (0 :: Int)
        let onPayload payload _ = do
              modifyIORef' calls (+ 1)
              pure (case payload of A.Object o -> Just (A.Object (KeyMap.insert "requestMetadata" (A.object [("team", "a")]) o)); _ -> Nothing)
        (message, requests) <- runStrict [tool "preferred" (Just StrictPrefer), tool "required" (Just StrictRequire), tool "ordinary" Nothing] (withBase (\b -> b {prOnPayload = Just onPayload})) [rejection, okStop]
        amStopReason message @?= StopStop
        readIORef calls >>= (@?= 2)
        case map recordedBody requests of
          [first, second] -> do
            let spec body i = key "toolSpec" (nth i (key "tools" (key "toolConfig" body)))
            key "strict" (spec first 0) @?= A.Bool True
            -- 必填列表的顺序取决于 JSON 对象的键序（aeson 按键排序），这里只比较集合。
            sortValues (key "required" (key "json" (key "inputSchema" (spec first 0)))) @?= ["optional", "value"]
            key "optional" (key "properties" (key "json" (key "inputSchema" (spec first 0)))) @?= A.object [("anyOf", A.toJSON [A.object [("type", "number")], A.object [("type", "null")]])]
            hasKey "strict" (spec second 0) @?= False
            key "json" (key "inputSchema" (spec second 0)) @?= A.Object parameters
            spec second 1 @?= spec first 1
            key "strict" (spec second 1) @?= A.Bool True
            spec second 2 @?= spec first 2
            key "requestMetadata" second @?= A.object [("team", "a")]
          other -> assertFailure ("请求数：" <> show (length other))
        case amDiagnostics message of
          Just [diagnostic] -> do
            diagType diagnostic @?= "bedrock_strict_tools_fallback"
            fmap deMessage (diagError diagnostic) @?= Just unionLimitMessage
            fmap deName (diagError diagnostic) @?= Just Nothing
            fmap A.Object (diagDetails diagnostic) @?= Just (A.object [("reason", "strict_tool_limits_exceeded")])
          other -> assertFailure (show other)
    , testCase "没有 prefer 的严格工具时不重试" do
        (message, requests) <- runStrict [tool "required" (Just StrictRequire), tool "ordinary" Nothing] id [rejection]
        amStopReason message @?= StopError
        amErrorMessage message @?= Just ("Validation error: " <> unionLimitMessage)
        length requests @?= 1
    , testCase "其他校验错误不重试" do
        (message, requests) <- runStrict [tool "preferred" (Just StrictPrefer)] id [FakeResponse 400 [("x-amzn-errortype", "ValidationException")] "{\"message\":\"messages: field required\"}"]
        amStopReason message @?= StopError
        length requests @?= 1
    , testCase "只重试一次" do
        (message, requests) <- runStrict [tool "preferred" (Just StrictPrefer)] id [rejection]
        amStopReason message @?= StopError
        length requests @?= 2
    , testCase "没有会话时不记住拒绝" do
        (_, first) <- runStrict [tool "preferred" (Just StrictPrefer)] id [rejection, okStop]
        (_, second) <- runStrict [tool "preferred" (Just StrictPrefer)] id [okStop]
        map strictFlags (first ++ second) @?= [[Just True], [Nothing], [Just True]]
    , testCase "被拒绝的会话之后直接按非严格发送 prefer 的工具（#11626）" do
        let tools = [tool "preferred" (Just StrictPrefer), tool "required" (Just StrictRequire)]
            session = withSession "bedrock-test-rejected"
        (_, first) <- runStrict tools session [rejection, okStop]
        (second, secondRequests) <- runStrict tools session [okStop]
        (_, other) <- runStrict tools (withSession "bedrock-test-other") [okStop]
        amStopReason second @?= StopStop
        amDiagnostics second @?= Nothing
        map strictFlags (first ++ secondRequests ++ other) @?= [[Just True, Just True], [Nothing, Just True], [Nothing, Just True], [Just True, Just True]]
    , testCase "会话资源清理之后重新尝试严格采样" do
        (_, first) <- runStrict [tool "preferred" (Just StrictPrefer)] (withSession "bedrock-test-cleaned") [rejection, okStop]
        cleanupSessionResources (Just "bedrock-test-cleaned")
        (_, second) <- runStrict [tool "preferred" (Just StrictPrefer)] (withSession "bedrock-test-cleaned") [okStop]
        map strictFlags (first ++ second) @?= [[Just True], [Nothing], [Just True]]
    ]
  where
    -- 在线上观察到的消息：严格工具里有 20 个可选参数。
    unionLimitMessage =
      "The model returned the following errors: Schemas contains too many parameters with union types (20 parameters with type arrays or anyOf). This causes exponential compilation cost. Reduce the number of nullable or union-typed parameters (limit: 16 parameters with unions)."
    rejection = FakeResponse 400 [("x-amzn-errortype", "ValidationException")] (BL.toStrict (A.encode (A.object [("message", A.String unionLimitMessage)])))
    parameters = schemaObject [("value", A.object [("type", "string")]), ("optional", A.object [("type", "number")])] ["value"]
    tool name strictness = Tool name "Look up a value" parameters (JsonSchemaStrict <$> strictness)
    model = mapModelFields (\f -> f {mfMaxTokens = 100}) (bedrockModel "us.anthropic.claude-opus-5-5" "Claude Opus 5.5 (US)" False [] strictCompat)
    runStrict tools adjust = run model (Context Nothing [MUser (UserMessage (UserText "Hello") 1)] tools) adjust
    withSession session options = options {streamSessionId = Just session}
    strictFlags request = [case key "strict" (key "toolSpec" spec) of A.Bool b -> Just b; _ -> Nothing | spec <- arrayValues (key "tools" (key "toolConfig" (recordedBody request)))]
    sortValues value = sortOn show (arrayValues value)
    arrayValues = \case
      A.Array values -> toList values
      _ -> []

-- 统一接口

simpleTests :: TestTree
simpleTests =
  testGroup
    "统一接口"
    [ testCase "预算思考的 Claude：思考预算放进输出上限" do
        body <- simpleBody sonnet45 (\o -> o {streamMaxTokens = Just 4000, streamExtra = (streamExtra o) {seReasoning = Just TLHigh}})
        key "maxTokens" (key "inferenceConfig" body) @?= A.Number 20384
        key "budget_tokens" (key "thinking" (key "additionalModelRequestFields" body)) @?= A.Number 16384
    , testCase "输出上限太小时思考预算留出 1024 给回答" do
        let small = mapModelFields (\f -> f {mfMaxTokens = 3000}) sonnet45
        body <- simpleBody small (\o -> o {streamExtra = (streamExtra o) {seReasoning = Just TLMedium}})
        key "maxTokens" (key "inferenceConfig" body) @?= A.Number 3000
        key "budget_tokens" (key "thinking" (key "additionalModelRequestFields" body)) @?= A.Number 1976
    , testCase "自适应 Claude 原样传推理等级；工具选择 none 去掉工具配置" do
        body <- simpleBody opus48 (\o -> o {streamExtra = (streamExtra o) {seReasoning = Just TLLow, seToolChoice = Just ToolChoiceNone}})
        key "output_config" (key "additionalModelRequestFields" body) @?= A.object [("effort", "low")]
        hasKey "toolConfig" body @?= False
    , testCase "不推理时不发思考设置" do
        body <- simpleBody sonnet45 id
        hasKey "additionalModelRequestFields" body @?= False
    ]
  where
    simpleBody model adjust = do
      (fetch, recorded) <- scriptedFetch [okStop]
      let tools = [Tool "lookup" "d" (schemaObject [] []) Nothing]
          -- 统一接口读真实的进程环境，所以用 API 密钥（Bearer）认证，不依赖环境里的 AWS 凭据。
          options = adjust simpleStreamOptions {streamBase = defaultRequestOptions {prFetch = Just fetch, prMaxRetries = Just 0, prApiKey = Just "bedrock-api-key"}, streamCacheRetention = Just CacheNone}
      _ <- streamBedrockSimple model (normalizeContext (Context Nothing [MUser (UserMessage (UserText "hi") 1)] tools)) options >>= streamResult
      readIORef recorded >>= head' >>= pure . recordedBody

-- 内置目录

catalogTests :: TestTree
catalogTests =
  testGroup
    "内置目录"
    [ testCase "目录里有 Bedrock 模型" do
        assertBool "模型数" (not (null models))
    , testCase "Claude Opus 5 只经推理配置提供" do
        assertBool "global.anthropic.claude-opus-5" ("global.anthropic.claude-opus-5" `elem` ids)
        assertBool "anthropic.claude-opus-5" ("anthropic.claude-opus-5" `notElem` ids)
    , testCase "内置的 EU 推理配置用 eu-central-1 的运行时端点" do
        [modelInfoBaseUrl model | model <- models, modelInfoId model == "eu.anthropic.claude-sonnet-4-5-20250929-v1:0"]
          @?= ["https://bedrock-runtime.eu-central-1.amazonaws.com"]
    ]
  where
    models = builtinChatModelsOf "amazon-bedrock"
    ids = map modelInfoId models
