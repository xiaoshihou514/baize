{-# LANGUAGE DataKinds #-}

-- OpenAI Chat Completions 的测试，移植自上游 test/openai-completions-*.test.ts 等文件。
-- 上游用假的 openai SDK 截获请求体；这里用假的 HTTP 传输记录真实发出的请求，并回放 SSE 响应体。
module Baize.Test.OpenAICompletionsTests (tests) where

import Baize.Api (ApiKind (OpenAICompletions), ApiWitness (..))
import Baize.Api.OpenAICompletions
import Baize.Api.OpenAICompletions.Compat
import Baize.Api.OpenAICompletions.Messages (convertMessages)
import Baize.Api.OpenAICompletions.OrderedJson (parseOrderedJsonText)
import Baize.Api.OpenAICompletions.Reasoning
import Baize.Auth (ProviderAuth (ApiKeyOnly), envApiKeyAuth, keylessAuth)
import Baize.Codec (decodeModelCatalog)
import Baize.Compat
import Baize.Cost
import Baize.EventStream
import Baize.Fetch
import Baize.Json (JsonObject)
import Baize.ModelSchema
import Baize.Models (complete, completeSimple, createModels, defaultCreateModelsOptions, plainRequest, setProvider)
import Baize.Options
import Baize.Provider (ChatApi (..), ChatImpl (ChatByApi), CreateProviderOptions (cpModels), createProvider, createProviderOptions, someChatApi)
import Baize.Retry (isRetryableAssistantError)
import Baize.Test.Support
import Baize.Thinking (getSupportedThinkingLevels)
import Baize.Types
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM, forM_)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import Data.IORef
import Data.List (find, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

-- 工具

-- 读取内置的模型目录。
loadCatalog :: IO [(Text, [AnyModel])]
loadCatalog = do
  bytes <- B.readFile "data/models.json"
  either (\err -> assertFailure ("无法读取模型目录：" <> err)) pure (decodeModelCatalog bytes)

findCatalogModel :: Text -> Text -> IO SomeModel
findCatalogModel provider modelId = do
  catalog <- loadCatalog
  case [model | AnyChat model <- fromMaybe [] (lookup provider catalog), modelInfoId model == modelId] of
    model : _ -> pure model
    [] -> assertFailure ("目录里没有 " <> T.unpack provider <> "/" <> T.unpack modelId)

-- 目录里的 Chat Completions 模型，带着它的 compat。
catalogModel :: Text -> Text -> IO (Model 'OpenAICompletions)
catalogModel provider modelId =
  findCatalogModel provider modelId >>= \some -> case narrowApi some of
    Just model -> pure model
    Nothing -> assertFailure (T.unpack modelId <> " 不是 openai-completions 模型")

-- 目录里的模型改用 Chat Completions 并去掉 compat，对应上游的 { ...baseModel, api: "openai-completions" }。
asCompletions :: Text -> Text -> IO (Model 'OpenAICompletions)
asCompletions provider modelId = do
  some <- findCatalogModel provider modelId
  pure (withSomeModel some (\model -> KnownModel WOpenAICompletions Nothing (modelFields model)))

withCompat :: OpenAICompletionsCompat -> Model 'OpenAICompletions -> Model 'OpenAICompletions
withCompat compat = setModelCompat (Just compat)

withFields :: (ModelFields -> ModelFields) -> Model 'OpenAICompletions -> Model 'OpenAICompletions
withFields = mapModelFields

-- 自定义的 Chat Completions 模型。
customModel :: Text -> Text -> Text -> Model 'OpenAICompletions
customModel provider modelId baseUrl =
  KnownModel
    WOpenAICompletions
    Nothing
    (testFields provider modelId) {mfBaseUrl = baseUrl, mfCost = zeroCost, mfReasoning = False, mfContextWindow = 128000, mfMaxTokens = 4096}

-- 上游 localOpenAICompletionsModel：本地 vLLM。
localModel :: Text -> Model 'OpenAICompletions
localModel modelId = withFields (\f -> f {mfReasoning = True, mfMaxTokens = 8192}) (customModel "local-vllm" modelId "http://localhost:8000/v1")

compatWith :: (OpenAICompletionsCompat -> OpenAICompletionsCompat) -> OpenAICompletionsCompat
compatWith f = f emptyOpenAICompletionsCompat

user :: Text -> Message
user text = MUser (UserMessage (UserText text) 0)

contextOf :: Maybe Text -> [Message] -> [Tool] -> TranscriptContext
contextOf systemPrompt messages tools = normalizeContext (Context systemPrompt messages tools)

hi :: TranscriptContext
hi = contextOf Nothing [user "Hi"] []

assistantOf :: Text -> Text -> [AssistantContent] -> StopReason -> AssistantMessage
assistantOf provider modelId content stop =
  (pendingAssistantMessage "openai-completions" provider modelId 0) {amContent = content, amStopReason = stop}

toolResult :: Text -> Text -> [UserContentBlock] -> Message
toolResult callId name content = MToolResult (ToolResultMessage callId name content Nothing Nothing Nothing False 0 Nothing)

textBlock :: Text -> UserContentBlock
textBlock text = UText (TextContent text Nothing)

toolCall :: Text -> Text -> [(Text, A.Value)] -> AssistantContent
toolCall callId name arguments = AToolCall (ToolCall callId name (KeyMap.fromList [(Key.fromText k, v) | (k, v) <- arguments]) Nothing Nothing Nothing)

thinking :: Text -> Maybe Text -> AssistantContent
thinking text signature = AThinking (ThinkingContent text signature False)

-- Type.Object：全部属性必填，除了列在第二个参数里的。
objectSchema :: [(Text, A.Value)] -> [Text] -> JsonObject
objectSchema properties optional =
  KeyMap.fromList
    [ ("type", "object")
    , ("properties", A.object [(Key.fromText k, v) | (k, v) <- properties])
    , ("required", A.toJSON [k | (k, _) <- properties, k `notElem` optional])
    ]

stringType, boolType :: A.Value
stringType = A.object [("type", "string")]
boolType = A.object [("type", "boolean")]

mkTool :: Text -> Text -> JsonObject -> Tool
mkTool name description parameters = Tool name description parameters Nothing

pingTool :: Tool
pingTool = mkTool "ping" "Ping tool" (objectSchema [("ok", boolType)] [])

readTool :: Tool
readTool = mkTool "read" "Read a file" (objectSchema [("path", stringType)] [])

-- 默认的响应：一个以 stop 结束、带用量的块。
stopChunk :: A.Value
stopChunk =
  A.object
    [ ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop")]])
    , ("usage", A.object [("prompt_tokens", A.Number 1), ("completion_tokens", A.Number 1), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 0)]), ("completion_tokens_details", A.object [("reasoning_tokens", A.Number 0)])])
    ]

-- 保留成员顺序的原文 SSE 响应体。
rawSse :: [Text] -> B.ByteString
rawSse chunks = B.concat ["data: " <> TE.encodeUtf8 chunk <> "\n\n" | chunk <- chunks]

noExtra :: OpenAICompletionsExtra
noExtra = OpenAICompletionsExtra Nothing Nothing Nothing

requestBase :: Fetch -> ProviderRequestOptions
requestBase fetch = defaultRequestOptions {prApiKey = Just "test", prFetch = Just fetch}

directOptions :: Fetch -> ApiStreamOptions 'OpenAICompletions
directOptions fetch = (streamOptions noExtra) {streamBase = requestBase fetch}

simpleOptions :: Fetch -> SimpleStreamOptions
simpleOptions fetch = simpleStreamOptions {streamBase = requestBase fetch}

-- 一次请求的结果：最终消息与记录到的请求。
data Captured = Captured
  { capMessage :: AssistantMessage
  , capRequests :: [RecordedRequest]
  }

capBody :: Captured -> A.Value
capBody captured = case capRequests captured of
  [] -> A.Null
  requests -> recordedBody (last requests)

capHeader :: Text -> Captured -> Maybe Text
capHeader name captured = case capRequests captured of
  [] -> Nothing
  requests -> lookup (T.toLower name) [(T.toLower k, v) | (k, v) <- recordedHeaders (last requests)]

-- 直接调用适配器的 stream。
direct :: [B.ByteString] -> Model 'OpenAICompletions -> TranscriptContext -> (ApiStreamOptions 'OpenAICompletions -> ApiStreamOptions 'OpenAICompletions) -> IO Captured
direct chunks model context adjust = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] chunks
  message <- streamOpenAICompletions model context (adjust (directOptions fetch)) >>= streamResult
  Captured message <$> readIORef recorded

-- 调用适配器的 streamSimple。
simple :: [B.ByteString] -> Model 'OpenAICompletions -> TranscriptContext -> (SimpleStreamOptions -> SimpleStreamOptions) -> IO Captured
simple chunks model context adjust = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] chunks
  message <- streamOpenAICompletionsSimple model context (adjust (simpleOptions fetch)) >>= streamResult
  Captured message <$> readIORef recorded

defaultBody :: [B.ByteString]
defaultBody = [sseBody [stopChunk]]

-- 只取请求体。
payloadOf :: Model 'OpenAICompletions -> TranscriptContext -> (ApiStreamOptions 'OpenAICompletions -> ApiStreamOptions 'OpenAICompletions) -> IO A.Value
payloadOf model context adjust = capBody <$> direct defaultBody model context adjust

simplePayload :: Model 'OpenAICompletions -> TranscriptContext -> (SimpleStreamOptions -> SimpleStreamOptions) -> IO A.Value
simplePayload model context adjust = capBody <$> simple defaultBody model context adjust

withReasoning :: Maybe ThinkingLevel -> SimpleStreamOptions -> SimpleStreamOptions
withReasoning level options = options {streamExtra = (streamExtra options) {seReasoning = level}}

withEffort :: OpenAIReasoningEffort -> ApiStreamOptions 'OpenAICompletions -> ApiStreamOptions 'OpenAICompletions
withEffort effort options = options {streamExtra = (streamExtra options) {ocpReasoningEffort = Just effort}}

setBase :: (ProviderRequestOptions -> ProviderRequestOptions) -> StreamOptions ext -> StreamOptions ext
setBase f options = options {streamBase = f (streamBase options)}

-- 按路径取 JSON 值。
at :: [Text] -> A.Value -> Maybe A.Value
at [] value = Just value
at (k : rest) (A.Object o) = KeyMap.lookup (Key.fromText k) o >>= at rest
at _ _ = Nothing

field :: Text -> A.Value -> Maybe A.Value
field k = at [k]

messagesOf :: A.Value -> [A.Value]
messagesOf body = case field "messages" body of
  Just (A.Array items) -> foldr (:) [] items
  _ -> []

rolesOf :: [A.Value] -> [Maybe A.Value]
rolesOf = map (field "role")

firstAssistant :: A.Value -> Maybe A.Value
firstAssistant body = find ((== Just "assistant") . field "role") (messagesOf body)

listOf :: Maybe A.Value -> [A.Value]
listOf = \case
  Just (A.Array items) -> foldr (:) [] items
  _ -> []

-- 一个 Chat Completions 流式块。
chunkWith :: [(A.Key, A.Value)] -> Maybe Text -> A.Value
chunkWith delta finish =
  A.object
    [ ("id", "chatcmpl-test")
    , ("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object delta), ("finish_reason", maybe A.Null A.String finish)]])
    ]

-- 全部为 False 的兼容性设置，对应上游测试里的 baseCompat。
baseCompat :: ResolvedCompat
baseCompat =
  ResolvedCompat
    { rcSupportsStore = True
    , rcSupportsDeveloperRole = True
    , rcSupportsReasoningEffort = True
    , rcSupportsUsageInStreaming = True
    , rcSupportsFinishReason = True
    , rcMaxTokensField = MaxCompletionTokens
    , rcRequiresToolResultName = False
    , rcRequiresAssistantAfterToolResult = False
    , rcRequiresNonNullAssistantContent = False
    , rcRequiresToolsWithToolHistory = False
    , rcRequiresThinkingAsText = False
    , rcRequiresReasoningContentOnAssistantMessages = False
    , rcThinkingFormat = FormatOpenAI
    , rcOpenRouterRouting = Nothing
    , rcVercelGatewayRouting = Nothing
    , rcChatTemplateKwargs = Map.empty
    , rcChatTemplateArgs = Map.empty
    , rcZaiToolStream = False
    , rcSupportsThinkingTokenBudget = False
    , rcThinkingTokenBudgetField = Nothing
    , rcSupportsStrictMode = True
    , rcSupportsOpenAIGrammarTools = False
    , rcSupportsMidConvoSystemMessages = False
    , rcSupportsMidConvoToolAdditions = False
    , rcCacheControlFormat = Just CacheControlAnthropic
    , rcSendSessionAffinityHeaders = False
    , rcSessionAffinityFormat = SAFOpenAI
    , rcSupportsLongCacheRetention = True
    , rcPromptCacheKeyMode = Nothing
    , rcVllmPriority = Nothing
    }

convert :: Model 'OpenAICompletions -> TranscriptContext -> ResolvedCompat -> IO [A.Value]
convert model context compat = map A.Object <$> convertMessages model context compat Map.empty

tests :: TestTree
tests =
  testGroup
    "OpenAI Chat Completions"
    [ signatureTests
    , requestTests
    , keylessTests
    , googleToolSignatureTests
    , retryTests
    , responseTests
    , stopReasonTests
    , reasoningDetailsTests
    , reasoningOpaqueTests
    , conversionTests
    , cacheControlTests
    , promptCacheTests
    , emptyToolsTests
    , thinkingBudgetTests
    , toolChoiceTests
    , thinkingFormatTests
    , azureTests
    , openRouterTests
    , samplingTests
    , thinkingLevelTests
    ]

-- 由 JSON 原文得到一条 reasoning_details。
detailFrom :: Text -> IO ReasoningDetail
detailFrom text = case parseOrderedJsonText text >>= parseReasoningDetail of
  Just detail -> pure detail
  Nothing -> assertFailure ("不是合法的 reasoning_details：" <> T.unpack text)

encryptedText :: Text
encryptedText = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted\"}"

signatureTests :: TestTree
signatureTests =
  testGroup
    "思考签名"
    [ testCase "四种格式都能往返" do
        encrypted <- detailFrom encryptedText
        forM_
          [ SignatureField FieldReasoningContent
          , SignatureDetails [encrypted]
          , SignatureOpaque (Just FieldReasoningText) "opaque-1"
          , SignatureOpaque Nothing "opaque-1"
          ]
          \signature -> decodeThinkingSignature (Just (encodeThinkingSignature signature)) @?= Just signature
    , testCase "读取存下的格式，细节保持原来的成员顺序" do
        encrypted <- detailFrom encryptedText
        decodeThinkingSignature (Just "reasoning") @?= Just (SignatureField FieldReasoning)
        decodeThinkingSignature (Just ("[" <> encryptedText <> "]")) @?= Just (SignatureDetails [encrypted])
        encodeThinkingSignature (SignatureDetails [encrypted]) @?= "[" <> encryptedText <> "]"
        decodeThinkingSignature (Just "{\"field\":\"reasoning_text\",\"reasoning_opaque\":\"o\"}") @?= Just (SignatureOpaque (Just FieldReasoningText) "o")
        encodeThinkingSignature (SignatureOpaque (Just FieldReasoningText) "opaque-1") @?= "{\"field\":\"reasoning_text\",\"reasoning_opaque\":\"opaque-1\"}"
        encodeThinkingSignature (SignatureOpaque Nothing "o") @?= "{\"reasoning_opaque\":\"o\"}"
    , testCase "不是回放数据的签名解码为空" do
        forM_
          [ Nothing
          , Just ""
          , Just "anthropic-signature"
          , Just "[]"
          , Just "[not json"
          , Just "[{\"type\":\"unknown\"}]"
          , Just "{\"reasoning_opaque\":\"\"}"
          , Just "{\"field\":\"content\",\"reasoning_opaque\":\"o\"}"
          , Just "{not json"
          ]
          \signature -> decodeThinkingSignature signature @?= Nothing
    , testCase "读取旧会话存在工具调用上的加密细节" do
        encrypted <- detailFrom encryptedText
        decodeLegacyToolCallReasoningDetail (Just encryptedText) @?= Just encrypted
        decodeLegacyToolCallReasoningDetail (Just "{\"type\":\"reasoning.encrypted\",\"id\":\"\",\"data\":\"encrypted\"}") @?= Nothing
        decodeLegacyToolCallReasoningDetail (Just "google-thought-signature") @?= Nothing
    ]

requestTests :: TestTree
requestTests =
  testGroup
    "请求"
    [ testCase "POST {baseUrl}/chat/completions，带 SDK 的认证头与流式用量" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct defaultBody model (contextOf (Just "sys") [user "hi"] []) id
        case capRequests captured of
          [request] -> do
            recordedMethod request @?= "POST"
            recordedUrl request @?= "https://api.openai.com/v1/chat/completions"
          other -> assertFailure ("请求数不对：" <> show (length other))
        capHeader "authorization" captured @?= Just "Bearer test"
        capHeader "content-type" captured @?= Just "application/json"
        let body = capBody captured
        field "model" body @?= Just "gpt-4o-mini"
        field "stream" body @?= Just (A.Bool True)
        field "stream_options" body @?= Just (A.object [("include_usage", A.Bool True)])
        field "store" body @?= Just (A.Bool False)
        rolesOf (messagesOf body) @?= [Just "system", Just "user"]
        amStopReason (capMessage captured) @?= StopStop
    , testCase "网址拼接与 SDK 一致" do
        chatCompletionsUrl "https://x.test/v1" @?= "https://x.test/v1/chat/completions"
        chatCompletionsUrl "https://x.test/v1/" @?= "https://x.test/v1/chat/completions"
        chatCompletionsUrl "" @?= "https://api.openai.com/v1/chat/completions"
    , testCase "没有 API 密钥时以上游的消息失败" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct defaultBody model hi (setBase \b -> b {prApiKey = Nothing})
        amStopReason (capMessage captured) @?= StopError
        amErrorMessage (capMessage captured) @?= Just "No API key for provider: openai"
        length (capRequests captured) @?= 0
    , testCase "请求头里有 authorization 时不需要密钥" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct defaultBody model hi (setBase \b -> b {prApiKey = Nothing, prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer upstream")])})
        amStopReason (capMessage captured) @?= StopStop
        capHeader "authorization" captured @?= Just "Bearer upstream"
    , testCase "使用 Cloudflare 网关凭据时不发送虚假 Bearer" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct defaultBody model hi (setBase \b -> b {prApiKey = Nothing, prHeaders = Just (ProviderHeaders [("CF-AIG-Authorization", Just "Bearer gateway")])})
        amStopReason (capMessage captured) @?= StopStop
        capHeader "cf-aig-authorization" captured @?= Just "Bearer gateway"
        capHeader "authorization" captured @?= Nothing
    , testCase "被抑制的认证头不算已配置" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct defaultBody model hi (setBase \b -> b {prApiKey = Nothing, prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer upstream"), ("authorization", Nothing)])})
        amErrorMessage (capMessage captured) @?= Just "No API key for provider: openai"
        length (capRequests captured) @?= 0
    , testCase "compat.vllmPriority 作为顶层 priority 发送" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- payloadOf (withCompat (compatWith \c -> c {ocVllmPriority = Just 10}) model) (contextOf (Just "sys") [user "hi"] []) id
        field "priority" body @?= Just (A.Number 10)
        plain <- payloadOf model (contextOf (Just "sys") [user "hi"] []) id
        field "priority" plain @?= Nothing
    , testCase "GitHub Copilot 带动态请求头" do
        let model = withFields (\f -> f {mfReasoning = True}) (customModel "github-copilot" "gemini-test" "https://api.individual.githubcopilot.com")
        captured <- direct defaultBody model hi id
        capHeader "X-Initiator" captured @?= Just "user"
        capHeader "Openai-Intent" captured @?= Just "conversation-edits"
    , testCase "onPayload 可以替换请求体" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let hook payload _ = pure (Just (case payload of A.Object o -> A.Object (KeyMap.insert "temperature" (A.Number 0.1) o); other -> other))
        body <- payloadOf model hi (setBase \b -> b {prOnPayload = Just hook})
        field "temperature" body @?= Just (A.Number 0.1)
    , testCase "非 2xx：error.message 与 error 对象按 SDK 与上游的规则组成消息" do
        model <- asCompletions "openai" "gpt-4o-mini"
        (fetch, _) <- fakeFetch 400 [] ["{\"error\":{\"message\":\"bad things\",\"code\":\"E42\"}}"]
        message <- streamOpenAICompletions model hi (directOptions fetch) >>= streamResult
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "400: {\"message\":\"bad things\",\"code\":\"E42\"}"
        (fetch2, _) <- fakeFetch 500 [] ["upstream exploded"]
        message2 <- streamOpenAICompletions model hi (directOptions fetch2) >>= streamResult
        amErrorMessage message2 @?= Just "500 upstream exploded"
        (fetch3, _) <- fakeFetch 400 [] ["{\"detail\":\"x\"}"]
        message3 <- streamOpenAICompletions model hi (directOptions fetch3) >>= streamResult
        amErrorMessage message3 @?= Just "400 status code (no body)"
    , testCase "流里带 error 的事件结束回复并附上 metadata.raw" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- direct [rawSse ["{\"error\":{\"message\":\"Provider returned error\",\"code\":502,\"metadata\":{\"raw\":\"upstream timeout\"}}}"]] model hi id
        amStopReason (capMessage captured) @?= StopError
        amErrorMessage (capMessage captured) @?= Just "Provider returned error\nupstream timeout"
    ]

keylessTests :: TestTree
keylessTests =
  testGroup
    "无认证的兼容服务"
    [ testCase "模型集合的完整与简化接口都发送不含认证头的请求" do
        let auth = ApiKeyOnly (keylessAuth "Local")
        forM_ [False, True] $ \isSimple -> do
          captured <- fromCollection isSimple auth openAICompletionsKeylessApi id
          amStopReason (capMessage captured) @?= StopStop
          map recordedUrl (capRequests captured) @?= ["http://127.0.0.1:8000/v1/chat/completions"]
          capHeader "authorization" captured @?= Nothing
          capHeader "cf-aig-authorization" captured @?= Nothing
          field "model" (capBody captured) @?= Just "local-model"
    , testCase "缺失配置仍拒绝；不改变默认适配器的认证要求" do
        let missing = ApiKeyOnly (envApiKeyAuth "Local" [])
            keyless = ApiKeyOnly (keylessAuth "Local")
        missingCapture <- fromCollection True missing openAICompletionsKeylessApi id
        defaultCapture <- fromCollection True keyless openAICompletionsApi id
        forM_ [missingCapture, defaultCapture] $ \captured -> do
          amStopReason (capMessage captured) @?= StopError
          length (capRequests captured) @?= 0
    , testCase "显式请求头覆盖密钥；请求头也可明确删除认证" do
        let auth = ApiKeyOnly (keylessAuth "Local")
            withHeader value base = base {prApiKey = Just "real-key", prHeaders = Just (ProviderHeaders [("AUTHORIZATION", value)])}
        explicit <- fromCollection True auth openAICompletionsKeylessApi (withHeader (Just "Custom explicit"))
        capHeader "authorization" explicit @?= Just "Custom explicit"
        withKey <- fromCollection False auth openAICompletionsKeylessApi (\base -> base {prApiKey = Just "real-key"})
        capHeader "authorization" withKey @?= Just "Bearer real-key"
        suppressed <- fromCollection True auth openAICompletionsKeylessApi (withHeader Nothing)
        amStopReason (capMessage suppressed) @?= StopStop
        capHeader "authorization" suppressed @?= Nothing
    , testCase "没有明确的网址时，不回退到 OpenAI 官方地址发送无认证请求" do
        (fetch, recorded) <- fakeFetch 200 [] defaultBody
        let model = customModel "local" "local-model" ""
        result <- chatStream openAICompletionsKeylessApi model hi (setBase (\base -> base {prApiKey = Nothing}) (directOptions fetch)) >>= streamResult
        amStopReason result @?= StopError
        length <$> readIORef recorded >>= (@?= 0)
    ]
  where
    fromCollection isSimple auth api adjust = do
      (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] defaultBody
      let model = KnownModel WOpenAICompletions Nothing (chatModelFields "local-model" "local" "http://127.0.0.1:8000/v1")
          context = Context Nothing [user "Hi"] []
          base = adjust defaultRequestOptions {prFetch = Just fetch}
      models <- createModels defaultCreateModelsOptions
      provider <- createProvider (createProviderOptions "local" auth (ChatByApi [someChatApi api] Map.empty)) {cpModels = [AnyChat (someModelOf model)]}
      setProvider models provider
      message <-
        if isSimple
          then completeSimple models model context (plainRequest simpleStreamOptions {streamBase = base})
          else complete models model context (plainRequest (streamOptions noExtra) {streamBase = base})
      Captured message <$> readIORef recorded

googleToolSignatureTests :: TestTree
googleToolSignatureTests =
  testCase "Gemini 工具调用签名按流下标保留，只向同一端点的同一模型原样回传" do
    let model = customModel "google-compatible" "gemini" "https://example.test/v1beta/openai"
        context = contextOf Nothing [user "Read a file and ping"] [readTool, pingTool]
        events =
          [ "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"read-1\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"file\\\"}\"},\"extra_content\":{\"google\":{\"thought_signature\":\"c2ln+/==\"}}},{\"index\":1,\"id\":\"ping-1\",\"function\":{\"name\":\"ping\",\"arguments\":\"{\\\"ok\\\":true}\"}}]}}]}"
          , "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"extra_content\":{\"google\":{\"thought_signature\":\"c2lnMQ==\"}}}]},\"finish_reason\":\"tool_calls\"}]}"
          ]
    first <- direct [rawSse events] model context id
    let result = capMessage first
        signatures = [tcThoughtSignature call | AToolCall call <- amContent result]
        follow = contextOf Nothing [user "Read a file and ping", MAssistant result, toolResult "read-1" "read" [textBlock "read"], toolResult "ping-1" "ping" [textBlock "pong"]] [readTool, pingTool]
        replay body = map (at ["extra_content", "google", "thought_signature"]) (listOf (firstAssistant body >>= field "tool_calls"))
    amStopReason result @?= StopToolUse
    length (filter isJust signatures) @?= 2
    same <- payloadOf model follow id
    replay same @?= [Just "c2ln+/==", Just "c2lnMQ=="]
    different <- payloadOf (withFields (\f -> f {mfId = "another-model"}) model) follow id
    replay different @?= [Nothing, Nothing]
    differentEndpoint <- payloadOf (withFields (\f -> f {mfBaseUrl = "https://another.example.test/v1beta/openai"}) model) follow id
    replay differentEndpoint @?= [Nothing, Nothing]

-- 依次返回给定状态与响应头的传输；最后一个响应是成功的流。
sequenceFetch :: [(Int, [(Text, Text)], B.ByteString)] -> IO (Fetch, IORef Int)
sequenceFetch responses = do
  remaining <- newIORef responses
  count <- newIORef 0
  let fetch = Fetch \_ -> do
        modifyIORef' count (+ 1)
        next <- atomicModifyIORef' remaining \case
          [] -> ([], Nothing)
          (r : rest) -> (rest, Just r)
        (status, headers, body) <- maybe (throwIO (ErrorCall "没有更多响应")) pure next
        chunks <- newIORef [body]
        pure
          HttpResponse
            { responseStatusCode = status
            , responseStatusText = ""
            , responseHeaderList = headers
            , responseReadChunk = atomicModifyIORef' chunks \case
                [] -> ([], B.empty)
                (c : rest) -> (rest, c)
            , responseClose = pure ()
            }
  pure (fetch, count)

okStream :: B.ByteString
okStream = sseBody [chunkWith [("content", "ok")] Nothing, chunkWith [] (Just "stop")]

retryModel :: Model 'OpenAICompletions
retryModel = customModel "opencode-go" "test-model" "https://opencode.ai/zen/go/v1"

retryTests :: TestTree
retryTests =
  testGroup
    "重试"
    [ testCase "默认不重试" do
        (fetch, count) <- sequenceFetch [(429, [], "{\"error\":{\"message\":\"rate limited\"}}"), (200, [], okStream)]
        message <- streamOpenAICompletions retryModel hi (directOptions fetch) >>= streamResult
        readIORef count >>= (@?= 1)
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "429: {\"message\":\"rate limited\"}"
    , testCase "按 maxRetries 重试，等待服务端要求的延迟" do
        (fetch, count) <-
          sequenceFetch
            [ (429, [("retry-after-ms", "100")], "{\"error\":{\"message\":\"rate limited\"}}")
            , (500, [("retry-after-ms", "100")], "{\"error\":{\"message\":\"server error\"}}")
            , (200, [], okStream)
            ]
        message <- streamOpenAICompletions retryModel hi (setBase (\b -> b {prMaxRetries = Just 2, prMaxRetryDelayMs = Just 100}) (directOptions fetch)) >>= streamResult
        readIORef count >>= (@?= 3)
        amStopReason message @?= StopStop
        amContent message @?= [AText (TextContent "ok" Nothing)]
    , testCase "服务端要求的延迟超过上限时立即失败" do
        (fetch, count) <- sequenceFetch [(429, [("retry-after", "277403")], "{\"error\":{\"message\":\"rate limited\"}}")]
        message <- streamOpenAICompletions retryModel hi (setBase (\b -> b {prMaxRetries = Just 2, prMaxRetryDelayMs = Just 1000}) (directOptions fetch)) >>= streamResult
        amStopReason message @?= StopError
        let err = fromMaybe "" (amErrorMessage message)
        assertBool (T.unpack err) ("Server requested 277403s retry delay (max: 1s)" `T.isInfixOf` err)
        assertBool (T.unpack err) ("rate limited" `T.isInfixOf` err)
        readIORef count >>= (@?= 1)
    ]

openRouterAuto :: Model 'OpenAICompletions
openRouterAuto = withFields (\f -> f {mfContextWindow = 200000, mfMaxTokens = 8192}) (customModel "openrouter" "openrouter/auto" "https://openrouter.ai/api/v1")

usageValue :: Int -> Int -> A.Value
usageValue prompt completion =
  A.object [("prompt_tokens", A.Number (fromIntegral prompt)), ("completion_tokens", A.Number (fromIntegral completion)), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 0)]), ("completion_tokens_details", A.object [("reasoning_tokens", A.Number 0)])]

modelChunk :: Text -> Maybe Text -> [(A.Key, A.Value)] -> Maybe Text -> Maybe A.Value -> A.Value
modelChunk chunkId routed delta finish usage =
  A.object
    ( [("id", A.String chunkId), ("choices", A.toJSON [A.object ([("index", A.Number 0), ("delta", A.object delta)] ++ [("finish_reason", A.String r) | Just r <- [finish]])])]
        ++ [("model", A.String m) | Just m <- [routed]]
        ++ [("usage", u) | Just u <- [usage]]
    )

responseTests :: TestTree
responseTests =
  testGroup
    "回复"
    [ testCase "路由到的 chunk.model 写进 responseModel，model 不变" do
        captured <-
          simple
            [sseBody [modelChunk "chatcmpl-1" (Just "anthropic/claude-opus-4.8") [("content", "hi")] Nothing Nothing, modelChunk "chatcmpl-1" (Just "anthropic/claude-opus-4.8") [] (Just "stop") (Just (usageValue 10 5))]]
            openRouterAuto
            hi
            id
        let message = capMessage captured
        amModel message @?= "openrouter/auto"
        amResponseModel message @?= Just "anthropic/claude-opus-4.8"
        amProvider message @?= "openrouter"
        amStopReason message @?= StopStop
        amResponseId message @?= Just "chatcmpl-1"
    , testCase "chunk.model 与请求的 id 相同时没有 responseModel" do
        captured <- simple [sseBody [modelChunk "c2" (Just "openrouter/auto") [("content", "hi")] Nothing Nothing, modelChunk "c2" (Just "openrouter/auto") [] (Just "stop") (Just (usageValue 1 1))]] openRouterAuto hi id
        amResponseModel (capMessage captured) @?= Nothing
    , testCase "忽略空的或缺席的 chunk.model" do
        captured <-
          simple
            [sseBody [modelChunk "c3" Nothing [("content", "hi")] Nothing Nothing, modelChunk "c3" (Just "") [("content", "!")] Nothing Nothing, modelChunk "c3" Nothing [] (Just "stop") (Just (usageValue 1 2))]]
            openRouterAuto
            hi
            id
        amResponseModel (capMessage captured) @?= Nothing
        amContent (capMessage captured) @?= [AText (TextContent "hi!" Nothing)]
    , testCase "把提供商的原始块（含 OpenRouter 元数据）交给观察者（#9784）" do
        let firstChunk = modelChunk "chatcmpl-1" (Just "anthropic/claude-sonnet-4.6") [("content", "hello")] Nothing Nothing
            finalChunk =
              A.object
                [ ("id", "chatcmpl-1")
                , ("model", "anthropic/claude-sonnet-4.6")
                , ("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object []), ("finish_reason", "stop")]])
                , ("usage", A.object [("prompt_tokens", A.Number 10), ("completion_tokens", A.Number 2), ("total_tokens", A.Number 12), ("cost", A.Number 0.0012), ("is_byok", A.Bool False)])
                , ("openrouter_metadata", A.object [("strategy", "direct"), ("region", "iad")])
                ]
        events <- newIORef []
        captured <- simple [sseBody [firstChunk, finalChunk]] openRouterAuto hi \o -> o {streamOnProviderStreamEvent = Just \event _ -> modifyIORef' events (++ [event])}
        amContent (capMessage captured) @?= [AText (TextContent "hello" Nothing)]
        readIORef events >>= (@?= [firstChunk, finalChunk])
    , testCase "非 BYOK 的 OpenRouter 用它报告的总额，不重复计上游成本（#9980）" do
        let model = withFields (\f -> f {mfProvider = "openrouter-work"}) openRouterAuto
            chunk =
              A.object
                [ ("id", "chatcmpl-cost")
                , ("model", "openrouter/auto")
                , ("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object [("content", "done")]), ("finish_reason", "stop")]])
                , ("usage", A.object [("prompt_tokens", A.Number 100), ("completion_tokens", A.Number 20), ("cost", A.Number 0.004), ("is_byok", A.Bool False), ("cost_details", A.object [("upstream_inference_cost", A.Number 0.003)])])
                ]
        captured <- simple [sseBody [chunk]] model hi id
        let cost = usageCost (amUsage (capMessage captured))
        (costInput cost, costOutput cost, costCacheRead cost, costCacheWrite cost) @?= (0, 0, 0, 0)
        costTotal cost @?= 0.004
        costTotalFromProvider cost @?= Just True
    , testCase "BYOK 的 OpenRouter 加上上游推理成本" do
        let chunk =
              A.object
                [ ("id", "chatcmpl-byok")
                , ("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object [("content", "done")]), ("finish_reason", "stop")]])
                , ("usage", A.object [("prompt_tokens", A.Number 100), ("completion_tokens", A.Number 20), ("cost", A.Number 0.0002), ("is_byok", A.Bool True), ("cost_details", A.object [("upstream_inference_cost", A.Number 0.003)])])
                ]
        captured <- simple [sseBody [chunk]] openRouterAuto hi id
        let cost = usageCost (amUsage (capMessage captured))
        assertBool (show (costTotal cost)) (abs (costTotal cost - 0.0032) < 1e-10)
        costTotalFromProvider cost @?= Just True
    , testCase "completion_tokens 已含推理词元，不重复计算" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let usage = A.object [("prompt_tokens", A.Number 10), ("completion_tokens", A.Number 33), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 0)]), ("completion_tokens_details", A.object [("reasoning_tokens", A.Number 21)])]
        captured <- simple [sseBody [A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop")]]), ("usage", usage)]]] model hi id
        let u = amUsage (capMessage captured)
        (usageInput u, usageOutput u, usageTotalTokens u, usageReasoning u) @?= (10, 33, 43, Just 21)
    , testCase "保留 prompt_tokens_details 里的缓存读写数" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let usage = A.object [("prompt_tokens", A.Number 100), ("completion_tokens", A.Number 5), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 50), ("cache_write_tokens", A.Number 30)]), ("completion_tokens_details", A.object [("reasoning_tokens", A.Number 0)])]
        captured <- simple [sseBody [chunkWith [("content", "OK")] Nothing, A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop")]]), ("usage", usage)]]] model hi id
        let u = amUsage (capMessage captured)
        (usageInput u, usageCacheRead u, usageCacheWrite u, usageTotalTokens u) @?= (20, 50, 30, 105)
        fallback <- simple [sseBody [chunkWith [("content", "OK")] Nothing, A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop"), ("usage", usage)]])]]] model hi id
        let v = amUsage (capMessage fallback)
        (usageInput v, usageCacheRead v, usageCacheWrite v, usageTotalTokens v) @?= (20, 50, 30, 105)
    , testCase "completion_tokens_details 没有推理词元时读顶层 reasoning_tokens（#12019）" do
        model <- catalogModel "github-copilot" "gemini-4-argon"
        let usage = A.object [("prompt_tokens", A.Number 10), ("completion_tokens", A.Number 40), ("prompt_tokens_details", A.object [("cached_tokens", A.Number 0)]), ("reasoning_tokens", A.Number 30)]
        captured <- simple [sseBody [chunkWith [("content", "OK")] Nothing, A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop")]]), ("usage", usage)]]] model hi id
        usageReasoning (amUsage (capMessage captured)) @?= Just 30
        usageOutput (amUsage (capMessage captured)) @?= 40
    , testCase "DeepSeek 与 Kimi 的缓存命中字段" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let deepseek = A.object [("prompt_tokens", A.Number 100), ("completion_tokens", A.Number 5), ("prompt_cache_hit_tokens", A.Number 40)]
            kimi = A.object [("prompt_tokens", A.Number 100), ("completion_tokens", A.Number 5), ("cached_tokens", A.Number 60)]
        forM_ [(deepseek, 40), (kimi, 60)] \(usage, expected) -> do
          captured <- simple [sseBody [A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object [("content", "OK")]), ("finish_reason", "stop")]]), ("usage", usage)]]] model hi id
          usageCacheRead (amUsage (capMessage captured)) @?= expected
          usageInput (amUsage (capMessage captured)) @?= 100 - expected
    ]

-- 带 native_finish_reason 的块。
nativeChunk :: [(A.Key, A.Value)] -> Maybe Text -> Maybe Text -> A.Value
nativeChunk delta finish native =
  A.object
    [ ("id", "gen-1")
    , ( "choices"
      , A.toJSON
          [ A.object
              ( [("index", A.Number 0), ("delta", A.object delta), ("finish_reason", maybe A.Null A.String finish)]
                  ++ [("native_finish_reason", A.String n) | Just n <- [native]]
              )
          ]
      )
    ]

openAIModel :: Model 'OpenAICompletions
openAIModel = withFields (\f -> f {mfMaxTokens = 4096}) (customModel "openai" "test-model" "https://api.openai.com/v1")

openRouterGemini :: Model 'OpenAICompletions
openRouterGemini = withFields (\f -> f {mfId = "google/gemini-4-neon", mfProvider = "openrouter", mfBaseUrl = "https://openrouter.ai/api/v1"}) openAIModel

hello :: TranscriptContext
hello = contextOf Nothing [user "hello"] []

stopReasonTests :: TestTree
stopReasonTests =
  testGroup
    "停止原因"
    [ testCase "成功结束时保留原始的 finish_reason" do
        captured <- direct [sseBody [nativeChunk [] (Just "stop") Nothing]] openAIModel hello id
        let message = capMessage captured
        amStopReason message @?= StopStop
        amRawStopReason message @?= Just "stop"
        amErrorMessage message @?= Nothing
    , testCase "content_filter 是不可重试的错误" do
        captured <- direct [sseBody [nativeChunk [] (Just "content_filter") Nothing]] openAIModel hello id
        let message = capMessage captured
        amStopReason message @?= StopError
        amRawStopReason message @?= Just "content_filter"
        amErrorMessage message @?= Just "Provider finish_reason: content_filter"
        isRetryableAssistantError message @?= False
    , testCase "finish_reason 为 error 的流可以重试（#12206）" do
        captured <- direct [sseBody [nativeChunk [] (Just "error") Nothing]] openAIModel hello id
        let message = capMessage captured
        amStopReason message @?= StopError
        amErrorMessage message @?= Just "Provider finish_reason: error"
        isRetryableAssistantError message @?= True
    , testCase "非标准的 finish_reason 变成错误" do
        model <- catalogModel "zai" "glm-5.2"
        captured <- simple [sseBody [chunkWith [("content", "partial")] Nothing, chunkWith [] (Just "network_error")]] model hi id
        amStopReason (capMessage captured) @?= StopError
        amErrorMessage (capMessage captured) @?= Just "Provider finish_reason: network_error"
    , testCase "OpenRouter：成功的 finish_reason 后面的 native 原因只记录，有文字的一轮不变（#12407）" do
        captured <- direct [sseBody [nativeChunk [("content", "Done.")] Nothing Nothing, nativeChunk [] (Just "stop") (Just "MALFORMED_RESPONSE")]] openRouterGemini hello id
        let message = capMessage captured
        amStopReason message @?= StopStop
        amRawStopReason message @?= Just "stop.MALFORMED_RESPONSE"
        amErrorMessage message @?= Nothing
    , testCase "OpenRouter：只有推理的 MALFORMED_RESPONSE 变成可重试的错误" do
        captured <- direct [sseBody [nativeChunk [("reasoning", "Let me think.")] Nothing Nothing, nativeChunk [] (Just "stop") (Just "MALFORMED_RESPONSE")]] openRouterGemini hello id
        let message = capMessage captured
        amStopReason message @?= StopError
        amRawStopReason message @?= Just "stop.MALFORMED_RESPONSE"
        amErrorMessage message @?= Just "OpenRouter returned an empty response (native_finish_reason: MALFORMED_RESPONSE)"
        isRetryableAssistantError message @?= True
    , testCase "OpenRouter：malformed_response 不区分大小写，只有空白的文字不算输出" do
        captured <- direct [sseBody [nativeChunk [("content", "  ")] Nothing Nothing, nativeChunk [] (Just "stop") (Just "malformed_response")]] openRouterGemini hello id
        amStopReason (capMessage captured) @?= StopError
        isRetryableAssistantError (capMessage captured) @?= True
    , testCase "OpenRouter：其他 native 原因的空 stop 保持 stop" do
        forM_ ["end_turn", "OTHER", "SAFETY"] \native -> do
          captured <- direct [sseBody [nativeChunk [] (Just "stop") (Just native)]] openRouterGemini hello id
          amStopReason (capMessage captured) @?= StopStop
          amRawStopReason (capMessage captured) @?= Just ("stop." <> native)
          amErrorMessage (capMessage captured) @?= Nothing
    , testCase "OpenRouter：记录工具调用的 native 原因" do
        let call = A.toJSON [A.object [("index", A.Number 0), ("id", "call_1"), ("function", A.object [("name", "read"), ("arguments", "{}")])]]
        captured <- direct [sseBody [nativeChunk [("tool_calls", call)] Nothing Nothing, nativeChunk [] (Just "tool_calls") (Just "STOP")]] openRouterGemini hello id
        amStopReason (capMessage captured) @?= StopToolUse
        amRawStopReason (capMessage captured) @?= Just "tool_calls.STOP"
    , testCase "OpenRouter：错误消息附上 native 原因，仍可重试" do
        captured <- direct [sseBody [nativeChunk [] (Just "error") (Just "MALFORMED_FUNCTION_CALL")]] openRouterGemini hello id
        let message = capMessage captured
        amRawStopReason message @?= Just "error.MALFORMED_FUNCTION_CALL"
        amErrorMessage message @?= Just "Provider finish_reason: error (native_finish_reason: MALFORMED_FUNCTION_CALL)"
        isRetryableAssistantError message @?= True
    , testCase "OpenRouter：后面只重复 finish_reason 的块保留 native 原因" do
        captured <- direct [sseBody [nativeChunk [] (Just "error") (Just "MALFORMED_FUNCTION_CALL"), nativeChunk [] (Just "error") Nothing]] openRouterGemini hello id
        amRawStopReason (capMessage captured) @?= Just "error.MALFORMED_FUNCTION_CALL"
        amErrorMessage (capMessage captured) @?= Just "Provider finish_reason: error (native_finish_reason: MALFORMED_FUNCTION_CALL)"
    , testCase "OpenRouter：与 finish_reason 相同的 native 原因不重复" do
        captured <- direct [sseBody [nativeChunk [] (Just "stop") (Just "stop")]] openRouterGemini hello id
        amRawStopReason (capMessage captured) @?= Just "stop"
    , testCase "非 OpenRouter 的提供商忽略 native_finish_reason" do
        captured <- direct [sseBody [nativeChunk [] (Just "stop") (Just "MALFORMED_RESPONSE")]] openAIModel hello id
        amRawStopReason (capMessage captured) @?= Just "stop"
    , testCase "忽略 null 块" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <-
          simple
            [rawSse ["null"], sseBody [chunkWith [("content", "OK")] Nothing, A.object [("id", "chatcmpl-test"), ("choices", A.toJSON [A.object [("delta", A.object []), ("finish_reason", "stop")]]), ("usage", usageValue 3 1)]]]
            model
            hi
            id
        let message = capMessage captured
        amStopReason message @?= StopStop
        amErrorMessage message @?= Nothing
        amResponseId message @?= Just "chatcmpl-test"
        usageTotalTokens (amUsage message) @?= 4
        amContent message @?= [AText (TextContent "OK" Nothing)]
    , testCase "只有 null finish_reason 的流以错误结束" do
        model <- asCompletions "openai" "gpt-4o-mini"
        captured <- simple [sseBody [chunkWith [("content", "partial answer")] Nothing, chunkWith [("content", "partial answer")] Nothing]] model hi id
        amStopReason (capMessage captured) @?= StopError
        amErrorMessage (capMessage captured) @?= Just "Stream ended without finish_reason"
    , testCase "compat 关闭 finish_reason 时接受没有它的流" do
        model <- withCompat (compatWith \c -> c {ocSupportsFinishReason = Just False}) <$> asCompletions "openai" "gpt-4o-mini"
        captured <- simple [sseBody [chunkWith [("content", "complete answer")] Nothing]] model hi id
        amStopReason (capMessage captured) @?= StopStop
        amErrorMessage (capMessage captured) @?= Nothing
        amContent (capMessage captured) @?= [AText (TextContent "complete answer" Nothing)]
    , testCase "事件顺序：start、各块的增量与结束、done" do
        model <- asCompletions "openai" "gpt-4o-mini"
        (fetch, _) <- fakeFetch 200 [] [sseBody [chunkWith [("content", "a")] Nothing, chunkWith [("content", "b")] (Just "stop")]]
        open <- streamOpenAICompletions model hi (directOptions fetch) >>= expectStarted
        (blocks, outcome) <- readAll open
        blockKinds blocks @?= ["text_start", "text_delta", "text_delta", "text_end"]
        case outcome of
          StreamDone DoneStop message -> amContent message @?= [AText (TextContent "ab" Nothing)]
          _ -> assertFailure "期望正常结束"
    ]

-- 原文的流式块，保留 delta 的成员顺序。
rawChunk :: Text -> Text -> Maybe Text -> Text
rawChunk modelId delta finish =
  "{\"id\":\"chatcmpl-test\",\"model\":\"" <> modelId <> "\",\"choices\":[{\"index\":0,\"delta\":" <> delta <> ",\"finish_reason\":" <> maybe "null" (\f -> "\"" <> f <> "\"") finish <> "}]}"

rawToolCall :: Text -> Int -> Text -> Text
rawToolCall modelId index callId =
  rawChunk modelId ("{\"tool_calls\":[{\"index\":" <> T.pack (show index) <> ",\"id\":\"" <> callId <> "\",\"type\":\"function\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"README.md\\\"}\"}}]}") Nothing

geminiOnOpenRouter :: Model 'OpenAICompletions
geminiOnOpenRouter = withFields (\f -> f {mfReasoning = True, mfContextWindow = 100000}) (customModel "openrouter" "google/gemini-test" "https://openrouter.ai/api/v1")

-- 运行一轮，再把它的结果回放一轮，返回两轮的结果。
replayRound :: Model 'OpenAICompletions -> [Text] -> (AssistantMessage -> AssistantMessage) -> IO (AssistantMessage, A.Value)
replayRound model firstChunks prepare = do
  first <- direct [rawSse firstChunks] model (contextOf Nothing [] [readTool]) id
  second <- direct [rawSse [rawChunk (modelIdOf model) "{\"content\":\"ok\"}" (Just "stop")]] model (contextOf Nothing [MAssistant (prepare (capMessage first))] [readTool]) id
  pure (capMessage first, capBody second)

thinkingOf :: AssistantMessage -> Maybe ThinkingContent
thinkingOf message = case [block | AThinking block <- amContent message] of
  block : _ -> Just block
  [] -> Nothing

-- 解析 JSON 原文，供与请求体比较。
jsonOf :: Text -> A.Value
jsonOf text = fromMaybe A.Null (A.decodeStrict (TE.encodeUtf8 text))

reasoningDetailsTests :: TestTree
reasoningDetailsTests =
  testGroup
    "reasoning_details"
    [ testCase "reasoning_details 存进思考签名并原样回放" do
        let detail = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted-signature\"}"
            m = "google/gemini-test"
        (message, body) <- replayRound geminiOnOpenRouter [rawChunk m ("{\"reasoning_details\":[" <> detail <> "]}") Nothing, rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")] id
        thinkingOf message @?= Just (ThinkingContent "" (Just ("[" <> detail <> "]")) False)
        [call | AToolCall call <- amContent message] @?= [ToolCall "call_1" "read" (KeyMap.fromList [("path", "README.md")]) Nothing Nothing Nothing]
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf ("[" <> detail <> "]"))
    , testCase "旧会话存在工具调用签名里的加密细节也能回放" do
        let detail = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted-signature\"}"
            m = "google/gemini-test"
            legacy message =
              message
                { amContent =
                    [ case block of
                        AToolCall call -> AToolCall call {tcThoughtSignature = Just detail}
                        other -> other
                    | block <- amContent message
                    , case block of AThinking _ -> False; _ -> True
                    ]
                }
        (_, body) <- replayRound geminiOnOpenRouter [rawChunk m ("{\"reasoning_details\":[" <> detail <> "]}") Nothing, rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")] legacy
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf ("[" <> detail <> "]"))
    , testCase "带签名的文本与摘要细节保持原来的次序" do
        let m = "google/gemini-test"
            signedText = "{\"type\":\"reasoning.text\",\"text\":\"I should call the read tool.\",\"signature\":\"sha256:signed-text\",\"id\":\"reasoning-text-1\",\"format\":\"anthropic-claude-v1\",\"index\":0}"
            encrypted = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted-signature\"}"
            summary = "{\"type\":\"reasoning.summary\",\"summary\":\"Decided to inspect the requested file.\",\"id\":\"reasoning-summary-1\",\"format\":\"anthropic-claude-v1\",\"index\":1}"
            expected = "[" <> signedText <> "," <> encrypted <> "," <> summary <> "]"
        (message, body) <-
          replayRound
            geminiOnOpenRouter
            [ rawChunk m ("{\"reasoning\":\"I should call the read tool.\",\"reasoning_details\":[" <> signedText <> "]}") Nothing
            , rawChunk m ("{\"reasoning_details\":[" <> encrypted <> "," <> summary <> "]}") Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        thinkingOf message @?= Just (ThinkingContent "I should call the read tool." (Just expected) False)
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf expected)
        (firstAssistant body >>= field "reasoning") @?= Nothing
    , testCase "相邻的文本与摘要增量在回放前合并" do
        let m = "google/gemini-test"
            encrypted = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted-signature\"}"
            laterSummary = "{\"type\":\"reasoning.summary\",\"summary\":\"After encrypted block.\",\"format\":\"openai-responses-v1\",\"index\":0}"
            expected =
              "[{\"type\":\"reasoning.text\",\"text\":\"The user wants the time.\",\"index\":0,\"signature\":\"sha256:text-signature\",\"format\":\"openai-responses-v1\"},"
                <> "{\"type\":\"reasoning.summary\",\"summary\":\"Looked up time.\",\"index\":0,\"format\":\"openai-responses-v1\"},"
                <> encrypted
                <> ","
                <> laterSummary
                <> "]"
            deltas =
              [ "{\"type\":\"reasoning.text\",\"text\":\"The\",\"index\":0}"
              , "{\"type\":\"reasoning.text\",\"text\":\" user wants the time.\",\"signature\":\"sha256:text-signature\",\"format\":\"openai-responses-v1\",\"index\":0}"
              , "{\"type\":\"reasoning.summary\",\"summary\":\"Looked\",\"index\":0}"
              , "{\"type\":\"reasoning.summary\",\"summary\":\" up time.\",\"format\":\"openai-responses-v1\",\"index\":0}"
              , encrypted
              , laterSummary
              ]
        (message, body) <-
          replayRound
            geminiOnOpenRouter
            ([rawChunk m ("{\"reasoning_details\":[" <> d <> "]}") Nothing | d <- deltas] ++ [rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")])
            id
        thinkingOf message @?= Just (ThinkingContent "" (Just expected) False)
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf expected)
    , testCase "保留没有文本的 reasoning.text 增量带来的签名（#9534）" do
        let m = "google/gemini-test"
            expected = "[{\"type\":\"reasoning.text\",\"text\":\"I should call the read tool.\",\"index\":0,\"signature\":\"sha256:late-signature\",\"format\":\"anthropic-claude-v1\"}]"
        (message, body) <-
          replayRound
            geminiOnOpenRouter
            [ rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"text\":\"I should call the read tool.\",\"index\":0}]}" Nothing
            , rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"signature\":\"sha256:late-signature\",\"format\":\"anthropic-claude-v1\",\"index\":0}]}" Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        thinkingOf message @?= Just (ThinkingContent "" (Just expected) False)
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf expected)
    , testCase "text 为 null 的单独签名增量补成空文本（#9534）" do
        let m = "google/gemini-test"
        (_, body) <-
          replayRound
            geminiOnOpenRouter
            [ rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"text\":null,\"signature\":\"sha256:standalone-signature\",\"format\":\"anthropic-claude-v1\",\"index\":0}]}" Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        (firstAssistant body >>= field "reasoning_details")
          @?= Just (jsonOf "[{\"type\":\"reasoning.text\",\"text\":\"\",\"signature\":\"sha256:standalone-signature\",\"format\":\"anthropic-claude-v1\",\"index\":0}]")
    , testCase "index 不同的 reasoning.text 分开保存，两个签名都留下（#12615）" do
        let m = "google/gemini-test"
        (_, body) <-
          replayRound
            geminiOnOpenRouter
            [ rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"index\":0,\"text\":\"\",\"signature\":\"S0\",\"format\":\"anthropic-claude-v1\"}]}" Nothing
            , rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"index\":1,\"text\":\"Checking the calendar.\",\"format\":\"anthropic-claude-v1\"}]}" Nothing
            , rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.text\",\"index\":1,\"signature\":\"S1\",\"format\":\"anthropic-claude-v1\"}]}" Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        (firstAssistant body >>= field "reasoning_details")
          @?= Just
            ( jsonOf
                "[{\"type\":\"reasoning.text\",\"index\":0,\"text\":\"\",\"signature\":\"S0\",\"format\":\"anthropic-claude-v1\"},{\"type\":\"reasoning.text\",\"index\":1,\"text\":\"Checking the calendar.\",\"signature\":\"S1\",\"format\":\"anthropic-claude-v1\"}]"
            )
    , testCase "同一增量里的 reasoning_content 与 content：思考在文本之前（#10926）" do
        let m = "google/gemini-test"
        captured <- direct [rawSse [rawChunk m "{\"role\":\"assistant\",\"reasoning_content\":\"thinking\",\"content\":\"answer\"}" (Just "stop")]] geminiOnOpenRouter (contextOf Nothing [] [readTool]) id
        amContent (capMessage captured) @?= [thinking "thinking" (Just "reasoning_content"), AText (TextContent "answer" Nothing)]
    , testCase "同一增量里的 reasoning_details 与 content：思考在文本之前" do
        let m = "google/gemini-test"
        captured <- direct [rawSse [rawChunk m "{\"reasoning_details\":[{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"x\"}],\"content\":\"answer\"}" (Just "stop")]] geminiOnOpenRouter (contextOf Nothing [] [readTool]) id
        map contentBlockType (amContent (capMessage captured)) @?= ["thinking", "text"]
    ]

copilotGemini :: Model 'OpenAICompletions
copilotGemini = withFields (\f -> f {mfReasoning = True, mfContextWindow = 100000}) (customModel "github-copilot" "gemini-test" "https://api.individual.githubcopilot.com")

reasoningOpaqueTests :: TestTree
reasoningOpaqueTests =
  testGroup
    "reasoning_opaque（#12418）"
    [ testCase "reasoning_opaque 与它之前流出的 reasoning_text 一起回放" do
        let m = "gemini-test"
        (message, body) <-
          replayRound
            copilotGemini
            [ rawChunk m "{\"role\":\"assistant\",\"reasoning_text\":\"Read the readme\"}" Nothing
            , rawChunk m "{\"reasoning_text\":\" first.\"}" Nothing
            , rawChunk m "{\"role\":\"assistant\",\"reasoning_opaque\":\"opaque-1\"}" Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        case amContent message of
          first : _ -> first @?= thinking "Read the readme first." (Just "{\"field\":\"reasoning_text\",\"reasoning_opaque\":\"opaque-1\"}")
          [] -> assertFailure "没有内容"
        let assistant = firstAssistant body
        (assistant >>= field "content") @?= Just A.Null
        (assistant >>= field "reasoning_text") @?= Just "Read the readme first."
        (assistant >>= field "reasoning_opaque") @?= Just "opaque-1"
    , testCase "回放最新的 reasoning_opaque 与拼接的推理文本" do
        let m = "gemini-test"
        (_, body) <-
          replayRound
            copilotGemini
            [ rawChunk m "{\"reasoning_text\":\"Read the readme.\"}" Nothing
            , rawChunk m "{\"reasoning_opaque\":\"opaque-first\"}" Nothing
            , rawToolCall m 0 "call_1"
            , rawChunk m "{\"reasoning_text\":\" Then the manifest.\"}" Nothing
            , rawChunk m "{\"reasoning_opaque\":\"opaque-second\"}" Nothing
            , rawToolCall m 1 "call_2"
            , rawChunk m "{}" (Just "tool_calls")
            ]
            id
        (firstAssistant body >>= field "reasoning_text") @?= Just "Read the readme. Then the manifest."
        (firstAssistant body >>= field "reasoning_opaque") @?= Just "opaque-second"
    , testCase "没有推理文本的 reasoning_opaque 也回放" do
        let m = "gemini-test"
        (message, body) <-
          replayRound copilotGemini [rawChunk m "{\"content\":\"Checking.\",\"reasoning_opaque\":\"opaque-only\"}" Nothing, rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")] id
        map contentBlockType (amContent message) @?= ["thinking", "text", "toolCall"]
        (firstAssistant body >>= field "content") @?= Just "Checking."
        (firstAssistant body >>= field "reasoning_opaque") @?= Just "opaque-only"
        (firstAssistant body >>= field "reasoning_text") @?= Nothing
    , testCase "同一块里的 reasoning_text 与 reasoning_opaque" do
        let m = "gemini-test"
        (_, body) <- replayRound copilotGemini [rawChunk m "{\"reasoning_text\":\"Plan.\",\"reasoning_opaque\":\"opaque-1\"}" Nothing, rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")] id
        (firstAssistant body >>= field "reasoning_text") @?= Just "Plan."
        (firstAssistant body >>= field "reasoning_opaque") @?= Just "opaque-1"
    , testCase "同时有 reasoning_details 时回放细节而不是不透明值" do
        let m = "gemini-test"
            detail = "{\"type\":\"reasoning.encrypted\",\"id\":\"call_1\",\"data\":\"encrypted\"}"
        (_, body) <-
          replayRound
            copilotGemini
            [rawChunk m ("{\"reasoning_text\":\"Plan.\",\"reasoning_details\":[" <> detail <> "]}") Nothing, rawChunk m "{\"reasoning_opaque\":\"opaque-1\"}" Nothing, rawToolCall m 0 "call_1", rawChunk m "{}" (Just "tool_calls")]
            id
        (firstAssistant body >>= field "reasoning_details") @?= Just (jsonOf ("[" <> detail <> "]"))
        (firstAssistant body >>= field "reasoning_opaque") @?= Nothing
        (firstAssistant body >>= field "reasoning_text") @?= Nothing
    , testCase "流失败时思考块也保留 reasoning_opaque" do
        let m = "gemini-test"
        captured <- direct [rawSse [rawChunk m "{\"reasoning_text\":\"Plan.\"}" Nothing, rawChunk m "{\"reasoning_opaque\":\"opaque-1\"}" Nothing]] copilotGemini (contextOf Nothing [] [readTool]) id
        let message = capMessage captured
        amStopReason message @?= StopError
        assertBool "错误消息" ("Stream ended without finish_reason" `T.isInfixOf` fromMaybe "" (amErrorMessage message))
        take 1 (amContent message) @?= [thinking "Plan." (Just "{\"field\":\"reasoning_text\",\"reasoning_opaque\":\"opaque-1\"}")]
    , testCase "不向另一个模型回放 reasoning_opaque" do
        let m = "gemini-test"
        (_, body) <-
          replayRound
            copilotGemini
            [rawChunk m "{\"reasoning_text\":\"Plan.\"}" Nothing, rawChunk m "{\"reasoning_opaque\":\"opaque-1\"}" Nothing, rawChunk m "{\"content\":\"Done.\"}" (Just "stop")]
            (\message -> message {amModel = "other-model"})
        (firstAssistant body >>= field "content") @?= Just "Done."
        (firstAssistant body >>= field "reasoning_opaque") @?= Nothing
        (firstAssistant body >>= field "reasoning_text") @?= Nothing
    ]

imageBlock :: UserContentBlock
imageBlock = UImage (ImageContent "ZmFrZQ==" "image/png")

-- 一次工具调用及其结果之后用户继续。
toolRoundContext :: Model 'OpenAICompletions -> TranscriptContext
toolRoundContext model =
  contextOf
    Nothing
    [ user "Run the command"
    , MAssistant (assistantOf (modelProviderOf model) (modelIdOf model) [toolCall "tool-1" "bash" [("command", "true")]] StopToolUse)
    , toolResult "tool-1" "bash" [textBlock "ok"]
    , user "Thanks"
    ]
    []

visionModel :: IO (Model 'OpenAICompletions)
visionModel = withFields (\f -> f {mfInput = [TextModality, ImageModality]}) <$> asCompletions "openai" "gpt-4o-mini"

reproModel :: Model 'OpenAICompletions
reproModel =
  withCompat (compatWith \c -> c {ocRequiresThinkingAsText = Just True}) $
    withFields (\f -> f {mfReasoning = True, mfBaseUrl = "http://127.0.0.1:1"}) (customModel "repro-provider" "repro-model" "http://127.0.0.1:1")

reproContext :: [AssistantContent] -> TranscriptContext
reproContext content =
  contextOf Nothing [MUser (UserMessage (UserText "hello") 1), MAssistant (assistantOf "repro-provider" "repro-model" content StopStop), MUser (UserMessage (UserText "continue") 3)] []

conversionTests :: TestTree
conversionTests =
  testGroup
    "消息转换"
    [ testCase "Workers AI 的模型按目录要求发送非 null 的助手内容（#12194）" do
        forM_
          [ ("@cf/ibm-granite/granite-4.0-h-micro", A.String "")
          , ("@cf/meta/llama-3.3-70b-instruct-fp8-fast", A.String "")
          , ("@cf/openai/gpt-oss-120b", A.String "")
          , ("@cf/openai/gpt-oss-20b", A.String "")
          , ("@cf/zai-org/glm-5.3", A.Null)
          ]
          \(modelId, content) -> do
            model <- catalogModel "cloudflare-workers-ai" modelId
            body <- payloadOf model (toolRoundContext model) id
            let messages = messagesOf body
            rolesOf messages @?= [Just "user", Just "assistant", Just "tool", Just "user"]
            case messages of
              [_, assistant, _, _] -> do
                field "content" assistant @?= Just content
                (map (field "id") (listOf (field "tool_calls" assistant))) @?= [Just "tool-1"]
              _ -> assertFailure "消息数不对"
    , testCase "只有工具调用的助手消息默认发送 null 内容" do
        model <- visionModel
        messages <- convert model (toolRoundContext model) baseCompat
        [field "content" m | m <- messages, field "role" m == Just "assistant"] @?= [Just A.Null]
    , testCase "requiresNonNullAssistantContent 发送空串，不插入衔接消息" do
        model <- visionModel
        messages <- convert model (toolRoundContext model) baseCompat {rcRequiresNonNullAssistantContent = True}
        rolesOf messages @?= [Just "user", Just "assistant", Just "tool", Just "user"]
        [field "content" m | m <- messages, field "role" m == Just "assistant"] @?= [Just ""]
    , testCase "requiresAssistantAfterToolResult 仍然插入衔接的助手消息" do
        model <- visionModel
        messages <- convert model (toolRoundContext model) baseCompat {rcRequiresAssistantAfterToolResult = True}
        rolesOf messages @?= [Just "user", Just "assistant", Just "tool", Just "assistant", Just "user"]
        [field "content" m | m <- messages, field "role" m == Just "assistant"] @?= [Just "", Just "I have processed the tool results."]
    , testCase "requiresToolResultName 给工具结果加 name" do
        model <- visionModel
        messages <- convert model (toolRoundContext model) baseCompat {rcRequiresToolResultName = True}
        [field "name" m | m <- messages, field "role" m == Just "tool"] @?= [Just "bash"]
    , testCase "思考作为文本：思考加文本的回放是文本块数组" do
        let compat = (resolveCompat reproModel) {rcCacheControlFormat = Nothing}
        messages <- convert reproModel (reproContext [thinking "internal reasoning" Nothing, AText (TextContent "visible answer" Nothing)]) compat
        take 1 (drop 1 messages)
          @?= [A.object [("role", "assistant"), ("content", A.toJSON [A.object [("type", "text"), ("text", "internal reasoning")], A.object [("type", "text"), ("text", "visible answer")]])]]
    , testCase "思考作为文本：只有思考的回放" do
        messages <- convert reproModel (reproContext [thinking "internal reasoning" Nothing]) (resolveCompat reproModel)
        take 1 (drop 1 messages) @?= [A.object [("role", "assistant"), ("content", A.toJSON [A.object [("type", "text"), ("text", "internal reasoning")]])]]
    , testCase "思考作为文本的回放能发到端点" do
        captured <- direct [sseBody [chunkWith [("role", "assistant"), ("content", "ok")] Nothing, A.object [("id", "x"), ("choices", A.toJSON [A.object [("index", A.Number 0), ("delta", A.object []), ("finish_reason", "stop")]]), ("usage", A.object [("prompt_tokens", A.Number 1), ("completion_tokens", A.Number 1)])]] <> "data: [DONE]\n\n"] reproModel (reproContext [thinking "internal reasoning" Nothing, AText (TextContent "visible answer" Nothing)]) id
        recordedUrl <$> capRequests captured @?= ["http://127.0.0.1:1/chat/completions"]
        take 1 (drop 1 (messagesOf (capBody captured)))
          @?= [A.object [("role", "assistant"), ("content", A.toJSON [A.object [("type", "text"), ("text", "internal reasoning")], A.object [("type", "text"), ("text", "visible answer")]])]]
        amStopReason (capMessage captured) @?= StopStop
    , testCase "带图片的用户消息省略空的文本块（#9797）" do
        model <- visionModel
        messages <- convert model (contextOf Nothing [MUser (UserMessage (UserBlocks [textBlock "", imageBlock]) 0)] []) baseCompat
        messages @?= [A.object [("role", "user"), ("content", A.toJSON [A.object [("type", "image_url"), ("image_url", A.object [("url", "data:image/png;base64,ZmFrZQ==")])]])]]
    , testCase "连续工具结果的图片放到它们之后的一条用户消息里" do
        model <- visionModel
        let resultWithImage callId = toolResult callId "read" [textBlock "Read image file [image/png]", imageBlock]
            context =
              contextOf
                Nothing
                [ user "Read the images"
                , MAssistant (assistantOf "openai" "gpt-4o-mini" [toolCall "tool-1" "read" [("path", "img-1.png")], toolCall "tool-2" "read" [("path", "img-2.png")]] StopToolUse)
                , resultWithImage "tool-1"
                , resultWithImage "tool-2"
                ]
                []
        messages <- convert model context baseCompat
        rolesOf messages @?= [Just "user", Just "assistant", Just "tool", Just "tool", Just "user"]
        case reverse messages of
          lastMessage : _ -> length [p | p <- listOf (field "content" lastMessage), field "type" p == Just "image_url"] @?= 2
          [] -> assertFailure "没有消息"
    , testCase "空白的工具结果用 (no tool output) 占位（#8720）" do
        model <- visionModel
        forM_ ["", "\r\n", " \n\t"] \text -> do
          let context =
                contextOf
                  Nothing
                  [user "Run the command", MAssistant (assistantOf "openai" "gpt-4o-mini" [toolCall "tool-1" "bash" [("command", "true")]] StopToolUse), toolResult "tool-1" "bash" [textBlock text]]
                  []
          messages <- convert model context baseCompat
          [field "content" m | m <- messages, field "role" m == Just "tool"] @?= [Just "(no tool output)"]
    , testCase "来自 Responses 的工具调用 id 归一化成 Chat Completions 接受的形式" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let longItem = T.replicate 60 "a+/="
            context =
              contextOf
                Nothing
                [ user "go"
                , MAssistant (assistantOf "openai-codex" "gpt-5" [toolCall ("call_1|" <> longItem) "bash" []] StopToolUse)
                , toolResult ("call_1|" <> longItem) "bash" [textBlock "ok"]
                ]
                []
        messages <- convert model context baseCompat
        let ids = [field "tool_call_id" m | m <- messages, field "role" m == Just "tool"]
        case ids of
          [Just (A.String toolCallId)] -> do
            assertBool (T.unpack toolCallId) (T.length toolCallId <= 40)
            assertBool (T.unpack toolCallId) ("call_1_" `T.isPrefixOf` toolCallId)
          other -> assertFailure (show other)
    ]

cacheQwen :: Model 'OpenAICompletions
cacheQwen =
  withCompat (compatWith \c -> c {ocCacheControlFormat = Just CacheControlAnthropic}) $
    withFields (\f -> f {mfReasoning = True, mfMaxTokens = 32000}) (customModel "openrouter" "custom-qwen" "https://example.com/v1")

cacheContext :: [Message] -> TranscriptContext
cacheContext messages = contextOf (Just "System prompt") messages [readTool]

ephemeral :: Maybe A.Value
ephemeral = Just (A.object [("type", "ephemeral")])

expectAnthropicMarkers :: A.Value -> Assertion
expectAnthropicMarkers body = do
  let messages = messagesOf body
      instruction = find (\m -> field "role" m `elem` [Just "system", Just "developer"]) messages
  (map (field "cache_control") . take 1 . listOf . field "content" <$> instruction) @?= Just [ephemeral]
  map (field "cache_control") (listOf (field "tools" body)) @?= [ephemeral]
  case reverse messages of
    lastMessage : _ -> do
      field "role" lastMessage @?= Just "user"
      map (field "cache_control") (take 1 (listOf (field "content" lastMessage))) @?= [ephemeral]
    [] -> assertFailure "没有消息"

cacheControlTests :: TestTree
cacheControlTests =
  testGroup
    "cacheControlFormat"
    [ testCase "compat 选了 anthropic 时打上缓存标记" do
        body <- payloadOf cacheQwen (cacheContext [user "Hello"]) id
        expectAnthropicMarkers body
    , testCase "OpenRouter 的 Anthropic 批处理别名保留缓存标记" do
        model <- catalogModel "openrouter" "anthropic/claude-fable-5.1:batch"
        body <- payloadOf model (cacheContext [user "Hello"]) id
        expectAnthropicMarkers body
    , testCase "对话的缓存标记移到工具结果上" do
        model <- catalogModel "openrouter" "anthropic/claude-fable-5.1:batch"
        body <-
          payloadOf
            model
            (cacheContext [user "Read the file", MAssistant (assistantOf "openrouter" (modelIdOf model) [toolCall "call_1" "read" [("path", "README.md")]] StopToolUse), toolResult "call_1" "read" [textBlock "file contents"]])
            id
        let messages = messagesOf body
        (find ((== Just "user") . field "role") messages >>= field "content") @?= Just "Read the file"
        case reverse messages of
          lastMessage : _ -> do
            field "role" lastMessage @?= Just "tool"
            map (field "cache_control") (take 1 (listOf (field "content" lastMessage))) @?= [ephemeral]
          [] -> assertFailure "没有消息"
    , testCase "长保留且支持时带 1h 的 ttl" do
        body <- payloadOf cacheQwen (cacheContext [user "Hello"]) \o -> o {streamCacheRetention = Just CacheLong}
        map (field "cache_control") (listOf (field "tools" body)) @?= [Just (A.object [("type", "ephemeral"), ("ttl", "1h")])]
    , testCase "cacheRetention 为 none 时不打标记" do
        body <- payloadOf cacheQwen (cacheContext [user "Hello"]) \o -> o {streamCacheRetention = Just CacheNone}
        let messages = messagesOf body
        (find (\m -> field "role" m `elem` [Just "system", Just "developer"]) messages >>= field "content") @?= Just "System prompt"
        map (field "cache_control") (listOf (field "tools" body)) @?= [Nothing]
        (case reverse messages of lastMessage : _ -> field "content" lastMessage; [] -> Nothing) @?= Just "Hello"
    ]

-- 上游 prompt-cache 测试里的模型：去掉 compat 的 gpt-4o-mini。
cacheModel :: (ModelFields -> ModelFields) -> Maybe OpenAICompletionsCompat -> IO (Model 'OpenAICompletions)
cacheModel adjust compat = setModelCompat compat . withFields adjust <$> asCompletions "openai" "gpt-4o-mini"

proxy :: ModelFields -> ModelFields
proxy f = f {mfBaseUrl = "https://proxy.example.com/v1"}

cacheRequest :: Model 'OpenAICompletions -> Maybe CacheRetention -> Maybe Text -> IO Captured
cacheRequest model retention sessionId =
  direct defaultBody model (contextOf (Just "sys") [user "hi"] []) \o -> o {streamCacheRetention = retention, streamSessionId = sessionId}

promptCacheTests :: TestTree
promptCacheTests =
  testGroup
    "提示缓存与会话亲和"
    [ testCase "直连 OpenAI 时设置 prompt_cache_key" do
        model <- cacheModel id Nothing
        body <- capBody <$> cacheRequest model Nothing (Just "session-123")
        field "prompt_cache_key" body @?= Just "session-123"
        field "prompt_cache_retention" body @?= Nothing
    , testCase "长保留时 prompt_cache_retention 为 24h" do
        model <- cacheModel id Nothing
        body <- capBody <$> cacheRequest model (Just CacheLong) (Just "session-456")
        field "prompt_cache_key" body @?= Just "session-456"
        field "prompt_cache_retention" body @?= Just "24h"
    , testCase "prompt_cache_key 截到 64 个字符" do
        model <- cacheModel id Nothing
        body <- capBody <$> cacheRequest model Nothing (Just (T.replicate 67 "x"))
        field "prompt_cache_key" body @?= Just (A.String (T.replicate 64 "x"))
    , testCase "cacheRetention 为 none 时省略缓存字段" do
        model <- cacheModel id Nothing
        body <- capBody <$> cacheRequest model (Just CacheNone) (Just "session-789")
        (field "prompt_cache_key" body, field "prompt_cache_retention" body) @?= (Nothing, Nothing)
    , testCase "不支持长保留的代理省略缓存字段" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocSupportsLongCacheRetention = Just False}))
        body <- capBody <$> cacheRequest model (Just CacheLong) (Just "session-proxy")
        (field "prompt_cache_key" body, field "prompt_cache_retention" body) @?= (Nothing, Nothing)
    , testCase "启用了缓存键的代理在各种保留下都发送稳定的键" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKEnabled, ocSupportsLongCacheRetention = Just False}))
        forM_ [Nothing, Just CacheShort, Just CacheLong] \retention -> do
          first <- cacheRequest model retention (Just "session-proxy")
          repeated <- cacheRequest model retention (Just "session-proxy")
          other <- cacheRequest model retention (Just "other-session")
          field "prompt_cache_key" (capBody first) @?= Just "session-proxy"
          field "prompt_cache_key" (capBody repeated) @?= field "prompt_cache_key" (capBody first)
          field "prompt_cache_key" (capBody other) @?= Just "other-session"
          field "prompt_cache_retention" (capBody first) @?= Nothing
          capHeader "session_id" first @?= Nothing
    , testCase "auto 或未设置时代理保持默认行为" do
        forM_ [Nothing, Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKAuto})] \compat -> do
          model <- cacheModel proxy compat
          short <- capBody <$> cacheRequest model Nothing (Just "session-proxy")
          long <- capBody <$> cacheRequest model (Just CacheLong) (Just "session-proxy")
          field "prompt_cache_key" short @?= Nothing
          field "prompt_cache_key" long @?= Just "session-proxy"
          field "prompt_cache_retention" long @?= Just "24h"
    , testCase "启用了缓存键的代理也尊重关闭缓存" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKEnabled}))
        body <- capBody <$> direct defaultBody model (contextOf (Just "sys") [user "hi"] []) \o -> setBase (\b -> b {prEnv = Just (Map.fromList [("PI_CACHE_RETENTION", "long")])}) o {streamCacheRetention = Just CacheNone, streamSessionId = Just "session-proxy"}
        (field "prompt_cache_key" body, field "prompt_cache_retention" body) @?= (Nothing, Nothing)
    , testCase "disabled 关闭缓存键，长保留照旧" do
        model <- cacheModel id (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKDisabled}))
        forM_ [(CacheShort, Nothing), (CacheLong, Just "24h")] \(retention, expected) -> do
          body <- capBody <$> cacheRequest model (Just retention) (Just "session-disabled")
          field "prompt_cache_key" body @?= Nothing
          field "prompt_cache_retention" body @?= expected
    , testCase "代理可以单独关闭缓存键" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKDisabled, ocSupportsLongCacheRetention = Just True}))
        body <- capBody <$> cacheRequest model (Just CacheLong) (Just "session-proxy")
        field "prompt_cache_key" body @?= Nothing
        field "prompt_cache_retention" body @?= Just "24h"
    , testCase "没有会话时不编造缓存键" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKEnabled}))
        body <- capBody <$> cacheRequest model Nothing Nothing
        field "prompt_cache_key" body @?= Nothing
    , testCase "代理的缓存键按 Unicode 字符截到 64 个" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocPromptCacheKeyMode = Just PCKEnabled}))
        body <- capBody <$> cacheRequest model Nothing (Just (T.replicate 67 "𐐀"))
        field "prompt_cache_key" body @?= Just (A.String (T.replicate 64 "𐐀"))
    , testCase "PI_CACHE_RETENTION=long 对直连 OpenAI 生效" do
        model <- cacheModel id Nothing
        body <- capBody <$> direct defaultBody model (contextOf (Just "sys") [user "hi"] []) \o -> setBase (\b -> b {prEnv = Just (Map.fromList [("PI_CACHE_RETENTION", "long")])}) o {streamSessionId = Just "session-env"}
        field "prompt_cache_key" body @?= Just "session-env"
        field "prompt_cache_retention" body @?= Just "24h"
    , testCase "sendSessionAffinityHeaders 时发送会话亲和请求头" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just True}))
        captured <- cacheRequest model Nothing (Just "session-affinity")
        capHeader "session_id" captured @?= Just "session-affinity"
        capHeader "x-client-request-id" captured @?= Just "session-affinity"
        capHeader "x-session-affinity" captured @?= Just "session-affinity"
    , testCase "Fireworks 发送会话亲和" do
        forM_ ["accounts/fireworks/models/glm-5p3", "accounts/fireworks/routers/glm-5p3-fast"] \modelId -> do
          model <- catalogModel "fireworks" modelId
          captured <- cacheRequest model Nothing (Just "fireworks-session")
          capHeader "x-session-affinity" captured @?= Just "fireworks-session"
    , testCase "Baseten 目录模型发送会话亲和" do
        model <- catalogModel "baseten" "zai-org/GLM-5.2"
        captured <- cacheRequest model Nothing (Just "baseten-catalog-session")
        capHeader "x-session-affinity" captured @?= Just "baseten-catalog-session"
        capHeader "x-client-request-id" captured @?= Just "baseten-catalog-session"
    , testCase "openai-nosession 格式不发送 session_id" do
        model <- cacheModel id (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just True, ocSessionAffinityFormat = Just SAFNoSession}))
        captured <- cacheRequest model Nothing (Just "session-nosession")
        field "session_id" (capBody captured) @?= Nothing
        field "prompt_cache_key" (capBody captured) @?= Just "session-nosession"
        capHeader "session_id" captured @?= Nothing
        capHeader "x-client-request-id" captured @?= Just "session-nosession"
        capHeader "x-session-affinity" captured @?= Just "session-nosession"
        capHeader "x-session-id" captured @?= Nothing
    , testCase "openrouter 格式只发送 x-session-id" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just True, ocSessionAffinityFormat = Just SAFOpenRouter}))
        captured <- cacheRequest model Nothing (Just "session-proxy")
        field "prompt_cache_key" (capBody captured) @?= Nothing
        capHeader "x-session-id" captured @?= Just "session-proxy"
        (capHeader "session_id" captured, capHeader "x-client-request-id" captured, capHeader "x-session-affinity" captured) @?= (Nothing, Nothing, Nothing)
    , testCase "内置的 OpenRouter 模型默认发送 x-session-id" do
        model <- catalogModel "openrouter" "auto"
        captured <- cacheRequest model Nothing (Just "session-openrouter")
        field "prompt_cache_key" (capBody captured) @?= Nothing
        capHeader "x-session-id" captured @?= Just "session-openrouter"
        (capHeader "session_id" captured, capHeader "x-client-request-id" captured, capHeader "x-session-affinity" captured) @?= (Nothing, Nothing, Nothing)
    , testCase "关闭后 OpenRouter 不发送会话亲和" do
        model <- cacheModel (\f -> f {mfProvider = "openrouter", mfBaseUrl = "https://openrouter.ai/api/v1"}) (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just False}))
        captured <- cacheRequest model Nothing (Just "session-openrouter")
        field "prompt_cache_key" (capBody captured) @?= Nothing
        capHeader "x-session-id" captured @?= Nothing
    , testCase "cacheRetention 为 none 时不发送会话亲和" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just True}))
        captured <- cacheRequest model (Just CacheNone) (Just "session-affinity")
        (capHeader "session_id" captured, capHeader "x-client-request-id" captured, capHeader "x-session-affinity" captured) @?= (Nothing, Nothing, Nothing)
    , testCase "显式的请求头覆盖生成的会话亲和头" do
        model <- cacheModel proxy (Just (compatWith \c -> c {ocSendSessionAffinityHeaders = Just True}))
        let headers = ProviderHeaders [("session_id", Just "override-session"), ("x-client-request-id", Just "override-request"), ("x-session-affinity", Just "override-affinity")]
        captured <- direct defaultBody model (contextOf (Just "sys") [user "hi"] []) \o -> setBase (\b -> b {prHeaders = Just headers}) o {streamSessionId = Just "session-affinity"}
        capHeader "session_id" captured @?= Just "override-session"
        capHeader "x-client-request-id" captured @?= Just "override-request"
        capHeader "x-session-affinity" captured @?= Just "override-affinity"
    ]

emptyToolsTests :: TestTree
emptyToolsTests =
  testGroup
    "空工具与最大词元（#3649）"
    [ testCase "没有工具时不发送 tools 字段" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- simplePayload model (contextOf Nothing [user "hi"] []) id
        field "tools" body @?= Nothing
    , testCase "默认的 maxTokens 用模型的上限" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- simplePayload model (contextOf Nothing [user "hi"] []) id
        field "max_tokens" body @?= Nothing
        field "max_completion_tokens" body @?= Just (A.Number (fromIntegral (mfMaxTokens (modelFields model))))
    , testCase "显式的 maxTokens" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- simplePayload model (contextOf Nothing [user "hi"] []) \o -> o {streamMaxTokens = Just 1234}
        field "max_completion_tokens" body @?= Just (A.Number 1234)
    , testCase "maxTokens 限制在剩余的上下文之内" do
        model <- withFields (\f -> f {mfContextWindow = 10000, mfMaxTokens = 8000}) <$> asCompletions "openai" "gpt-4o-mini"
        forM_ [Nothing, Just 7000] \maxTokens -> do
          body <- simplePayload model (contextOf Nothing [user (T.replicate 8000 "x")] []) \o -> o {streamMaxTokens = maxTokens}
          field "max_tokens" body @?= Nothing
          field "max_completion_tokens" body @?= Just (A.Number 3618)
    , testCase "有工具历史而没有工具时默认省略 tools（#11843）" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let context =
              contextOf
                Nothing
                [ user "use the tool"
                , MAssistant (assistantOf "openai" "gpt-4o-mini" [toolCall "t1" "noop" []] StopToolUse)
                , toolResult "t1" "noop" [textBlock "done"]
                ]
                []
        body <- simplePayload model context id
        field "tools" body @?= Nothing
        withHistory <- simplePayload (withCompat (compatWith \c -> c {ocRequiresToolsWithToolHistory = Just True}) model) context id
        field "tools" withHistory @?= Just (A.toJSON ([] :: [A.Value]))
    ]

-- 本地 vLLM 上的 GLM。
vllmModel :: OpenAICompletionsCompat -> Model 'OpenAICompletions
vllmModel compat =
  withCompat compat $
    withFields (\f -> f {mfReasoning = True, mfContextWindow = 262144, mfMaxTokens = 16384}) (customModel "local-vllm" "zai-org/glm-5.2" "http://localhost:8000/v1")

zaiBudget :: OpenAICompletionsCompat
zaiBudget = compatWith \c -> c {ocThinkingFormat = Just FormatZai, ocSupportsThinkingTokenBudget = Just True}

budgets :: [(ThinkingLevel, Int)] -> ThinkingBudgets
budgets entries =
  ThinkingBudgets
    { budgetMinimal = lookup TLMinimal entries
    , budgetLow = lookup TLLow entries
    , budgetMedium = lookup TLMedium entries
    , budgetHigh = lookup TLHigh entries
    }

budgetPayload :: OpenAICompletionsCompat -> Maybe ThinkingLevel -> Maybe ThinkingBudgets -> Maybe Int -> IO A.Value
budgetPayload compat level thinkingBudgets maxTokens =
  simplePayload (vllmModel compat) hi \o ->
    (withReasoning level o) {streamMaxTokens = maxTokens, streamExtra = (streamExtra (withReasoning level o)) {seThinkingBudgets = thinkingBudgets}}

thinkingBudgetTests :: TestTree
thinkingBudgetTests =
  testGroup
    "思考词元预算"
    [ testCase "发送请求等级的预算" do
        body <- budgetPayload zaiBudget (Just TLMedium) (Just (budgets [(TLMedium, 4096)])) Nothing
        field "thinking_token_budget" body @?= Just (A.Number 4096)
    , testCase "既没有字段也没有别名时不发送" do
        body <- budgetPayload (compatWith \c -> c {ocThinkingFormat = Just FormatZai}) (Just TLMedium) (Just (budgets [(TLMedium, 4096)])) Nothing
        map (`field` body) ["thinking_token_budget", "thinking_budget", "thinking_budget_tokens"] @?= [Nothing, Nothing, Nothing]
    , testCase "思考关闭时不发送" do
        body <- budgetPayload zaiBudget Nothing (Just (budgets [(TLHigh, 8192)])) Nothing
        field "thinking_token_budget" body @?= Nothing
    , testCase "xhigh 与 max 钳制到 high 的预算" do
        forM_ [TLXhigh, TLMax] \level -> do
          body <- budgetPayload zaiBudget (Just level) (Just (budgets [(TLHigh, 8192)])) Nothing
          field "thinking_token_budget" body @?= Just (A.Number 8192)
    , testCase "预算碰到回复上限时给回答留出余地" do
        body <- budgetPayload zaiBudget (Just TLHigh) Nothing Nothing
        field "thinking_token_budget" body @?= Just (A.Number (16384 - 1024))
    , testCase "调用方的 max_tokens 更低时以它为上限" do
        body <- budgetPayload zaiBudget (Just TLHigh) (Just (budgets [(TLHigh, 8192)])) (Just 4096)
        field "thinking_token_budget" body @?= Just (A.Number (4096 - 1024))
    , testCase "thinkingTokenBudgetField 指定字段名" do
        forM_ [(BudgetFieldThinkingBudget, "thinking_budget"), (BudgetFieldThinkingBudgetTokens, "thinking_budget_tokens")] \(budgetField, name) -> do
          body <- budgetPayload (compatWith \c -> c {ocThinkingFormat = Just FormatQwen, ocThinkingTokenBudgetField = Just budgetField}) (Just TLMedium) (Just (budgets [(TLMedium, 4096)])) Nothing
          field name body @?= Just (A.Number 4096)
          field "thinking_token_budget" body @?= Nothing
    , testCase "thinkingTokenBudgetField 优先于布尔别名" do
        body <- budgetPayload (compatWith \c -> c {ocThinkingFormat = Just FormatZai, ocSupportsThinkingTokenBudget = Just True, ocThinkingTokenBudgetField = Just BudgetFieldThinkingBudget}) (Just TLMedium) (Just (budgets [(TLMedium, 4096)])) Nothing
        field "thinking_budget" body @?= Just (A.Number 4096)
        field "thinking_token_budget" body @?= Nothing
    , testCase "$var thinking.budget 把钳制后的预算放进 chat_template_kwargs" do
        let compat =
              compatWith \c ->
                c
                  { ocThinkingFormat = Just FormatChatTemplate
                  , ocChatTemplateKwargs = Just (Map.fromList [("enable_thinking", KwargVar VarThinkingEnabled Nothing), ("thinking_budget", KwargVar VarThinkingBudget Nothing)])
                  }
        body <- budgetPayload compat (Just TLHigh) Nothing Nothing
        field "chat_template_kwargs" body @?= Just (A.object [("enable_thinking", A.Bool True), ("thinking_budget", A.Number (16384 - 1024))])
        field "thinking_token_budget" body @?= Nothing
        off <- budgetPayload compat Nothing Nothing Nothing
        field "chat_template_kwargs" off @?= Just (A.object [("enable_thinking", A.Bool False)])
    ]

-- 带一个工具的上下文。
withPing :: Text -> TranscriptContext
withPing text = contextOf Nothing [user text] [pingTool]

-- 必填 required、可选 optional 的工具，要求在可能时严格采样。
preferStrictTool :: Tool
preferStrictTool = (mkTool "ping" "Ping tool" (objectSchema [("required", stringType), ("optional", stringType)] ["optional"])) {toolConstrainedSampling = Just (JsonSchemaStrict StrictPrefer)}

firstFunction :: A.Value -> Maybe A.Value
firstFunction body = case listOf (field "tools" body) of
  tool : _ -> field "function" tool
  [] -> Nothing

-- 数组按排序比较：aeson 的对象按键的字典序保存，严格 schema 补全的 required 列表也是字典序。
sortedStrings :: Maybe A.Value -> [Text]
sortedStrings value = sort [t | A.String t <- listOf value]

toolChoiceTests :: TestTree
toolChoiceTests =
  testGroup
    "工具与 tool_choice"
    [ testCase "把 toolChoice 发进请求体" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- payloadOf model (withPing "Call ping with ok=true") \o -> o {streamExtra = noExtra {ocpToolChoice = Just FunctionRequired}}
        field "tool_choice" body @?= Just "required"
        assertBool "应有工具" (not (null (listOf (field "tools" body))))
    , testCase "统一接口的 toolChoice 在没有工具时也发送" do
        model <- asCompletions "openai" "gpt-4o-mini"
        body <- simplePayload model (contextOf Nothing [user "Summarize the conversation"] []) \o -> o {streamExtra = (streamExtra o) {seToolChoice = Just ToolChoiceNone}}
        field "tool_choice" body @?= Just "none"
        field "tools" body @?= Nothing
    , testCase "compat 关闭严格模式时不带 strict" do
        model <- withCompat (compatWith \c -> c {ocSupportsStrictMode = Just False}) <$> asCompletions "openai" "gpt-4o-mini"
        body <- simplePayload model (withPing "Call ping with ok=true") id
        assertBool "应有 function" (isJust (firstFunction body))
        (firstFunction body >>= field "strict") @?= Nothing
    , testCase "未知的兼容端点默认用非严格工具（#9816）" do
        body <- simplePayload (localModel "local-model") (contextOf Nothing [user "Call ping"] [preferStrictTool]) id
        (firstFunction body >>= field "strict") @?= Nothing
        sortedStrings (firstFunction body >>= at ["parameters", "required"]) @?= ["required"]
    , testCase "支持严格模式的内置模型保留严格工具" do
        model <- catalogModel "deepseek" "deepseek-v4-pro"
        (modelCompat model >>= ocSupportsStrictMode) @?= Just True
        body <- simplePayload model (contextOf Nothing [user "Call ping"] [preferStrictTool]) id
        (firstFunction body >>= field "strict") @?= Just (A.Bool True)
        sortedStrings (firstFunction body >>= at ["parameters", "required"]) @?= ["optional", "required"]
    , testCase "Groq 不约束工具参数，发送非严格工具" do
        model <- catalogModel "groq" "openai/gpt-oss-20b"
        (modelCompat model >>= ocSupportsStrictMode) @?= Just False
        body <- simplePayload model (contextOf Nothing [user "Call ping"] [preferStrictTool]) id
        (firstFunction body >>= field "strict") @?= Nothing
        sortedStrings (firstFunction body >>= at ["parameters", "required"]) @?= ["required"]
    , testCase "要求严格却做不到时以错误结束" do
        let tool = preferStrictTool {toolConstrainedSampling = Just (JsonSchemaStrict StrictRequire)}
        captured <- simple defaultBody (localModel "local-model") (contextOf Nothing [user "Call ping"] [tool]) id
        amStopReason (capMessage captured) @?= StopError
        amErrorMessage (capMessage captured) @?= Just "Tool \"ping\" requires JSON-schema constrained sampling, but strict tools are unsupported."
    , testCase "语法约束工具作为 custom 工具发送，流式输入写进参数" do
        let grammarTool =
              (mkTool "apply" "Apply a patch" (objectSchema [("patch", stringType)] []))
                { toolConstrainedSampling = Just (GrammarConstrained [(OpenAILark, "start: /.+/")])
                }
            model = withCompat (compatWith \c -> c {ocSupportsOpenAIGrammarTools = Just True}) (localModel "local-model")
            customCall input = A.object [("tool_calls", A.toJSON [A.object [("index", A.Number 0), ("id", "call_1"), ("type", "custom"), ("custom", A.object ([("name", "apply")] ++ [("input", A.String i) | Just i <- [input]]))]])]
            deltaOf (A.Object o) = [(k, v) | (k, v) <- KeyMap.toList o]
            deltaOf _ = []
        captured <-
          direct
            [sseBody [chunkWith (deltaOf (customCall Nothing)) Nothing, chunkWith (deltaOf (customCall (Just "*** Begin"))) Nothing, chunkWith (deltaOf (customCall (Just " Patch"))) Nothing, chunkWith [] (Just "tool_calls")]]
            model
            (contextOf Nothing [user "patch it"] [grammarTool])
            id
        (listOf (field "tools" (capBody captured)) >>= \t -> [field "type" t, at ["custom", "format", "grammar", "syntax"] t]) @?= [Just "custom", Just "lark"]
        amStopReason (capMessage captured) @?= StopToolUse
        [tcArguments call | AToolCall call <- amContent (capMessage captured)] @?= [KeyMap.fromList [("patch", "*** Begin Patch")]]
        -- 回放时作为 custom 工具调用。
        body <- payloadOf model (contextOf Nothing [user "patch it", MAssistant (capMessage captured), toolResult "call_1" "apply" [textBlock "ok"]] [grammarTool]) id
        (listOf (firstAssistant body >>= field "tool_calls") >>= \c -> [field "type" c, at ["custom", "input"] c]) @?= [Just "custom", Just "*** Begin Patch"]
    , testCase "z.ai 模型有工具时开启 tool_stream" do
        model <- catalogModel "zai" "glm-5.2"
        body <- simplePayload model (withPing "Call ping with ok=true") id
        field "tool_stream" body @?= Just (A.Bool True)
        noTools <- simplePayload model hi id
        field "tool_stream" noTools @?= Nothing
    , testCase "目录里的 z.ai 元数据" do
        forM_ ["glm-4.7", "glm-5-turbo", "glm-5.2"] \modelId -> do
          model <- catalogModel "zai" modelId
          (modelCompat model >>= ocZaiToolStream) @?= Just True
        forM_ ["glm-5.2", "glm-5.2-highspeed"] \modelId -> do
          model <- catalogModel "zai" modelId
          (modelCompat model >>= ocSupportsReasoningEffort) @?= Just True
          mfThinkingLevelMap (modelFields model)
            @?= Just (Map.fromList [(MTLOff, Just "none"), (MTLLevel TLMinimal, Nothing), (MTLLevel TLLow, Nothing), (MTLLevel TLMedium, Nothing), (MTLLevel TLHigh, Just "high"), (MTLLevel TLXhigh, Nothing), (MTLLevel TLMax, Just "max")])
        forM_ ["zai", "zai-coding-cn"] \provider -> do
          model <- catalogModel provider "glm-5.3"
          mfThinkingLevelMap (modelFields model)
            @?= Just (Map.fromList [(MTLOff, Nothing), (MTLLevel TLMinimal, Nothing), (MTLLevel TLLow, Just "low"), (MTLLevel TLMedium, Nothing), (MTLLevel TLHigh, Just "high"), (MTLLevel TLXhigh, Nothing), (MTLLevel TLMax, Just "max")])
    , testCase "忽略函数工具调用增量上的空 custom 对象" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let call = A.toJSON [A.object [("index", A.Number 0), ("id", "call_1"), ("type", "function"), ("function", A.object [("name", "read"), ("arguments", "{\"path\":\"README.md\"}")]), ("custom", A.object [])]]
        captured <- simple [sseBody [chunkWith [("tool_calls", call)] (Just "tool_calls")]] model (contextOf Nothing [user "Read README.md"] [readTool]) id
        amContent (capMessage captured) @?= [AToolCall (ToolCall "call_1" "read" (KeyMap.fromList [("path", "README.md")]) Nothing Nothing Nothing)]
    , testCase "提供商中途改变 id 时按稳定的 index 合并工具调用增量" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let callDelta callId name arguments = A.toJSON [A.object [("index", A.Number 0), ("id", A.String callId), ("type", "function"), ("function", A.object [("name", name), ("arguments", A.String arguments)])]]
        (fetch, _) <-
          fakeFetch
            200
            []
            [ sseBody
                [ chunkWith [("tool_calls", callDelta "functions.read:0" "read" "")] Nothing
                , chunkWith [("tool_calls", callDelta "chatcmpl-tool-a" A.Null "{\"path\":\"README")] Nothing
                , A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object [("tool_calls", callDelta "chatcmpl-tool-b" A.Null ".md\"}")]), ("finish_reason", "tool_calls")]]), ("usage", usageValue 10 5)]
                ]
            ]
        open <- streamOpenAICompletionsSimple model (contextOf Nothing [user "Read README.md"] [readTool]) (simpleOptions fetch) >>= expectStarted
        (blocks, outcome) <- readAll open
        [blockContentIndex b | b <- blocks, streamEventName (EvBlock b) `elem` ["toolcall_start", "toolcall_delta", "toolcall_end"]] @?= [0, 0, 0, 0, 0]
        case outcome of
          StreamDone DoneToolUse message -> amContent message @?= [AToolCall (ToolCall "functions.read:0" "read" (KeyMap.fromList [("path", "README.md")]) Nothing Nothing Nothing)]
          _ -> assertFailure "期望以 toolUse 结束"
    , testCase "内容、推理与并行工具调用的增量各自累积" do
        model <- asCompletions "openai" "gpt-4o-mini"
        let call index callId name arguments =
              A.object
                ( [("index", A.Number index) | index >= 0]
                    ++ [("id", A.String i) | Just i <- [callId]]
                    ++ [("type", "function"), ("function", A.object ([("name", A.String n) | Just n <- [name]] ++ [("arguments", A.String arguments)]))]
                )
            tools =
              [ readTool
              , mkTool "grep" "Search a file" (objectSchema [("pattern", stringType), ("path", stringType)] [])
              , mkTool "list" "List a directory" (objectSchema [("path", stringType)] [])
              , mkTool "write" "Write a file" (objectSchema [("path", stringType), ("content", stringType)] [])
              ]
        (fetch, _) <-
          fakeFetch
            200
            []
            [ sseBody
                [ chunkWith
                    [ ("content", "answer 1")
                    , ("reasoning_content", "think 1")
                    , ( "tool_calls"
                      , A.toJSON
                          [ call 0 (Just "tc_read_initial") (Just "read") "{\"path\":\"README"
                          , call 1 (Just "tc_grep_initial") (Just "grep") "{\"pattern\":\"TODO"
                          , call (-1) (Just "tc_list_no_index") (Just "list") "{\"path\":\"packages"
                          , call (-1) (Just "tc_write_no_index") (Just "write") "{\"path\":\"out"
                          ]
                      )
                    ]
                    Nothing
                , chunkWith
                    [ ("content", " answer 2")
                    , ( "tool_calls"
                      , A.toJSON
                          [ call 1 (Just "tc_grep_changed") Nothing "\",\"path\":\"src"
                          , call (-1) (Just "tc_write_no_index") Nothing ".txt\",\"content\":\"ok\"}"
                          , call (-1) (Just "tc_list_no_index") Nothing "/ai\"}"
                          ]
                      )
                    ]
                    Nothing
                , chunkWith
                    [ ("content", "\n")
                    , ("reasoning_content", " think 2")
                    , ("tool_calls", A.toJSON [call 0 (Just "tc_read_changed") Nothing ".md\"}", call 1 Nothing Nothing "\"}"])
                    ]
                    (Just "tool_calls")
                ]
            ]
        open <- streamOpenAICompletionsSimple model (contextOf Nothing [user "Think, answer, and use tools."] tools) (simpleOptions fetch) >>= expectStarted
        (blocks, outcome) <- readAll open
        let kinds = blockKinds blocks
            count name = length (filter (== name) kinds)
            toolEventsAt index = [streamEventName (EvBlock b) | b <- blocks, blockContentIndex b == index]
        map count ["text_start", "text_delta", "text_end", "thinking_start", "thinking_delta", "thinking_end", "toolcall_start", "toolcall_delta", "toolcall_end"]
          @?= [1, 3, 1, 1, 2, 1, 4, 9, 4]
        toolEventsAt 2 @?= ["toolcall_start", "toolcall_delta", "toolcall_delta", "toolcall_end"]
        toolEventsAt 3 @?= ["toolcall_start", "toolcall_delta", "toolcall_delta", "toolcall_delta", "toolcall_end"]
        toolEventsAt 4 @?= ["toolcall_start", "toolcall_delta", "toolcall_delta", "toolcall_end"]
        toolEventsAt 5 @?= ["toolcall_start", "toolcall_delta", "toolcall_delta", "toolcall_end"]
        case outcome of
          StreamDone DoneToolUse message ->
            amContent message
              @?= [ thinking "think 1 think 2" (Just "reasoning_content")
                  , AText (TextContent "answer 1 answer 2\n" Nothing)
                  , toolCall "tc_read_initial" "read" [("path", "README.md")]
                  , toolCall "tc_grep_initial" "grep" [("pattern", "TODO"), ("path", "src")]
                  , toolCall "tc_list_no_index" "list" [("path", "packages/ai")]
                  , toolCall "tc_write_no_index" "write" [("path", "out.txt"), ("content", "ok")]
                  ]
          _ -> assertFailure "期望以 toolUse 结束"
    ]

reasoningPayload :: Model 'OpenAICompletions -> Maybe ThinkingLevel -> IO A.Value
reasoningPayload model level = simplePayload model hi (withReasoning level)

-- 第一条消息的角色。
firstRole :: Model 'OpenAICompletions -> IO (Maybe A.Value)
firstRole model = do
  body <- simplePayload model (contextOf (Just "Follow instructions.") [user "Hi"] []) id
  pure (case messagesOf body of first : _ -> field "role" first; [] -> Nothing)

-- 工具调用、工具结果之后用户继续的转录。
replayContext :: Text -> Text -> [AssistantContent] -> [Message] -> TranscriptContext
replayContext provider modelId content following =
  contextOf
    Nothing
    ([user "Read README.md", MAssistant (assistantOf provider modelId content StopToolUse), toolResult "call_1" "read" [textBlock "contents"]] ++ following)
    []

thinkingFormatTests :: TestTree
thinkingFormatTests =
  testGroup
    "思考参数格式"
    [ testCase "Groq 模型没有映射时保留普通的 reasoning_effort" do
        model <- catalogModel "groq" "openai/gpt-oss-20b"
        body <- reasoningPayload model (Just TLMedium)
        field "reasoning_effort" body @?= Just "medium"
    , testCase "z.ai GLM-5.2 的思考等级映射到 reasoning_effort" do
        model <- catalogModel "zai" "glm-5.2"
        forM_ [(TLLow, "high"), (TLMedium, "high"), (TLHigh, "high"), (TLMax, "max")] \(level, effort) -> do
          body <- reasoningPayload model (Just level)
          field "thinking" body @?= Just (A.object [("type", "enabled"), ("clear_thinking", A.Bool False)])
          field "reasoning_effort" body @?= Just (A.String effort)
    , testCase "z.ai 回放 reasoning_content 时保持思考开启" do
        model <- catalogModel "zai" "glm-5.2"
        body <-
          simplePayload
            model
            (replayContext "zai" "glm-5.2" [thinking "prior reasoning" (Just "reasoning_content"), toolCall "call_1" "read" [("path", "README.md")]] [user "Continue"])
            (withReasoning (Just TLHigh))
        (firstAssistant body >>= field "reasoning_content") @?= Just "prior reasoning"
        field "thinking" body @?= Just (A.object [("type", "enabled"), ("clear_thinking", A.Bool False)])
    , testCase "z.ai GLM-5.2 思考关闭时没有 reasoning_effort" do
        model <- catalogModel "zai" "glm-5.2"
        body <- reasoningPayload model Nothing
        field "thinking" body @?= Just (A.object [("type", "disabled")])
        field "reasoning_effort" body @?= Nothing
    , testCase "OpenAI 推理模型的指令用 developer" do
        model <- asCompletions "openai" "gpt-5.5"
        firstRole model >>= (@?= Just "developer")
    , testCase "其他兼容主机上的推理模型用 system（#10741）" do
        groq <- catalogModel "groq" "qwen/qwen3.8-27b"
        openRouter <- forM ["deepseek/deepseek-v4-pro", "openai/gpt-5.2-codex", "anthropic/claude-fable-5.1:batch"] (catalogModel "openrouter")
        let azureBaseUrl = "https://my-resource.openai.azure.com/openai/v1"
        azureModel <- withFields (\f -> f {mfBaseUrl = azureBaseUrl}) <$> catalogModel "azure" "deepseek-v4-pro"
        let azureHost = withFields (\f -> f {mfProvider = "my-azure", mfBaseUrl = azureBaseUrl}) (localModel "gpt-5.5")
        forM_ ([groq, localModel "qwen3.8-27b"] ++ openRouter ++ [azureModel, azureHost]) \model -> do
          mfReasoning (modelFields model) @?= True
          firstRole model >>= (@?= Just "system")
    , testCase "目录里的推理回放元数据" do
        kimi <- catalogModel "openrouter" "moonshotai/kimi-k2.6"
        (modelCompat kimi >>= ocRequiresReasoningContentOnAssistantMessages) @?= Just True
        forM_ ["xiaomi", "xiaomi-token-plan-cn", "xiaomi-token-plan-ams", "xiaomi-token-plan-sgp"] \provider -> do
          model <- catalogModel provider "mimo-v2.6-pro"
          (modelCompat model >>= ocRequiresReasoningContentOnAssistantMessages) @?= Just True
          (modelCompat model >>= ocThinkingFormat) @?= Just FormatDeepSeek
          (modelCompat model >>= ocMaxTokensField) @?= Nothing
          (modelCompat model >>= ocSupportsDeveloperRole) @?= Nothing
        forM_ ["qwen-token-plan", "qwen-token-plan-cn", "qwen-token-plan-individual", "qwen-token-plan-individual-cn"] \provider -> do
          model <- catalogModel provider "qwen3.7-max"
          (modelCompat model >>= ocThinkingFormat) @?= Just FormatQwen
          (modelCompat model >>= ocRequiresReasoningContentOnAssistantMessages) @?= Nothing
          (modelCompat model >>= ocSupportsStore) @?= Just False
    , testCase "Xiaomi MiMo 缺思考时以空 reasoning_content 回放工具调用" do
        model <- catalogModel "xiaomi" "mimo-v2.6-pro"
        body <- simplePayload model (replayContext "xiaomi" "mimo-v2.6-pro" [toolCall "call_1" "read" [("path", "README.md")]] []) (withReasoning (Just TLHigh))
        (firstAssistant body >>= field "reasoning_content") @?= Just ""
        field "thinking" body @?= Just (A.object [("type", "enabled")])
        field "reasoning_effort" body @?= Nothing
    , testCase "OpenCode Go 的 reasoning 增量记为 reasoning_content" do
        model <- asCompletions "opencode-go" "kimi-k3"
        captured <- simple [sseBody [chunkWith [("reasoning", "think")] (Just "stop")]] model hi id
        amContent (capMessage captured) @?= [thinking "think" (Just "reasoning_content")]
        other <- asCompletions "openai" "gpt-4o-mini"
        capturedOther <- simple [sseBody [chunkWith [("reasoning", "think")] (Just "stop")]] other hi id
        amContent (capMessage capturedOther) @?= [thinking "think" (Just "reasoning")]
    , testCase "OpenCode Go 的 reasoning 思考块作为 reasoning_content 回放" do
        model <- asCompletions "opencode-go" "kimi-k3"
        let compat = (detectCompat model) {rcSupportsStore = False, rcSupportsReasoningEffort = True, rcCacheControlFormat = Nothing}
            assistant = assistantOf "opencode-go" "kimi-k3" [thinking "think" (Just "reasoning"), toolCall "call_1" "read" [("path", "README.md")]] StopStop
        messages <- convert model (contextOf Nothing [MAssistant assistant] []) compat
        case messages of
          first : _ -> do
            field "reasoning_content" first @?= Just "think"
            field "reasoning" first @?= Nothing
          [] -> assertFailure "没有消息"
    , testCase "Moonshot Kimi K2.7 Code 不发送关闭的思考" do
        forM_ ["moonshotai", "moonshotai-cn"] \provider -> do
          model <- catalogModel provider "kimi-k2.7-code"
          body <- reasoningPayload model Nothing
          (field "thinking" body, field "reasoning_effort" body) @?= (Nothing, Nothing)
    , testCase "Moonshot Kimi K2.6 思考关闭时发送 disabled" do
        model <- catalogModel "moonshotai-cn" "kimi-k2.6"
        body <- reasoningPayload model Nothing
        field "thinking" body @?= Just (A.object [("type", "disabled")])
        field "reasoning_effort" body @?= Nothing
    , testCase "OpenCode、DeepSeek 与 Z.AI 发送 max_tokens" do
        nativeDeepSeek <- forM ["deepseek-flash", "deepseek-v4-pro"] (catalogModel "deepseek")
        forM_ nativeDeepSeek \model -> (modelCompat model >>= ocMaxTokensField) @?= Just MaxTokens
        openCode <- forM [("opencode-go", "kimi-k3"), ("opencode", "kimi-k3")] (uncurry catalogModel)
        zai <- forM ["glm-5-turbo", "glm-5.2"] (catalogModel "zai")
        let custom = withFields (\f -> f {mfProvider = "custom-deepseek", mfBaseUrl = "https://api.deepseek.com"}) (localModel "custom-deepseek-model")
            upper = withFields (\f -> f {mfBaseUrl = "https://API.DeepSeek.COM"}) custom
        forM_ (openCode ++ nativeDeepSeek ++ zai ++ [custom, upper]) \model -> do
          body <- simplePayload model hi \o -> o {streamMaxTokens = Just 123}
          field "max_tokens" body @?= Just (A.Number 123)
          field "max_completion_tokens" body @?= Nothing
    , testCase "GitHub Copilot 有努力等级的模型发送 reasoning_effort（#12019）" do
        model <- catalogModel "github-copilot" "gemini-4-argon"
        forM_ [(TLLow, "low"), (TLHigh, "high")] \(level, effort) -> do
          body <- reasoningPayload model (Just level)
          field "reasoning_effort" body @?= Just effort
    , testCase "OpenRouter 用 reasoning 对象而不是 reasoning_effort" do
        model <- catalogModel "openrouter" "deepseek/deepseek-r1-0528"
        body <- reasoningPayload model (Just TLHigh)
        field "reasoning" body @?= Just (A.object [("effort", "high")])
        field "reasoning_effort" body @?= Nothing
    , testCase "可配置的聊天模板布尔思考参数" do
        let model = withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatChatTemplate, ocSupportsReasoningEffort = Just False, ocChatTemplateKwargs = Just (Map.fromList [("thinking", KwargVar VarThinkingEnabled Nothing)])}) (localModel "deepseek-ai/DeepSeek-V3.1")
        forM_ [(Just TLHigh, True), (Nothing, False)] \(level, expected) -> do
          body <- reasoningPayload model level
          field "chat_template_kwargs" body @?= Just (A.object [("thinking", A.Bool expected)])
          (field "thinking" body, field "reasoning_effort" body) @?= (Nothing, Nothing)
    , testCase "qwen 聊天模板思考参数" do
        let model = withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatQwenChatTemplate, ocSupportsReasoningEffort = Just False}) (localModel "Qwen/Qwen3-Coder")
        forM_ [(Just TLHigh, True), (Nothing, False)] \(level, expected) -> do
          body <- reasoningPayload model level
          field "chat_template_kwargs" body @?= Just (A.object [("enable_thinking", A.Bool expected), ("preserve_thinking", A.Bool True)])
          field "reasoning_effort" body @?= Nothing
    , testCase "聊天模板的努力等级变量与静态参数" do
        let model =
              withCompat
                (compatWith \c -> c {ocThinkingFormat = Just FormatChatTemplate, ocSupportsReasoningEffort = Just False, ocChatTemplateKwargs = Just (Map.fromList [("preserve_thinking", KwargBool True), ("reasoning_effort", KwargVar VarThinkingEffort (Just True))])})
                (withFields (\f -> f {mfThinkingLevelMap = Just (Map.fromList [(MTLLevel TLXhigh, Just "max")])}) (localModel "unsloth/gpt-oss-120b-GGUF"))
        body <- reasoningPayload model (Just TLXhigh)
        field "chat_template_kwargs" body @?= Just (A.object [("preserve_thinking", A.Bool True), ("reasoning_effort", "max")])
        field "reasoning_effort" body @?= Nothing
        off <- reasoningPayload model Nothing
        field "chat_template_kwargs" off @?= Just (A.object [("preserve_thinking", A.Bool True)])
    , testCase "Ant Ling 的兼容性元数据" do
        model <- catalogModel "ant-ling" "Ling-3.1-flash"
        let compat = modelCompat model
        (compat >>= ocSupportsStore, compat >>= ocSupportsReasoningEffort, compat >>= ocMaxTokensField, compat >>= ocThinkingFormat, compat >>= ocSupportsStrictMode, compat >>= ocSupportsLongCacheRetention)
          @?= (Just False, Just False, Just MaxTokens, Just FormatDeepSeek, Just True, Just False)
        body <-
          simplePayload model (contextOf (Just "Follow instructions.") [user "Hi"] []) \o ->
            (withReasoning (Just TLHigh) o) {streamMaxTokens = Just 123, streamCacheRetention = Just CacheLong, streamSessionId = Just "ant-ling-session"}
        field "max_tokens" body @?= Just (A.Number 123)
        field "max_completion_tokens" body @?= Nothing
        (case messagesOf body of first : _ -> field "role" first; [] -> Nothing) @?= Just "system"
        field "thinking" body @?= Just (A.object [("type", "enabled")])
        map (`field` body) ["reasoning_effort", "store", "prompt_cache_key", "prompt_cache_retention"] @?= [Nothing, Nothing, Nothing, Nothing]
    , testCase "已弃用的 ant-ling 格式与 deepseek 发出相同的请求" do
        model <- catalogModel "ant-ling" "Ling-3.1-flash"
        let legacy = setModelCompat ((\c -> c {ocThinkingFormat = Just FormatAntLing}) <$> modelCompat model) model
        forM_ [Nothing, Just TLHigh] \level -> do
          a <- reasoningPayload legacy level
          b <- reasoningPayload model level
          a @?= b
    , testCase "Ant Ling 的每个思考等级都开启思考，关闭时 disabled" do
        model <- catalogModel "ant-ling" "Ling-3.1-flash"
        getSupportedThinkingLevels True (mfThinkingLevelMap (modelFields model)) @?= [MTLOff, MTLLevel TLHigh]
        forM_ [TLMinimal, TLLow, TLMedium, TLHigh, TLXhigh] \level -> do
          body <- reasoningPayload model (Just level)
          field "thinking" body @?= Just (A.object [("type", "enabled")])
          field "reasoning_effort" body @?= Nothing
        off <- reasoningPayload model Nothing
        field "thinking" off @?= Just (A.object [("type", "disabled")])
    , testCase "together 格式" do
        let model = withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatTogether, ocSupportsReasoningEffort = Just True}) (localModel "together-model")
        body <- reasoningPayload model (Just TLLow)
        field "reasoning" body @?= Just (A.object [("enabled", A.Bool True)])
        field "reasoning_effort" body @?= Just "low"
        off <- reasoningPayload model Nothing
        field "reasoning" off @?= Just (A.object [("enabled", A.Bool False)])
        field "reasoning_effort" off @?= Nothing
    , testCase "string-thinking 格式" do
        let model = withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatStringThinking}) (localModel "string-model")
        body <- reasoningPayload model (Just TLMedium)
        field "thinking" body @?= Just "medium"
        off <- reasoningPayload model Nothing
        field "thinking" off @?= Just "none"
        let noOff = withFields (\f -> f {mfThinkingLevelMap = Just (Map.fromList [(MTLOff, Nothing)])}) model
        offMissing <- reasoningPayload noOff Nothing
        field "thinking" offMissing @?= Nothing
    , testCase "baseten 格式：chat_template_args 与映射后的 reasoning_effort" do
        model <- catalogModel "baseten" "zai-org/GLM-5.2"
        body <- reasoningPayload model (Just TLHigh)
        field "chat_template_args" body @?= Just (A.object [("enable_thinking", A.Bool True)])
        field "reasoning_effort" body @?= Just "high"
        off <- reasoningPayload model Nothing
        field "chat_template_args" off @?= Just (A.object [("enable_thinking", A.Bool False)])
        field "reasoning_effort" off @?= Just "none"
    , testCase "qwen 格式：enable_thinking 与 reasoning_effort" do
        let model = withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatQwen, ocSupportsReasoningEffort = Just True}) (localModel "qwen")
        body <- reasoningPayload model (Just TLHigh)
        field "enable_thinking" body @?= Just (A.Bool True)
        field "reasoning_effort" body @?= Just "high"
        off <- reasoningPayload model Nothing
        field "enable_thinking" off @?= Just (A.Bool False)
    , testCase "OpenAI 格式关闭时发送映射的 off 值" do
        model <- asCompletions "openai" "gpt-5.5"
        off <- reasoningPayload model Nothing
        field "reasoning_effort" off @?= Just "none"
    , testCase "OpenRouter 与 Vercel 的路由偏好" do
        let routing = OpenRouterRouting Nothing Nothing Nothing Nothing Nothing (Just ["anthropic"]) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
            model = withCompat (compatWith \c -> c {ocOpenRouterRouting = Just routing, ocVercelGatewayRouting = Just (VercelGatewayRouting (Just ["bedrock"]) Nothing)}) (localModel "routed")
        body <- reasoningPayload model Nothing
        field "provider" body @?= Just (A.object [("order", A.toJSON ["anthropic" :: Text])])
        field "providerOptions" body @?= Just (A.object [("gateway", A.object [("only", A.toJSON ["bedrock" :: Text])])])
        let empty = withCompat (compatWith \c -> c {ocVercelGatewayRouting = Just (VercelGatewayRouting Nothing Nothing)}) (localModel "routed")
        emptyBody <- reasoningPayload empty Nothing
        field "providerOptions" emptyBody @?= Nothing
    ]

azureDeepSeek :: IO (Model 'OpenAICompletions)
azureDeepSeek = withFields (\f -> f {mfBaseUrl = "https://my-resource.services.ai.azure.com/openai/v1"}) <$> catalogModel "azure" "deepseek-v4-pro"

sysHi :: TranscriptContext
sysHi = contextOf (Just "sys") [user "hi"] []

-- Azure Foundry 上的 DeepSeek（#9645）：只移植适配器相关的部分；端点解析与部署名映射属于 Azure 提供商。
azureTests :: TestTree
azureTests =
  testGroup
    "Azure 上的 deepseek-v4-pro"
    [ testCase "用 reasoning_effort 开启思考，不用 DeepSeek 的 thinking 字段" do
        model <- azureDeepSeek
        body <- simplePayload model sysHi (withReasoning (Just TLHigh))
        field "reasoning_effort" body @?= Just "high"
        field "thinking" body @?= Nothing
    , testCase "部署不接受的思考等级被钳制" do
        model <- azureDeepSeek
        body <- simplePayload model sysHi (withReasoning (Just TLMax))
        field "reasoning_effort" body @?= Just "high"
    , testCase "没有请求思考时不发送 reasoning_effort" do
        model <- azureDeepSeek
        body <- simplePayload model sysHi id
        (field "reasoning_effort" body, field "thinking" body) @?= (Nothing, Nothing)
    , testCase "长保留（请求或 PI_CACHE_RETENTION）也不发送提示缓存参数" do
        model <- azureDeepSeek
        fromEnv <- payloadOf model sysHi \o -> setBase (\b -> b {prEnv = Just (Map.fromList [("PI_CACHE_RETENTION", "long")])}) o {streamSessionId = Just "session-env"}
        explicit <- payloadOf model sysHi \o -> o {streamCacheRetention = Just CacheLong, streamSessionId = Just "session-1"}
        forM_ [fromEnv, explicit] \body -> (field "prompt_cache_key" body, field "prompt_cache_retention" body) @?= (Nothing, Nothing)
    , testCase "系统提示用 system 角色" do
        model <- azureDeepSeek
        body <- payloadOf model sysHi (withEffort OpenAIEffortLow)
        take 1 (messagesOf body) @?= [A.object [("role", "system"), ("content", "sys")]]
    , testCase "对话中途的系统消息原地保留" do
        model <- azureDeepSeek
        let system text = MSystem (SystemMessage (SystemText text) [] [] [] 0)
        body <- payloadOf model (contextOf (Just "first") [user "hi", system "second", user "again"] []) id
        rolesOf (messagesOf body) @?= [Just "system", Just "user", Just "system", Just "user"]
    , testCase "回放 reasoning_content，缓存前缀不变" do
        model <- azureDeepSeek
        let assistant = assistantOf "azure" "deepseek-v4-pro" [thinking "internal reasoning" (Just "reasoning_content"), AText (TextContent "answer" Nothing)] StopStop
        body <- payloadOf model (contextOf (Just "sys") [user "first", MAssistant assistant, user "second"] []) id
        (firstAssistant body >>= field "reasoning_content") @?= Just "internal reasoning"
    , testCase "请求的 model 是目录 id" do
        model <- azureDeepSeek
        captured <- direct defaultBody model sysHi id
        field "model" (capBody captured) @?= Just "deepseek-v4-pro"
        amModel (capMessage captured) @?= "deepseek-v4-pro"
    ]

-- OpenRouter 上推理必选的模型的映射（上游 getOpenRouterThinkingLevelMap 的结果）。
mandatoryMap :: ThinkingLevelMap
mandatoryMap =
  Map.fromList [(MTLOff, Nothing), (MTLLevel TLMinimal, Nothing), (MTLLevel TLLow, Just "low"), (MTLLevel TLMedium, Nothing), (MTLLevel TLHigh, Just "high"), (MTLLevel TLXhigh, Nothing), (MTLLevel TLMax, Just "max")]

stealthModel :: Maybe ThinkingLevelMap -> Model 'OpenAICompletions
stealthModel levelMap =
  withCompat (compatWith \c -> c {ocThinkingFormat = Just FormatOpenRouter}) $
    withFields (\f -> f {mfReasoning = True, mfThinkingLevelMap = levelMap}) (customModel "openrouter" "stealth/ox-alpha" "https://example.invalid/v1")

usageWithCost :: Double -> Usage
usageWithCost total = zeroUsage {usageInput = 1, usageOutput = 1, usageTotalTokens = 2, usageCost = Cost 0.25 0.75 0 0 total Nothing}

openRouterTests :: TestTree
openRouterTests =
  testGroup
    "OpenRouter"
    [ testCase "推理必选的模型在后台调用不请求时省略 reasoning" do
        body <- simplePayload (stealthModel (Just mandatoryMap)) (contextOf Nothing [user "Hello"] []) id
        field "reasoning" body @?= Nothing
    , testCase "仍然发送显式选择的努力等级" do
        body <- simplePayload (stealthModel (Just mandatoryMap)) (contextOf Nothing [user "Hello"] []) (withReasoning (Just TLLow))
        field "reasoning" body @?= Just (A.object [("effort", "low")])
    , testCase "可选推理的模型继续显式关闭推理" do
        body <- simplePayload (stealthModel Nothing) (contextOf Nothing [user "Hello"] []) id
        field "reasoning" body @?= Just (A.object [("effort", "none")])
    , testCase "按提供商或端点识别 OpenRouter" do
        isOpenRouterTarget "openrouter" "https://example.com" @?= True
        isOpenRouterTarget "openrouter-work" "https://openrouter.ai/api/v1" @?= True
        isOpenRouterTarget "custom" "https://example.com/v1" @?= False
    , testCase "非 BYOK 用 OpenRouter 报告的成本" do
        let cost = applyOpenRouterReportedCost (usageCost (usageWithCost 1)) (OpenRouterUsageAccounting (Just 0) (Just False) (Just (OpenRouterCostDetails (Just 0) (Just 0) (Just 0))))
        (costTotal cost, costTotalFromProvider cost) @?= (0, Just True)
    , testCase "BYOK 加上上游推理成本" do
        let cost = applyOpenRouterReportedCost (usageCost (usageWithCost 1)) (OpenRouterUsageAccounting (Just 0.1) (Just True) (Just (OpenRouterCostDetails (Just 0.9) (Just 0.6) (Just 0.3))))
        (costTotal cost, costTotalFromProvider cost) @?= (1, Just True)
    , testCase "上游总额缺席时用提示与补全之和" do
        let cost = applyOpenRouterReportedCost (usageCost (usageWithCost 1)) (OpenRouterUsageAccounting (Just 0.1) (Just True) (Just (OpenRouterCostDetails Nothing (Just 0.6) (Just 0.3))))
        assertBool (show (costTotal cost)) (abs (costTotal cost - 1) < 1e-9)
        costTotalFromProvider cost @?= Just True
    , testCase "计费信息不完整时保留目录总额" do
        let base = (usageCost (usageWithCost 1)) {costTotalFromProvider = Just False}
            once = applyOpenRouterReportedCost base (OpenRouterUsageAccounting Nothing (Just False) Nothing)
            twice = applyOpenRouterReportedCost once (OpenRouterUsageAccounting (Just 0.1) (Just True) Nothing)
        (costTotal twice, costTotalFromProvider twice) @?= (1, Just False)
    , testCase "流式用量里的上游总额缺席时不用提示与补全之和" do
        let usage = A.object [("prompt_tokens", A.Number 10), ("completion_tokens", A.Number 2), ("cost", A.Number 0.1), ("is_byok", A.Bool True), ("cost_details", A.object [("upstream_inference_prompt_cost", A.Number 0.6), ("upstream_inference_completions_cost", A.Number 0.3)])]
        captured <- simple [sseBody [A.object [("id", "x"), ("choices", A.toJSON [A.object [("delta", A.object [("content", "ok")]), ("finish_reason", "stop")]]), ("usage", usage)]]] openRouterAuto hi id
        costTotalFromProvider (usageCost (amUsage (capMessage captured))) @?= Just False
    ]

samplingModel :: Maybe JsonObject -> Model 'OpenAICompletions
samplingModel params =
  withFields (\f -> f {mfSamplingParams = params, mfMaxTokens = 16384}) (customModel "custom-provider" "custom-model" "http://127.0.0.1:9/v1")

obj :: [(A.Key, A.Value)] -> JsonObject
obj = KeyMap.fromList

samplingTests :: TestTree
samplingTests =
  testGroup
    "采样参数"
    [ testCase "请求的采样参数并入请求体" do
        body <- payloadOf (samplingModel Nothing) hello \o -> o {streamSamplingParams = Just (obj [("top_p", A.Number 0.95), ("top_k", A.Number 0), ("min_p", A.Number 0)])}
        map (`field` body) ["top_p", "top_k", "min_p"] @?= [Just (A.Number 0.95), Just (A.Number 0), Just (A.Number 0)]
    , testCase "都没有设置时不发送" do
        body <- payloadOf (samplingModel Nothing) hello id
        (field "temperature" body, field "top_p" body) @?= (Nothing, Nothing)
    , testCase "直接调用也应用模型的采样参数，请求的键优先（#9506）" do
        body <- payloadOf (samplingModel (Just (obj [("top_p", A.Number 0.95), ("min_p", A.Number 0.05)]))) hello \o -> o {streamSamplingParams = Just (obj [("top_p", A.Number 0.5)])}
        (field "top_p" body, field "min_p" body) @?= (Just (A.Number 0.5), Just (A.Number 0.05))
    , testCase "统一接口传递请求的采样参数" do
        body <- simplePayload (samplingModel Nothing) hello \o -> o {streamSamplingParams = Just (obj [("top_p", A.Number 0.5)])}
        field "top_p" body @?= Just (A.Number 0.5)
    , testCase "生效思考等级的参数覆盖模型默认值" do
        let model =
              withFields
                (\f -> f {mfReasoning = True, mfThinkingLevelMap = Just (Map.fromList [(MTLLevel TLLow, Nothing), (MTLLevel TLMedium, Nothing)]), mfSamplingParamsByThinkingLevel = Just (Map.fromList [(MTLLevel TLHigh, obj [("temperature", A.Number 0.8), ("top_k", A.Number 64)])])})
                (samplingModel (Just (obj [("temperature", A.Number 1), ("top_p", A.Number 0.95)])))
        body <- simplePayload model hello (withReasoning (Just TLLow))
        map (`field` body) ["temperature", "top_p", "top_k"] @?= [Just (A.Number 0.8), Just (A.Number 0.95), Just (A.Number 64)]
    , testCase "推理关闭时用 off 的参数" do
        let model = withFields (\f -> f {mfSamplingParamsByThinkingLevel = Just (Map.fromList [(MTLOff, obj [("temperature", A.Number 0.7)])])}) (samplingModel Nothing)
        body <- simplePayload model hello id
        field "temperature" body @?= Just (A.Number 0.7)
    , testCase "流选项的键覆盖思考等级的键" do
        let model = withFields (\f -> f {mfReasoning = True, mfSamplingParamsByThinkingLevel = Just (Map.fromList [(MTLLevel TLLow, obj [("temperature", A.Number 0.6), ("top_p", A.Number 0.95)])])}) (samplingModel Nothing)
        body <- simplePayload model hello \o -> (withReasoning (Just TLLow) o) {streamSamplingParams = Just (obj [("top_p", A.Number 0.5)])}
        (field "temperature" body, field "top_p" body) @?= (Just (A.Number 0.6), Just (A.Number 0.5))
    , testCase "直接调用时思考等级的参数位于模型与请求之间" do
        let model = withFields (\f -> f {mfReasoning = True, mfSamplingParamsByThinkingLevel = Just (Map.fromList [(MTLLevel TLLow, obj [("temperature", A.Number 0.6), ("top_k", A.Number 64)])])}) (samplingModel (Just (obj [("temperature", A.Number 1), ("top_p", A.Number 0.95)])))
        body <- payloadOf model hello \o -> (withEffort OpenAIEffortLow o) {streamSamplingParams = Just (obj [("top_p", A.Number 0.5)])}
        map (`field` body) ["temperature", "top_p", "top_k"] @?= [Just (A.Number 0.6), Just (A.Number 0.5), Just (A.Number 64)]
    , testCase "采样参数覆盖同名的请求字段" do
        body <- payloadOf (samplingModel Nothing) hello \o -> o {streamTemperature = Just 0, streamSamplingParams = Just (obj [("temperature", A.Number 1)])}
        field "temperature" body @?= Just (A.Number 1)
    ]

levelsOf :: Model 'OpenAICompletions -> [ModelThinkingLevel]
levelsOf model = getSupportedThinkingLevels (mfReasoning (modelFields model)) (mfThinkingLevelMap (modelFields model))

thinkingLevelTests :: TestTree
thinkingLevelTests =
  testGroup
    "目录模型支持的思考等级"
    [ testCase "OpenRouter GPT-5.5 Pro 只有 medium、high、xhigh" do
        model <- catalogModel "openrouter" "openai/gpt-5.5-pro"
        levelsOf model @?= map MTLLevel [TLMedium, TLHigh, TLXhigh]
    , testCase "DeepSeek V4.1 Flash 在 DeepSeek 与 OpenRouter 上是 off、low、high、max" do
        forM_ [("deepseek", "deepseek-flash"), ("openrouter", "deepseek/deepseek-v4.1-flash")] \(provider, modelId) -> do
          model <- catalogModel provider modelId
          levelsOf model @?= [MTLOff, MTLLevel TLLow, MTLLevel TLHigh, MTLLevel TLMax]
    , testCase "opencode-go 上的 DeepSeek V4.1 Flash 是 low、high、max" do
        model <- catalogModel "opencode-go" "deepseek-v4.1-flash"
        levelsOf model @?= map MTLLevel [TLLow, TLHigh, TLMax]
    , testCase "Moonshot Kimi K2.7 Code 没有 off" do
        forM_ ["moonshotai", "moonshotai-cn"] \provider -> do
          model <- catalogModel provider "kimi-k2.7-code"
          levelsOf model @?= map MTLLevel [TLMinimal, TLLow, TLMedium, TLHigh]
    , testCase "Kimi K3 与 Kimi Coding K3 是 low、high、max" do
        forM_ [("moonshotai", "kimi-k3"), ("moonshotai-cn", "kimi-k3"), ("kimi-coding", "k3")] \(provider, modelId) -> do
          model <- catalogModel provider modelId
          levelsOf model @?= map MTLLevel [TLLow, TLHigh, TLMax]
    , testCase "OpenRouter 上的 DeepSeek V4 Flash 是 off、high、xhigh" do
        model <- catalogModel "openrouter" "deepseek/deepseek-v4-flash"
        levelsOf model @?= [MTLOff, MTLLevel TLHigh, MTLLevel TLXhigh]
    , testCase "统一接口把 xhigh 钳制到模型支持的等级" do
        model <- catalogModel "github-copilot" "gemini-4-argon"
        body <- reasoningPayload model (Just TLXhigh)
        field "reasoning_effort" body @?= Just "high"
    ]
