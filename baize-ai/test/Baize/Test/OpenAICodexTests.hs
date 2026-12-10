{-# LANGUAGE DataKinds #-}

-- OpenAI Codex Responses 的测试：SSE 与 WebSocket 两种传输、重试、续接与回退。
-- 移植自上游 test/openai-codex-stream.test.ts 与 openai-responses-input-transformations.test.ts
-- 里 Codex 的用例。WebSocket 用假的连接，睡眠与时钟用可替换的钩子，测试不等真实的时间。
module Baize.Test.OpenAICodexTests (tests) where

import Baize.Abort
import Baize.Api (ApiKind (..))
import Baize.Api.OpenAICodexResponses
import Baize.Compat (OpenAIResponsesCompat (..), emptyOpenAIResponsesCompat)
import Baize.Diagnostic (AssistantMessageDiagnostic (..))
import Baize.EventStream
import Baize.Fetch
import Baize.Identity (formatUserAgent)
import Baize.Json (objectFromList)
import Baize.ModelSchema
import Baize.Options
import Baize.Test.OpenAIResponsesTests (assistantFrom, at, atKey, codexModelWith, j, levelMap, listOf, tool, userText)
import Baize.Test.Support
import Baize.Time (nowMillis)
import Baize.Types
import qualified Codec.Compression.Zstd as Z
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

-- 账户 acc_test、account-a、account-b 的假令牌：载荷是 {"https://api.openai.com/auth": {"chatgpt_account_id": …}}。
tokenAccTest, tokenAccountA, tokenAccountB :: Text
tokenAccTest = "aaa.eyJodHRwczovL2FwaS5vcGVuYWkuY29tL2F1dGgiOiB7ImNoYXRncHRfYWNjb3VudF9pZCI6ICJhY2NfdGVzdCJ9fQ==.bbb"
tokenAccountA = "aaa.eyJodHRwczovL2FwaS5vcGVuYWkuY29tL2F1dGgiOiB7ImNoYXRncHRfYWNjb3VudF9pZCI6ICJhY2NvdW50LWEifX0=.bbb"
tokenAccountB = "aaa.eyJodHRwczovL2FwaS5vcGVuYWkuY29tL2F1dGgiOiB7ImNoYXRncHRfYWNjb3VudF9pZCI6ICJhY2NvdW50LWIifX0=.bbb"

codexUrl :: Text
codexUrl = "https://chatgpt.com/backend-api/codex/responses"

-- 模型

codexModel :: Text -> Model 'OpenAICodexResponses
codexModel modelId = codexModelWith modelId Nothing id

gpt51Codex :: Model 'OpenAICodexResponses
gpt51Codex = codexModel "gpt-5.1-codex"

-- 事件

-- 上游 buildSSEPayload 的事件。
helloEvents :: Text -> Maybe Bool -> [A.Value]
helloEvents status endTurn =
  [ j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"status\":\"in_progress\",\"content\":[]}}"
  , j "{\"type\":\"response.content_part.added\",\"part\":{\"type\":\"output_text\",\"text\":\"\"}}"
  , j "{\"type\":\"response.output_text.delta\",\"delta\":\"Hello\"}"
  , j "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"status\":\"completed\",\"content\":[{\"type\":\"output_text\",\"text\":\"Hello\"}]}}"
  , A.object
      [ ("type", if status == "incomplete" then "response.incomplete" else "response.completed")
      , ( "response"
        , A.object $
            [ ("status", A.String status)
            , ("incomplete_details", if status == "incomplete" then j "{\"reason\":\"max_output_tokens\"}" else A.Null)
            , ("usage", j "{\"input_tokens\":5,\"output_tokens\":3,\"total_tokens\":8,\"input_tokens_details\":{\"cached_tokens\":0}}")
            ]
              ++ [("end_turn", A.Bool value) | Just value <- [endTurn]]
        )
      ]
  ]

helloSse :: B.ByteString
helloSse = sseBody (helloEvents "completed" Nothing)

textOf :: AssistantMessage -> Maybe Text
textOf message = case [txText block | AText block <- amContent message] of
  (value : _) -> Just value
  [] -> Nothing

-- 传输

-- 一个可编程的假传输：每次请求交给『respond』，它给出状态、响应头与响应体的块。
-- 响应体的块读完之后，『hang』为 True 时读取阻塞到取消信号触发（模拟一直开着的响应体）。
-- 记录请求体时，带 Content-Encoding: zstd 的请求先解压，所以断言看到的总是原始 JSON。
data FakeHttp = FakeHttp
  { httpRequests :: IORef [RecordedRequest]
  , httpFetch :: Fetch
  }

fakeHttp :: (Int -> HttpRequest -> IO (Int, [(Text, Text)], [B.ByteString], Bool)) -> IO FakeHttp
fakeHttp respond = do
  recorded <- newIORef []
  pure (FakeHttp recorded (recordAndRespond recorded respond))

-- 记下一次请求，再把它交给『respond』并按给出的块回放响应体。
-- 记录请求体时，带 Content-Encoding: zstd 的请求先解压，所以断言看到的总是原始 JSON。
recordAndRespond :: IORef [RecordedRequest] -> (Int -> HttpRequest -> IO (Int, [(Text, Text)], [B.ByteString], Bool)) -> Fetch
recordAndRespond recorded respond = Fetch $ \request -> do
  let raw = requestBody request
      bodyBytes
        | lookup "content-encoding" [(T.toLower name, value) | (name, value) <- requestHeaders request] == Just "zstd" =
            case Z.decompress raw of
              Z.Decompress plain -> plain
              Z.Error message -> error ("测试里的假传输无法解压 zstd 请求体: " ++ message)
              Z.Skip -> error "测试里的假传输收到空的 zstd 请求体"
        | otherwise = raw
  index <- length <$> readIORef recorded
  modifyIORef' recorded (++ [RecordedRequest (requestMethod request) (requestUrl request) (requestHeaders request) (fromMaybe A.Null (A.decodeStrict bodyBytes))])
  (status, headers, chunks, hang) <- respond (index + 1) request
  remaining <- newIORef chunks
  pure
    HttpResponse
      { responseStatusCode = status
      , responseStatusText = ""
      , responseHeaderList = headers
      , responseReadChunk = do
          next <- atomicModifyIORef' remaining nextChunk
          case next of
            Just chunk -> pure chunk
            Nothing
              | hang -> waitAborted (requestSignal request) >> pure B.empty
              | otherwise -> pure B.empty
      , responseClose = pure ()
      }

-- 取出下一块响应体；没有剩余的块时为 Nothing。
nextChunk :: [B.ByteString] -> ([B.ByteString], Maybe B.ByteString)
nextChunk [] = ([], Nothing)
nextChunk (chunk : rest) = (rest, Just chunk)

-- 每次都回答同样的 SSE。
sseHttp :: B.ByteString -> IO FakeHttp
sseHttp payload = fakeHttp (\_ _ -> pure (200, [("content-type", "text/event-stream")], [payload], False))

-- 假的 WebSocket 服务端：记下每次连接的请求头、每次发送与关闭。
data FakeServer = FakeServer
  { serverConnections :: IORef Int
  , serverHeaders :: IORef [[(Text, Text)]]
  , serverSent :: IORef [(Int, A.Value)]
  , serverClosed :: IORef [Int]
  }

newFakeServer :: IO FakeServer
newFakeServer = FakeServer <$> newIORef 0 <*> newIORef [] <*> newIORef [] <*> newIORef []

-- 连接立刻打开；每次发送交给『respond』（连接编号、全部发送里的序号、请求体），它给出要推送的事件。
fakeConnector :: FakeServer -> (Int -> Int -> A.Value -> IO [SocketEvent]) -> WebSocketConnector
fakeConnector server respond _ headers = do
  connectionId <- atomicModifyIORef' (serverConnections server) (\n -> (n + 1, n + 1))
  modifyIORef' (serverHeaders server) (++ [headers])
  queue <- newTQueueIO
  open <- newTVarIO True
  pure
    CodexSocket
      { socketSend = \text -> do
          let value = fromMaybe A.Null (A.decodeStrict (TE.encodeUtf8 text))
          index <- atomicModifyIORef' (serverSent server) (\sent -> (sent ++ [(connectionId, value)], length sent + 1))
          events <- respond connectionId index value
          atomically (mapM_ (writeTQueue queue) events)
      , socketNext = readTQueue queue
      , socketClose = \_ _ -> do
          atomically (writeTVar open False)
          modifyIORef' (serverClosed server) (++ [connectionId])
      , socketIsOpen = readTVarIO open
      }

wsMessage :: A.Value -> SocketEvent
wsMessage = SocketMessage . TE.decodeUtf8 . BL.toStrict . A.encode

completedMessage :: Text -> SocketEvent
completedMessage responseId =
  wsMessage (A.object [("type", "response.completed"), ("response", A.object [("id", A.String responseId), ("status", "completed"), ("usage", j "{\"input_tokens\":5,\"output_tokens\":3,\"total_tokens\":8}")])])

-- 不连接网络、不睡眠的钩子。睡眠的毫秒数记在给定的列表里。
testHooks :: WebSocketConnector -> IORef [Int] -> CodexHooks
testHooks connector sleeps = CodexHooks connector (\_ ms -> modifyIORef' sleeps (++ [ms])) nowMillis

noWebSocket :: WebSocketConnector
noWebSocket _ _ = ioError (userError "unexpected websocket")

-- 选项

codexOptions :: Fetch -> Text -> ApiStreamOptions 'OpenAICodexResponses
codexOptions fetch token =
  (streamOptions (OpenAICodexResponsesExtra Nothing Nothing Nothing Nothing Nothing))
    { streamBase = defaultRequestOptions {prApiKey = Just token, prFetch = Just fetch}
    , streamTransport = Just TransportSse
    }

withBase :: (ProviderRequestOptions -> ProviderRequestOptions) -> StreamOptions ext -> StreamOptions ext
withBase f options = options {streamBase = f (streamBase options)}

withExtra :: (ext -> ext) -> StreamOptions ext -> StreamOptions ext
withExtra f options = options {streamExtra = f (streamExtra options)}

sayHello :: TranscriptContext
sayHello = normalizeContext (Context (Just "You are a helpful assistant.") [userText "Say hello"] [])

runCodex :: CodexHooks -> Model 'OpenAICodexResponses -> TranscriptContext -> ApiStreamOptions 'OpenAICodexResponses -> IO AssistantMessage
runCodex hooks model context options = streamOpenAICodexResponsesWith hooks model context options >>= streamResult

-- 用 SSE 发一次请求。
sseOnce :: Model 'OpenAICodexResponses -> TranscriptContext -> (ApiStreamOptions 'OpenAICodexResponses -> ApiStreamOptions 'OpenAICodexResponses) -> IO (AssistantMessage, [RecordedRequest])
sseOnce model context adjust = do
  http <- sseHttp helloSse
  sleeps <- newIORef []
  result <- runCodex (testHooks noWebSocket sleeps) model context (adjust (codexOptions (httpFetch http) tokenAccTest))
  requests <- readIORef (httpRequests http)
  pure (result, requests)

header :: Text -> RecordedRequest -> Maybe Text
header name request = lookup (T.toLower name) [(T.toLower key, value) | (key, value) <- recordedHeaders request]

body :: Text -> RecordedRequest -> Maybe A.Value
body key = atKey key . recordedBody

-- 输入条目的摘要：角色，configuration_update 带上它的努力等级。
summarizeInput :: A.Value -> [Text]
summarizeInput value =
  [ case (atKey "type" item, at ["reasoning", "effort"] item, atKey "role" item) of
      (Just "configuration_update", Just (A.String effort), _) -> "configuration_update:" <> effort
      (_, _, Just (A.String role)) -> role
      (Just (A.String kind), _, _) -> kind
      _ -> ""
  | item <- listOf (atKey "input" value)
  ]

tests :: TestTree
tests =
  testGroup
    "OpenAI Codex Responses"
    [ sseTests
    , requestBodyTests
    , retryTests
    , webSocketTests
    ]

-- SSE

sseTests :: TestTree
sseTests =
  testGroup
    "SSE"
    [ testCase "SSE 请求体用 zstd 压缩，并声明 Content-Encoding: zstd" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) tokenAccTest)
        textOf result @?= Just "Hello"
        [request] <- readIORef (httpRequests http)
        lookup "content-encoding" (map (\(name, value) -> (T.toLower name, value)) (recordedHeaders request)) @?= Just "zstd"
        atKey "model" (recordedBody request) @?= Just (A.String "gpt-5.1-codex")
    , testCase "流式 SSE 回复并转发原始的提供商事件" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        events <- newIORef []
        let options = (codexOptions (httpFetch http) tokenAccTest) {streamOnProviderStreamEvent = Just (\event model -> modifyIORef' events (++ [(atKey "type" event, modelInfoId model)]))}
        stream' <- streamOpenAICodexResponsesWith (testHooks noWebSocket sleeps) gpt51Codex sayHello options
        open <- expectStarted stream'
        (blocks, outcome) <- readAll open
        assertBool "有文本增量" ("text_delta" `elem` blockKinds blocks)
        case outcome of
          StreamDone DoneStop final -> textOf final @?= Just "Hello"
          _ -> assertFailure "期望正常结束"
        readIORef events
          >>= (@?= [(Just (A.String kind), "gpt-5.1-codex") | kind <- ["response.output_item.added", "response.content_part.added", "response.output_text.delta", "response.output_item.done", "response.completed"]])
        [request] <- readIORef (httpRequests http)
        recordedUrl request @?= codexUrl
        header "Authorization" request @?= Just ("Bearer " <> tokenAccTest)
        header "chatgpt-account-id" request @?= Just "acc_test"
        header "OpenAI-Beta" request @?= Just "responses=experimental"
        header "originator" request @?= Just "pi"
        header "User-Agent" request @?= Just (formatUserAgent Nothing)
        header "accept" request @?= Just "text/event-stream"
        header "x-api-key" request @?= Nothing
    , testCase "处理末尾没有空行的终止事件（#9047）" $ do
        let payload = TE.encodeUtf8 (T.stripEnd (TE.decodeUtf8 helloSse))
        http <- sseHttp payload
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) tokenAccTest)
        amStopReason result @?= StopStop
        textOf result @?= Just "Hello"
    , testCase "响应体一直开着时在 response.completed 之后结束，并记下 end_turn" $ do
        http <- fakeHttp (\_ _ -> pure (200, [], [sseBody (helloEvents "completed" (Just False)) <> "data: [DONE]\n\n"], True))
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) tokenAccTest)
        textOf result @?= Just "Hello"
        amStopReason result @?= StopStop
        amEndTurn result @?= Just False
    , testCase "响应体一直开着时 response.incomplete 映射成 length" $ do
        http <- fakeHttp (\_ _ -> pure (200, [], [sseBody (helloEvents "incomplete" Nothing)], True))
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) tokenAccTest)
        textOf result @?= Just "Hello"
        amStopReason result @?= StopLength
    , testCase "响应头在超时之内没到时中止 SSE 请求" $ do
        calls <- newIORef (0 :: Int)
        let fetch = Fetch $ \request -> do
              modifyIORef' calls (+ 1)
              waitAborted (requestSignal request)
              ioError (userError "unreachable")
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (withBase (\b -> b {prTimeoutMs = Just 10}) (codexOptions fetch tokenAccTest))
        readIORef calls >>= (@?= 1)
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "Codex SSE response headers timed out after 10ms"
    , testCase "响应头到达之后取消会中止读取响应体" $ do
        let first =
              sseBody
                [ j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"status\":\"in_progress\",\"content\":[]}}"
                , j "{\"type\":\"response.output_text.delta\",\"delta\":\"one\"}"
                ]
        http <- fakeHttp (\_ _ -> pure (200, [], [first], True))
        controller <- newAbortController
        sleeps <- newIORef []
        let options = withBase (\b -> b {prSignal = Just (controllerSignal controller)}) (codexOptions (httpFetch http) tokenAccTest)
        stream' <- streamOpenAICodexResponsesWith (testHooks noWebSocket sleeps) gpt51Codex sayHello options
        open <- expectStarted stream'
        let loop acc =
              awaitNext open >>= \case
                BlockUpdate block -> do
                  when (blockKind block == TextDelta "one") (abort (controllerSignal controller))
                  loop (block : acc)
                StreamEnded outcome -> pure (reverse acc, outcome)
        (blocks, outcome) <- loop []
        case outcome of
          StreamError ErrorAborted final -> amErrorMessage final @?= Just "Request was aborted"
          _ -> assertFailure "期望以取消结束"
        [delta | BlockEvent {blockKind = TextDelta delta} <- blocks] @?= ["one"]
    , testCase "带会话时设置 session-id、x-client-request-id 与 prompt_cache_key" $ do
        (_, [request]) <- sseOnce gpt51Codex sayHello (\o -> o {streamSessionId = Just "test-session-123"})
        header "session-id" request @?= Just "test-session-123"
        header "session_id" request @?= Nothing
        header "x-client-request-id" request @?= Just "test-session-123"
        body "prompt_cache_key" request @?= Just "test-session-123"
    , testCase "cacheRetention none 时不带缓存亲和" $ do
        (_, [request]) <- sseOnce gpt51Codex sayHello (\o -> o {streamSessionId = Just "one-off-summary", streamCacheRetention = Just CacheNone})
        header "session-id" request @?= Nothing
        header "x-client-request-id" request @?= Nothing
        body "prompt_cache_key" request @?= Nothing
    , testCase "没有会话时不设置会话请求头" $ do
        (_, [request]) <- sseOnce gpt51Codex sayHello id
        header "session-id" request @?= Nothing
        header "x-client-request-id" request @?= Nothing
    , testCase "prompt_cache_key 与 session-id 截到 64 个字符" $ do
        (_, [request]) <- sseOnce gpt51Codex sayHello (\o -> o {streamSessionId = Just (T.replicate 67 "x")})
        body "prompt_cache_key" request @?= Just (A.String (T.replicate 64 "x"))
        header "session-id" request @?= Just (T.replicate 64 "x")
        header "x-client-request-id" request @?= Just (T.replicate 64 "x")
    , testCase "模型与调用方的请求头覆盖 originator 与 User-Agent，认证不能被覆盖" $ do
        let model = codexModelWith "gpt-5.1-codex" Nothing (\f -> f {mfHeaders = [("originator", "my-app")]})
        (_, [request]) <-
          sseOnce model sayHello $
            withBase (\b -> b {prHeaders = Just (ProviderHeaders [("user-agent", Just "my-app/1.0"), ("Authorization", Just "Bearer ignored")])})
        header "originator" request @?= Just "my-app"
        header "User-Agent" request @?= Just "my-app/1.0"
        header "Authorization" request @?= Just ("Bearer " <> tokenAccTest)
    , testCase "Codex 在 response.done 里报告的推理移除也被记下" $ do
        let terminal = j "{\"type\":\"response.done\",\"response\":{\"id\":\"resp_codex\",\"status\":\"completed\",\"output\":[],\"input_transformations\":[{\"type\":\"reasoning\",\"id\":\"rs_edited\",\"action\":\"removed\",\"reason\":\"prefix_mismatch\"},{\"type\":\"reasoning\",\"id\":\"rs_old_turn\",\"action\":\"removed\",\"reason\":\"turn_boundary\"}]}}"
        http <- sseHttp (sseBody [terminal])
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) (codexModel "gpt-6.2-sol") (normalizeContext (Context Nothing [userText "Hello"] [])) (codexOptions (httpFetch http) tokenAccTest)
        amStopReason result @?= StopStop
        map diagType (fromMaybe [] (amDiagnostics result)) @?= ["openai_input_transformations"]
        map diagDetails (fromMaybe [] (amDiagnostics result))
          @?= [Just (objectFromList [("transformations", j "[{\"type\":\"reasoning\",\"id\":\"rs_edited\",\"action\":\"removed\",\"reason\":\"prefix_mismatch\"}]")])]
    , testCase "无法解析的令牌在请求之前失败" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) "not-a-jwt")
        amErrorMessage result @?= Just "Failed to extract accountId from token"
        readIORef (httpRequests http) >>= (@?= 0) . length
    ]

-- 请求体

requestBodyTests :: TestTree
requestBodyTests =
  testGroup
    "请求体"
    [ testCase "统一接口保留 gpt-5.5 的 xhigh 努力等级" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        let model = codexModelWith "gpt-5.5" Nothing (\f -> f {mfThinkingLevelMap = levelMap [("xhigh", Just "xhigh")]})
            options = (streamOptions (SimpleExtra Nothing (Just TLXhigh) Nothing Nothing)) {streamBase = defaultRequestOptions {prApiKey = Just tokenAccTest, prFetch = Just (httpFetch http)}, streamTransport = Just TransportSse}
        _ <- streamOpenAICodexResponsesSimpleWith (testHooks noWebSocket sleeps) model sayHello options >>= streamResult
        [request] <- readIORef (httpRequests http)
        body "reasoning" request @?= Just (j "{\"effort\":\"xhigh\",\"summary\":\"auto\"}")
    , testCase "转发 required 工具选择" $ do
        let context = normalizeContext (Context Nothing [userText "Do not call ping."] [tool "ping" [("value", "string")] ["value"] Nothing])
        (_, [request]) <- sseOnce (codexModel "gpt-5.5") context (withExtra (\e -> e {ocToolChoice = Just ResponseToolRequired}))
        body "tool_choice" request @?= Just "required"
    , testCase "系统提示作为开头的 developer 条目，而不是 instructions（#12273）" $ do
        let model = codexModel "gpt-6.2-sol"
            userItem = j "{\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Say hello\"}]}"
        (_, [withPrompt]) <- sseOnce model (normalizeContext (Context (Just "Be terse.") [userText "Say hello"] [])) id
        (_, [withoutPrompt]) <- sseOnce model (normalizeContext (Context Nothing [userText "Say hello"] [])) id
        body "instructions" withPrompt @?= Nothing
        listOf (body "input" withPrompt) @?= [j "{\"role\":\"developer\",\"content\":\"Be terse.\"}", userItem]
        listOf (body "input" withoutPrompt) @?= [userItem]
    , testCase "重建起始的请求努力等级，只发等级变化（#12269、#12361）" $ do
        let model = codexModelWith "gpt-6.2-sol" (Just emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just True}) id
        historyRef <- newIORef []
        bodies <- newIORef []
        forM_ [OpenAIEffortHigh, OpenAIEffortHigh, OpenAIEffortLow, OpenAIEffortLow] $ \effort -> do
          modifyIORef' historyRef (++ [userText "Again"])
          history <- readIORef historyRef
          (reply, [request]) <- sseOnce model (normalizeContext (Context Nothing history [])) (withExtra (\e -> e {ocReasoningEffort = Just effort}))
          amProviderThinkingLevel reply @?= Just (if effort == OpenAIEffortHigh then "high" else "low")
          modifyIORef' historyRef (++ [MAssistant reply])
          modifyIORef' bodies (++ [recordedBody request])
        sent <- readIORef bodies
        map (atKey "reasoning") sent @?= replicate 4 (Just (j "{\"effort\":\"high\",\"summary\":\"auto\"}"))
        map summarizeInput sent
          @?= [ ["user"]
              , ["user", "assistant", "user"]
              , ["user", "assistant", "user", "assistant", "user", "configuration_update:low"]
              , ["user", "assistant", "user", "assistant", "user", "configuration_update:low", "assistant", "user"]
              ]
    , testCase "只用所请求模型保留下来的回复确定起点" $ do
        let compat = Just emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just True}
            model = codexModelWith "gpt-6-sol" compat id
            other = codexModelWith "gpt-6-luna" compat id
            user = userText "Again"
            effort e = withExtra (\x -> x {ocReasoningEffort = Just e})
        (first, [r1]) <- sseOnce other (normalizeContext (Context Nothing [user] [])) (effort OpenAIEffortLow)
        let history = [user, MAssistant first, user]
        (second, [r2]) <- sseOnce model (normalizeContext (Context Nothing history [])) (effort OpenAIEffortHigh)
        (_, [r3]) <- sseOnce model (normalizeContext (Context Nothing (history ++ [MAssistant second, user]) [])) (effort OpenAIEffortLow)
        (_, [r4]) <- sseOnce model (normalizeContext (Context Nothing [user] [])) (effort OpenAIEffortLow)
        map (at ["reasoning", "effort"] . recordedBody) [r1, r2, r3, r4] @?= map (Just . A.String) ["low", "high", "high", "low"]
    , testCase "关闭（省略推理选项）作为请求的起点" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        let model = codexModelWith "gpt-6-sol" (Just emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just True}) (\f -> f {mfThinkingLevelMap = levelMap [("off", Just "none")]})
            options = (streamOptions (SimpleExtra Nothing Nothing Nothing Nothing)) {streamBase = defaultRequestOptions {prApiKey = Just tokenAccTest, prFetch = Just (httpFetch http)}, streamTransport = Just TransportSse}
        result <- streamOpenAICodexResponsesSimpleWith (testHooks noWebSocket sleeps) model (normalizeContext (Context Nothing [userText "Say hello"] [])) options >>= streamResult
        amProviderThinkingLevel result @?= Just "none"
        [request] <- readIORef (httpRequests http)
        body "reasoning" request @?= Just (j "{\"effort\":\"none\",\"summary\":\"auto\"}")
        summarizeInput (recordedBody request) @?= ["user"]
    , testCase "没有 supportsMidConvoEffort 时等级作为 reasoning.effort 发送" $ do
        (result, [request]) <- sseOnce (codexModel "gpt-5.6-sol") (normalizeContext (Context Nothing [userText "Say hello"] [])) (withExtra (\e -> e {ocReasoningEffort = Just OpenAIEffortHigh}))
        amProviderThinkingLevel result @?= Nothing
        body "reasoning" request @?= Just (j "{\"effort\":\"high\",\"summary\":\"auto\"}")
        summarizeInput (recordedBody request) @?= ["user"]
    , testCase "maxTokens 作为 max_output_tokens 发送，至少 16，模型声明不支持时不发" $ do
        let context = normalizeContext (Context Nothing [userText "Say hello"] [])
        (_, [five]) <- sseOnce (codexModel "gpt-6.2-sol") context (\o -> o {streamMaxTokens = Just 5000})
        (_, [four]) <- sseOnce (codexModel "gpt-6.2-sol") context (\o -> o {streamMaxTokens = Just 4})
        (_, [none']) <- sseOnce (codexModelWith "gpt-6.2-sol" (Just emptyOpenAIResponsesCompat {orSupportsMaxOutputTokens = Just False}) id) context (\o -> o {streamMaxTokens = Just 5000})
        body "max_output_tokens" five @?= Just (A.Number 5000)
        body "max_output_tokens" four @?= Just (A.Number 16)
        body "max_output_tokens" none' @?= Nothing
    , testCase "显式设置严格模式：普通工具为 null，约束采样的工具为 true" $ do
        let context =
              normalizeContext
                ( Context
                    Nothing
                    [userText "Use a tool"]
                    [ tool "optional" [("value", "string")] ["value"] Nothing
                    , tool "strict" [("value", "string")] ["value"] (Just (JsonSchemaStrict StrictPrefer))
                    ]
                )
        (_, [request]) <- sseOnce (codexModel "gpt-5.5") context id
        [(atKey "type" t, atKey "name" t, atKey "strict" t) | t <- listOf (body "tools" request)]
          @?= [(Just "function", Just "optional", Just A.Null), (Just "function", Just "strict", Just (A.Bool True))]
    , testCase "minimal 努力等级按映射钳制到 low" $
        forM_ ["gpt-5.3-codex", "gpt-5.4", "gpt-5.5"] $ \modelId -> do
          let model = codexModelWith modelId Nothing (\f -> f {mfThinkingLevelMap = levelMap [("minimal", Just "low")]})
          (_, [request]) <- sseOnce model sayHello (withExtra (\e -> e {ocReasoningEffort = Just OpenAIEffortMinimal}))
          body "reasoning" request @?= Just (j "{\"effort\":\"low\",\"summary\":\"auto\"}")
    , testCase "Codex 回显 default 时按客户端发出的服务层级计价" $
        forM_ [("gpt-5.1-codex", TierFlex, 0.5), ("gpt-5.1-codex", TierPriority, 2), ("gpt-5.5", TierFlex, 0.5), ("gpt-5.5", TierPriority, 2.5)] $ \(modelId, tier, multiplier) -> do
          let terminal = j "{\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"service_tier\":\"default\",\"usage\":{\"input_tokens\":1000000,\"output_tokens\":1000000,\"total_tokens\":2000000,\"input_tokens_details\":{\"cached_tokens\":0}}}}"
          http <- sseHttp (sseBody (take 4 (helloEvents "completed" Nothing) ++ [terminal]))
          sleeps <- newIORef []
          let model = codexModelWith modelId Nothing (\f -> f {mfCost = zeroCost {mcInput = 1, mcOutput = 2}})
          result <- runCodex (testHooks noWebSocket sleeps) model sayHello (withExtra (\e -> e {ocServiceTier = Just (Just tier)}) (codexOptions (httpFetch http) tokenAccTest))
          let cost = usageCost (amUsage result)
          (costInput cost, costOutput cost, costTotal cost) @?= (1 * multiplier, 2 * multiplier, 3 * multiplier)
    ]

-- 重试

retryTests :: TestTree
retryTests =
  testGroup
    "SSE 重试"
    [ testCase "429 后按 retry-after 重试，成功后结束" $ do
        http <- fakeHttp $ \index _ ->
          pure $
            if index <= 3
              then (429, [("retry-after", "0")], ["{\"error\":{\"message\":\"rate limited\"}}"], False)
              else (200, [], [helloSse], False)
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (withBase (\b -> b {prMaxRetries = Just 3}) (codexOptions (httpFetch http) tokenAccTest))
        amStopReason result @?= StopStop
        readIORef (httpRequests http) >>= (@?= 4) . length
        readIORef sleeps >>= (@?= [0, 0, 0])
    , testCase "按 retry-after-ms、retry-after 秒数与 HTTP 日期等待" $ do
        now <- nowMillis
        let date = "Wed, 13 May 2026 00:00:45 GMT"
            dateNow = 1778630400000 -- 2026-05-13T00:00:00Z
        forM_
          [ ([("retry-after-ms", "1500")], 1500, now)
          , ([("retry-after", "60")], 60000, now)
          , ([("retry-after", date)], 45000, dateNow)
          ]
          $ \(headers, expected, clock) -> do
            http <- fakeHttp $ \index _ ->
              pure $
                if index == 1
                  then (429, ("content-type", "application/json") : headers, ["{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"rate limited\"}}"], False)
                  else (200, [], [helloSse], False)
            sleeps <- newIORef []
            let hooks = (testHooks noWebSocket sleeps) {codexNow = pure clock}
            result <- runCodex hooks gpt51Codex sayHello (withBase (\b -> b {prMaxRetries = Just 1}) (codexOptions (httpFetch http) tokenAccTest))
            textOf result @?= Just "Hello"
            readIORef sleeps >>= (@?= [expected])
            readIORef (httpRequests http) >>= (@?= 2) . length
    , testCase "要求的重试延迟超过上限时立刻失败" $
        forM_ [429, 503] $ \status -> do
          http <- fakeHttp (\_ _ -> pure (status, [("content-type", "application/json"), ("retry-after", "2")], ["{\"error\":{\"code\":\"temporarily_unavailable\",\"message\":\"retry later\"}}"], False))
          sleeps <- newIORef []
          result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (withBase (\b -> b {prMaxRetries = Just 3, prMaxRetryDelayMs = Just 1000}) (codexOptions (httpFetch http) tokenAccTest))
          amStopReason result @?= StopError
          amErrorMessage result @?= Just "Server requested 2s retry delay (max: 1s)"
          readIORef (httpRequests http) >>= (@?= 1) . length
    , testCase "没有重试请求头时按指数退避" $ do
        http <- fakeHttp $ \index _ ->
          pure $
            if index <= 3
              then (429, [("content-type", "application/json")], ["{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"rate limited\"}}"], False)
              else (200, [], [helloSse], False)
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (withBase (\b -> b {prMaxRetries = Just 3}) (codexOptions (httpFetch http) tokenAccTest))
        textOf result @?= Just "Hello"
        readIORef sleeps >>= (@?= [1000, 2000, 4000])
        readIORef (httpRequests http) >>= (@?= 4) . length
    , testCase "用量上限给出友好的说明且不重试" $ do
        http <- fakeHttp (\_ _ -> pure (429, [], ["{\"error\":{\"code\":\"usage_limit_reached\",\"plan_type\":\"PLUS\",\"message\":\"\"}}"], False))
        sleeps <- newIORef []
        result <- runCodex (testHooks noWebSocket sleeps) gpt51Codex sayHello (codexOptions (httpFetch http) tokenAccTest)
        amErrorMessage result @?= Just "You have hit your ChatGPT usage limit (plus plan)."
    ]

-- WebSocket

webSocketTests :: TestTree
webSocketTests =
  testGroup
    "WebSocket"
    [ testCase "统一接口转发 auto 传输与原始的提供商事件" $ do
        server <- newFakeServer
        let respond _ _ _ =
              pure (map wsMessage (take 4 (helloEvents "completed" Nothing)) ++ [wsMessage (j "{\"type\":\"response.done\",\"response\":{\"status\":\"completed\",\"end_turn\":false,\"usage\":{\"input_tokens\":5,\"output_tokens\":3,\"total_tokens\":8,\"input_tokens_details\":{\"cached_tokens\":0}}}}")])
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        events <- newIORef []
        let options =
              (streamOptions (SimpleExtra Nothing Nothing Nothing Nothing))
                { streamBase = defaultRequestOptions {prApiKey = Just tokenAccTest, prFetch = Just (httpFetch http)}
                , streamSessionId = Just "session-auto"
                , streamTransport = Just TransportAuto
                , streamOnProviderStreamEvent = Just (\event _ -> modifyIORef' events (++ [atKey "type" event]))
                }
        result <- streamOpenAICodexResponsesSimpleWith (testHooks (fakeConnector server respond) sleeps) gpt51Codex sayHello options >>= streamResult
        amEndTurn result @?= Just False
        readIORef (serverSent server) >>= (@?= 1) . length
        readIORef events >>= (@?= map (Just . A.String) ["response.output_item.added", "response.content_part.added", "response.output_text.delta", "response.output_item.done", "response.done"])
        [headers] <- readIORef (serverHeaders server)
        lookup "session-id" headers @?= Just "session-auto"
        lookup "session_id" headers @?= Nothing
        lookup "x-client-request-id" headers @?= Just "session-auto"
        lookup "openai-beta" headers @?= Just "responses_websockets=2026-02-06"
        lookup "accept" headers @?= Nothing
        readIORef (httpRequests http) >>= (@?= 0) . length
        stats <- getOpenAICodexWebSocketDebugStats "session-auto"
        (statsCachedContextRequests <$> stats, statsFullContextRequests <$> stats) @?= (Just 1, Just 1)
    , testCase "缓存的连接限定于认证的账户（#7284）" $ do
        server <- newFakeServer
        let respond _ index _ = pure [completedMessage ("resp_" <> T.pack (show index))]
        sleeps <- newIORef []
        http <- sseHttp "unexpected"
        let hooks = testHooks (fakeConnector server respond) sleeps
            options token = (codexOptions (httpFetch http) token) {streamSessionId = Just "shared-session", streamTransport = Just TransportWebsocketCached}
            empty = normalizeContext (Context Nothing [] [])
        forM_ [tokenAccountA, tokenAccountB, tokenAccountA] $ \token -> runCodex hooks gpt51Codex empty (options token)
        connected <- readIORef (serverHeaders server)
        map (lookup "chatgpt-account-id") connected @?= [Just "account-a", Just "account-b"]
        map (lookup "authorization") connected @?= [Just ("Bearer " <> tokenAccountA), Just ("Bearer " <> tokenAccountB)]
        readIORef (httpRequests http) >>= (@?= 0) . length
        stats <- getOpenAICodexWebSocketDebugStats "shared-session"
        (statsConnectionsCreated <$> stats, statsConnectionsReused <$> stats) @?= (Just 2, Just 1)
        closeOpenAICodexWebSocketSessions (Just "shared-session")
    , testCase "cacheRetention none 时用完即关的一次性连接" $ do
        server <- newFakeServer
        let respond connection _ _ = pure [completedMessage ("resp_" <> T.pack (show connection))]
        sleeps <- newIORef []
        http <- sseHttp "unexpected"
        let options = (codexOptions (httpFetch http) tokenAccTest) {streamCacheRetention = Just CacheNone, streamSessionId = Just "one-off-summary", streamTransport = Just TransportAuto}
        forM_ [1 :: Int, 2] $ \_ -> runCodex (testHooks (fakeConnector server respond) sleeps) gpt51Codex sayHello options
        readIORef (serverConnections server) >>= (@?= 2)
        readIORef (serverClosed server) >>= (@?= [1, 2])
        sent <- readIORef (serverSent server)
        map (atKey "prompt_cache_key" . snd) sent @?= [Nothing, Nothing]
        getOpenAICodexWebSocketDebugStats "one-off-summary" >>= (@?= Nothing)
        readIORef (httpRequests http) >>= (@?= 0) . length
    , testCase "连接超时之前没打开时回退到 SSE" $ do
        http <- sseHttp helloSse
        sleeps <- newIORef []
        let hanging _ _ = threadDelay 10_000_000 >> ioError (userError "unreachable")
            options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "ws-connect-timeout", streamTransport = Just TransportAuto, streamWebsocketConnectTimeoutMs = Just 50}
        result <- runCodex (testHooks hanging sleeps) gpt51Codex sayHello (withBase (\b -> b {prTimeoutMs = Just 300_000}) options)
        textOf result @?= Just "Hello"
        readIORef (httpRequests http) >>= (@?= 1) . length
        stats <- getOpenAICodexWebSocketDebugStats "ws-connect-timeout"
        (statsWebsocketFailures <$> stats, statsSseFallbacks <$> stats, stats >>= statsWebsocketFallbackActive, stats >>= statsLastWebSocketError)
          @?= (Just 1, Just 1, Just True, Just "WebSocket connect timeout after 50ms")
        map diagType (fromMaybe [] (amDiagnostics result)) @?= ["provider_transport_failure"]
    , testCase "输出开始之前到达连接上限时重连一次" $ do
        server <- newFakeServer
        let respond connection _ _ =
              pure
                [ if connection == 1
                    then wsMessage (j "{\"type\":\"error\",\"error\":{\"code\":\"websocket_connection_limit_reached\"}}")
                    else completedMessage "resp_1"
                ]
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        result <- runCodex (testHooks (fakeConnector server respond) sleeps) gpt51Codex (normalizeContext (Context Nothing [] [])) ((codexOptions (httpFetch http) tokenAccTest) {streamTransport = Nothing})
        amStopReason result @?= StopStop
        readIORef (serverConnections server) >>= (@?= 2)
        readIORef (httpRequests http) >>= (@?= 0) . length
    , testCase "输出开始之后的连接寿命上限：这次以错误结束，重试用新连接" $ do
        server <- newFakeServer
        let respond connection _ _ =
              pure $
                if connection == 1
                  then
                    [ wsMessage (j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[]}}")
                    , wsMessage (j "{\"type\":\"response.reasoning_summary_text.delta\",\"delta\":\"unfinished thinking\"}")
                    , wsMessage (j "{\"type\":\"error\",\"error\":{\"code\":\"websocket_connection_limit_reached\",\"message\":\"Responses websocket connection limit reached (60 minutes). Create a new websocket connection to continue.\"}}")
                    ]
                  else
                    [ wsMessage (j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_2\",\"role\":\"assistant\",\"content\":[]}}")
                    , wsMessage (j "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_2\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Recovered\"}]}}")
                    , completedMessage "resp_2"
                    ]
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        let options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "connection-limit-thinking", streamTransport = Just TransportWebsocketCached}
            hooks = testHooks (fakeConnector server respond) sleeps
            empty = normalizeContext (Context Nothing [] [])
        first <- runCodex hooks gpt51Codex empty options
        amStopReason first @?= StopError
        amErrorMessage first @?= Just "Codex error: Responses websocket connection limit reached (60 minutes). Create a new websocket connection to continue."
        [thText block | AThinking block <- amContent first] @?= ["unfinished thinking"]
        second <- runCodex hooks gpt51Codex empty options
        amStopReason second @?= StopStop
        textOf second @?= Just "Recovered"
        readIORef (serverConnections server) >>= (@?= 2)
        readIORef (serverClosed server) >>= assertBool "第一个连接被关闭" . elem 1
        sent <- readIORef (serverSent server)
        map (atKey "previous_response_id" . snd) sent @?= [Nothing, Nothing]
        readIORef (httpRequests http) >>= (@?= 0) . length
        closeOpenAICodexWebSocketSessions (Just "connection-limit-thinking")
    , testCase "第一个事件之前空闲超时时回退到 SSE" $ do
        server <- newFakeServer
        http <- sseHttp helloSse
        sleeps <- newIORef []
        let options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "ws-idle-before-start", streamTransport = Just TransportAuto}
        result <- runCodex (testHooks (fakeConnector server (\_ _ _ -> pure [])) sleeps) gpt51Codex sayHello (withBase (\b -> b {prTimeoutMs = Just 50}) options)
        textOf result @?= Just "Hello"
        readIORef (serverSent server) >>= (@?= 1) . length
        readIORef (httpRequests http) >>= (@?= 1) . length
        stats <- getOpenAICodexWebSocketDebugStats "ws-idle-before-start"
        (statsWebsocketFailures <$> stats, statsSseFallbacks <$> stats, stats >>= statsWebsocketFallbackActive) @?= (Just 1, Just 1, Just True)
    , testCase "流开始之后空闲超时以错误结束" $ do
        server <- newFakeServer
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        let respond _ _ _ = pure [wsMessage (j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"status\":\"in_progress\",\"content\":[]}}")]
            options = (codexOptions (httpFetch http) tokenAccTest) {streamTransport = Just TransportAuto}
        result <- runCodex (testHooks (fakeConnector server respond) sleeps) gpt51Codex sayHello (withBase (\b -> b {prTimeoutMs = Just 50}) options)
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "WebSocket idle timeout after 50ms"
        readIORef (httpRequests http) >>= (@?= 0) . length
    , testCase "接近后端的连接寿命上限时开新的缓存连接" $ do
        server <- newFakeServer
        clock <- newIORef (1_783_036_800_000 :: Int)
        let respond connection _ _ = pure [completedMessage ("resp_" <> T.pack (show connection))]
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        let hooks = (testHooks (fakeConnector server respond) sleeps) {codexNow = readIORef clock}
            options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "aged-ws-session", streamTransport = Just TransportWebsocketCached}
        first <- runCodex hooks gpt51Codex sayHello options
        modifyIORef' clock (+ 46 * 60 * 1000)
        _ <- runCodex hooks gpt51Codex (normalizeContext (Context (Just "You are a helpful assistant.") [userText "Say hello", MAssistant first, userText "Now finish"] [])) options
        readIORef (serverConnections server) >>= (@?= 2)
        map fst <$> readIORef (serverSent server) >>= (@?= [1, 2])
        stats <- getOpenAICodexWebSocketDebugStats "aged-ws-session"
        (statsConnectionsCreated <$> stats, statsConnectionsReused <$> stats) @?= (Just 2, Just 0)
        closeOpenAICodexWebSocketSessions (Just "aged-ws-session")
    , testCase "思考等级改变时 websocket-cached 仍只发增量（#12269）" $ do
        server <- newFakeServer
        let respond _ index _ = do
              let responseId = "resp_" <> T.pack (show index)
                  item = A.object [("type", "message"), ("id", A.String ("msg_" <> T.pack (show index))), ("role", "assistant"), ("status", "completed"), ("content", j "[{\"type\":\"output_text\",\"text\":\"OK\"}]")]
              pure
                [ wsMessage (A.object [("type", "response.created"), ("response", A.object [("id", A.String responseId)])])
                , wsMessage (A.object [("type", "response.output_item.added"), ("item", item)])
                , wsMessage (j "{\"type\":\"response.output_text.delta\",\"delta\":\"OK\"}")
                , wsMessage (A.object [("type", "response.output_item.done"), ("item", item)])
                , completedMessage responseId
                ]
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        let model = codexModelWith "gpt-6.2-sol" (Just emptyOpenAIResponsesCompat {orSupportsMidConvoEffort = Just True}) id
            hooks = testHooks (fakeConnector server respond) sleeps
        historyRef <- newIORef []
        forM_ (zip [1 :: Int ..] [OpenAIEffortLow, OpenAIEffortHigh, OpenAIEffortHigh]) $ \(turn, effort) -> do
          modifyIORef' historyRef (++ [userText ("Turn " <> T.pack (show turn))])
          history <- readIORef historyRef
          reply <-
            runCodex hooks model (normalizeContext (Context Nothing history [])) $
              withExtra (\e -> e {ocReasoningEffort = Just effort}) ((codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "session-effort-deltas", streamTransport = Just TransportWebsocketCached})
          modifyIORef' historyRef (++ [MAssistant reply])
        sent <- map snd <$> readIORef (serverSent server)
        map (atKey "reasoning") sent @?= replicate 3 (Just (j "{\"effort\":\"low\",\"summary\":\"auto\"}"))
        map (atKey "previous_response_id") sent @?= [Nothing, Just "resp_1", Just "resp_2"]
        map summarizeInput sent @?= [["user"], ["user", "configuration_update:high"], ["user"]]
        stats <- getOpenAICodexWebSocketDebugStats "session-effort-deltas"
        (statsFullContextRequests <$> stats, statsDeltaRequests <$> stats) @?= (Just 1, Just 2)
        closeOpenAICodexWebSocketSessions (Just "session-effort-deltas")
    , testCase "websocket-cached 只发回复之后的输入增量" $ do
        server <- newFakeServer
        let respond _ index _ = do
              let responseId = "resp_" <> T.pack (show index)
                  output
                    | index == 1 =
                        [ j "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"sample_tool\",\"input\":\"\"}}"
                        , j "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"abc\"}"
                        , j "{\"type\":\"response.custom_tool_call_input.done\",\"item_id\":\"ctc_1\",\"input\":\"abc\"}"
                        , j "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"sample_tool\",\"input\":\"abc\"}}"
                        ]
                    | otherwise = []
              pure (wsMessage (A.object [("type", "response.created"), ("response", A.object [("id", A.String responseId)])]) : map wsMessage output ++ [completedMessage responseId])
        http <- sseHttp "unexpected"
        sleeps <- newIORef []
        let model = codexModelWith "gpt-5.1-codex" (Just emptyOpenAIResponsesCompat {orSupportsOpenAIGrammarTools = Just True}) id
            sampleTool = tool "sample_tool" [("payload", "string")] ["payload"] (Just (GrammarConstrained [(OpenAILark, "start: /[a-z]+/")]))
            hooks = testHooks (fakeConnector server respond) sleeps
            options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just "session-1", streamTransport = Just TransportWebsocketCached}
            firstMessages = [userText "Use the tool"]
            prompt = Just "You are a helpful assistant."
        first <- runCodex hooks model (normalizeContext (Context prompt firstMessages [sampleTool])) options
        let result = MToolResult (ToolResultMessage "call_1|ctc_1" "sample_tool" [UText (TextContent "real result" Nothing)] Nothing Nothing Nothing False 2 Nothing)
        _ <- runCodex hooks model (normalizeContext (Context prompt (firstMessages ++ [MAssistant first, result, userText "Now finish"]) [sampleTool])) options
        sent <- map snd <$> readIORef (serverSent server)
        length sent @?= 2
        map (atKey "store") sent @?= [Just (A.Bool False), Just (A.Bool False)]
        map (atKey "previous_response_id") sent @?= [Nothing, Just "resp_1"]
        map (listOf . atKey "input") sent
          @?= [ [j "{\"role\":\"developer\",\"content\":\"You are a helpful assistant.\"}", j "{\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Use the tool\"}]}"]
              , [j "{\"type\":\"custom_tool_call_output\",\"call_id\":\"call_1\",\"output\":\"real result\"}", j "{\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Now finish\"}]}"]
              ]
        stats <- getOpenAICodexWebSocketDebugStats "session-1"
        fmap (\s -> (statsRequests s, statsConnectionsCreated s, statsConnectionsReused s, statsCachedContextRequests s, statsStoreTrueRequests s, statsFullContextRequests s, statsDeltaRequests s, statsLastDeltaInputItems s, statsLastPreviousResponseId s)) stats
          @?= Just (2, 1, 1, 2, 0, 1, 1, Just 2, Just "resp_1")
        closeOpenAICodexWebSocketSessions (Just "session-1")
    , testCase "缺失的续接经由 WebSocket 恢复" $ missingContinuation False
    , testCase "缺失的续接经由 SSE 恢复" $ missingContinuation True
    , testCase "转录里有工具调用的回复也能回放（与 Responses 共用转换）" $ do
        let assistant = assistantFrom "openai-codex-responses" "openai-codex" "gpt-5.1-codex" [AToolCall (ToolCall "call_1|fc_1" "read" (objectFromList [("path", "a")]) Nothing Nothing Nothing)] StopToolUse
        (_, [request]) <- sseOnce gpt51Codex (normalizeContext (Context Nothing [userText "go", MAssistant assistant] [])) id
        summarizeInput (recordedBody request) @?= ["user", "function_call", "function_call_output"]
    ]
  where
    missingContinuation viaSse = do
      server <- newFakeServer
      let sessionId = if viaSse then "missing-continuation-sse" else "missing-continuation-websocket"
          respond _ index _
            | index == 2 =
                pure
                  [ wsMessage (j "{\"type\":\"codex.rate_limits\",\"plan_type\":\"plus\",\"rate_limits\":{\"allowed\":true,\"limit_reached\":false}}")
                  , wsMessage (j "{\"type\":\"error\",\"status\":400,\"error\":{\"code\":\"previous_response_not_found\",\"message\":\"Previous response with id 'resp_1' not found.\",\"param\":\"previous_response_id\"}}")
                  ]
            | index == 3 && viaSse = pure [SocketError "retry websocket failed"]
            | otherwise = do
                let (responseId, messageId, text) = if index == 1 then ("resp_1", "msg_1", "Hello") else ("resp_2", "msg_2", "Recovered")
                pure
                  [ wsMessage (A.object [("type", "response.created"), ("response", A.object [("id", A.String responseId)])])
                  , wsMessage (A.object [("type", "response.output_item.added"), ("output_index", A.Number 0), ("item", A.object [("type", "message"), ("id", A.String messageId), ("role", "assistant"), ("status", "in_progress"), ("content", A.toJSON ([] :: [A.Value]))])])
                  , wsMessage (A.object [("type", "response.output_item.done"), ("output_index", A.Number 0), ("item", A.object [("type", "message"), ("id", A.String messageId), ("role", "assistant"), ("status", "completed"), ("content", A.toJSON [A.object [("type", "output_text"), ("text", A.String text)]])])])
                  , completedMessage responseId
                  ]
      http <- sseHttp helloSse
      sleeps <- newIORef []
      let hooks = testHooks (fakeConnector server respond) sleeps
          options = (codexOptions (httpFetch http) tokenAccTest) {streamSessionId = Just sessionId, streamTransport = Just TransportWebsocketCached}
      first <- runCodex hooks gpt51Codex sayHello options
      stream' <- streamOpenAICodexResponsesWith hooks gpt51Codex (normalizeContext (Context (Just "You are a helpful assistant.") [userText "Say hello", MAssistant first, userText "Now finish"] [])) options
      open <- expectStarted stream'
      (_, outcome) <- readAll open
      case outcome of
        StreamDone DoneStop second -> textOf second @?= Just (if viaSse then "Hello" else "Recovered")
        StreamDone _ _ -> assertFailure "期望以 stop 结束"
        StreamError _ failed -> assertFailure ("意外的错误：" <> show (amErrorMessage failed))
      readIORef (serverConnections server) >>= (@?= 2)
      sent <- readIORef (serverSent server)
      map fst sent @?= [1, 1, 2]
      case map snd sent of
        [_, delta, full] -> do
          atKey "previous_response_id" delta @?= Just "resp_1"
          listOf (atKey "input" delta) @?= [j "{\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Now finish\"}]}"]
          atKey "previous_response_id" full @?= Nothing
          length (listOf (atKey "input" full)) @?= 4
        other -> assertFailure ("意外的发送：" <> show (length other))
      readIORef (httpRequests http) >>= (@?= (if viaSse then 1 else 0)) . length
      stats <- getOpenAICodexWebSocketDebugStats sessionId
      fmap (\s -> (statsRequests s, statsConnectionsCreated s, statsConnectionsReused s, statsFullContextRequests s, statsDeltaRequests s, statsWebsocketFailures s, statsSseFallbacks s)) stats
        @?= Just (3, 2, 1, 2, 1, if viaSse then 1 else 0, if viaSse then 1 else 0)
      closeOpenAICodexWebSocketSessions (Just sessionId)
