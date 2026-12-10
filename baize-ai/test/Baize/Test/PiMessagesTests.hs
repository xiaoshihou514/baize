{-# LANGUAGE DataKinds #-}

-- pi-messages 适配器经过模型集合的端到端测试：认证、请求体、请求头、SSE 解码与事件归一化。
module Baize.Test.PiMessagesTests (tests) where

import Baize.Api (ApiKind (PiMessages))
import Baize.Api.PiMessages (piMessagesApi)
import Baize.Auth
import Baize.Diagnostic (AssistantMessageDiagnostic (..))
import Baize.EventStream
import Baize.Fetch (Fetch)
import Baize.Models
import Baize.Options
import Baize.Provider
import Baize.Test.Support
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit

-- 一个只有 pi-messages 网关提供商的集合。
setup :: () -> IO (Models, Model 'PiMessages)
setup () = do
  models <- createModels defaultCreateModelsOptions
  provider <-
    createProvider
      (createProviderOptions "gateway" (ApiKeyOnly (envApiKeyAuth "Gateway key" ["BAIZE_TEST_UNSET_KEY"])) (ChatByApi [someChatApi piMessagesApi] Map.empty))
        { cpModels = [AnyChat (SomeModel (piMessagesModel "gateway"))]
        }
  setProvider models provider
  pure (models, piMessagesModel "gateway")

userContext :: Text -> Context
userContext text = Context {contextSystemPrompt = Just "be brief", contextMessages = [MUser (UserMessage (UserText text) 1)], contextTools = []}

-- 带密钥与传输的选项。
withFetch :: Fetch -> ApiStreamOptions 'PiMessages
withFetch fetch =
  (streamOptions (PiMessagesExtra Nothing Nothing Nothing))
    { streamBase = defaultRequestOptions {prApiKey = Just "sk-test", prFetch = Just fetch}
    , streamMaxTokens = Just 100
    }

tests :: TestTree
tests =
  testGroup
    "pi-messages"
    [ testCase "文本回复：事件顺序、最终消息与请求的形状" do
        (fetch, recorded) <-
          fakeFetch 200 [("content-type", "text/event-stream")] . pure . sseBody $
            [ A.object [("type", "start")]
            , A.object [("type", "text_start"), ("contentIndex", A.Number 0)]
            , A.object [("type", "text_delta"), ("contentIndex", A.Number 0), ("delta", "Hel")]
            , A.object [("type", "text_delta"), ("contentIndex", A.Number 0), ("delta", "lo")]
            , A.object [("type", "text_end"), ("contentIndex", A.Number 0), ("content", "Hello")]
            , A.object
                [ ("type", "done")
                , ("reason", "stop")
                , ("responseId", "resp_1")
                , ("usage", A.object [("input", A.Number 10), ("output", A.Number 2), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("totalTokens", A.Number 12), ("cost", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("total", A.Number 0.5)])])
                ]
            ]
        (models, model) <- setup ()
        stream' <- stream models model (userContext "hi") (plainRequest (withFetch fetch))
        open <- expectStarted stream'
        (blocks, outcome) <- readAll open
        blockKinds blocks @?= ["text_start", "text_delta", "text_delta", "text_end"]
        case outcome of
          StreamDone DoneStop message -> do
            amContent message @?= [AText (TextContent "Hello" Nothing)]
            amResponseId message @?= Just "resp_1"
            usageTotalTokens (amUsage message) @?= 12
            costTotal (usageCost (amUsage message)) @?= 0.5
            amStopReason message @?= StopStop
          _ -> assertFailure "期望正常结束"
        [request] <- readIORef recorded
        recordedUrl request @?= "https://backend.test/v1/messages"
        lookup "authorization" (recordedHeaders request) @?= Just "Bearer sk-test"
        lookup "accept" (recordedHeaders request) @?= Just "text/event-stream"
        case recordedBody request of
          A.Object body -> do
            KeyMap.lookup "model" body @?= Just "m1"
            case KeyMap.lookup "context" body of
              Just (A.Object context) -> case KeyMap.lookup "messages" context of
                Just (A.Array messages) -> length messages @?= 2
                _ -> assertFailure "context.messages 不是数组"
              _ -> assertFailure "没有 context"
            KeyMap.lookup "options" body @?= Just (A.object [("maxTokens", A.Number 100)])
          _ -> assertFailure "请求体不是对象"
    , testCase "工具调用：部分参数随片段增长，结束时用后端给出的完整调用" do
        (fetch, _) <-
          fakeFetch 200 [] . pure . sseBody $
            [ A.object [("type", "start")]
            , A.object [("type", "toolcall_start"), ("contentIndex", A.Number 0), ("id", "call_1"), ("toolName", "echo")]
            , A.object [("type", "toolcall_delta"), ("contentIndex", A.Number 0), ("delta", "{\"text\":\"pa")]
            , A.object [("type", "toolcall_delta"), ("contentIndex", A.Number 0), ("delta", "ckage\"}")]
            , A.object [("type", "toolcall_end"), ("contentIndex", A.Number 0), ("toolCall", A.object [("type", "toolCall"), ("id", "call_1"), ("name", "echo"), ("arguments", A.object [("text", "package")])])]
            , A.object [("type", "done"), ("reason", "toolUse"), ("usage", A.object [("input", A.Number 1), ("output", A.Number 1), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("totalTokens", A.Number 2), ("cost", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("total", A.Number 0)])])]
            ]
        (models, model) <- setup ()
        open <- stream models model (userContext "x") (plainRequest (withFetch fetch)) >>= expectStarted
        (blocks, outcome) <- readAll open
        let partials = [tcArguments call | BlockEvent {blockKind = ToolcallDelta _, blockPartial = partial} <- blocks, AToolCall call <- amContent partial]
        partials @?= [KeyMap.fromList [("text", "pa")], KeyMap.fromList [("text", "package")]]
        case outcome of
          StreamDone DoneToolUse message -> case amContent message of
            [AToolCall call] -> do
              tcId call @?= "call_1"
              tcArguments call @?= KeyMap.fromList [("text", "package")]
            other -> assertFailure ("意外的内容：" <> show other)
          _ -> assertFailure "期望以 toolUse 结束"
    , testCase "非 2xx：错误消息带状态、错误码，诊断带细节" do
        (fetch, _) <- fakeFetch 400 [] ["{\"error\":{\"message\":\"bad things\",\"code\":\"E42\"}}"]
        (models, model) <- setup ()
        result <- complete models model (userContext "x") (plainRequest (withFetch fetch))
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "400 Bad Request: bad things (E42)"
        case amDiagnostics result of
          Just [diagnostic] -> diagType diagnostic @?= "pi_messages_response_failure"
          other -> assertFailure ("意外的诊断：" <> show other)
    , testCase "后端的 error 事件：开始之后以 error 结束并保留部分内容" do
        (fetch, _) <-
          fakeFetch 200 [] . pure . sseBody $
            [ A.object [("type", "start")]
            , A.object [("type", "text_start"), ("contentIndex", A.Number 0)]
            , A.object [("type", "text_delta"), ("contentIndex", A.Number 0), ("delta", "par")]
            , A.object [("type", "error"), ("reason", "error"), ("errorMessage", "upstream overloaded"), ("usage", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("totalTokens", A.Number 0), ("cost", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("total", A.Number 0)])])]
            ]
        (models, model) <- setup ()
        result <- complete models model (userContext "x") (plainRequest (withFetch fetch))
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "upstream overloaded"
        amContent result @?= [AText (TextContent "par" Nothing)]
    , testCase "流在终止事件之前断开算出错" do
        (fetch, _) <- fakeFetch 200 [] [sseBody [A.object [("type", "start")]]]
        (models, model) <- setup ()
        result <- complete models model (userContext "x") (plainRequest (withFetch fetch))
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "gateway stream ended without a terminal event"
    , testCase "越界的 contentIndex 被拒绝" do
        (fetch, _) <- fakeFetch 200 [] [sseBody [A.object [("type", "start")], A.object [("type", "text_delta"), ("contentIndex", A.Number 3), ("delta", "x")]]]
        (models, model) <- setup ()
        result <- complete models model (userContext "x") (plainRequest (withFetch fetch))
        amErrorMessage result @?= Just "Invalid contentIndex 3 in pi-messages text_delta event"
    , testCase "没有密钥时在准备阶段失败，提供商未配置" do
        (fetch, recorded) <- fakeFetch 200 [] []
        (models, model) <- setup ()
        let options = (withFetch fetch) {streamBase = defaultRequestOptions {prFetch = Just fetch}}
        result <- complete models model (userContext "x") (plainRequest options)
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "Provider is not configured: gateway"
        readIORef recorded >>= (@?= 0) . length
    , testCase "transformHeaders 在最后运行，且请求头名字不区分大小写" do
        (fetch, recorded) <- fakeFetch 200 [] [sseBody [A.object [("type", "start")], A.object [("type", "done"), ("reason", "stop"), ("usage", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("totalTokens", A.Number 0), ("cost", A.object [("input", A.Number 0), ("output", A.Number 0), ("cacheRead", A.Number 0), ("cacheWrite", A.Number 0), ("total", A.Number 0)])])]]]
        (models, model) <- setup ()
        let base = withFetch fetch
            options = base {streamBase = (streamBase base) {prHeaders = Just (ProviderHeaders [("X-Client", Just "app")])}}
            transform (ProviderHeaders entries) = pure (ProviderHeaders (entries ++ [("x-request-id", Just "r-1")]))
        _ <- complete models model (userContext "x") (ModelsRequest (Just transform) options)
        [request] <- readIORef recorded
        lookup "X-Client" (recordedHeaders request) @?= Just "app"
        lookup "x-request-id" (recordedHeaders request) @?= Just "r-1"
    ]
