{-# LANGUAGE DataKinds #-}

module Main (main) where

import Baize.Abort (abort, controllerSignal, isAborted, newAbortController, throwIfAborted)
import Baize.Api (ApiWitness (..))
import Baize.Api.AnthropicMessages (streamAnthropicMessages)
import Baize.Api.OpenAICompletions (openAICompletionsKeylessApi, streamOpenAICompletions)
import Baize.Api.OpenAIResponses (streamOpenAIResponses)
import Baize.EventStream (EventStream, StreamPhase (Pending), drainEvents)
import Baize.Fetch (Fetch (..), HttpRequest (requestSignal))
import Baize.ModelSchema (CacheRetention (CacheNone))
import Baize.Options
import Baize.Provider (chatStream)
import Baize.Types
import Control.Exception (finally)
import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isControl, isSpace)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Network.URI (URI (..), URIAuth (..), parseURI)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.Timeout (timeout)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

data Target = Target
  { targetUrl :: Text
  , targetModel :: Text
  , targetKey :: Maybe Text
  }

main :: IO ()
main = do
  enabled <- envText "BAIZE_LIVE_BASE_URL"
  case enabled of
    Nothing -> putStrLn "跳过在线集成测试：未设置 BAIZE_LIVE_BASE_URL。"
    Just url -> do
      base <- baseWithoutVersion "BAIZE_LIVE_BASE_URL" url
      anthropic <- loadTarget base "ANTHROPIC" "anthropic/claude-haiku-5-5"
      openai <- loadTarget base "OPENAI" "gpt-5.6-luna"
      openAIAPI <- fromMaybe "responses" <$> envText "BAIZE_LIVE_OPENAI_API"
      anthropicTests <- if isJust (targetKey anthropic)
        then pure [adapterTests "anthropic-messages" anthropic (anthropicRequest anthropic)]
        else [] <$ putStrLn "跳过 Anthropic Messages：未设置 BAIZE_LIVE_ANTHROPIC_API_KEY。"
      openAITests <- case openAIAPI of
        "responses" | isJust (targetKey openai) -> pure [adapterTests "openai-responses" openai (responsesRequest openai)]
        "responses" -> [] <$ putStrLn "跳过 OpenAI Responses：未设置 BAIZE_LIVE_OPENAI_API_KEY。"
        "completions" -> pure [adapterTests "openai-completions" openai (completionsRequest openai)]
        _ -> die "BAIZE_LIVE_OPENAI_API 只能为 responses 或 completions。"
      let suites = anthropicTests ++ openAITests
      when (not (null suites)) (defaultMain (testGroup "baize-ai-integration" suites))

envText :: String -> IO (Maybe Text)
envText name = do
  value <- fmap (T.strip . T.pack) <$> lookupEnv name
  pure (value >>= \text -> if T.null text then Nothing else Just text)

-- Anthropic 自己追加 /v1；OpenAI 的适配器只追加协议路径。
baseWithoutVersion :: String -> Text -> IO Text
baseWithoutVersion name value = case parseURI (T.unpack value) of
  Just URI {uriScheme, uriAuthority = Just URIAuth {uriUserInfo = "", uriRegName}, uriQuery = "", uriFragment = ""}
    | uriScheme `elem` ["http:", "https:"], not (null uriRegName) ->
        pure (fromMaybe trimmed (T.stripSuffix "/v1" trimmed))
  _ -> die (name <> " 必须是 HTTP 或 HTTPS 基础网址，不得包含用户信息、查询或片段。")
  where
    trimmed = T.dropWhileEnd (== '/') value

loadTarget :: Text -> String -> Text -> IO Target
loadTarget base provider defaultModel = do
  let prefix = "BAIZE_LIVE_" <> provider
      urlName = prefix <> "_BASE_URL"
      modelName = prefix <> "_MODEL"
      keyName = prefix <> "_API_KEY"
  override <- envText urlName
  targetUrl <- maybe (pure base) (baseWithoutVersion urlName) override
  targetModel <- fromMaybe defaultModel <$> envText modelName
  targetKey <- envText keyName
  forM_ ((modelName, targetModel) : [(keyName, key) | Just key <- [targetKey]]) $ \(name, value) ->
    when (T.any (\c -> isSpace c || isControl c) value) $
      die (name <> " 不得包含空白或控制字符。")
  pure Target {targetUrl, targetModel, targetKey}

-- 外部模型目录和通用认证都不参与：测试只使用显式选定的模型、网址和凭据。
liveModelFields :: Target -> Text -> Text -> ModelFields
liveModelFields Target {targetModel} provider url =
  (chatModelFields targetModel provider url)
    { mfContextWindow = 32_000
    , mfMaxTokens = toolReplyTokenLimit
    }

data ToolMode = DefaultTools | RequireTool | DisableTools

type LiveRequest = ToolMode -> Context -> (ProviderRequestOptions -> ProviderRequestOptions) -> IO (EventStream 'Pending)

outputTokenLimit :: Int
outputTokenLimit = 96

-- 回传工具结果后，代理可能把模型的内部推理也算进输出上限。
toolReplyTokenLimit :: Int
toolReplyTokenLimit = 256

liveRequest :: Target -> (Context -> StreamOptions extra -> IO (EventStream 'Pending)) -> (ToolMode -> extra) -> LiveRequest
liveRequest Target {targetKey} start choose mode context configure =
  start context $
    (streamOptions (choose mode))
      { streamBase = configure $
          defaultRequestOptions
             { prApiKey = targetKey
            , prMaxRetries = Just 0
            , prTimeoutMs = Just 30_000
            }
      , streamMaxTokens = Just $ case mode of
          DisableTools -> toolReplyTokenLimit
          _ -> outputTokenLimit
      , streamCacheRetention = Just CacheNone
      }

anthropicRequest :: Target -> LiveRequest
anthropicRequest target = liveRequest target (streamAnthropicMessages model . normalizeContext) choose
  where
    model = KnownModel WAnthropicMessages Nothing (liveModelFields target "anthropic" (targetUrl target))
    choose mode = (emptyApiExtra WAnthropicMessages) {aeToolChoice = toolChoice mode}
    toolChoice = \case
      DefaultTools -> Nothing
      RequireTool -> Just (ChoiceTool (toolName echoTool))
      DisableTools -> Just ChoiceNone

responsesRequest :: Target -> LiveRequest
responsesRequest target = liveRequest target (streamOpenAIResponses model . normalizeContext) choose
  where
    model = KnownModel WOpenAIResponses Nothing (liveModelFields target "openai" (targetUrl target <> "/v1"))
    choose mode = (emptyApiExtra WOpenAIResponses) {orToolChoice = toolChoice mode}
    toolChoice = \case
      DefaultTools -> Nothing
      RequireTool -> Just (ResponseToolFunction (toolName echoTool))
      DisableTools -> Just ResponseToolNone

completionsRequest :: Target -> LiveRequest
completionsRequest target = liveRequest target (start model . normalizeContext) choose
  where
    start = case targetKey target of
      Just _ -> streamOpenAICompletions
      Nothing -> chatStream openAICompletionsKeylessApi
    model = KnownModel WOpenAICompletions Nothing (liveModelFields target "openai" (targetUrl target <> "/v1"))
    choose mode = (emptyApiExtra WOpenAICompletions) {ocpToolChoice = toolChoice mode}
    toolChoice = \case
      DefaultTools -> Nothing
      RequireTool -> Just (FunctionNamed (toolName echoTool))
      DisableTools -> Just FunctionNone

adapterTests :: String -> Target -> LiveRequest -> TestTree
adapterTests name target request =
  testGroup name
    [ testCase "unicode-stream" (unicodeStream target request)
    , testCase "tool-roundtrip" (toolRoundtrip target request)
    , testCase "pre-aborted" (preAborted request)
    ]

unicodeStream :: Target -> LiveRequest -> Assertion
unicodeStream target request = do
  let marker = "白泽雪山"
      context = shortContext "Reply with these exact characters and nothing else: 白泽雪山" []
  (blocks, final) <- runSuccessful target request DefaultTools DoneStop context
  let text = assistantText final
      textEnds = [piece | BlockEvent {blockKind = TextEnd piece} <- blocks]
      textStarts = [event | event@BlockEvent {blockKind = TextStart} <- blocks]
  assertBool "回复应保留 Unicode 字符" (marker `T.isInfixOf` text)
  assertBool "必须收到文本开始事件" (not (null textStarts))
  T.concat textEnds @?= text
  forM_ textStarts $ \BlockEvent {blockContentIndex = index, blockPartial} -> do
    let initial = case drop index (amContent blockPartial) of
          AText block : _ -> txText block
          _ -> ""
        kinds = [blockKind event | event <- blocks, blockContentIndex event == index]
    case kinds of
      TextStart : rest | TextEnd end : reversed <- reverse rest -> do
        let deltas = T.concat [delta | TextDelta delta <- reverse reversed]
        assertBool "必须收到非空文本增量" (not (T.null deltas))
        initial <> deltas @?= end
      _ -> assertFailure ("文本事件顺序异常：" <> show kinds)

toolRoundtrip :: Target -> LiveRequest -> Assertion
toolRoundtrip target request = do
  let initial = shortContext "Call live_echo once with label set to 雪山. Then copy the tool result exactly." [echoTool]
      expected = KM.singleton "label" (A.String "雪山")
      receipt = "白泽回执-7Q"
  (blocks, toolTurn) <- runSuccessful target request RequireTool DoneToolUse initial
  call <- case [toolCall | AToolCall toolCall <- amContent toolTurn] of
    [toolCall] -> pure toolCall
    calls -> assertFailure ("预期一次工具调用，实际次数：" <> show (length calls))
  tcName call @?= toolName echoTool
  assertBool "工具调用必须带标识" (not (T.null (tcId call)))
  tcArgumentsError call @?= Nothing
  tcArguments call @?= expected
  index <- case [blockContentIndex | BlockEvent {blockContentIndex, blockKind = ToolcallStart} <- blocks] of
    [one] -> pure one
    _ -> assertFailure "预期一次工具开始事件"
  let kinds = [blockKind event | event <- blocks, blockContentIndex event == index]
  case kinds of
    ToolcallStart : rest | ToolcallEnd ended : reversed <- reverse rest -> do
      let raw = T.concat [piece | ToolcallDelta piece <- reverse reversed]
      assertBool "必须收到非空工具参数增量" (not (T.null raw))
      A.eitherDecodeStrict (encodeUtf8 raw) @?= Right (A.Object expected)
      ended @?= call
    _ -> assertFailure ("工具事件顺序异常：" <> show kinds)
  let result =
        ToolResultMessage
          { trToolCallId = tcId call
          , trToolName = tcName call
          , trContent = [UText (TextContent receipt Nothing)]
          , trDetails = Nothing
          , trUsage = Nothing
          , trNestedCalls = Nothing
          , trIsError = False
          , trTimestamp = 0
          , trDurationMs = Nothing
          }
      followUp = initial {contextMessages = contextMessages initial <> [MAssistant toolTurn, MToolResult result]}
  (_, final) <- runSuccessful target request DisableTools DoneStop followUp
  assertBool "回复应回显只出现在工具结果中的回执" (receipt `T.isInfixOf` assistantText final)

preAborted :: LiveRequest -> Assertion
preAborted request = do
  controller <- newAbortController
  let signal = controllerSignal controller
  abort signal
  activeFetch <- newIORef False
  -- 即使取消检查回归，也不让这个用例向提供商发请求。
  let guardFetch = Fetch $ \httpRequest -> do
        let transportSignal = requestSignal httpRequest
        cancelled <- isAborted transportSignal
        writeIORef activeFetch (not cancelled)
        throwIfAborted transportSignal
        assertFailure "已取消的请求尝试访问网络"
      configure options = options {prSignal = Just signal, prFetch = Just guardFetch}
  observed <- timeout 5_000_000 $ request DefaultTools (shortContext "Hello" []) configure >>= drainEvents
  readIORef activeFetch >>= (@?= False)
  case observed of
    Just [EvError ErrorAborted final] -> do
      amStopReason final @?= StopAborted
      amContent final @?= []
      usageTotalTokens (amUsage final) @?= 0
    _ -> assertFailure "发出请求前取消后，应只收到取消终止事件"

runSuccessful :: Target -> LiveRequest -> ToolMode -> DoneReason -> Context -> IO ([BlockEvent], AssistantMessage)
runSuccessful Target {targetModel, targetKey} request mode expected context = do
  controller <- newAbortController
  let signal = controllerSignal controller
  responses <- newIORef []
  let onResponse response _ = modifyIORef' responses (response :)
      configure options = options {prSignal = Just signal, prOnResponse = Just onResponse}
  observed <- timeout 45_000_000 (request mode context configure >>= drainEvents) `finally` abort signal
  events <- maybe (assertFailure "等待事件流超时") pure observed
  case reverse events of
    EvError reason final : _ ->
      assertFailure ("流失败：" <> show reason <> "：" <> T.unpack (redact (fromMaybe "无错误说明" (amErrorMessage final))))
    EvDone reason final : reversed | EvStart _ : middle <- reverse reversed -> do
      assertEqual ("停止原因（输出词元：" <> show (usageOutput (amUsage final)) <> "）") expected reason
      amStopReason final @?= doneReasonToStop expected
      amModel final @?= targetModel
      amErrorMessage final @?= Nothing
      httpResponses <- readIORef responses
      case httpResponses of
        [response] -> do
          assertBool "预期 HTTP 成功状态" (responseStatus response >= 200 && responseStatus response < 300)
          assertBool "预期服务器发送事件响应类型" $
            maybe False (T.isPrefixOf "text/event-stream" . T.toLower) (lookup "content-type" (responseHeaders response))
        _ -> assertEqual "预期仅一次 HTTP 响应" 1 (length httpResponses)
      let usage = amUsage final
      assertBool "应报告正数输入词元（含缓存）" (usageInput usage + usageCacheRead usage + usageCacheWrite usage > 0)
      assertBool "应报告正数输出词元和总词元" (usageOutput usage > 0 && usageTotalTokens usage > 0)
      traverse onlyBlock middle >>= \blocks -> pure (blocks, final)
    _ -> assertFailure ("预期开始、内容、结束事件：" <> show (map streamEventName events))
  where
    redact = maybe id (`T.replace` "<已隐藏>") targetKey
    onlyBlock (EvBlock block) = pure block
    onlyBlock event = assertFailure ("流中部出现非内容事件：" <> T.unpack (streamEventName event))

shortContext :: Text -> [Tool] -> Context
shortContext prompt tools = Context (Just "Be concise.") [MUser (UserMessage (UserText prompt) 0)] tools

assistantText :: AssistantMessage -> Text
assistantText message = T.concat [txText block | AText block <- amContent message]

echoTool :: Tool
echoTool =
  Tool
    { toolName = "live_echo"
    , toolDescription = "Return a receipt for a label."
    , toolParameters = KM.fromList
        [ ("type", "object")
        , ("properties", A.object ["label" A..= A.object ["type" A..= ("string" :: Text)]])
        , ("required", A.toJSON ["label" :: Text])
        , ("additionalProperties", A.Bool False)
        ]
    , toolConstrainedSampling = Nothing
    }
