{-# LANGUAGE DataKinds #-}

-- faux 提供商经过模型集合的测试，移植上游 test/faux-provider.test.ts 的主要用例。
module Baize.Test.FauxTests (tests) where

import Baize.Abort
import Baize.EventStream
import Baize.Faux
import Baize.Models
import Baize.Options
import Baize.Test.Support (blockKinds, expectStarted, readAll)
import Baize.Types
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromJust)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

-- 一个只有 faux 提供商的集合。
setup :: FauxProviderOptions -> IO (Models, FauxProviderHandle)
setup options = do
  models <- createModels defaultCreateModelsOptions
  faux <- fauxProvider options
  setProvider models (fauxProviderValue faux)
  pure (models, faux)

userContext :: Text -> Context
userContext text = Context Nothing [MUser (UserMessage (UserText text) 1)] []

simple :: SimpleStreamOptions
simple = simpleStreamOptions

tests :: TestTree
tests =
  testGroup
    "faux"
    [ testCase "按顺序回放脚本里的回复，并换成请求的模型" do
        (models, faux) <- setup defaultFauxProviderOptions
        first <- fauxAssistantMessage [fauxText "one"] defaultFauxMessageOptions
        second <- fauxAssistantMessage [fauxText "two"] defaultFauxMessageOptions
        fauxSetResponses faux [FauxReply first, FauxReply second]
        let model = fromJust (fauxGetModel faux Nothing)
        a <- completeSimple models model (userContext "a") (plainRequest simple)
        b <- completeSimple models model (userContext "b") (plainRequest simple)
        amContent a @?= [fauxText "one"]
        amContent b @?= [fauxText "two"]
        amProvider a @?= "faux"
        amApi a @?= fauxApi faux
        amModel a @?= "faux-1"
        fauxPendingResponseCount faux >>= (@?= 0)
        fsCallCount <$> fauxGetState faux >>= (@?= 2)
    , testCase "队列空时得到出错的回复" do
        (models, faux) <- setup defaultFauxProviderOptions
        result <- completeSimple models (fromJust (fauxGetModel faux Nothing)) (userContext "a") (plainRequest simple)
        amStopReason result @?= StopError
        amErrorMessage result @?= Just "No more faux responses queued"
    , testCase "思考、文字与工具调用按片段流出" do
        (models, faux) <- setup defaultFauxProviderOptions
        call <- fauxToolCall "echo" (KeyMap.fromList [("text", "package.json")]) (Just "call_1")
        reply <- fauxAssistantMessage [fauxThinking "Need to inspect package metadata first.", call] defaultFauxMessageOptions {fmStopReason = StopToolUse}
        fauxSetResponses faux [FauxReply reply]
        open <- streamSimple models (fromJust (fauxGetModel faux Nothing)) (userContext "a") (plainRequest simple) >>= expectStarted
        (blocks, outcome) <- readAll open
        let kinds = blockKinds blocks
        take 1 kinds @?= ["thinking_start"]
        assertBool "有思考片段" ("thinking_delta" `elem` kinds)
        assertBool "有工具参数片段" ("toolcall_delta" `elem` kinds)
        last kinds @?= "toolcall_end"
        case outcome of
          StreamDone DoneToolUse message -> amContent message @?= [fauxThinking "Need to inspect package metadata first.", call]
          _ -> assertFailure "期望以 toolUse 结束"
    , testCase "用量按约 4 个字符一个词元估算" do
        (models, faux) <- setup defaultFauxProviderOptions
        reply <- fauxAssistantMessage [fauxText "12345678"] defaultFauxMessageOptions
        fauxSetResponses faux [FauxReply reply]
        result <- completeSimple models (fromJust (fauxGetModel faux Nothing)) (userContext "abcd") (plainRequest simple)
        usageOutput (amUsage result) @?= 2
        assertBool "输入词元为正" (usageInput (amUsage result) > 0)
    , testCase "带会话 id 时第二次请求读模拟的提示缓存" do
        (models, faux) <- setup defaultFauxProviderOptions
        replies <- mapM (\t -> fauxAssistantMessage [fauxText t] defaultFauxMessageOptions) ["first", "second"]
        fauxSetResponses faux (map FauxReply replies)
        let options = simple {streamSessionId = Just "session-1"}
            model = fromJust (fauxGetModel faux Nothing)
            context = userContext "Summarize package.json and then call echo"
        first <- completeSimple models model context (plainRequest options)
        second <- completeSimple models model context {contextMessages = contextMessages context ++ [MAssistant first]} (plainRequest options)
        usageCacheRead (amUsage first) @?= 0
        assertBool "第一次写缓存" (usageCacheWrite (amUsage first) > 0)
        assertBool "第二次读缓存" (usageCacheRead (amUsage second) > 0)
    , testCase "请求被取消时以 aborted 结束" do
        (models, faux) <- setup defaultFauxProviderOptions {foTokensPerSecond = Just 5}
        reply <- fauxAssistantMessage [fauxText (mconcat (replicate 50 "word "))] defaultFauxMessageOptions
        fauxSetResponses faux [FauxReply reply]
        controller <- newAbortController
        let options = simple {streamBase = defaultRequestOptions {prSignal = Just (controllerSignal controller)}}
        stream' <- streamSimple models (fromJust (fauxGetModel faux Nothing)) (userContext "a") (plainRequest options)
        open <- expectStarted stream'
        _ <- awaitNext open
        abort (controllerSignal controller)
        (_, outcome) <- readAll open
        case outcome of
          StreamError ErrorAborted message -> amErrorMessage message @?= Just "Request was aborted"
          _ -> assertFailure "期望以 aborted 结束"
    , testCase "回复工厂看到请求的上下文与状态" do
        (models, faux) <- setup defaultFauxProviderOptions
        let factory context _ state _ = do
              let count = length (transcriptMessages context)
              fauxAssistantMessage [fauxText (tshow count <> "/" <> tshow (fsCallCount state))] defaultFauxMessageOptions
        fauxSetResponses faux [FauxFactory factory]
        result <- completeSimple models (fromJust (fauxGetModel faux Nothing)) (userContext "a") (plainRequest simple)
        amContent result @?= [fauxText "1/1"]
    , testCase "延迟响应：先返回句柄，取回若干次之后得到最终回复" do
        (models, faux) <- setup defaultFauxProviderOptions {foDeferred = Just (FauxDeferredOptions 1 (Just 10))}
        reply <- fauxAssistantMessage [fauxText "late"] defaultFauxMessageOptions
        fauxSetResponses faux [FauxReply reply]
        let model = fromJust (fauxGetModel faux Nothing)
        submitted <- completeSimple models model (userContext "a") (plainRequest simple {streamExtra = (streamExtra simple) {seDeferred = Just (DeferredRequest Nothing)}})
        (amStopReason submitted, amErrorMessage submitted) @?= (StopDeferred, Nothing)
        let deferredHandle = fromJust (amDeferred submitted)
            fetchOptions = DeferredFetchOptions defaultRequestOptions Nothing
        pending <- fetchDeferred models model deferredHandle (plainRequest fetchOptions)
        (amStopReason pending, amErrorMessage pending) @?= (StopDeferred, Nothing)
        final <- fetchDeferred models model deferredHandle (plainRequest fetchOptions)
        amContent final @?= [fauxText "late"]
        fsDeferredFetchCount <$> fauxGetState faux >>= (@?= 2)
    ]
  where
    tshow :: Int -> Text
    tshow = T.pack . show
