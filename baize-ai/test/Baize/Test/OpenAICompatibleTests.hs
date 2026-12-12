{-# LANGUAGE DataKinds #-}

-- | 经模型集合验证自建提供方的认证、目录配置与思考诊断。
module Baize.Test.OpenAICompatibleTests (tests) where

import Baize.AI
import Baize.Diagnostic (diagDetails, diagType)
import Baize.Test.Support
import Data.Aeson (Value (String))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup "自建 OpenAI 兼容提供方"
    [ testCase "无密钥构造器会登记模型，用指定地址发送不带认证头的请求" do
        (response, requests) <- runRequest CompatibleKeyless Nothing id
        amStopReason response @?= StopStop
        case requests of
          [request] -> do
            recordedUrl request @?= "https://endpoint.test/v1/chat/completions"
            authHeader request @?= Nothing
          other -> assertFailure ("预期恰有一次请求，实际：" <> show (length other))
    , testCase "需要认证的构造器读取已配置的密钥；缺失时不会退回无认证" do
        let authentication = CompatibleApiKey (envApiKeyAuth "测试密钥" ["COMPAT_TEST_KEY"])
        (success, requested) <- runRequest authentication (Just "test-key") id
        amStopReason success @?= StopStop
        map authHeader requested @?= [Just "Bearer test-key"]
        (missing, notRequested) <- runRequest authentication Nothing id
        amStopReason missing @?= StopError
        length notRequested @?= 0
    , testCase "不支持超高思考等级时，记录实际发生的等级调整" do
        (response, _) <- runRequest CompatibleKeyless Nothing (withReasoning (Just TLXhigh))
        amStopReason response @?= StopStop
        let diagnostics = fromMaybe [] (amDiagnostics response)
        map diagType diagnostics @?= ["thinking_level_adjusted"]
        map diagDetails diagnostics @?= [Just (KeyMap.fromList [("requested", String "xhigh"), ("effective", String "high")])]
    , testCase "思考等级未改变或未请求时，不生成调整诊断" do
        (unchanged, _) <- runRequest CompatibleKeyless Nothing (withReasoning (Just TLHigh))
        (unspecified, _) <- runRequest CompatibleKeyless Nothing id
        amDiagnostics unchanged @?= Nothing
        amDiagnostics unspecified @?= Nothing
    ]
  where
    authHeader request = lookup "authorization" [(T.toLower name, value) | (name, value) <- recordedHeaders request]

withReasoning :: Maybe ThinkingLevel -> SimpleStreamOptions -> SimpleStreamOptions
withReasoning selected options = options {streamExtra = (streamExtra options) {seReasoning = selected}}

runRequest :: OpenAICompatibleAuth -> Maybe Text -> (SimpleStreamOptions -> SimpleStreamOptions) -> IO (AssistantMessage, [RecordedRequest])
runRequest authentication credential adjust = do
  let fields = (chatModelFields "mock-1" "不要沿用这个编号" "https://unused.test/v1") {mfReasoning = True}
      original = KnownModel WOpenAICompletions Nothing fields
      provider = "compat-test"
      env = maybe Map.empty (Map.singleton "COMPAT_TEST_KEY") credential
      authContext = defaultAuthContext {ctxEnv = \name -> pure (Map.lookup name env)}
  registry <- createModels defaultCreateModelsOptions {cmAuthContext = Just authContext}
  setProvider registry =<< createProvider (openAICompatibleProviderOptions provider "https://endpoint.test/v1" authentication [original])
  selected <- getModel registry provider "mock-1"
  case selected of
    Nothing -> assertFailure "未在指定提供方下登记模型"
    Just (SomeModel model) -> do
      modelProviderOf model @?= provider
      modelBaseUrlOf model @?= "https://endpoint.test/v1"
      (fetch, recorded) <- fakeFetch 200 [("content-type", "text/event-stream")] ["data: {\"choices\":[{\"delta\":{\"content\":\"ok\"},\"finish_reason\":\"stop\"}]}\n\n"]
      let context = Context Nothing [MUser (UserMessage (UserText "你好") 0)] []
          options = adjust simpleStreamOptions {streamBase = defaultRequestOptions {prFetch = Just fetch}}
      response <- completeSimple registry model context (plainRequest options)
      (response,) <$> readIORef recorded
