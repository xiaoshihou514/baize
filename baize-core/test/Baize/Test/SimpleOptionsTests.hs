-- SimpleOptions 的测试：输出上限与上下文窗口的钳制（上游 test/clamp-max-tokens.test.ts）、
-- 思考预算与输出上限的协调（上游 api/simple-options.ts 的 adjustMaxTokensForThinking 等），
-- 以及采样参数的合并与基础选项的构造。
module Baize.Test.SimpleOptionsTests (tests) where

import Baize.Api (ApiKind (..))
import Baize.Json (JsonObject, objectFromList)
import Baize.ModelSchema
import Baize.Options
import Baize.SimpleOptions
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "SimpleOptions"
    [ clampMaxTokensTests
    , thinkingBudgetTests
    , adjustMaxTokensTests
    , samplingParamsTests
    , baseOptionsTests
    , testCase "chatModelFields 生成可覆盖的聊天模型默认字段" do
        let fields = chatModelFields "local-model" "local" "http://127.0.0.1:8000/v1"
        (mfId fields, mfName fields, mfProvider fields, mfBaseUrl fields)
          @?= ("local-model", "local-model", "local", "http://127.0.0.1:8000/v1")
        (mfInput fields, mfCost fields, mfReasoning fields, mfThinkingLevelMap fields)
          @?= ([TextModality], zeroCost, False, Nothing)
        (mfContextWindow fields, mfMaxTokens fields) @?= (8192, 1024)
    ]

window :: Int
window = 1_048_576

-- 最后一条助手消息的用量锚定估算，所以估算的输入正好是给定的词元数。
contextWithInput :: Int -> [Message]
contextWithInput inputTokens =
  [ MUser UserMessage {umContent = UserText "hi", umTimestamp = 1}
  , MAssistant
      (pendingAssistantMessage "openai-completions" "openai" "gpt-4o-mini" 2)
        { amContent = [AText TextContent {txText = "ok", txSignature = Nothing}]
        , amUsage = zeroUsage {usageInput = inputTokens, usageTotalTokens = inputTokens}
        , amStopReason = StopStop
        }
  ]

clampMaxTokensTests :: TestTree
clampMaxTokensTests =
  testGroup
    "clampMaxTokensToContext"
    [ testCase "留出输入的 15% 不用，OpenRouter 多数一些也装得下（#10497）" do
        -- #10497 里失败的请求：OpenRouter 数出 229,747 个输入词元，估算是 220,815。
        let maxTokens = clampMaxTokensToContext window (contextWithInput 220_815) 943_718
        maxTokens @?= window - 220_815 - 33_123
        assertBool "OpenRouter 数出的输入加上输出不超过窗口" (229_747 + maxTokens <= window)
    , testCase "输入很少时至少留出 4096 个词元" do
        clampMaxTokensToContext window (contextWithInput 10_000) window @?= window - 10_000 - 4096
    , testCase "模型的输出上限已经装得下时保持不变" do
        clampMaxTokensToContext window (contextWithInput 100_000) 64_000 @?= 64_000
    , testCase "比例余量没有空间时最多给 32768 个词元" do
        clampMaxTokensToContext window (contextWithInput 912_000) 943_718 @?= 32_768
    , testCase "装不下 32768 个词元时用实际空间减 4096" do
        clampMaxTokensToContext window (contextWithInput 1_030_000) 943_718 @?= window - 1_030_000 - 4096
    , testCase "小窗口只保留固定的 4096 余量" do
        clampMaxTokensToContext 32_768 (contextWithInput 20_000) 32_768 @?= 32_768 - 20_000 - 4096
    , testCase "输入已经超过窗口时给 1 个词元" do
        clampMaxTokensToContext window (contextWithInput 1_050_000) 943_718 @?= 1
    , testCase "窗口未知（不大于 0）时只保证至少 1 个词元" do
        clampMaxTokensToContext 0 (contextWithInput 1_050_000) 5_000 @?= 5_000
        clampMaxTokensToContext (-1) [] 0 @?= 1
    , testCase "窗口已知时不抬高请求的上限，0 仍是 0" do
        clampMaxTokensToContext window (contextWithInput 10) 0 @?= 0
    ]

-- 只覆盖中等预算的自定义预算。
customMedium :: ThinkingBudgets
customMedium = ThinkingBudgets {budgetMinimal = Nothing, budgetLow = Nothing, budgetMedium = Just 3_000, budgetHigh = Nothing}

thinkingBudgetTests :: TestTree
thinkingBudgetTests =
  testGroup
    "思考预算"
    [ testCase "默认预算" do
        map (`thinkingBudgetForLevel` Nothing) [TLMinimal, TLLow, TLMedium, TLHigh] @?= [1_024, 2_048, 8_192, 16_384]
    , testCase "超高与最大用高的预算" do
        clampReasoning TLXhigh @?= TLHigh
        clampReasoning TLMax @?= TLHigh
        clampReasoning TLLow @?= TLLow
        thinkingBudgetForLevel TLXhigh Nothing @?= 16_384
        thinkingBudgetForLevel TLMax (Just customMedium {budgetHigh = Just 20_000}) @?= 20_000
    , testCase "自定义预算逐级覆盖默认预算" do
        thinkingBudgetForLevel TLMedium (Just customMedium) @?= 3_000
        thinkingBudgetForLevel TLLow (Just customMedium) @?= 2_048
    , testCase "给回答至少留 1024 个词元" do
        clampThinkingBudgetToAnswerRoom 16_384 8_000 @?= 6_976
        clampThinkingBudgetToAnswerRoom 1_000 8_000 @?= 1_000
        clampThinkingBudgetToAnswerRoom 1_000 500 @?= 0
        minAnswerTokenCount @?= 1_024
    ]

adjustMaxTokensTests :: TestTree
adjustMaxTokensTests =
  testGroup
    "adjustMaxTokensForThinking"
    [ testCase "没有显式上限时用模型的上限，预算放在里面" do
        adjustMaxTokensForThinking Nothing 32_000 TLMedium Nothing @?= (32_000, 8_192)
    , testCase "显式上限之上加上思考预算" do
        adjustMaxTokensForThinking (Just 4_000) 32_000 TLMedium Nothing @?= (12_192, 8_192)
    , testCase "加上预算后不超过模型的上限" do
        adjustMaxTokensForThinking (Just 30_000) 32_000 TLHigh Nothing @?= (32_000, 16_384)
    , testCase "上限不大于预算时压缩预算，给回答留 1024 个词元" do
        adjustMaxTokensForThinking Nothing 8_000 TLHigh Nothing @?= (8_000, 6_976)
        adjustMaxTokensForThinking Nothing 500 TLMinimal Nothing @?= (500, 0)
    , testCase "上限正好等于预算时同样压缩" do
        adjustMaxTokensForThinking (Just 0) 10_000 TLLow Nothing @?= (2_048, 1_024)
    , testCase "超高按高的预算，并用自定义预算" do
        adjustMaxTokensForThinking (Just 1_000) 100_000 TLXhigh Nothing @?= (17_384, 16_384)
        adjustMaxTokensForThinking (Just 1_000) 100_000 TLMedium (Just customMedium) @?= (4_000, 3_000)
    ]

-- 带采样参数的推理模型。
samplingModel :: Model 'CustomApi
samplingModel =
  CustomModel
    "openai-completions"
    ModelFields
      { mfId = "sampler"
      , mfName = "Sampler"
      , mfProvider = "test"
      , mfBaseUrl = "https://example.com/v1"
      , mfInput = []
      , mfInputLimits = Nothing
      , mfCost = zeroCost
      , mfHeaders = []
      , mfRank = Nothing
      , mfLabel = Nothing
      , mfReasoning = True
      , mfThinkingLevelMap = Nothing
      , mfPromptCache = Nothing
      , mfContextWindow = 128_000
      , mfMaxTokens = 4_096
      , mfSamplingParams = Just (params [("temperature", A.Number 0.6), ("top_p", A.Number 0.95)])
      , mfSamplingParamsByThinkingLevel =
          Just
            ( Map.fromList
                [ (MTLOff, params [("temperature", A.Number 0.7)])
                , (MTLLevel TLHigh, params [("temperature", A.Number 1), ("top_k", A.Number 20)])
                ]
            )
      }

params :: [(Text, A.Value)] -> JsonObject
params = objectFromList

plainModel :: Model 'CustomApi
plainModel = mapModelFields (\fields -> fields {mfSamplingParams = Nothing, mfSamplingParamsByThinkingLevel = Nothing}) samplingModel

samplingParamsTests :: TestTree
samplingParamsTests =
  testGroup
    "resolveSamplingParams"
    [ testCase "都没有时没有采样参数" do
        resolveSamplingParams plainModel MTLOff Nothing @?= Nothing
    , testCase "按等级的覆盖盖过模型默认，请求的参数再盖过两者" do
        resolveSamplingParams samplingModel (MTLLevel TLHigh) (Just (params [("top_k", A.Number 40)]))
          @?= Just (params [("temperature", A.Number 1), ("top_p", A.Number 0.95), ("top_k", A.Number 40)])
    , testCase "按钳制后的生效等级选取覆盖" do
        -- 普通推理模型不提供 max，钳制到 high。
        resolveSamplingParams samplingModel (MTLLevel TLMax) Nothing
          @?= Just (params [("temperature", A.Number 1), ("top_p", A.Number 0.95), ("top_k", A.Number 20)])
    , testCase "没有该等级的覆盖时用模型默认" do
        resolveSamplingParams samplingModel (MTLLevel TLLow) Nothing
          @?= Just (params [("temperature", A.Number 0.6), ("top_p", A.Number 0.95)])
    , testCase "只有请求的参数时原样使用" do
        resolveSamplingParams plainModel MTLOff (Just (params [("seed", A.Number 1)])) @?= Just (params [("seed", A.Number 1)])
    ]

baseOptionsTests :: TestTree
baseOptionsTests =
  testGroup
    "buildBaseOptions"
    [ testCase "没有思考等级时按关闭选采样参数，输出上限用模型的" do
        let built = buildBaseOptions samplingModel [] Nothing simpleStreamOptions
        streamSamplingParams built @?= Just (params [("temperature", A.Number 0.7), ("top_p", A.Number 0.95)])
        streamMaxTokens built @?= Just 4_096
    , testCase "请求的输出上限同样钳制到上下文窗口" do
        let options = simpleStreamOptions {streamMaxTokens = Just 200_000}
        streamMaxTokens (buildBaseOptions samplingModel [] Nothing options) @?= Just (128_000 - 4_096)
    , testCase "显式的非空密钥优先，空密钥沿用选项里的" do
        let options = simpleStreamOptions {streamBase = (streamBase simpleStreamOptions) {prApiKey = Just "from-options"}}
        prApiKey (streamBase (buildBaseOptions plainModel [] (Just "explicit") options)) @?= Just "explicit"
        prApiKey (streamBase (buildBaseOptions plainModel [] (Just "") options)) @?= Just "from-options"
        prApiKey (streamBase (buildBaseOptions plainModel [] Nothing options)) @?= Just "from-options"
    , testCase "思考等级来自统一接口的 reasoning" do
        let options = simpleStreamOptions {streamExtra = (streamExtra simpleStreamOptions) {seReasoning = Just TLHigh}}
        streamSamplingParams (buildBaseOptions samplingModel [] Nothing options)
          @?= Just (params [("temperature", A.Number 1), ("top_p", A.Number 0.95), ("top_k", A.Number 20)])
    ]
