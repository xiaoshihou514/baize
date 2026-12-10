-- Cost 的测试：按目录单价计算成本（上游 models.ts 的 calculateCost，及
-- anthropic-cache-write-1h-cost.test.ts 里的计价断言），以及 OpenRouter 报告计费额的替换
-- （上游 utils/openrouter-cost.ts 与 test/openrouter-cost.test.ts）。
module Baize.Test.CostTests (tests) where

import Baize.Cost
import Baize.ModelSchema (ModelCost (..), ModelCostTier (..))
import Baize.Types
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Cost"
    [ cacheWriteTests
    , tierTests
    , imageOutputTests
    , totalTests
    , openRouterTargetTests
    , openRouterReportedCostTests
    ]

-- 只有四项单价的目录价格。
rates :: Double -> Double -> Double -> Double -> ModelCost
rates input output cacheRead cacheWrite =
  ModelCost
    { mcInput = input
    , mcOutput = output
    , mcCacheRead = cacheRead
    , mcCacheWrite = cacheWrite
    , mcImageOutput = Nothing
    , mcTiers = Nothing
    }

-- 门槛之上的一档价格。
tier :: Double -> ModelCost -> ModelCostTier
tier above cost = ModelCostTier {tierInputTokensAbove = above, tierCost = cost}

-- 只设输入、输出、缓存读、缓存写的用量。
usageOf :: Int -> Int -> Int -> Int -> Usage
usageOf input output cacheRead cacheWrite =
  zeroUsage
    { usageInput = input
    , usageOutput = output
    , usageCacheRead = cacheRead
    , usageCacheWrite = cacheWrite
    , usageTotalTokens = input + output + cacheRead + cacheWrite
    }

-- 浮点数在 1e-10 之内相等，对应上游的 toBeCloseTo(value, 10)。
assertClose :: String -> Double -> Double -> Assertion
assertClose label expected actual =
  assertBool
    (label <> "：期望 " <> show expected <> "，实际 " <> show actual)
    (abs (expected - actual) < 1e-10)

-- claude-opus-4-8 的目录价格：输入 5，5 分钟缓存写入 6.25（每百万词元）。1 小时写入 = 2 倍输入 = 10。
opus :: ModelCost
opus = rates 5 25 0.5 6.25

cacheWriteTests :: TestTree
cacheWriteTests =
  testGroup
    "1 小时缓存写入"
    [ testCase "1 小时部分按 2 倍输入价，其余按 5 分钟价" do
        let usage = (usageOf 100 5 0 1_000_000) {usageCacheWrite1h = Just 400_000}
        -- 600k × 6.25/M + 400k × 10/M = 3.75 + 4.0 = 7.75
        assertClose "缓存写入成本" 7.75 (costCacheWrite (calculateCost opus usage))
    , testCase "只在 message_delta 里报告的 1 小时写入同样按 2 倍输入价（#9210）" do
        -- vercel-ai-gateway 的 anthropic/claude-haiku-4.5：输入 1，缓存写入 1.25。
        let haiku = rates 1 5 0.1 1.25
            usage = (usageOf 3 4 0 6535) {usageCacheWrite1h = Just 6535}
        assertClose "缓存写入成本" (6535 * 1 * 2 / 1_000_000) (costCacheWrite (calculateCost haiku usage))
    , testCase "没有拆分时全部按 5 分钟价" do
        let usage = usageOf 100 5 0 1_000_000
        assertClose "缓存写入成本" 6.25 (costCacheWrite (calculateCost opus usage))
    , testCase "拆分为 0 时同样全部按 5 分钟价" do
        let usage = (usageOf 100 5 0 1_000_000) {usageCacheWrite1h = Just 0}
        assertClose "缓存写入成本" 6.25 (costCacheWrite (calculateCost opus usage))
    ]

-- OpenRouter 目录里的分档价格（上游 model-cost-tiers.test.ts 的期望值）。
openRouterTiered :: ModelCost
openRouterTiered =
  (rates 0.1 0.5 0.01 0.125) {mcTiers = Just [tier 100_000 (rates 0.5 2.5 0.05 0.625)]}

-- Vercel AI Gateway 目录里的两档价格。
gatewayTiered :: [ModelCostTier] -> ModelCost
gatewayTiered tiers = (rates 1 5 0.2 0) {mcTiers = Just tiers}

gatewayTiers :: [ModelCostTier]
gatewayTiers = [tier 32_000 (rates 1.8 9 0.2 0), tier 128_000 (rates 3 15 0.2 0)]

tierTests :: TestTree
tierTests =
  testGroup
    "分档价格"
    [ testCase "输入量正好等于门槛时用基础价格" do
        let cost = calculateCost openRouterTiered (usageOf 100_000 1_000_000 0 0)
        assertClose "输入成本" 0.01 (costInput cost)
        assertClose "输出成本" 0.5 (costOutput cost)
    , testCase "输入量超过门槛时四项都用该档价格" do
        let cost = calculateCost openRouterTiered (usageOf 100_001 1_000_000 0 0)
        assertClose "输入成本" (100_001 * 0.5 / 1_000_000) (costInput cost)
        assertClose "输出成本" 2.5 (costOutput cost)
    , testCase "缓存读与缓存写也计入门槛的输入量" do
        let cost = calculateCost openRouterTiered (usageOf 1 0 60_000 40_000)
        assertClose "输入成本" (0.5 / 1_000_000) (costInput cost)
        assertClose "缓存读成本" (60_000 * 0.05 / 1_000_000) (costCacheRead cost)
        assertClose "缓存写成本" (40_000 * 0.625 / 1_000_000) (costCacheWrite cost)
    , testCase "输出词元不计入门槛的输入量" do
        let cost = calculateCost openRouterTiered (usageOf 10 500_000 0 0)
        assertClose "输出成本" 0.25 (costOutput cost)
    , testCase "命中多档时用门槛最高的一档" do
        let cost = calculateCost (gatewayTiered gatewayTiers) (usageOf 200_000 1_000_000 0 0)
        assertClose "输入成本" 0.6 (costInput cost)
        assertClose "输出成本" 15 (costOutput cost)
    , testCase "只命中较低的一档时用它" do
        let cost = calculateCost (gatewayTiered gatewayTiers) (usageOf 100_000 1_000_000 0 0)
        assertClose "输入成本" 0.18 (costInput cost)
        assertClose "输出成本" 9 (costOutput cost)
    , testCase "档位的顺序无关紧要" do
        let cost = calculateCost (gatewayTiered (reverse gatewayTiers)) (usageOf 200_000 1_000_000 0 0)
        assertClose "输出成本" 15 (costOutput cost)
    , testCase "门槛相同的两档取先列出的一档" do
        let tied = gatewayTiered [tier 32_000 (rates 2 10 0 0), tier 32_000 (rates 4 20 0 0)]
            cost = calculateCost tied (usageOf 50_000 1_000_000 0 0)
        assertClose "输出成本" 10 (costOutput cost)
    , testCase "1 小时缓存写入按命中档的输入价加倍" do
        let usage = (usageOf 0 0 0 200_000) {usageCacheWrite1h = Just 200_000}
            cost = calculateCost openRouterTiered usage
        assertClose "缓存写成本" (200_000 * 0.5 * 2 / 1_000_000) (costCacheWrite cost)
    , testCase "空的档位列表等于没有分档" do
        let cost = calculateCost (gatewayTiered []) (usageOf 200_000 0 0 0)
        assertClose "输入成本" 0.2 (costInput cost)
    ]

-- 图像模型：输出 2，图像输出 40（每百万词元）。
imageModel :: ModelCost
imageModel = (rates 1 2 0 0) {mcImageOutput = Just 40}

imageOutputTests :: TestTree
imageOutputTests =
  testGroup
    "图像输出"
    [ testCase "图像词元按图像价，其余输出按输出价" do
        let usage = (usageOf 0 1_000 0 0) {usageImageOutput = Just 600}
        assertClose "输出成本" ((400 * 2 + 600 * 40) / 1_000_000) (costOutput (calculateCost imageModel usage))
    , testCase "没有拆分时全部输出都按图像价" do
        assertClose "输出成本" (1_000 * 40 / 1_000_000) (costOutput (calculateCost imageModel (usageOf 0 1_000 0 0)))
    , testCase "报告的图像词元多于输出时以输出为上限" do
        let usage = (usageOf 0 1_000 0 0) {usageImageOutput = Just 5_000}
        assertClose "输出成本" (1_000 * 40 / 1_000_000) (costOutput (calculateCost imageModel usage))
    , testCase "不是图像模型时忽略图像词元" do
        let usage = (usageOf 0 1_000 0 0) {usageImageOutput = Just 600}
        assertClose "输出成本" (1_000 * 2 / 1_000_000) (costOutput (calculateCost (rates 1 2 0 0) usage))
    , testCase "图像价取基础价格，不随分档变化" do
        let tiered = imageModel {mcTiers = Just [tier 10 ((rates 3 6 0 0) {mcImageOutput = Just 100})]}
            usage = (usageOf 100 1_000 0 0) {usageImageOutput = Just 600}
        assertClose "输出成本" ((400 * 6 + 600 * 40) / 1_000_000) (costOutput (calculateCost tiered usage))
    ]

totalTests :: TestTree
totalTests =
  testGroup
    "总额"
    [ testCase "总额是四项之和，且标为估算" do
        let usage = (usageOf 1_000 2_000 3_000 4_000) {usageCacheWrite1h = Just 1_000}
            cost = calculateCost opus usage
        assertClose "总额" (costInput cost + costOutput cost + costCacheRead cost + costCacheWrite cost) (costTotal cost)
        assertClose "输入成本" 0.005 (costInput cost)
        assertClose "输出成本" 0.05 (costOutput cost)
        assertClose "缓存读成本" 0.0015 (costCacheRead cost)
        assertClose "缓存写成本" ((3_000 * 6.25 + 1_000 * 10) / 1_000_000) (costCacheWrite cost)
        costTotalFromProvider cost @?= Just False
    , testCase "withCalculatedCost 把算好的成本写进用量，其余字段不变" do
        let usage = (usageOf 1_000_000 0 0 0) {usageReasoning = Just 7}
            model = ImageModel "img" "图像" PiImage "pi" "https://example.com" [] Nothing opus [] Nothing Nothing []
            updated = withCalculatedCost model usage
        assertClose "输入成本" 5 (costInput (usageCost updated))
        usageReasoning updated @?= Just 7
        usageInput updated @?= 1_000_000
    , testCase "calculateCostFor 用模型的目录价格" do
        let model = ImageModel "img" "图像" PiImage "pi" "https://example.com" [] Nothing opus [] Nothing Nothing []
        calculateCostFor model (usageOf 0 1_000_000 0 0) @?= calculateCost opus (usageOf 0 1_000_000 0 0)
    ]

openRouterTargetTests :: TestTree
openRouterTargetTests =
  testGroup
    "isOpenRouterTarget"
    [ testCase "认出内置提供商与使用 OpenRouter 端点的自定义提供商" do
        isOpenRouterTarget "openrouter" "https://example.com" @?= True
        isOpenRouterTarget "openrouter-work" "https://openrouter.ai/api/v1" @?= True
        isOpenRouterTarget "custom" "https://example.com/v1" @?= False
    , testCase "区域端点按主机名认出" do
        isOpenRouterTarget "custom" "https://eu.openrouter.ai/api/v1" @?= True
    ]

-- 目录估算的成本：总额 1。
catalogCost :: Cost
catalogCost =
  Cost
    { costInput = 0.25
    , costOutput = 0.75
    , costCacheRead = 0
    , costCacheWrite = 0
    , costTotal = 1
    , costTotalFromProvider = Nothing
    }

details :: Maybe Double -> Maybe Double -> Maybe Double -> OpenRouterCostDetails
details = OpenRouterCostDetails

accounting :: Maybe Double -> Maybe Bool -> Maybe OpenRouterCostDetails -> OpenRouterUsageAccounting
accounting = OpenRouterUsageAccounting

openRouterReportedCostTests :: TestTree
openRouterReportedCostTests =
  testGroup
    "applyOpenRouterReportedCost"
    [ testCase "非 BYOK 请求用 OpenRouter 报告的计费额" do
        let cost = applyOpenRouterReportedCost catalogCost (accounting (Just 0) (Just False) (Just (details (Just 0) (Just 0) (Just 0))))
        costTotal cost @?= 0
        costTotalFromProvider cost @?= Just True
    , testCase "BYOK 请求加上上游推理成本" do
        let cost = applyOpenRouterReportedCost catalogCost (accounting (Just 0.1) (Just True) (Just (details (Just 0.9) (Just 0.6) (Just 0.3))))
        costTotal cost @?= 1
        costTotalFromProvider cost @?= Just True
    , testCase "缺少上游总值时用提示与补全成本之和" do
        let cost = applyOpenRouterReportedCost catalogCost (accounting (Just 0.1) (Just True) (Just (details Nothing (Just 0.6) (Just 0.3))))
        assertBool "总额约为 1" (abs (costTotal cost - 1) < 0.005)
        costTotalFromProvider cost @?= Just True
    , testCase "计费信息不全时保留目录总额" do
        let start = catalogCost {costTotalFromProvider = Just False}
            first = applyOpenRouterReportedCost start (accounting Nothing (Just False) Nothing)
            second = applyOpenRouterReportedCost first (accounting (Just 0.1) (Just True) Nothing)
        costTotal second @?= 1
        costTotalFromProvider second @?= Just False
    , testCase "计费额无效（负数、NaN、无穷）时保留目录总额" do
        let invalid = [-0.1, 0 / 0, 1 / 0]
        mapM_
          (\value -> applyOpenRouterReportedCost catalogCost (accounting (Just value) (Just False) Nothing) @?= catalogCost)
          invalid
    , testCase "不知道是否 BYOK 时保留目录总额" do
        applyOpenRouterReportedCost catalogCost (accounting (Just 0.1) Nothing Nothing) @?= catalogCost
    , testCase "上游总值无效时不改用提示与补全之和" do
        let reported = accounting (Just 0.1) (Just True) (Just (details (Just (-1)) (Just 0.6) (Just 0.3)))
        applyOpenRouterReportedCost catalogCost reported @?= catalogCost
    , testCase "缺少上游总值且提示或补全成本无效时保留目录总额" do
        let missingCompletions = accounting (Just 0.1) (Just True) (Just (details Nothing (Just 0.6) Nothing))
            negativePrompt = accounting (Just 0.1) (Just True) (Just (details Nothing (Just (-0.6)) (Just 0.3)))
        applyOpenRouterReportedCost catalogCost missingCompletions @?= catalogCost
        applyOpenRouterReportedCost catalogCost negativePrompt @?= catalogCost
    , testCase "替换总额时不动各分项" do
        let cost = applyOpenRouterReportedCost catalogCost (accounting (Just 0.4) (Just False) Nothing)
        costInput cost @?= 0.25
        costOutput cost @?= 0.75
        costTotal cost @?= 0.4
    ]
