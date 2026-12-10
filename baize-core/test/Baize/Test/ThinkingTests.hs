-- Thinking 的测试：模型支持的思考等级与等级的钳制
-- （上游 models.ts 的 getSupportedThinkingLevels、clampThinkingLevel，及 test/max-thinking.test.ts）。
module Baize.Test.ThinkingTests (tests) where

import Baize.ModelSchema
import Baize.Thinking
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: TestTree
tests =
  testGroup
    "Thinking"
    [ supportedTests
    , clampTests
    , propertyTests
    ]

off, minimal, low, medium, high, xhigh, maxLevel :: ModelThinkingLevel
off = MTLOff
minimal = MTLLevel TLMinimal
low = MTLLevel TLLow
medium = MTLLevel TLMedium
high = MTLLevel TLHigh
xhigh = MTLLevel TLXhigh
maxLevel = MTLLevel TLMax

-- 由等级与映射值造出映射；映射值为 Nothing 表示该等级不受支持（上游的 null）。
levelMap :: [(ModelThinkingLevel, Maybe Text)] -> Maybe ThinkingLevelMap
levelMap = Just . Map.fromList

-- openai-codex 的 gpt-5.6、gpt-6 系列的映射：xhigh 与 max 映射成同名值。
codexMap :: Maybe ThinkingLevelMap
codexMap = levelMap [(xhigh, Just "xhigh"), (maxLevel, Just "max")]

supportedTests :: TestTree
supportedTests =
  testGroup
    "getSupportedThinkingLevels"
    [ testCase "等级表由低到高" do
        extendedThinkingLevels @?= [off, minimal, low, medium, high, xhigh, maxLevel]
    , testCase "普通推理模型不提供 xhigh 与 max" do
        getSupportedThinkingLevels True Nothing @?= [off, minimal, low, medium, high]
    , testCase "映射了 xhigh 与 max 的模型提供全部等级" do
        getSupportedThinkingLevels True codexMap @?= extendedThinkingLevels
    , testCase "high 与 max 之间可以有空缺" do
        getSupportedThinkingLevels True (levelMap [(xhigh, Nothing), (maxLevel, Just "max")])
          @?= [off, minimal, low, medium, high, maxLevel]
    , testCase "不支持推理的模型只有关闭" do
        getSupportedThinkingLevels False Nothing @?= [off]
        getSupportedThinkingLevels False codexMap @?= [off]
    , testCase "映射为不支持的等级被隐藏，包括关闭" do
        getSupportedThinkingLevels True (levelMap [(off, Nothing), (minimal, Nothing)])
          @?= [low, medium, high]
    , testCase "普通等级映射成任意值都仍然可用" do
        getSupportedThinkingLevels True (levelMap [(minimal, Just "low"), (high, Just "max")])
          @?= [off, minimal, low, medium, high]
    , testCase "空映射等于没有映射" do
        getSupportedThinkingLevels True (Just Map.empty) @?= getSupportedThinkingLevels True Nothing
    ]

clampTests :: TestTree
clampTests =
  testGroup
    "clampThinkingLevel"
    [ testCase "普通推理模型把 max 钳制到 high" do
        clampThinkingLevel True Nothing maxLevel @?= high
        clampThinkingLevel True Nothing xhigh @?= high
    , testCase "high 与 max 之间有空缺时 xhigh 向上取 max" do
        clampThinkingLevel True (levelMap [(xhigh, Nothing), (maxLevel, Just "max")]) xhigh @?= maxLevel
    , testCase "支持的等级原样返回" do
        mapM_ (\level -> clampThinkingLevel True codexMap level @?= level) extendedThinkingLevels
    , testCase "不支持推理的模型总是关闭" do
        clampThinkingLevel False Nothing high @?= off
        clampThinkingLevel False codexMap maxLevel @?= off
    , testCase "不能关闭思考的模型把关闭向上取最低等级" do
        clampThinkingLevel True (levelMap [(off, Nothing)]) off @?= minimal
    , testCase "先向上找，再向下找" do
        let holes = levelMap [(minimal, Nothing), (low, Nothing)]
        clampThinkingLevel True holes minimal @?= medium
        clampThinkingLevel True (levelMap [(high, Nothing)]) high @?= medium
    , testCase "没有任何可用等级时是关闭" do
        let none = levelMap [(level, Nothing) | level <- extendedThinkingLevels]
        getSupportedThinkingLevels True none @?= []
        clampThinkingLevel True none medium @?= off
    ]

-- 随机的映射：每个等级缺席、不支持或映射成一个字符串。
genLevelMap :: Gen (Maybe ThinkingLevelMap)
genLevelMap = do
  entries <- mapM entryFor extendedThinkingLevels
  oneof [pure Nothing, pure (Just (Map.fromList (catMaybes entries)))]
  where
    entryFor level = elements [Nothing, Just (level, Nothing), Just (level, Just "value")]

propertyTests :: TestTree
propertyTests =
  testGroup
    "性质"
    [ testProperty "钳制的结果总是可用的等级（有可用等级时）" $
        forAll genLevelMap \thinkingMap ->
          forAll (elements extendedThinkingLevels) \requested ->
            forAll arbitrary \reasoning ->
              let available = getSupportedThinkingLevels reasoning thinkingMap
               in not (null available) ==> clampThinkingLevel reasoning thinkingMap requested `elem` available
    , testProperty "钳制先取不低于请求的最低可用等级" $
        forAll genLevelMap \thinkingMap ->
          forAll (elements extendedThinkingLevels) \requested ->
            let available = getSupportedThinkingLevels True thinkingMap
                higher = filter (>= requested) available
             in not (null higher) ==> clampThinkingLevel True thinkingMap requested === minimum higher
    , testProperty "可用等级保持由低到高的顺序" $
        forAll genLevelMap \thinkingMap ->
          let available = getSupportedThinkingLevels True thinkingMap
           in and (zipWith (<) available (drop 1 available))
    ]
