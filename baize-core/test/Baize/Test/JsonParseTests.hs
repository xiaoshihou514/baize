-- 容错 JSON 解析的测试，移植上游 test/json-parse.test.ts，并补充 repairJson 的逐条规则。
module Baize.Test.JsonParseTests (tests) where

import Baize.Json
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests = testGroup "JsonParse" [repairTests, parseWithRepairTests, toolArgumentsTests]

-- 期望的对象。
object :: [(Text, A.Value)] -> JsonObject
object = objectFromList

repairTests :: TestTree
repairTests =
  testGroup
    "repairJson"
    [ testCase "字符串外的文本原样保留" $
        repairJson "{ \"a\" :\n 1 }" @?= "{ \"a\" :\n 1 }"
    , testCase "字符串里的原始控制字符被转义" $
        repairJson "{\"a\":\"x\ny\tz\r\b\f\x01\x1f\"}" @?= "{\"a\":\"x\\ny\\tz\\r\\b\\f\\u0001\\u001f\"}"
    , testCase "无效转义前的反斜杠被加倍" $
        repairJson "{\"a\":\"\\d \\q\"}" @?= "{\"a\":\"\\\\d \\\\q\"}"
    , testCase "合法的转义保持不变" $
        repairJson "{\"a\":\"\\\" \\\\ \\/ \\b \\f \\n \\r \\t \\u00e9\"}" @?= "{\"a\":\"\\\" \\\\ \\/ \\b \\f \\n \\r \\t \\u00e9\"}"
    , testCase "不足四位十六进制数字的 \\u 保留为文本" $ do
        repairJson "{\"a\":\"\\usepackage\"}" @?= "{\"a\":\"\\\\usepackage\"}"
        repairJson "{\"a\":\"\\u12\"}" @?= "{\"a\":\"\\\\u12\"}"
    , testCase "文本末尾孤零零的反斜杠被加倍" $
        repairJson "\"abc\\" @?= "\"abc\\\\"
    , testCase "孤立的代理项转义换成 U+FFFD，成对的保留" $ do
        -- 上游的 JSON.parse 接受孤立代理项；Text 存不下它们，aeson 拒绝它们，所以修复时替换掉。
        repairJson "\"\\ud83d\\ude00\"" @?= "\"\\ud83d\\ude00\""
        repairJson "\"\\ud83dx\"" @?= "\"\\ufffdx\""
        repairJson "\"\\ude00\"" @?= "\"\\ufffd\""
    , testProperty "合法 JSON 的文本修复前后相同" $
        forAll genValue \value ->
          let text = TE.decodeUtf8 (BL.toStrict (A.encode value))
           in repairJson text === text
    ]

parseWithRepairTests :: TestTree
parseWithRepairTests =
  testGroup
    "parseJsonWithRepair"
    [ testCase "保留无效的 \\u 转义为文本，不丢字段（#10868）" $ do
        parseJsonWithRepair "{\"text\":\"\\url{x}\"}" @?= Right (A.Object (object [("text", A.String "\\url{x}")]))
        parseJsonWithRepair "{\"path\":\"a.tex\",\"content\":\"\\usepackage{x}\",\"mode\":\"w\"}"
          @?= Right (A.Object (object [("path", A.String "a.tex"), ("content", A.String "\\usepackage{x}"), ("mode", A.String "w")]))
    , testCase "解码合法的 \\u 转义" $
        parseJsonWithRepair "{\"text\":\"caf\\u00e9 \\url\"}" @?= Right (A.Object (object [("text", A.String "café \\url")]))
    , testCase "原始控制字符被修复后读入" $
        parseJsonWithRepair "{\"a\":\"x\ny\"}" @?= Right (A.Object (object [("a", A.String "x\ny")]))
    , testCase "孤立的代理项读成 U+FFFD" $
        parseJsonWithRepair "{\"a\":\"\\ud83d!\"}" @?= Right (A.Object (object [("a", A.String "\xFFFD!")]))
    , testCase "修复不了的文本报告失败" $ do
        assertBool "截断的对象" (isLeft (parseJsonWithRepair "{\"a\":1"))
        assertBool "畸形的数字" (isLeft (parseJsonWithRepair "{\"a\":.5}"))
    , testCase "parseJsonObjectWithRepair 只接受对象" $ do
        parseJsonObjectWithRepair "{\"a\":1}" @?= Right (object [("a", A.Number 1)])
        assertBool "数组不是对象" (isLeft (parseJsonObjectWithRepair "[1]"))
    ]

toolArgumentsTests :: TestTree
toolArgumentsTests =
  testGroup
    "parseToolCallArguments（#10897）"
    [ testCase "解析完整的 JSON 并修复无效转义" $ do
        let result = parseToolCallArguments (Just "{\"kind\":\"seek\",\"note\":\"\\url\"}")
        toolArguments result @?= object [("kind", A.String "seek"), ("note", A.String "\\url")]
        toolArgumentsError result @?= Nothing
    , testCase "空文本与缺席的文本得到空参数" $
        mapM_
          ( \input -> do
              let result = parseToolCallArguments input
              toolArguments result @?= KeyMap.empty
              toolArgumentsError result @?= Nothing
          )
          [Nothing, Just "", Just "  \n\t"]
    , testCase "不保留畸形 JSON 的合法前缀" $ do
        let raw = "{\"action\":\"apply\",\"actions\":[{\"kind\":\"seek\",\"time\":.5}]}"
            result = parseToolCallArguments (Just raw)
        toolArguments result @?= KeyMap.empty
        assertBool "错误里带有原文预览" (maybe False ("\n\n参数原文预览：\n" `T.isInfixOf`) (toolArgumentsError result))
        assertBool "错误以原文结尾" (maybe False (raw `T.isSuffixOf`) (toolArgumentsError result))
    , testCase "不补全截断的 JSON" $ do
        let raw = "{\"kind\":\"seek\",\"clipId\":\"clip-fl"
            result = parseToolCallArguments (Just raw)
        toolArguments result @?= KeyMap.empty
        assertBool "错误以原文结尾" (maybe False (raw `T.isSuffixOf`) (toolArgumentsError result))
    , testCase "语法错误只附前 256 个字符" $ do
        let raw = "{\"body\":\"" <> T.replicate 512 "长" <> "不要回显这个结尾"
            result = parseToolCallArguments (Just raw)
        toolArguments result @?= KeyMap.empty
        fmap (snd . T.breakOn "\n\n参数原文预览：\n") (toolArgumentsError result)
          @?= Just ("\n\n参数原文预览：\n" <> T.take 256 raw <> "…")
    , testCase "拒绝不是对象的 JSON" $ do
        let result = parseToolCallArguments (Just "[1,2]")
        toolArguments result @?= KeyMap.empty
        toolArgumentsError result @?= Just "工具参数必须是 JSON 对象"
    , testCase "null 也不是对象" $
        assertBool "报告错误" (isJust (toolArgumentsError (parseToolCallArguments (Just "null"))))
    ]

-- 随机的合法 JSON 值。
genValue :: Gen A.Value
genValue = sized go
  where
    go size =
      oneof $
        [ A.String . T.pack <$> listOf (elements "ab \n\t\\\"/é😀\x01{},:")
        , A.toJSON <$> (arbitrary :: Gen Int)
        , A.Bool <$> arbitrary
        , pure A.Null
        ]
          <> if size <= 0
            then []
            else
              [ A.toJSON <$> resize (size `div` 2) (listOf (go (size `div` 3)))
              , A.Object . object <$> resize (size `div` 2) (listOf ((,) . T.pack <$> listOf (elements "ab\"\\é") <*> go (size `div` 3)))
              ]
