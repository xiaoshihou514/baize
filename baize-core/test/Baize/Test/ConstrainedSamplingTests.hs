-- ConstrainedSampling 的测试，移植自上游 test/constrained-sampling.test.ts 中与本模块相关的部分。
module Baize.Test.ConstrainedSamplingTests (tests) where

import Baize.ConstrainedSampling
import Baize.Json (JsonObject)
import Baize.Types
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

json :: Text -> Value
json = either error id . A.eitherDecodeStrict . TE.encodeUtf8

object :: Text -> JsonObject
object t = case json t of
  Object o -> o
  _ -> error "不是对象"

tool :: JsonObject -> Maybe ConstrainedSampling -> Tool
tool parameters = Tool "sample_tool" "Sample tool" parameters

payloadSchema :: JsonObject
payloadSchema = object "{\"type\":\"object\",\"properties\":{\"payload\":{\"type\":\"string\"}},\"required\":[\"payload\"],\"additionalProperties\":false}"

-- 把一串操作作用在缓冲上，收集各段文本。
expectRight :: Either Text a -> IO a
expectRight = either (assertFailure . T.unpack) pure

tests :: TestTree
tests =
  testGroup
    "ConstrainedSampling"
    [ testCase "派生严格 schema，不改变工具定义" do
        let parameters =
              object
                "{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\"},\"offset\":{\"type\":\"number\"},\"metadata\":{\"type\":\"object\",\"properties\":{\"enabled\":{\"type\":\"boolean\"}}},\"nullable\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}},\"required\":[\"path\",\"metadata\"]}"
        strict <- either (assertFailure . show) pure (makeStrictJsonSchema parameters)
        KeyMap.lookup "additionalProperties" parameters @?= Nothing
        -- aeson 的对象按键的字典序保存，所以 required 按字典序列出全部属性。
        Object strict
          @?= json
            "{\"type\":\"object\",\"additionalProperties\":false,\"required\":[\"metadata\",\"nullable\",\"offset\",\"path\"],\"properties\":{\"path\":{\"type\":\"string\"},\"offset\":{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]},\"metadata\":{\"type\":\"object\",\"additionalProperties\":false,\"required\":[\"enabled\"],\"properties\":{\"enabled\":{\"anyOf\":[{\"type\":\"boolean\"},{\"type\":\"null\"}]}}},\"nullable\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}}}"
    , testCase "只有 enum 的节点保留严格模式（#12049）" do
        let parameters = object "{\"type\":\"object\",\"properties\":{\"level\":{\"enum\":[\"low\",\"high\"]}},\"required\":[\"level\"]}"
        resolveJsonSchemaStrictSampling (tool parameters (Just (JsonSchemaStrict StrictPrefer))) True Nothing @?= Right True
    , testGroup
        "不能安全转换的 schema：prefer 退回非严格，require 失败"
        [ testCase (T.unpack reason) do
            makeStrictJsonSchema parameters @?= Left (UnsupportedStrictSchema reason)
            resolveJsonSchemaStrictSampling (tool parameters (Just (JsonSchemaStrict StrictPrefer))) True Nothing @?= Right False
            case resolveJsonSchemaStrictSampling (tool parameters (Just (JsonSchemaStrict StrictRequire))) True Nothing of
              Left message -> assertBool (T.unpack message) (reason `T.isInfixOf` message && "Tool \"sample_tool\" requires JSON-schema constrained sampling" `T.isPrefixOf` message)
              Right _ -> assertFailure "应当失败"
        | (parameters, reason) <-
            [ (object "{\"type\":\"object\",\"properties\":{\"metadata\":{\"type\":\"object\",\"properties\":{},\"additionalProperties\":{\"type\":\"string\"}}},\"required\":[\"metadata\"]}", "schema-valued or true additionalProperties is unsupported")
            , (object "{\"allOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}}},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"number\"}}}]}", "allOf schemas are unsupported")
            , (object "{\"type\":\"object\",\"properties\":{\"value\":{\"anyOf\":[{\"type\":\"object\",\"properties\":{\"nested\":{\"type\":\"string\"}}},{\"type\":\"null\"}]}},\"required\":[\"value\"]}", "object and array unions are unsupported")
            , (object "{\"type\":\"object\",\"properties\":{\"child\":{\"$ref\":\"https://example.com/child.json\"}},\"required\":[\"child\"]}", "$ref schemas are unsupported")
            , (object "{\"type\":\"object\",\"properties\":{\"commandArguments\":{\"type\":\"array\",\"items\":{}}}}", "schemas without a type are unsupported")
            , (object "{\"type\":\"object\",\"properties\":{\"value\":{\"description\":\"Any JSON value\"}},\"required\":[\"value\"]}", "schemas without a type are unsupported")
            , (object "{\"type\":\"object\",\"properties\":{\"mode\":{\"const\":\"fast\"}},\"required\":[\"mode\"]}", "schemas without a type are unsupported")
            ]
        ]
    , testCase "其他不支持的情形" do
        makeStrictJsonSchema (object "{\"type\":\"string\"}") @?= Left (UnsupportedStrictSchema "root schema must have type object")
        makeStrictJsonSchema (object "{\"type\":\"object\",\"properties\":{\"a\":true}}") @?= Left (UnsupportedStrictSchema "boolean schemas are unsupported")
        makeStrictJsonSchema (object "{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}") @?= Left (UnsupportedStrictSchema "tuple schemas are unsupported")
        makeStrictJsonSchema (object "{\"type\":\"object\",\"required\":[\"x\"]}") @?= Left (UnsupportedStrictSchema "required contains an unknown property")
        makeStrictJsonSchema (object "{\"type\":\"string\",\"properties\":{}}") @?= Left (UnsupportedStrictSchema "properties require type object")
        makeStrictJsonSchema (object "{\"anyOf\":[]}") @?= Left (UnsupportedStrictSchema "anyOf must contain at least one schema")
        makeStrictJsonSchemaWith (Just (\k _ -> k == "format")) (object "{\"type\":\"object\",\"properties\":{\"d\":{\"type\":\"string\",\"format\":\"date\"}}}")
          @?= Left (UnsupportedStrictSchema "format: \"date\" is unsupported")
    , testCase "不支持严格模式的提供商" do
        resolveJsonSchemaStrictSampling (tool payloadSchema (Just (JsonSchemaStrict StrictPrefer))) False Nothing @?= Right False
        resolveJsonSchemaStrictSampling (tool payloadSchema (Just (JsonSchemaStrict StrictRequire))) False Nothing
          @?= Left "Tool \"sample_tool\" requires JSON-schema constrained sampling, but strict tools are unsupported."
        resolveJsonSchemaStrictSampling (tool payloadSchema Nothing) True Nothing @?= Right False
        prefersJsonSchemaStrictSampling (tool payloadSchema (Just (JsonSchemaStrict StrictPrefer))) @?= True
        prefersJsonSchemaStrictSampling (tool payloadSchema (Just (JsonSchemaStrict StrictRequire))) @?= False
        getJsonSchemaToolParameters (tool payloadSchema Nothing) False @?= Right payloadSchema
    , testCase "语法约束：取 lark，其次 regex" do
        let lark = tool payloadSchema (Just (GrammarConstrained [(OpenAILark, "start: /[a-z]+/")]))
        resolveGrammarConstrainedSampling lark True @?= Right (Just (GrammarConstrainedSampling OpenAILark "start: /[a-z]+/" "payload"))
        resolveGrammarConstrainedSampling lark False @?= Right Nothing
        let regex = tool payloadSchema (Just (GrammarConstrained [(OpenAILark, "  "), (OpenAIRegex, "[a-z]+")]))
        resolveGrammarConstrainedSampling regex True @?= Right (Just (GrammarConstrainedSampling OpenAIRegex "[a-z]+" "payload"))
        resolveGrammarConstrainedSampling (tool payloadSchema (Just (GrammarConstrained []))) True
          @?= Left "Tool \"sample_tool\" cannot use grammar constrained sampling: no supported grammar variant was provided."
        resolveGrammarConstrainedSampling (tool payloadSchema (Just (JsonSchemaStrict StrictPrefer))) True @?= Right Nothing
    , testCase "语法约束要求恰好一个必需的字符串属性" do
        let grammar = Just (GrammarConstrained [(OpenAILark, "start: /x/")])
            failure schema = resolveGrammarConstrainedSampling (tool (object schema) grammar) True
        failure "{\"type\":\"array\"}" @?= Left "Tool \"sample_tool\" cannot use grammar constrained sampling: grammar constrained sampling requires an object parameter schema."
        failure "{\"type\":\"object\",\"required\":[\"a\",\"b\"]}" @?= Left "Tool \"sample_tool\" cannot use grammar constrained sampling: grammar constrained sampling requires exactly one required string property."
        failure "{\"type\":\"object\",\"required\":[\"a\"]}" @?= Left "Tool \"sample_tool\" cannot use grammar constrained sampling: grammar constrained sampling requires a properties entry for a."
        failure "{\"type\":\"object\",\"required\":[\"a\"],\"properties\":{\"a\":{\"type\":\"number\"}}}" @?= Left "Tool \"sample_tool\" cannot use grammar constrained sampling: grammar constrained sampling property a must have type string."
    , testCase "各语法工具的输入属性" do
        let grammarTool = tool payloadSchema (Just (GrammarConstrained [(OpenAILark, "start: /x/")]))
            other = (tool payloadSchema Nothing) {toolName = "other"}
        createGrammarToolInputProperties [grammarTool, other] True @?= Right (Map.fromList [("sample_tool", "payload")])
        createGrammarToolInputProperties [grammarTool, other] False @?= Right Map.empty
    , testCase "语法工具调用的输入必须是字符串" do
        getGrammarToolInput "sample_tool" (object "{\"payload\":\"abc\"}") "payload" @?= Right "abc"
        getGrammarToolInput "sample_tool" (object "{}") "payload" @?= Left "Grammar tool call \"sample_tool\" requires argument \"payload\" to be a string."
        getGrammarToolInput "sample_tool" (object "{\"payload\":42}") "payload" @?= Left "Grammar tool call \"sample_tool\" requires argument \"payload\" to be a string."
    , testCase "语法输入的 JSON 增量只追加" do
        (buffer1, first) <- expectRight (appendGrammarToolInputJsonDelta emptyGrammarToolInputJsonBuffer "payload" "a\"")
        (buffer2, second) <- expectRight (closeGrammarToolInputJson buffer1 "payload" (Just "a\"\nb"))
        json (maybe "" id first <> maybe "" id second) @?= json "{\"payload\":\"a\\\"\\nb\"}"
        fmap snd (closeGrammarToolInputJson buffer2 "payload" (Just "a\"\nb")) @?= Right Nothing
        fmap snd (closeGrammarToolInputJson buffer2 "payload" (Just "changed"))
          @?= Left "grammar tool input for property \"payload\" changed after it was closed"
        fmap snd (appendGrammarToolInputJsonDelta buffer2 "payload" "x")
          @?= Left "grammar tool input for property \"payload\" changed after it was closed"
        grammarToolInput buffer2 @?= "a\"\nb"
        grammarToolInputClosed buffer2 @?= True
    , testCase "最终输入必须接续已流出的输入" do
        (buffer, _) <- expectRight (appendGrammarToolInputJsonDelta emptyGrammarToolInputJsonBuffer "payload" "abc")
        fmap snd (closeGrammarToolInputJson buffer "payload" (Just "abd"))
          @?= Left "grammar tool input for property \"payload\" changed non-monotonically"
    , testCase "空增量没有文本；没有最终输入时按已流出的输入关闭" do
        (buffer, none) <- expectRight (appendGrammarToolInputJsonDelta emptyGrammarToolInputJsonBuffer "payload" "")
        none @?= Nothing
        (_, closing) <- expectRight (closeGrammarToolInputJson buffer "payload" Nothing)
        closing @?= Just "{\"payload\":\"\"}"
    , testCase "流式拼出的 JSON 解析回原输入" do
        let deltas = [T.pack ("chunk " <> show i <> " \"quoted\" \\ \n\t\1") | i <- [0 :: Int .. 200]]
            step (current, acc) delta = case appendGrammarToolInputJsonDelta current "payload" delta of
              Right (next, piece) -> (next, acc <> maybe [] pure piece)
              Left e -> error (T.unpack e)
            (buffer, pieces) = foldl step (emptyGrammarToolInputJsonBuffer, []) deltas
        (_, closing) <- expectRight (closeGrammarToolInputJson buffer "payload" (Just (T.concat deltas)))
        json (T.concat (pieces ++ maybe [] pure closing)) @?= Object (KeyMap.singleton "payload" (String (T.concat deltas)))
    , testCase "关闭之后 append 失败" $
        assertBool "应当失败" (isLeft (appendGrammarToolInputJsonDelta (either (error . T.unpack) fst (closeGrammarToolInputJson emptyGrammarToolInputJsonBuffer "p" Nothing)) "p" "x"))
    ]
