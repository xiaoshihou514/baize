-- Validation 的测试：移植上游 pi-schema 的 validator.test.ts、coerce.test.ts，
-- pi-ai 的 validation.test.ts 与 validation-probes.test.ts，并跑一遍 JSON-Schema-Test-Suite 的 draft-07 夹具。
--
-- 上游用 TypeBox 构造的 schema 在这里写成等价的 JSON。只有 JavaScript 才有的值（bytes、bigint、
-- undefined、函数）与按对象身份的断言不移植。
module Baize.Test.ValidationTests (tests) where

import Baize.Types (Tool (..), ToolCall (..))
import Baize.Validation
import Baize.Validation.JsText (jsDoubleText, jsStringToNumber)
import Control.Exception (IOException, try)
import Control.Monad (forM, unless)
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

-- 工具

json :: Text -> Value
json = either error id . A.eitherDecodeStrict . TE.encodeUtf8

compileWith :: CompileOptions -> Text -> Validator
compileWith options schema = either (error . T.unpack) id (compileSchema options (json schema))

compileDefault :: Text -> Validator
compileDefault = compileWith defaultCompileOptions

withFormats :: CompileOptions
withFormats = defaultCompileOptions {optFormats = Just standardFormats}

rejecting :: CompileOptions
rejecting = defaultCompileOptions {optUnresolvedRefs = RejectUnresolved}

err :: Text -> Text -> Text -> ValidationError
err = ValidationError

checks :: Validator -> Text -> Bool
checks v = checkValue v . json

errorsOf :: Validator -> Text -> [ValidationError]
errorsOf v = validationErrors v . json

coerceWith :: Text -> Text -> Value
coerceWith schema = coerceValue (compileWith withFormats schema) . json

-- 对象 schema 里唯一必需属性 value 转换后的值。
coerceProperty :: Text -> Text -> Value
coerceProperty schema value =
  case coerceWith ("{\"type\":\"object\",\"properties\":{\"value\":" <> schema <> "},\"required\":[\"value\"]}") ("{\"value\":" <> value <> "}") of
    Object o -> maybe (error "没有 value") id (KeyMap.lookup "value" o)
    other -> other

parsed :: Validator -> Text -> Either [ValidationError] Value
parsed v = parseValue v . json

tests :: TestTree
tests =
  testGroup
    "Validation"
    [ validatorTests
    , coerceTests
    , toolTests
    , probeTests
    , textTests
    , suiteTests
    ]

-- pi-schema 的 validator.test.ts

readSchema :: Text
readSchema = "{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\"},\"offset\":{\"type\":\"integer\",\"minimum\":1}},\"required\":[\"path\"],\"additionalProperties\":false}"

blockSchema :: Text
blockSchema =
  "{\"anyOf\":[{\"type\":\"object\",\"properties\":{\"kind\":{\"const\":\"text\"},\"text\":{\"type\":\"string\"}},\"required\":[\"kind\",\"text\"],\"additionalProperties\":false},{\"type\":\"object\",\"properties\":{\"kind\":{\"const\":\"image\"},\"width\":{\"type\":\"integer\",\"minimum\":0}},\"required\":[\"kind\",\"width\"],\"additionalProperties\":false}]}"

filterSchema :: Text
filterSchema =
  "{\"type\":\"object\",\"properties\":{\"where\":{\"$ref\":\"#/$defs/F\"}},\"$defs\":{\"F\":{\"oneOf\":[{\"type\":\"object\",\"properties\":{\"field\":{\"type\":\"string\"},\"eq\":{\"type\":\"string\"}},\"required\":[\"field\",\"eq\"],\"additionalProperties\":false},{\"type\":\"object\",\"properties\":{\"and\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/F\"}}},\"required\":[\"and\"],\"additionalProperties\":false}]}}}"

validatorTests :: TestTree
validatorTests =
  testGroup
    "校验器"
    [ testGroup
        "错误"
        [ testCase "在字段处报告缺失的字段与未知的字段" $
            errorsOf (compileDefault readSchema) "{\"offset\":0,\"extra\":true}"
              @?= [ err "/path" "required" "missing"
                  , err "/offset" "minimum" "expected >= 1"
                  , err "/extra" "additionalProperties" "unknown field"
                  ]
        , testCase "有效的值没有错误" $ errorsOf (compileDefault readSchema) "{\"path\":\"a.ts\"}" @?= []
        , testCase "报告带标签联合按标签选中的分支" do
            let v = compileDefault ("{\"type\":\"array\",\"items\":" <> blockSchema <> "}")
            errorsOf v "[{\"kind\":\"text\",\"text\":\"a\"},{\"kind\":\"image\",\"width\":-1}]" @?= [err "/1/width" "minimum" "expected >= 0"]
            errorsOf v "[{\"kind\":\"video\"}]" @?= [err "/0/kind" "anyOf" "expected one of [\"text\",\"image\"]"]
        , testCase "路径里的 ~ 与 / 按 JSON Pointer 转义" $
            errorsOf (compileDefault "{\"type\":\"object\",\"properties\":{\"a/b~c\":{\"type\":\"string\"}}}") "{\"a/b~c\":1}"
              @?= [err "/a~1b~0c" "type" "expected string, got integer"]
        , testCase "跟随 $ref 进入被引用的 schema" $
            errorsOf
              (compileDefault "{\"$defs\":{\"point\":{\"type\":\"object\",\"properties\":{\"x\":{\"type\":\"number\"}},\"required\":[\"x\"]}},\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/point\"}}")
              "[{\"x\":1},{}]"
              @?= [err "/1/x" "required" "missing"]
        ]
    , testGroup
        "值"
        [ testCase "名字像 Object.prototype 成员的属性按自有属性检查" do
            let v = compileDefault "{\"type\":\"object\",\"properties\":{\"constructor\":{\"type\":\"string\"},\"toString\":{\"type\":\"number\"}},\"required\":[\"constructor\"],\"additionalProperties\":false}"
            checks v "{}" @?= False
            checks v "{\"constructor\":\"a\"}" @?= True
            checks v "{\"constructor\":\"a\",\"toString\":\"b\"}" @?= False
        , testCase "名字像 Object.prototype 成员的类型不接受任何值" $ checks (compileDefault "{\"type\":\"constructor\"}") "1" @?= False
        , testCase "检查可以单独使用" do
            let v = compileDefault readSchema
            filter (checkValue v) [json "{\"path\":\"a\"}", json "{\"path\":1}"] @?= [json "{\"path\":\"a\"}"]
        ]
    , testGroup
        "选项"
        [ testCase "不给格式时 format 只是注解" do
            let schema = "{\"type\":\"string\",\"format\":\"email\"}"
            checks (compileDefault schema) "\"not an email\"" @?= True
            checks (compileWith withFormats schema) "\"not an email\"" @?= False
            checks (compileWith withFormats schema) "\"a@example.com\"" @?= True
        , testCase "$ref 可以指向登记的文档" do
            let point = json "{\"type\":\"object\",\"properties\":{\"x\":{\"type\":\"number\"}},\"required\":[\"x\"]}"
                v = compileWith defaultCompileOptions {optSchemas = [("https://example.com/point.json", point)]} "{\"$ref\":\"https://example.com/point.json\"}"
            checks v "{\"x\":1}" @?= True
            checks v "{}" @?= False
        , testCase "指向不存在之处的 $ref 让编译失败" do
            let failure schema = either id (const "") (compileSchema defaultCompileOptions (json schema))
            assertBool "外部文档" ("Unresolved $ref" `T.isInfixOf` failure "{\"$ref\":\"https://example.com/missing.json\"}")
            assertBool "本地定义" ("Unresolved $ref" `T.isInfixOf` failure "{\"$ref\":\"#/$defs/missing\"}")
        , testCase "draft-07 的语义：$ref 覆盖兄弟关键字" do
            let schema = "{\"definitions\":{\"s\":{\"type\":\"string\"}},\"$ref\":\"#/definitions/s\",\"maxLength\":1}"
            checks (compileWith defaultCompileOptions {optDraft = Draft7} schema) "\"ab\"" @?= True
            checks (compileDefault schema) "\"ab\"" @?= False
        ]
    , testGroup
        "schema"
        [ testCase "递归的 schema" do
            let v = compileDefault "{\"type\":\"object\",\"properties\":{\"value\":{\"type\":\"number\"},\"children\":{\"type\":\"array\",\"items\":{\"$ref\":\"#\"}}},\"required\":[\"value\"]}"
            checks v "{\"value\":1,\"children\":[{\"value\":2,\"children\":[{\"value\":3}]}]}" @?= True
            errorsOf v "{\"value\":1,\"children\":[{\"value\":2,\"children\":[{}]}]}" @?= [err "/children/0/children/0/value" "required" "missing"]
        , testCase "相对的根 $id 只应用一次（#11697）" do
            let schema = "{\"$id\":\"schemas/tool.json\",\"type\":\"object\",\"properties\":{\"count\":{\"$ref\":\"#/$defs/count\"}},\"required\":[\"count\"],\"$defs\":{\"count\":{\"type\":\"integer\"}}}"
            checks (compileDefault schema) "{\"count\":2}" @?= True
            let v = compileWith rejecting schema
            checks v "{\"count\":2}" @?= True
            errorsOf v "{\"count\":\"a\"}" @?= [err "/count" "type" "expected integer, got string"]
            parsed (compileDefault schema) "{\"count\":\"2\"}" @?= Right (json "{\"count\":2}")
        , testCase "带 unevaluated 关键字的 schema 里相对的根 $id 只应用一次" do
            let props = "{\"$id\":\"schemas/tool.json\",\"type\":\"object\",\"properties\":{\"count\":{\"$ref\":\"#/$defs/count\"}},\"$defs\":{\"count\":{\"type\":\"integer\"}},\"unevaluatedProperties\":false}"
                v = compileWith rejecting props
            checks v "{\"count\":2}" @?= True
            errorsOf v "{\"count\":2,\"extra\":1}" @?= [err "/extra" "unevaluatedProperties" "unknown field"]
            let items = "{\"$id\":\"schemas/list.json\",\"type\":\"array\",\"prefixItems\":[{\"$ref\":\"#/$defs/count\"}],\"$defs\":{\"count\":{\"type\":\"integer\"}},\"unevaluatedItems\":false}"
            checks (compileWith rejecting items) "[2]" @?= True
            checks (compileDefault items) "[2,3]" @?= False
        , testCase "说明带相对 $id 的嵌套资源下的错误" do
            let cloned = "{\"$id\":\"https://example.com/root.json\",\"allOf\":[{\"$ref\":\"#/$defs/child\"}],\"$defs\":{\"child\":{\"$id\":\"schemas/tool.json\",\"$ref\":\"#/$defs/props\",\"unevaluatedProperties\":false,\"$defs\":{\"props\":{\"properties\":{\"count\":{\"type\":\"integer\"}}}}}}}"
            errorsOf (compileDefault cloned) "{\"count\":2,\"extra\":1}" @?= [err "/extra" "unevaluatedProperties" "unknown field"]
            let branch = "{\"$id\":\"https://example.com/root.json\",\"anyOf\":[{\"$id\":\"a/b.json\",\"$ref\":\"#/$defs/n\",\"$defs\":{\"n\":{\"type\":\"integer\"}}},{\"type\":\"boolean\"}]}"
            errorsOf (compileDefault branch) "{}" @?= [err "" "type" "expected integer, got object"]
        , testCase "畸形的 schema 编译失败" $
            case compileSchema defaultCompileOptions (json "{\"properties\":{\"a\":1}}") of
              Left message -> assertBool (T.unpack message) ("must be an object or a boolean" `T.isInfixOf` message)
              Right _ -> assertFailure "应当失败"
        ]
    , testGroup
        "未解析的引用"
        [ testCase "默认在编译时失败" do
            compileSchema defaultCompileOptions (json dangling) `failsWith` "Unresolved $ref #/definitions/Missing"
            compileSchema defaultCompileOptions (json external) `failsWith` "Unresolved $ref https://example.com/schemas/t.json"
        , testCase "unresolvedRefs: reject 时只让那一处的值失败" do
            mapM_
              ( \schema -> do
                  let v = compileWith rejecting schema
                  checks v "{}" @?= True
                  checks v "{\"t\":1}" @?= False
              )
              [dangling, external]
            errorsOf (compileWith rejecting dangling) "{\"t\":1}" @?= [err "/t" "$ref" "unresolved reference #/definitions/Missing"]
        , testCase "那一处的值不做转换" $
            parsed (compileWith rejecting dangling) "{\"t\":\"1\"}" @?= Left [err "/t" "$ref" "unresolved reference #/definitions/Missing"]
        , testCase "没有定义的相对引用" $
            errorsOf (compileWith rejecting "{\"type\":\"object\",\"properties\":{\"a\":{\"$ref\":\"A\"}}}") "{\"a\":{\"x\":\"1\"}}"
              @?= [err "/a" "$ref" "unresolved reference A"]
        ]
    , testGroup
        "作为属性、模式属性与数组项的叶子检查"
        [ testCase "与单独的检查一致" $
            mapM_
              ( \(schema, values) -> do
                  let alone = compileDefault schema
                      closed = compileDefault ("{\"type\":\"object\",\"properties\":{\"p\":" <> schema <> "},\"additionalProperties\":false}")
                      open = compileDefault ("{\"type\":\"object\",\"properties\":{\"p\":" <> schema <> "},\"required\":[\"q\"]}")
                      items = compileDefault ("{\"type\":\"array\",\"items\":" <> schema <> "}")
                  mapM_
                    ( \value -> do
                        let expected = checks alone value
                        [checks closed ("{\"p\":" <> value <> "}"), checks open ("{\"p\":" <> value <> ",\"q\":1}"), checks items ("[" <> value <> "]")]
                          @?= [expected, expected, expected]
                    )
                    values
              )
              leaves
        , testCase "以任意顺序找到属性" do
            let v = compileDefault "{\"type\":\"object\",\"properties\":{\"a\":{\"const\":1},\"b\":{\"type\":\"string\"},\"c\":{\"type\":\"integer\",\"minimum\":0}},\"required\":[\"a\",\"c\"],\"additionalProperties\":false}"
            map (checks v) ["{\"a\":1,\"b\":\"x\",\"c\":0}", "{\"c\":0,\"b\":\"x\",\"a\":1}", "{\"a\":1,\"c\":0,\"a2\":1}", "{\"c\":-1,\"a\":1}", "{\"c\":0,\"b\":1,\"a\":1}", "{\"c\":0,\"b\":\"x\"}"]
              @?= [True, True, False, False, False, False]
        ]
    , testCase "字符串长度按码点计" do
        checks (compileDefault "{\"type\":\"string\",\"maxLength\":1}") "\"😀\"" @?= True
        checks (compileDefault "{\"type\":\"string\",\"minLength\":2}") "\"😀\"" @?= False
        checks (compileDefault "{\"type\":\"string\",\"minLength\":2,\"maxLength\":2}") "\"😀😀\"" @?= True
    , testGroup
        "错误消息"
        [ testCase "最多列出 20 个枚举值" do
            let values = [T.pack ("v" <> show i) | i <- [0 :: Int .. 4999]]
                enum = "[" <> T.intercalate "," (map (\x -> "\"" <> x <> "\"") values) <> "]"
                v = compileDefault ("{\"type\":\"object\",\"properties\":{\"e\":{\"type\":\"string\",\"enum\":" <> enum <> "}}}")
            checks v "{\"e\":\"v4999\"}" @?= True
            map errorMessage (errorsOf v "{\"e\":\"v5000\"}")
              @?= ["expected one of [" <> T.intercalate "," (map (\x -> "\"" <> x <> "\"") (take 20 values)) <> ", ... and 4980 more]"]
            errorsOf (compileDefault "{\"enum\":[\"a\",\"b\"]}") "\"c\"" @?= [err "" "enum" "expected one of [\"a\",\"b\"]"]
        , testCase "接受 10000 个值的枚举" do
            let enum = "[" <> T.intercalate "," [T.pack ("\"member" <> show i <> "\"") | i <- [0 :: Int .. 9999]] <> "]"
            checks (compileDefault ("{\"enum\":" <> enum <> "}")) "\"member9999\"" @?= True
        , testCase "用文字描述 contains 的界" do
            let at extra = map errorMessage (take 1 (errorsOf (compileDefault ("{\"type\":\"array\"," <> extra <> "}")) "[\"a\"]"))
            at "\"contains\":{\"type\":\"number\"}" @?= ["expected at least 1 matching item"]
            at "\"contains\":{\"type\":\"number\"},\"minContains\":2" @?= ["expected at least 2 matching items"]
            at "\"contains\":{\"type\":\"string\"},\"maxContains\":0,\"minContains\":0" @?= ["expected at most 0 matching items"]
            at "\"contains\":{\"type\":\"number\"},\"minContains\":1,\"maxContains\":3" @?= ["expected between 1 and 3 matching items"]
        , testCase "oneOf 的失败归咎于声明了对象最多属性的分支" $
            errorsOf (compileDefault filterSchema) "{\"where\":{\"and\":[{\"field\":\"a\",\"eq\":1,\"x\":2}]}}"
              @?= [ err "/where/and/0/eq" "type" "expected string, got integer"
                  , err "/where/and/0/x" "additionalProperties" "unknown field"
                  ]
        , testCase "经同一引用在两处到达的值在每处各说明一次" $
            errorsOf
              (compileDefault "{\"type\":\"object\",\"properties\":{\"a\":{\"$ref\":\"#/$defs/P\"},\"b\":{\"$ref\":\"#/$defs/P\"}},\"$defs\":{\"P\":{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}}}}}")
              "{\"a\":{\"n\":\"x\"},\"b\":{\"n\":\"x\"}}"
              @?= [err "/a/n" "type" "expected integer, got string", err "/b/n" "type" "expected integer, got string"]
        ]
    , testCase "TypeBox 额外的格式：url 与 json-pointer-uri-fragment" do
        let url = compileWith withFormats "{\"type\":\"string\",\"format\":\"url\"}"
        checks url "\"https://example.com/a?b=1\"" @?= True
        checks url "\"not a url\"" @?= False
        let fragment = compileWith withFormats "{\"type\":\"string\",\"format\":\"json-pointer-uri-fragment\"}"
        checks fragment "\"#/a/b~1c\"" @?= True
        checks fragment "\"#/a b\"" @?= False
        checks fragment "\"/a\"" @?= False
    ]
  where
    dangling = "{\"type\":\"object\",\"properties\":{\"t\":{\"$ref\":\"#/definitions/Missing\"}}}"
    external = "{\"type\":\"object\",\"properties\":{\"t\":{\"$ref\":\"https://example.com/schemas/t.json\"}}}"
    failsWith result expected = case result of
      Left message -> assertBool (T.unpack message) (expected `T.isInfixOf` message)
      Right _ -> assertFailure "应当失败"
    leaves =
      [ ("{\"const\":\"a\"}", ["\"a\"", "\"b\"", "1", "null"])
      , ("{\"const\":null}", ["null", "0", "false", "\"null\""])
      , ("{\"enum\":[\"a\",1,null]}", ["\"a\"", "1", "null", "\"b\"", "2", "true"])
      , ("{\"type\":[\"string\",\"null\"]}", ["\"a\"", "null", "1", "{}", "[]"])
      , ("{\"type\":[\"integer\",\"boolean\"]}", ["1", "1.5", "true", "\"1\""])
      , ("{\"type\":[\"number\",\"array\"]}", ["1.5", "2", "[]", "{}"])
      , ("{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}", ["\"a\"", "null", "1"])
      , ("{\"anyOf\":[{\"type\":\"integer\"},{\"type\":\"string\",\"minLength\":2}]}", ["1", "1.5", "\"ab\"", "\"a\""])
      , ("{\"type\":\"integer\",\"minimum\":1,\"exclusiveMaximum\":5}", ["1", "4", "5", "0", "2.5", "\"2\""])
      , ("{\"type\":\"number\",\"exclusiveMinimum\":0,\"maximum\":1}", ["0.5", "1", "0", "1.5", "\"0.5\""])
      , ("{\"type\":\"integer\",\"multipleOf\":2}", ["2", "3", "2.5"])
      , ("{\"type\":\"string\",\"minLength\":2,\"maxLength\":3}", ["\"ab\"", "\"abc\"", "\"a\"", "\"abcd\"", "\"😀😀\"", "12"])
      , ("{\"type\":\"string\",\"pattern\":\"^a+$\"}", ["\"aa\"", "\"ab\"", "1"])
      , ("{\"minimum\":1}", ["1", "0", "\"x\"", "null"])
      ]

-- pi-schema 的 coerce.test.ts

coerceTests :: TestTree
coerceTests =
  testGroup
    "类型转换"
    [ testCase "不改变输入，只转换需要转换的部分" do
        let schema = "{\"type\":\"object\",\"properties\":{\"count\":{\"type\":\"number\"},\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}},\"required\":[\"count\",\"tags\"]}"
        coerceWith schema "{\"count\":\"42\",\"tags\":\"a\"}" @?= json "{\"count\":42,\"tags\":[\"a\"]}"
        coerceWith schema "{\"count\":42,\"tags\":[\"a\"]}" @?= json "{\"count\":42,\"tags\":[\"a\"]}"
    , testCase "转换不了的值留给校验报告" do
        let v = compileDefault "{\"type\":\"object\",\"properties\":{\"count\":{\"type\":\"number\"}},\"required\":[\"count\"]}"
            coerced = coerceValue v (json "{\"count\":\"many\"}")
        coerced @?= json "{\"count\":\"many\"}"
        checkValue v coerced @?= False
    , testCase "parse 返回转换后的值或它的错误" do
        let v = compileDefault "{\"type\":\"object\",\"properties\":{\"count\":{\"type\":\"number\"},\"name\":{\"type\":\"string\"}},\"required\":[\"count\",\"name\"]}"
        parsed v "{\"count\":\"many\",\"name\":7}" @?= Left [err "/count" "type" "expected number, got string"]
    , testCase "validate 不做转换" $
        validateValue (compileDefault "{\"type\":\"object\",\"properties\":{\"count\":{\"type\":\"number\"},\"tags\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}}}") (json "{\"count\":\"42\",\"tags\":\"a\"}")
          @?= Left [err "/count" "type" "expected number, got string", err "/tags" "type" "expected array, got string"]
    , testGroup
        "第 1 遍：可选的 null"
        [ testCase "去掉可选且不接受 null 的属性里的 null，嵌套的也去掉" $
            coerceWith
              "{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\"},\"offset\":{\"type\":\"number\"},\"nullable\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]},\"metadata\":{\"type\":\"object\",\"properties\":{\"enabled\":{\"type\":\"boolean\"}}}},\"required\":[\"path\",\"metadata\"]}"
              "{\"path\":\"file.txt\",\"offset\":null,\"nullable\":null,\"metadata\":{\"enabled\":null}}"
              @?= json "{\"path\":\"file.txt\",\"nullable\":null,\"metadata\":{}}"
        , testCase "保留属性是 $ref 的 null（引用可能接受它）" $
            coerceWith "{\"type\":\"object\",\"properties\":{\"value\":{\"$ref\":\"#/$defs/value\"}},\"$defs\":{\"value\":{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}}}" "{\"value\":null}"
              @?= json "{\"value\":null}"
        , testCase "走进数组项" $
            coerceWith "{\"type\":\"array\",\"items\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"integer\"}},\"required\":[\"a\"]}}" "[{\"a\":\"x\",\"b\":null}]"
              @?= json "[{\"a\":\"x\"}]"
        ]
    , testGroup
        "第 2 遍：TypeBox 的转换规则"
        [ testCase "按类型转换原始值" do
            coerceProperty "{\"type\":\"number\"}" "\"42\"" @?= json "42"
            coerceProperty "{\"type\":\"number\"}" "\"\"" @?= json "0"
            coerceProperty "{\"type\":\"number\"}" "\"true\"" @?= json "1"
            coerceProperty "{\"type\":\"integer\"}" "\"3.5\"" @?= json "3"
            coerceProperty "{\"type\":\"integer\"}" "1.5" @?= json "1"
            coerceProperty "{\"type\":\"boolean\"}" "\"1\"" @?= json "true"
            coerceProperty "{\"type\":\"boolean\"}" "\"FALSE\"" @?= json "false"
            coerceProperty "{\"type\":\"null\"}" "\"null\"" @?= Null
            coerceProperty "{\"type\":\"string\"}" "42" @?= json "\"42\""
        , testCase "把单个值包成数组并转换各项" do
            coerceProperty "{\"type\":\"array\",\"items\":{\"type\":\"number\"}}" "\"1\"" @?= json "[1]"
            coerceProperty "{\"type\":\"array\",\"items\":{\"type\":\"string\"}}" "null" @?= json "[\"null\"]"
        , testCase "元组就地转换各项，从不包装" do
            let tuple = "{\"type\":\"array\",\"prefixItems\":[{\"type\":\"number\"},{\"type\":\"boolean\"}],\"items\":false}"
            coerceProperty tuple "[\"1\",\"true\"]" @?= json "[1,true]"
            coerceProperty tuple "\"1\"" @?= json "\"1\""
        , testCase "const 与 enum 只在结果是成员时转换" do
            coerceProperty "{\"const\":1}" "\"1\"" @?= json "1"
            coerceProperty "{\"const\":1}" "\"2\"" @?= json "\"2\""
            coerceProperty "{\"enum\":[1,2,\"hello\"]}" "\"2\"" @?= json "2"
            coerceProperty "{\"enum\":[1,2,\"hello\"]}" "\"world\"" @?= json "\"world\""
        , testCase "联合保留已被接受的值，否则取第一个转换后被接受的分支" do
            let union = "{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}"
            coerceProperty union "null" @?= Null
            coerceProperty union "\"42\"" @?= json "42"
            coerceProperty union "\"null\"" @?= Null
            coerceProperty "{\"oneOf\":[{\"type\":\"boolean\"},{\"type\":\"number\"}]}" "\"1\"" @?= json "true"
        , testCase "allOf 依次用每个成员转换" $
            coerceWith "{\"allOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"}}},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"boolean\"}}}]}" "{\"a\":\"1\",\"b\":\"true\"}"
              @?= json "{\"a\":1,\"b\":true}"
        , testCase "跟随 $ref" $
            coerceWith "{\"type\":\"object\",\"properties\":{\"item\":{\"$ref\":\"#/$defs/item\"}},\"$defs\":{\"item\":{\"type\":\"object\",\"properties\":{\"id\":{\"type\":\"integer\"}}}}}" "{\"item\":{\"id\":\"7\"}}"
              @?= json "{\"item\":{\"id\":7}}"
        , testCase "带 $dynamicRef 的 schema 从根 $id 跟随相对的 $ref" do
            let schema = "{\"$id\":\"https://example.com/root.json\",\"$dynamicAnchor\":\"node\",\"type\":\"object\",\"properties\":{\"count\":{\"$ref\":\"defs/n.json\"},\"children\":{\"type\":\"array\",\"items\":{\"$dynamicRef\":\"#node\"}}}}"
                v = compileWith defaultCompileOptions {optSchemas = [("https://example.com/defs/n.json", json "{\"type\":\"integer\"}")]} schema
            coerceValue v (json "{\"count\":\"2\"}") @?= json "{\"count\":2}"
            parsed v "{\"count\":\"2\"}" @?= Right (json "{\"count\":2}")
        , testCase "转换 patternProperties 与 additionalProperties" $
            coerceWith "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"}},\"patternProperties\":{\"^n_\":{\"type\":\"number\"}},\"additionalProperties\":{\"type\":\"boolean\"}}" "{\"a\":\"1\",\"n_x\":\"2\",\"other\":\"true\"}"
              @?= json "{\"a\":1,\"n_x\":2,\"other\":true}"
        ]
    , testGroup
        "第 3 遍：按类型的原始转换"
        [ testCase "与 Ajv 的 coerceTypes 一致" $
            mapM_
              (\(schema, input, expected) -> coerceProperty schema input @?= json expected)
              [ ("{\"type\":\"number\"}", "true", "1")
              , ("{\"type\":\"number\"}", "null", "0")
              , ("{\"type\":\"integer\"}", "\"42\"", "42")
              , ("{\"type\":\"boolean\"}", "\"true\"", "true")
              , ("{\"type\":\"boolean\"}", "0", "false")
              , ("{\"type\":\"string\"}", "true", "\"true\"")
              , ("{\"type\":\"null\"}", "\"\"", "null")
              , ("{\"type\":\"null\"}", "0", "null")
              , ("{\"type\":\"null\"}", "false", "null")
              ]
        , testCase "匹配类型数组之一的值保留，否则取第一个能转换的类型" do
            coerceProperty "{\"type\":[\"number\",\"string\"]}" "\"1\"" @?= json "\"1\""
            coerceProperty "{\"type\":[\"boolean\",\"number\"]}" "\"1\"" @?= json "1"
            coerceProperty "{\"type\":[\"integer\",\"null\"]}" "\"5\"" @?= json "5"
        , testCase "可为 null 的数组接受 null" $ coerceProperty "{\"type\":[\"array\",\"null\"],\"items\":{\"type\":\"string\"}}" "null" @?= Null
        , testCase "值不匹配任何分支时转换可为 null 的联合" do
            coerceProperty "{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}" "\"42\"" @?= json "42"
            coerceProperty "{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}" "null" @?= Null
        , testCase "没有规则能转换的值保持无效" do
            let v = compileDefault "{\"type\":\"object\",\"properties\":{\"value\":{\"type\":\"integer\"}},\"required\":[\"value\"]}"
            mapM_ (\input -> checkValue v (coerceValue v (json ("{\"value\":" <> input <> "}"))) @?= False) ["\"abc\"", "\"4x\"", "{}", "[\"1\",\"2\"]"]
        ]
    , testGroup
        "几遍冲突时转换规则优先"
        [ testCase "必需的字符串里 null 变成 'null'" $ coerceProperty "{\"type\":\"string\"}" "null" @?= json "\"null\""
        , testCase "数里 '' 变成 0" $ coerceProperty "{\"type\":\"number\"}" "\"\"" @?= json "0"
        , testCase "'0' 变成布尔值" $ coerceProperty "{\"type\":\"boolean\"}" "\"0\"" @?= json "false"
        , testCase "整数里 '42.1' 截断" $ coerceProperty "{\"type\":\"integer\"}" "\"42.1\"" @?= json "42"
        , testCase "可选的 null 在转换之前去掉" $
            coerceWith "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}}}" "{\"name\":null}" @?= json "{}"
        ]
    , testGroup
        "递归的 schema"
        [ testCase "经递归联合按第一个接受的分支转换" do
            let v = compileDefault treeSchema
            parsed v "{\"t\":[\"a\",[\"b\"]]}" @?= Right (json "{\"t\":[\"a\",[\"b\"]]}")
            parsed v "{\"t\":5}" @?= Right (json "{\"t\":\"5\"}")
            parsed v "{\"t\":[5]}" @?= Right (json "{\"t\":[\"5\"]}")
            parsed (compileDefault jsonSchema) "{\"data\":{\"a\":[1,null]}}" @?= Right (json "{\"data\":{\"a\":[1,\"null\"]}}")
        , testCase "递归 schema 转换不了的值原样留下" do
            let v = compileDefault treeSchema
            assertBool "应当无效" (isLeft (parsed v "{\"t\":{}}"))
            coerceValue v (json "{\"t\":{\"a\":1}}") @?= json "{\"t\":{\"a\":1}}"
        , testCase "引用自身的标量或数组" do
            let v = compileDefault "{\"type\":\"object\",\"properties\":{\"value\":{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"array\",\"items\":{\"$ref\":\"#/properties/value\"}}]}},\"required\":[\"value\"]}"
            parsed v "{\"value\":\"42\"}" @?= Right (json "{\"value\":42}")
            parsed v "{\"value\":[\"1\",[\"2\"]]}" @?= Right (json "{\"value\":[1,[2]]}")
            assertBool "应当无效" (isLeft (parsed v "{\"value\":{}}"))
        , testCase "每次调用之间重置重入状态" do
            let v = compileDefault "{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"array\",\"items\":{\"$ref\":\"#\"}}]}"
            mapM_
              ( \_ -> do
                  assertBool "应当无效" (isLeft (parsed v "{}"))
                  parsed v "\"42\"" @?= Right (json "42")
                  parsed v "[1,\"2\",[\"3\"]]" @?= Right (json "[1,2,[3]]")
              )
              [1 :: Int .. 20]
        , testCase "每个分支都拒绝的深层值在线性时间里转换并说明" do
            let v = compileDefault deepSchema
                deep = iterate (\x -> "{\"c\":" <> x <> "}") "{\"x\":1}" !! 40
                missing = [err ("/s" <> T.replicate i "/c" <> "/a") "required" "missing" | i <- [0 .. 40]]
                leaf = err ("/s" <> T.replicate 40 "/c" <> "/x") "type" "expected object, got integer"
            parsed v ("{\"s\":" <> deep <> "}") @?= Left (missing ++ [leaf])
        ]
    , testGroup
        "各遍里的成员关键字"
        [ testCase "模式属性不交给 additionalProperties" do
            parsed (compileDefault "{\"type\":\"object\",\"patternProperties\":{\"^.*$\":{\"type\":\"number\"}},\"additionalProperties\":{\"type\":\"string\"}}") "{\"n1\":\"1\"}"
              @?= Right (json "{\"n1\":1}")
            coerceWith "{\"type\":\"object\",\"patternProperties\":{\"^n_\":{\"type\":[\"integer\",\"null\"]}},\"additionalProperties\":{\"type\":\"string\"}}" "{\"n_a\":\"5\",\"other\":7}"
              @?= json "{\"n_a\":5,\"other\":\"7\"}"
        , testCase "声明的、模式的与附加的属性值里的可选 null 一样去掉" $
            mapM_
              (\schema -> parsed (compileDefault schema) "{\"entry\":{\"n\":null}}" @?= Right (json "{\"entry\":{}}"))
              [ "{\"type\":\"object\",\"properties\":{\"entry\":" <> item <> "},\"required\":[\"entry\"]}"
              , "{\"type\":\"object\",\"additionalProperties\":" <> item <> "}"
              , "{\"type\":\"object\",\"patternProperties\":{\"^entry$\":" <> item <> "},\"additionalProperties\":false}"
              ]
        , testCase "模式与附加属性下的 null 保留：这些键不是可选属性" $
            parsed (compileDefault "{\"type\":\"object\",\"additionalProperties\":{\"type\":[\"integer\",\"null\"]}}") "{\"n\":null}" @?= Right (json "{\"n\":null}")
        , testCase "元组项里的可选 null 与数组项一样去掉" do
            let element = "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}}}"
            coerceValue (compileDefault ("{\"type\":\"array\",\"items\":" <> element <> "}")) (json "[{\"n\":null}]") @?= json "[{}]"
            coerceValue (compileDefault ("{\"type\":\"array\",\"prefixItems\":[" <> element <> "],\"items\":false}")) (json "[{\"n\":null}]") @?= json "[{}]"
        , testCase "第 3 遍按类型转换元组项" $
            coerceWith "{\"type\":\"array\",\"prefixItems\":[{\"type\":[\"integer\",\"null\"]},{\"type\":[\"boolean\",\"null\"]}]}" "[\"5\",\"true\"]" @?= json "[5,true]"
        , testCase "联合节点在分支之外声明的属性也转换" $
            parsed (compileDefault "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"integer\"},\"b\":{\"type\":\"integer\"}},\"anyOf\":[{\"required\":[\"a\"]},{\"required\":[\"b\"]}]}") "{\"a\":\"3.5\"}"
              @?= Right (json "{\"a\":3}")
        , testGroup
            "节点自己的属性转换后再检查候选"
            [ testCase keyword $
                parsed
                  ( compileDefault
                      ( "{\"type\":\"object\",\""
                          <> T.pack keyword
                          <> "\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":{\"type\":\"integer\"}}},\"required\":[\"a\"]},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"boolean\"}},\"required\":[\"b\"]}],\"properties\":{\"c\":{\"type\":\"integer\"}},\"required\":[\"c\"]}"
                      )
                  )
                  "{\"a\":\"3\",\"c\":\"2\"}"
                  @?= Right (json "{\"a\":[3],\"c\":2}")
            | keyword <- ["anyOf", "oneOf"]
            ]
        ]
    ]
  where
    item = "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\",\"minimum\":1}}}"

treeSchema :: Text
treeSchema = "{\"type\":\"object\",\"properties\":{\"t\":{\"$ref\":\"#/$defs/Tree\"}},\"$defs\":{\"Tree\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/Tree\"}}]}}}"

jsonSchema :: Text
jsonSchema =
  "{\"type\":\"object\",\"properties\":{\"data\":{\"$ref\":\"#/$defs/Json\"}},\"required\":[\"data\"],\"$defs\":{\"Json\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"number\"},{\"type\":\"boolean\"},{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/Json\"}},{\"type\":\"object\",\"additionalProperties\":{\"$ref\":\"#/$defs/Json\"}}]}}}"

deepSchema :: Text
deepSchema =
  "{\"type\":\"object\",\"properties\":{\"s\":{\"$ref\":\"#/$defs/S\"}},\"$defs\":{\"S\":{\"anyOf\":[{\"type\":\"object\",\"additionalProperties\":{\"$ref\":\"#/$defs/S\"},\"required\":[\"a\"]},{\"type\":\"object\",\"additionalProperties\":{\"$ref\":\"#/$defs/S\"},\"required\":[\"b\"]}]}}}"

-- pi-ai 的 validation.test.ts

echoTool :: Text -> Tool
echoTool schema = Tool "echo" "Echo tool" (asObject (json ("{\"type\":\"object\",\"properties\":{\"value\":" <> schema <> "},\"required\":[\"value\"]}"))) Nothing

asObject :: Value -> KeyMap.KeyMap Value
asObject (Object o) = o
asObject _ = error "不是对象"

callWith :: Text -> ToolCall
callWith arguments = ToolCall "tool-1" "echo" (asObject (json arguments)) Nothing Nothing Nothing

toolTests :: TestTree
toolTests =
  testGroup
    "工具参数"
    [ testCase "按普通 JSON schema 转换" $
        mapM_
          ( \(schema, input, expected) ->
              validateToolArguments (echoTool schema) (callWith ("{\"value\":" <> input <> "}")) @?= Right (asObject (json ("{\"value\":" <> expected <> "}")))
          )
          [ ("{\"type\":\"number\"}", "\"42\"", "42")
          , ("{\"type\":\"number\"}", "true", "1")
          , ("{\"type\":\"number\"}", "null", "0")
          , ("{\"type\":\"integer\"}", "\"42\"", "42")
          , ("{\"type\":\"boolean\"}", "\"true\"", "true")
          , ("{\"type\":\"boolean\"}", "\"false\"", "false")
          , ("{\"type\":\"boolean\"}", "1", "true")
          , ("{\"type\":\"boolean\"}", "0", "false")
          , ("{\"type\":\"string\"}", "null", "\"null\"")
          , ("{\"type\":\"string\"}", "true", "\"true\"")
          , ("{\"type\":\"null\"}", "\"\"", "null")
          , ("{\"type\":\"null\"}", "0", "null")
          , ("{\"type\":\"null\"}", "false", "null")
          , ("{\"type\":[\"number\",\"string\"]}", "\"1\"", "\"1\"")
          , ("{\"type\":[\"boolean\",\"number\"]}", "\"1\"", "1")
          , ("{\"type\":\"boolean\"}", "\"1\"", "true")
          , ("{\"type\":\"boolean\"}", "\"0\"", "false")
          , ("{\"type\":\"null\"}", "\"null\"", "null")
          , ("{\"type\":\"integer\"}", "\"42.1\"", "42")
          , ("{\"type\":\"array\",\"items\":{\"type\":\"number\"}}", "\"7\"", "[7]")
          ]
    , testCase "可选且不可为 null 的属性里的 null 当作省略" do
        let tool = Tool "echo" "Echo tool" (asObject (json "{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\"},\"offset\":{\"type\":\"number\"},\"nullable\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]},\"metadata\":{\"type\":\"object\",\"properties\":{\"enabled\":{\"type\":\"boolean\"}}}},\"required\":[\"path\",\"metadata\"]}")) Nothing
        validateToolArguments tool (callWith "{\"path\":\"file.txt\",\"offset\":null,\"nullable\":null,\"metadata\":{\"enabled\":null}}")
          @?= Right (asObject (json "{\"path\":\"file.txt\",\"nullable\":null,\"metadata\":{}}"))
    , testCase "引用的 schema 可为 null 时保留可选的 null" do
        let tool = Tool "echo" "" (asObject (json "{\"type\":\"object\",\"properties\":{\"value\":{\"$ref\":\"#/$defs/value\"}},\"$defs\":{\"value\":{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}}}")) Nothing
        validateToolArguments tool (callWith "{\"value\":null}") @?= Right (asObject (json "{\"value\":null}"))
    , testCase "保留已经匹配可为 null 的分支的值" do
        validateToolArguments (echoTool "{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}") (callWith "{\"value\":null}") @?= Right (asObject (json "{\"value\":null}"))
        validateToolArguments (echoTool "{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}") (callWith "{\"value\":null}") @?= Right (asObject (json "{\"value\":null}"))
        validateToolArguments (echoTool "{\"anyOf\":[{\"type\":\"number\"},{\"type\":\"null\"}]}") (callWith "{\"value\":\"42\"}") @?= Right (asObject (json "{\"value\":42}"))
        validateToolArguments (echoTool "{\"type\":[\"array\",\"null\"],\"items\":{\"type\":\"string\"}}") (callWith "{\"value\":null}") @?= Right (asObject (json "{\"value\":null}"))
    , testCase "拒绝不合法的转换" $
        mapM_
          ( \(schema, input) -> case validateToolArguments (echoTool schema) (callWith ("{\"value\":" <> input <> "}")) of
              Left message -> assertBool (T.unpack message) ("Validation failed" `T.isPrefixOf` message)
              Right _ -> assertFailure "应当失败"
          )
          [("{\"type\":\"boolean\"}", "\"yes\""), ("{\"type\":\"number\"}", "\"abc\""), ("{\"type\":\"null\"}", "\"nil\""), ("{\"type\":\"integer\"}", "\"4x\"")]
    , testCase "列出错误与收到的参数，格式与上游一字不差" $
        validateToolArguments (echoTool "{\"type\":\"number\"}") (callWith "{\"value\":\"many\"}")
          @?= Left "Validation failed for tool \"echo\":\n  - value: expected number, got string\n\nReceived arguments:\n{\n  \"value\": \"many\"\n}"
    , testCase "多个错误与嵌套的参数" $
        validateToolArguments
          (Tool "edit" "" (asObject (json "{\"type\":\"object\",\"properties\":{\"edits\":{\"type\":\"array\",\"items\":{\"type\":\"object\",\"properties\":{\"oldText\":{\"type\":\"string\"}},\"required\":[\"oldText\"]}}},\"required\":[\"edits\",\"path\"]}")) Nothing)
          (ToolCall "1" "edit" (asObject (json "{\"edits\":[{\"oldText\":[1,{}]},{}]}")) Nothing Nothing Nothing)
          @?= Left "Validation failed for tool \"edit\":\n  - path: missing\n  - edits.0.oldText: expected string, got array\n  - edits.1.oldText: missing\n\nReceived arguments:\n{\n  \"edits\": [\n    {\n      \"oldText\": [\n        1,\n        {}\n      ]\n    },\n    {}\n  ]\n}"
    , testCase "在属性处报告缺失的必需属性" $
        case validateToolArguments (echoTool "{\"type\":\"string\"}") (callWith "{}") of
          Left message -> assertBool (T.unpack message) ("  - value: missing" `T.isInfixOf` message)
          Right _ -> assertFailure "应当失败"
    , testCase "参数 JSON 畸形时报告它，而不是校验空参数（#10897）" $
        validateToolArguments (echoTool "{\"type\":\"string\"}") (callWith "{}") {tcArgumentsError = Just "Unexpected token"}
          @?= Left "Invalid arguments for tool \"echo\": Unexpected token"
    , testCase "按名字找工具" do
        validateToolCall [echoTool "{\"type\":\"string\"}"] (callWith "{\"value\":\"x\"}") @?= Right (asObject (json "{\"value\":\"x\"}"))
        validateToolCall [] (callWith "{}") @?= Left "Tool \"echo\" not found"
    , testCase "编译一次，反复校验" do
        validator <- either (assertFailure . T.unpack) pure (compileToolValidator (echoTool "{\"type\":\"integer\"}"))
        validateToolArgumentsWith validator (callWith "{\"value\":\"3\"}") @?= Right (asObject (json "{\"value\":3}"))
    , testCase "根 schema 把参数转成非对象时报告失败" $
        assertBool "应当失败" (isLeft (validateToolArguments (Tool "t" "" (asObject (json "{\"type\":\"array\"}")) Nothing) (callWith "{}")))
    , testCase "点分路径" do
        formatValidationPath "" @?= "root"
        formatValidationPath "/edits/0/oldText" @?= "edits.0.oldText"
        formatValidationPath "/a~1b/c~0d" @?= "a/b.c~d"
    ]

-- pi-ai 的 validation-probes.test.ts

data Outcome = Ok Value | Reject Text | Throw Text
  deriving (Eq, Show)

outcome :: Text -> Text -> Text -> Outcome
outcome name schema arguments =
  case validateToolArguments (Tool name "" (asObject (json schema)) Nothing) (ToolCall "1" name (asObject (json arguments)) Nothing Nothing Nothing) of
    Right value -> Ok (Object value)
    Left message
      | "Validation failed" `T.isPrefixOf` message -> Reject (T.strip (T.lines message !! 1))
      | otherwise -> Throw (T.takeWhile (/= '\n') message)

expecting :: Text -> Outcome
expecting t
  | Just rest <- T.stripPrefix "ok " t = Ok (json rest)
  | Just rest <- T.stripPrefix "REJECT " t = Reject rest
  | otherwise = Throw (T.drop 6 t)

object' :: Text -> Text -> Text
object' properties extra = "{\"type\":\"object\",\"properties\":" <> properties <> extra <> "}"

probeTests :: TestTree
probeTests =
  testGroup
    "审阅者的探针"
    ( [ testCase (T.unpack (name <> " " <> arguments)) (outcome name schema arguments @?= expecting expected)
      | (name, schema, arguments, expected) <- probes
      ]
        ++ [ testCase "非法的正则让编译失败" $
               case outcome "mcp-invalid-regex" (object' "{\"s\":{\"type\":\"string\",\"pattern\":\"[\"}}" "") "{\"s\":\"y\"}" of
                 Throw message -> assertBool (T.unpack message) ("Invalid regular expression: /[/: " `T.isPrefixOf` message)
                 other -> assertFailure (show other)
           , testCase "每个分支都拒绝的深层递归对象联合不做指数级的工作" do
               let deep = iterate (\x -> "{\"c\":" <> x <> "}") "{\"x\":1}" !! 40
               outcome "deep" deepSchema ("{\"s\":" <> deep <> "}") @?= Reject "- s.a: missing"
           , testCase "10000 个值的枚举接受最后一个成员" do
               let values = [T.pack ("member" <> show i) | i <- [0 :: Int .. 9999]]
                   quoted = map (\v -> "\"" <> v <> "\"") values
                   schema = "{\"type\":\"object\",\"properties\":{\"choice\":{\"type\":\"string\",\"enum\":[" <> T.intercalate "," quoted <> "]}},\"required\":[\"choice\"]}"
               outcome "enum" schema "{\"choice\":\"member9999\"}" @?= Ok (json "{\"choice\":\"member9999\"}")
               outcome "enum" schema "{\"choice\":\"x\"}" @?= Reject ("- choice: expected one of [" <> T.intercalate "," (take 20 quoted) <> ", ... and 9980 more]")
           ]
    )
  where
    item = "{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\",\"minimum\":1}}}"
    anyOfSiblings keyword =
      "{\"type\":\"object\",\""
        <> keyword
        <> "\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":{\"type\":\"integer\"}}},\"required\":[\"a\"]},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"boolean\"}},\"required\":[\"b\"]}],\"properties\":{\"c\":{\"type\":\"integer\"}},\"required\":[\"c\"]}"
    nodeSchema = "{\"type\":\"object\",\"properties\":{\"tree\":{\"$ref\":\"#/$defs/Node\"}},\"required\":[\"tree\"],\"$defs\":{\"Node\":{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"children\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/Node\"}}},\"required\":[\"name\",\"children\"]}}}"
    formats = object' "{\"e\":{\"type\":\"string\",\"format\":\"email\"},\"u\":{\"type\":\"string\",\"format\":\"uri\"},\"d\":{\"type\":\"string\",\"format\":\"date-time\"},\"x\":{\"type\":\"string\",\"format\":\"made-up\"},\"h\":{\"type\":\"string\",\"format\":\"hostname\"},\"r\":{\"type\":\"string\",\"format\":\"regex\"},\"i\":{\"type\":\"string\",\"format\":\"uuid\"},\"ip\":{\"type\":\"string\",\"format\":\"ipv4\"}}" ""
    probes :: [(Text, Text, Text, Text)]
    probes =
      [ ("cyclic", nodeSchema, "{\"tree\":{\"name\":\"a\",\"children\":[{\"name\":\"b\",\"children\":[]}]}}", "ok {\"tree\":{\"name\":\"a\",\"children\":[{\"name\":\"b\",\"children\":[]}]}}")
      , ("cyclic", nodeSchema, "{\"tree\":{\"name\":1,\"children\":[]}}", "ok {\"tree\":{\"name\":\"1\",\"children\":[]}}")
      , ("ref-with-$id", object' "{\"a\":{\"$ref\":\"A\"}}" ",\"required\":[\"a\"]", "{\"a\":{\"x\":\"1\"}}", "REJECT - a: unresolved reference A")
      , ("record-string", object' "{\"r\":{\"type\":\"object\",\"patternProperties\":{\"^.*$\":{\"type\":\"number\"}}}}" ",\"required\":[\"r\"]", "{\"r\":{\"a\":\"1\"}}", "ok {\"r\":{\"a\":1}}")
      , ("record-string", object' "{\"r\":{\"type\":\"object\",\"patternProperties\":{\"^.*$\":{\"type\":\"number\"}}}}" ",\"required\":[\"r\"]", "{\"r\":{\"a\":1,\"b\":\"x\"}}", "REJECT - r.b: expected number, got string")
      , ("record-literal-keys", object' "{\"r\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"},\"b\":{\"type\":\"number\"}},\"required\":[\"a\",\"b\"]}}" "", "{\"r\":{\"a\":1}}", "REJECT - r.b: missing")
      , ("record-literal-keys", object' "{\"r\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"},\"b\":{\"type\":\"number\"}},\"required\":[\"a\",\"b\"]}}" "", "{\"r\":{\"a\":1,\"b\":2,\"c\":3}}", "ok {\"r\":{\"a\":1,\"b\":2,\"c\":3}}")
      , ("intersect", "{\"allOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"}},\"required\":[\"a\"]},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"boolean\"}},\"required\":[\"b\"]}]}", "{\"a\":\"1\",\"b\":\"true\"}", "ok {\"a\":1,\"b\":true}")
      , ("intersect", "{\"allOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\"}},\"required\":[\"a\"]},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"boolean\"}},\"required\":[\"b\"]}]}", "{\"a\":1,\"b\":true,\"c\":1}", "ok {\"a\":1,\"b\":true,\"c\":1}")
      , ("union-objects", unionObjects, "{\"v\":{\"k\":\"x\",\"n\":\"2\"}}", "ok {\"v\":{\"k\":\"x\",\"n\":2}}")
      , ("union-objects", unionObjects, "{\"v\":{\"k\":\"y\",\"s\":2}}", "ok {\"v\":{\"k\":\"y\",\"s\":\"2\"}}")
      , ("minLength-astral", object' "{\"s\":{\"type\":\"string\",\"minLength\":2}}" ",\"required\":[\"s\"]", "{\"s\":\"😀\"}", "REJECT - s: expected at least 2 characters")
      , ("maxLength-astral", object' "{\"s\":{\"type\":\"string\",\"maxLength\":1}}" ",\"required\":[\"s\"]", "{\"s\":\"😀\"}", "ok {\"s\":\"😀\"}")
      , ("pattern-astral", object' "{\"s\":{\"type\":\"string\",\"pattern\":\"^.$\"}}" ",\"required\":[\"s\"]", "{\"s\":\"😀\"}", "ok {\"s\":\"😀\"}")
      , ("pattern-class-dash", object' "{\"s\":{\"type\":\"string\",\"pattern\":\"^[\\\\w-]+$\"}}" "", "{\"s\":\"a-b\"}", "ok {\"s\":\"a-b\"}")
      , ("pattern-unicode-prop", object' "{\"s\":{\"type\":\"string\",\"pattern\":\"^\\\\p{L}+$\"}}" "", "{\"s\":\"äb\"}", "ok {\"s\":\"äb\"}")
      , ("pattern-unicode-prop", object' "{\"s\":{\"type\":\"string\",\"pattern\":\"^\\\\p{L}+$\"}}" "", "{\"s\":\"p{L}\"}", "REJECT - s: expected to match ^\\p{L}+$")
      , ("multipleOf-float", object' "{\"n\":{\"type\":\"number\",\"multipleOf\":0.01}}" "", "{\"n\":0.07}", "ok {\"n\":0.07}")
      , ("multipleOf-float", object' "{\"n\":{\"type\":\"number\",\"multipleOf\":0.01}}" "", "{\"n\":1.1}", "ok {\"n\":1.1}")
      , ("uniqueItems-keyorder", object' "{\"a\":{\"type\":\"array\",\"uniqueItems\":true}}" "", "{\"a\":[{\"x\":1,\"y\":2},{\"y\":2,\"x\":1}]}", "REJECT - a: expected unique items")
      , ("uniqueItems-keyorder", object' "{\"a\":{\"type\":\"array\",\"uniqueItems\":true}}" "", "{\"a\":[1,1.0]}", "REJECT - a: expected unique items")
      , ("formats", formats, "{\"e\":\"a@b.co\"}", "ok {\"e\":\"a@b.co\"}")
      , ("formats", formats, "{\"e\":\"not-an-email\"}", "REJECT - e: expected format email")
      , ("formats", formats, "{\"u\":\"relative/path\"}", "REJECT - u: expected format uri")
      , ("formats", formats, "{\"u\":\"https://x.y/z\"}", "ok {\"u\":\"https://x.y/z\"}")
      , ("formats", formats, "{\"d\":\"2024-01-01T00:00:00Z\"}", "ok {\"d\":\"2024-01-01T00:00:00Z\"}")
      , ("formats", formats, "{\"d\":\"2024-01-01\"}", "REJECT - d: expected format date-time")
      , ("formats", formats, "{\"x\":\"anything\"}", "ok {\"x\":\"anything\"}")
      , ("formats", formats, "{\"h\":\"under_score.example\"}", "REJECT - h: expected format hostname")
      , ("formats", formats, "{\"r\":\"[\"}", "REJECT - r: expected format regex")
      , ("formats", formats, "{\"i\":\"00000000-0000-0000-0000-000000000000\"}", "ok {\"i\":\"00000000-0000-0000-0000-000000000000\"}")
      , ("formats", formats, "{\"i\":\"not\"}", "REJECT - i: expected format uuid")
      , ("formats", formats, "{\"ip\":\"999.1.1.1\"}", "REJECT - ip: expected format ipv4")
      , ("integer-big", object' "{\"n\":{\"type\":\"integer\"}}" ",\"required\":[\"n\"]", "{\"n\":1e21}", "ok {\"n\":1e+21}")
      , ("integer-big", object' "{\"n\":{\"type\":\"integer\"}}" ",\"required\":[\"n\"]", "{\"n\":9007199254740994}", "ok {\"n\":9007199254740994}")
      , ("additional-false", object' "{\"a\":{\"type\":\"string\"}}" ",\"required\":[\"a\"],\"additionalProperties\":false", "{\"a\":\"x\",\"b\":1}", "REJECT - b: unknown field")
      , ("prototype-key", object' "{\"constructor\":{\"type\":\"string\"},\"toString\":{\"type\":\"number\"}}" "", "{}", "ok {}")
      , ("prototype-key", object' "{\"constructor\":{\"type\":\"string\"},\"toString\":{\"type\":\"number\"}}" "", "{\"constructor\":1}", "ok {\"constructor\":\"1\"}")
      , ("proto-key-value", object' "{}" ",\"additionalProperties\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}", "{\"__proto__\":\"x\",\"a\":\"y\"}", "ok {\"__proto__\":[\"x\"],\"a\":[\"y\"]}")
      , ("mcp-draft7-ref-definitions", draft7Definitions, "{\"t\":{\"path\":\"a\"}}", "ok {\"t\":{\"path\":\"a\"}}")
      , ("mcp-draft7-ref-definitions", draft7Definitions, "{\"t\":{\"path\":42}}", "ok {\"t\":{\"path\":\"42\"}}")
      , ("mcp-ref-unresolved", object' "{\"t\":{\"$ref\":\"#/definitions/Missing\"}}" "", "{\"t\":1}", "REJECT - t: unresolved reference #/definitions/Missing")
      , ("mcp-ref-unresolved", object' "{\"t\":{\"$ref\":\"#/definitions/Missing\"}}" "", "{}", "ok {}")
      , ("mcp-ref-external", object' "{\"t\":{\"$ref\":\"https://example.com/schemas/t.json\"}}" "", "{\"t\":1}", "REJECT - t: unresolved reference https://example.com/schemas/t.json")
      , ("mcp-nullable-openapi", object' "{\"s\":{\"type\":\"string\",\"nullable\":true}}" ",\"required\":[\"s\"]", "{\"s\":null}", "ok {\"s\":\"null\"}")
      , ("mcp-nullable-openapi", object' "{\"s\":{\"type\":\"string\",\"nullable\":true}}" ",\"required\":[\"s\"]", "{\"s\":\"x\"}", "ok {\"s\":\"x\"}")
      , ("mcp-draft7-tuple", draft7Tuple, "{\"p\":[1,\"a\"]}", "ok {\"p\":[1,\"a\"]}")
      , ("mcp-draft7-tuple", draft7Tuple, "{\"p\":[1,\"a\",3]}", "REJECT - p.2: no value is allowed here")
      , ("mcp-draft7-tuple", draft7Tuple, "{\"p\":[\"1\",2]}", "ok {\"p\":[1,\"2\"]}")
      , ("mcp-draft7-ref-sibling", "{\"$schema\":\"http://json-schema.org/draft-07/schema#\",\"type\":\"object\",\"properties\":{\"s\":{\"$ref\":\"#/definitions/S\",\"maxLength\":1}},\"definitions\":{\"S\":{\"type\":\"string\"}}}", "{\"s\":\"abc\"}", "REJECT - s: expected at most 1 characters")
      , ("mcp-draft4-exclusive-bool", object' "{\"n\":{\"type\":\"number\",\"minimum\":0,\"exclusiveMinimum\":true}}" "", "{\"n\":0}", "ok {\"n\":0}")
      , ("mcp-draft4-exclusive-bool", object' "{\"n\":{\"type\":\"number\",\"minimum\":0,\"exclusiveMinimum\":true}}" "", "{\"n\":1}", "ok {\"n\":1}")
      , ("mcp-id-draft4", "{\"$schema\":\"http://json-schema.org/draft-04/schema#\",\"id\":\"http://x/y\",\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}}}", "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("mcp-bad-pattern", object' "{\"s\":{\"type\":\"string\",\"pattern\":\"(?<!x)y\"}}" "", "{\"s\":\"y\"}", "ok {\"s\":\"y\"}")
      , ("mcp-type-integer-float-0", object' "{\"n\":{\"type\":\"integer\"}}" "", "{\"n\":1.0}", "ok {\"n\":1}")
      , ("mcp-type-integer-float-0", object' "{\"n\":{\"type\":\"integer\"}}" "", "{\"n\":1.5}", "ok {\"n\":1}")
      , ("mcp-format-unknown", object' "{\"s\":{\"type\":\"string\",\"format\":\"binary\"}}" "", "{\"s\":\"xx\"}", "ok {\"s\":\"xx\"}")
      , ("mcp-required-null-string", object' "{\"q\":{\"type\":\"string\"}}" ",\"required\":[\"q\"]", "{\"q\":null}", "ok {\"q\":\"null\"}")
      , ("mcp-array-json-string", object' "{\"p\":{\"type\":\"array\",\"items\":{\"type\":\"string\"}}}" ",\"required\":[\"p\"]", "{\"p\":\"[\\\"a\\\",\\\"b\\\"]\"}", "ok {\"p\":[\"[\\\"a\\\",\\\"b\\\"]\"]}")
      , ("mcp-integer-float", object' "{\"n\":{\"type\":\"integer\"}}" ",\"required\":[\"n\"]", "{\"n\":3.7}", "ok {\"n\":3}")
      , ("mcp-integer-float", object' "{\"n\":{\"type\":\"integer\"}}" ",\"required\":[\"n\"]", "{\"n\":\"3.7\"}", "ok {\"n\":3}")
      , ("mcp-empty-schema", "{}", "{\"a\":1}", "ok {\"a\":1}")
      , ("mcp-type-object-no-props", "{\"type\":\"object\"}", "{\"a\":1}", "ok {\"a\":1}")
      , ("mcp-boolean-true-prop", object' "{\"a\":true,\"b\":false}" "", "{\"a\":1}", "ok {\"a\":1}")
      , ("mcp-boolean-true-prop", object' "{\"a\":true,\"b\":false}" "", "{\"b\":1}", "REJECT - b: no value is allowed here")
      , ("oneOf-overlap", object' "{\"v\":{\"oneOf\":[{\"type\":\"string\"},{\"type\":\"string\",\"maxLength\":5}]}}" "", "{\"v\":\"abc\"}", "REJECT - v: matches more than one alternative")
      , ("oneOf-overlap", object' "{\"v\":{\"oneOf\":[{\"type\":\"string\"},{\"type\":\"string\",\"maxLength\":5}]}}" "", "{\"v\":\"abcdefgh\"}", "ok {\"v\":\"abcdefgh\"}")
      , ("oneOf-number-integer", object' "{\"v\":{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"integer\"}]}}" "", "{\"v\":2}", "REJECT - v: matches more than one alternative")
      , ("oneOf-number-integer", object' "{\"v\":{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"integer\"}]}}" "", "{\"v\":2.5}", "ok {\"v\":2.5}")
      , ("oneOf-objects-open", oneOfOpen, "{\"v\":{\"a\":\"x\"}}", "REJECT - v: matches more than one alternative")
      , ("oneOf-objects-open", oneOfOpen, "{\"v\":{}}", "REJECT - v: matches more than one alternative")
      , ("if-then-else", ifThenElse, "{\"kind\":\"a\"}", "REJECT - n: missing")
      , ("if-then-else", ifThenElse, "{\"kind\":\"b\"}", "ok {\"kind\":\"b\"}")
      , ("dependentRequired", object' "{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"string\"}}" ",\"dependentRequired\":{\"a\":[\"b\"]}", "{\"a\":\"x\"}", "REJECT - b: required when a is present")
      , ("dependencies-d7", object' "{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"string\"}}" ",\"dependencies\":{\"a\":[\"b\"]}", "{\"a\":\"x\"}", "REJECT - b: required when a is present")
      , ("propertyNames", object' "{}" ",\"propertyNames\":{\"pattern\":\"^[a-z]+$\"}", "{\"abc\":1}", "ok {\"abc\":1}")
      , ("propertyNames", object' "{}" ",\"propertyNames\":{\"pattern\":\"^[a-z]+$\"}", "{\"ABC\":1}", "REJECT - ABC: invalid property name")
      , ("contains", object' "{\"l\":{\"type\":\"array\",\"contains\":{\"type\":\"number\"}}}" "", "{\"l\":[\"a\"]}", "REJECT - l: expected at least 1 matching item")
      , ("contains", object' "{\"l\":{\"type\":\"array\",\"contains\":{\"type\":\"number\"}}}" "", "{\"l\":[\"a\",1]}", "ok {\"l\":[\"a\",1]}")
      , ("not", object' "{\"s\":{\"not\":{\"type\":\"null\"}}}" "", "{\"s\":\"x\"}", "ok {\"s\":\"x\"}")
      , ("not", object' "{\"s\":{\"not\":{\"type\":\"null\"}}}" "", "{\"s\":null}", "ok {}")
      , ("minProperties", object' "{\"m\":{\"type\":\"object\",\"minProperties\":1}}" "", "{\"m\":{}}", "REJECT - m: expected at least 1 properties")
      , ("unevaluatedProperties", object' "{\"a\":{\"type\":\"string\"}}" ",\"unevaluatedProperties\":false", "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("unevaluatedProperties", object' "{\"a\":{\"type\":\"string\"}}" ",\"unevaluatedProperties\":false", "{\"a\":\"x\",\"b\":1}", "REJECT - b: unknown field")
      , ("allOf-additional-false", allOfAdditional, "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("allOf-additional-false", allOfAdditional, "{\"a\":\"x\",\"b\":\"y\"}", "REJECT - b: unknown field")
      , ("const-object", object' "{\"c\":{\"const\":{\"x\":1,\"y\":2}}}" "", "{\"c\":{\"y\":2,\"x\":1}}", "ok {\"c\":{\"y\":2,\"x\":1}}")
      , ("enum-object", object' "{\"e\":{\"enum\":[{\"x\":1,\"y\":2}]}}" "", "{\"e\":{\"y\":2,\"x\":1}}", "ok {\"e\":{\"y\":2,\"x\":1}}")
      , ("type-array-multi", object' "{\"v\":{\"type\":[\"string\",\"number\"]}}" "", "{\"v\":true}", "ok {\"v\":\"true\"}")
      , ("type-array-multi", object' "{\"v\":{\"type\":[\"string\",\"number\"]}}" "", "{\"v\":null}", "ok {}")
      , ("nullable-type-array", object' "{\"v\":{\"type\":[\"string\",\"null\"]}}" ",\"required\":[\"v\"]", "{\"v\":null}", "ok {\"v\":null}")
      , ("nullable-type-array", object' "{\"v\":{\"type\":[\"string\",\"null\"]}}" ",\"required\":[\"v\"]", "{\"v\":5}", "ok {\"v\":\"5\"}")
      , ("exclusiveMinimum-number", object' "{\"n\":{\"type\":\"number\",\"exclusiveMinimum\":0}}" "", "{\"n\":0}", "REJECT - n: expected > 0")
      , ("exclusiveMinimum-number", object' "{\"n\":{\"type\":\"number\",\"exclusiveMinimum\":0}}" "", "{\"n\":\"0\"}", "REJECT - n: expected > 0")
      , ("maxItems", object' "{\"l\":{\"type\":\"array\",\"maxItems\":1}}" "", "{\"l\":[1,2]}", "REJECT - l: expected at most 1 items")
      , ("maxItems", object' "{\"l\":{\"type\":\"array\",\"maxItems\":1}}" "", "{\"l\":\"x\"}", "ok {\"l\":[\"x\"]}")
      , ("discriminator-openapi", discriminator, "{\"p\":{\"kind\":\"a\",\"x\":\"1\"}}", "ok {\"p\":{\"kind\":\"a\",\"x\":1}}")
      , ("discriminator-openapi", discriminator, "{\"p\":{\"kind\":\"b\"}}", "ok {\"p\":{\"kind\":\"b\"}}")
      , ("ref-root-defs", refRootDefs, "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("ref-root-defs", refRootDefs, "{\"a\":1}", "ok {\"a\":\"1\"}")
      , ("ref-root-defs", refRootDefs, "{}", "REJECT - a: missing")
      , ("ref-recursive", "{\"$defs\":{\"N\":{\"type\":\"object\",\"properties\":{\"c\":{\"type\":\"array\",\"items\":{\"$ref\":\"#/$defs/N\"}},\"v\":{\"type\":\"integer\"}}}},\"type\":\"object\",\"properties\":{\"root\":{\"$ref\":\"#/$defs/N\"}}}", "{\"root\":{\"v\":\"2\",\"c\":[{\"v\":\"3\",\"c\":[]}]}}", "ok {\"root\":{\"v\":2,\"c\":[{\"v\":3,\"c\":[]}]}}")
      , ("ref-percent", object' "{\"a\":{\"$ref\":\"#/$defs/a%20b\"}}" ",\"$defs\":{\"a b\":{\"type\":\"string\"}}", "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("ref-percent", object' "{\"a\":{\"$ref\":\"#/$defs/a%20b\"}}" ",\"$defs\":{\"a b\":{\"type\":\"string\"}}", "{\"a\":1}", "ok {\"a\":\"1\"}")
      , ("ref-tilde", object' "{\"a\":{\"$ref\":\"#/$defs/a~1b\"}}" ",\"$defs\":{\"a/b\":{\"type\":\"string\"}}", "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("defs-with-$id", object' "{\"a\":{\"$ref\":\"item.json\"}}" ",\"$defs\":{\"item\":{\"$id\":\"item.json\",\"type\":\"string\"}}", "{\"a\":\"x\"}", "ok {\"a\":\"x\"}")
      , ("defs-with-$id", object' "{\"a\":{\"$ref\":\"item.json\"}}" ",\"$defs\":{\"item\":{\"$id\":\"item.json\",\"type\":\"string\"}}", "{\"a\":2}", "ok {\"a\":\"2\"}")
      , ("anyOf-null-default", object' "{\"v\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}],\"default\":null}}" "", "{\"v\":null}", "ok {\"v\":null}")
      , ("anyOf-null-default", object' "{\"v\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}],\"default\":null}}" "", "{}", "ok {}")
      , ("format-date-time-lower", object' "{\"d\":{\"type\":\"string\",\"format\":\"date-time\"}}" "", "{\"d\":\"2024-01-01t00:00:00z\"}", "ok {\"d\":\"2024-01-01t00:00:00z\"}")
      , ("format-date-time-lower", object' "{\"d\":{\"type\":\"string\",\"format\":\"date-time\"}}" "", "{\"d\":\"2024-01-01 00:00:00Z\"}", "REJECT - d: expected format date-time")
      , ("format-url", object' "{\"u\":{\"type\":\"string\",\"format\":\"url\"}}" "", "{\"u\":\"not a url\"}", "REJECT - u: expected format url")
      , ("integer-as-float-1e0", object' "{\"n\":{\"type\":\"integer\"}}" "", "{\"n\":1e3}", "ok {\"n\":1000}")
      , ("required-missing-props", "{\"type\":\"object\",\"required\":[\"a\"]}", "{}", "REJECT - a: missing")
      , ("required-missing-props", "{\"type\":\"object\",\"required\":[\"a\"]}", "{\"a\":null}", "ok {\"a\":null}")
      , ("string-to-number-trim", object' "{\"n\":{\"type\":\"number\"}}" "", "{\"n\":\" 12 \"}", "ok {\"n\":12}")
      , ("string-to-number-trim", object' "{\"n\":{\"type\":\"number\"}}" "", "{\"n\":\"0x10\"}", "ok {\"n\":16}")
      , ("string-to-number-trim", object' "{\"n\":{\"type\":\"number\"}}" "", "{\"n\":\"1e3\"}", "ok {\"n\":1000}")
      , ("string-to-number-trim", object' "{\"n\":{\"type\":\"number\"}}" "", "{\"n\":\"\"}", "ok {\"n\":0}")
      , ("tree valid", treeSchema, "{\"t\":[\"a\",[\"b\"]]}", "ok {\"t\":[\"a\",[\"b\"]]}")
      , ("tree number", treeSchema, "{\"t\":5}", "ok {\"t\":\"5\"}")
      , ("tree [5]", treeSchema, "{\"t\":[5]}", "ok {\"t\":[\"5\"]}")
      , ("tree object", treeSchema, "{\"t\":{}}", "REJECT - t: expected string, got object")
      , ("json valid", jsonSchema, "{\"data\":{\"a\":[1,\"x\",{\"b\":true}]}}", "ok {\"data\":{\"a\":[1,\"x\",{\"b\":true}]}}")
      , ("json null", jsonSchema, "{\"data\":null}", "ok {\"data\":\"null\"}")
      , ("json nested null", jsonSchema, "{\"data\":{\"a\":[1,null]}}", "ok {\"data\":{\"a\":[1,\"null\"]}}")
      , ("filter valid", filterSchema, "{\"where\":{\"and\":[{\"field\":\"a\",\"eq\":\"b\"}]}}", "ok {\"where\":{\"and\":[{\"field\":\"a\",\"eq\":\"b\"}]}}")
      , ("filter bad leaf", filterSchema, "{\"where\":{\"and\":[{\"field\":\"a\",\"eq\":1,\"x\":2}]}}", "REJECT - where.and.0.eq: expected string, got integer")
      , ("filter deep bad", filterSchema, "{\"where\":{\"and\":[{\"and\":[{\"and\":[{\"and\":[{\"and\":[{\"field\":1}]}]}]}]}]}}", "REJECT - where.and.0.and.0.and.0.and.0.and.0.eq: missing")
      , ("additionalProperties on declared properties", object' "{\"amount\":{\"type\":\"number\"},\"label\":{\"type\":\"string\"}}" ",\"required\":[\"amount\",\"label\"],\"additionalProperties\":{\"type\":\"integer\"}", "{\"amount\":3.5,\"label\":\"7\"}", "ok {\"amount\":3.5,\"label\":\"7\"}")
      , ("property names are not patterns", object' "{\"a.b\":{\"type\":\"integer\"},\"axb\":{\"type\":\"string\"}}" ",\"required\":[\"a.b\",\"axb\"]", "{\"a.b\":\"4\",\"axb\":\"5.8\"}", "ok {\"a.b\":4,\"axb\":\"5.8\"}")
      , ("StringEnum with an empty member from null", object' "{\"mode\":{\"type\":\"string\",\"enum\":[\"\",\"x\"]}}" ",\"required\":[\"mode\"]", "{\"mode\":null}", "ok {\"mode\":\"\"}")
      , ("integer from a string", object' "{\"n\":{\"type\":\"integer\"}}" ",\"required\":[\"n\"]", "{\"n\":\"42\"}", "ok {\"n\":42}")
      , ("declared", object' ("{\"entry\":" <> item <> "}") "", "{\"entry\":{\"n\":null}}", "ok {\"entry\":{}}")
      , ("additional", "{\"type\":\"object\",\"additionalProperties\":" <> item <> "}", "{\"entry\":{\"n\":null}}", "ok {\"entry\":{}}")
      , ("pattern", "{\"type\":\"object\",\"patternProperties\":{\"^entry$\":" <> item <> "},\"additionalProperties\":false}", "{\"entry\":{\"n\":null}}", "ok {\"entry\":{}}")
      , ("anyOf", anyOfSiblings "anyOf", "{\"a\":\"3\",\"c\":\"2\"}", "ok {\"a\":[3],\"c\":2}")
      , ("oneOf", anyOfSiblings "oneOf", "{\"a\":\"3\",\"c\":\"2\"}", "ok {\"a\":[3],\"c\":2}")
      ]
    unionObjects = object' "{\"v\":{\"anyOf\":[{\"type\":\"object\",\"properties\":{\"k\":{\"const\":\"x\"},\"n\":{\"type\":\"number\"}},\"required\":[\"k\",\"n\"]},{\"type\":\"object\",\"properties\":{\"k\":{\"const\":\"y\"},\"s\":{\"type\":\"string\"}},\"required\":[\"k\",\"s\"]}]}}" ",\"required\":[\"v\"]"
    draft7Definitions = "{\"$schema\":\"http://json-schema.org/draft-07/schema#\",\"type\":\"object\",\"properties\":{\"t\":{\"$ref\":\"#/definitions/T\"}},\"required\":[\"t\"],\"definitions\":{\"T\":{\"type\":\"object\",\"properties\":{\"path\":{\"type\":\"string\"}},\"required\":[\"path\"]}}}"
    draft7Tuple = "{\"$schema\":\"http://json-schema.org/draft-07/schema#\",\"type\":\"object\",\"properties\":{\"p\":{\"type\":\"array\",\"items\":[{\"type\":\"number\"},{\"type\":\"string\"}],\"additionalItems\":false}}}"
    oneOfOpen = object' "{\"v\":{\"oneOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}}},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"string\"}}}]}}" ""
    ifThenElse = object' "{\"kind\":{\"type\":\"string\"},\"n\":{\"type\":\"number\"}}" ",\"if\":{\"properties\":{\"kind\":{\"const\":\"a\"}}},\"then\":{\"required\":[\"n\"]}"
    allOfAdditional = "{\"allOf\":[{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}},\"additionalProperties\":false},{\"type\":\"object\",\"properties\":{\"b\":{\"type\":\"string\"}}}]}"
    discriminator = object' "{\"p\":{\"oneOf\":[{\"type\":\"object\",\"properties\":{\"kind\":{\"type\":\"string\",\"enum\":[\"a\"]},\"x\":{\"type\":\"number\"}},\"required\":[\"kind\"]},{\"type\":\"object\",\"properties\":{\"kind\":{\"type\":\"string\",\"enum\":[\"b\"]}},\"required\":[\"kind\"]}],\"discriminator\":{\"propertyName\":\"kind\"}}}" ""
    refRootDefs = "{\"$ref\":\"#/$defs/Root\",\"$defs\":{\"Root\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}},\"required\":[\"a\"]}}}"

-- JSON 文本与 JavaScript 的数

textTests :: TestTree
textTests =
  testGroup
    "JavaScript 的文本约定"
    [ testCase "Number::toString" do
        map jsDoubleText [0, 1, -1, 42, 0.07, 1.1, 1e21, 1e20, 123456789012345680000, 1.5e-7, 0.000001, 2 ** 53 + 2, 1 / 3, -0.5, 5e-324]
          @?= ["0", "1", "-1", "42", "0.07", "1.1", "1e+21", "100000000000000000000", "123456789012345680000", "1.5e-7", "0.000001", "9007199254740994", "0.3333333333333333", "-0.5", "5e-324"]
    , testCase "Number(string)" do
        map jsStringToNumber [" 12 ", "0x10", "1e3", "", ".5", "5.", "-0x10", "1_0", "Infinity", "+3", "0b101", "0o17", "abc", "1e", "\t\n"]
          @?= [Just 12, Just 16, Just 1000, Just 0, Just 0.5, Just 5, Nothing, Nothing, Just (1 / 0), Just 3, Just 5, Just 15, Nothing, Nothing, Just 0]
    , testCase "JSON.stringify 的转义与缩进" do
        jsonStringify (json "{\"a\":\"x\\\"\\n\\u0001é\",\"b\":[1,2.5,true,null],\"c\":{}}") @?= "{\"a\":\"x\\\"\\n\\u0001é\",\"b\":[1,2.5,true,null],\"c\":{}}"
        jsonStringifyPretty (json "{\"a\":[1,{\"b\":[]}],\"c\":{}}") @?= "{\n  \"a\": [\n    1,\n    {\n      \"b\": []\n    }\n  ],\n  \"c\": {}\n}"
    ]

-- JSON-Schema-Test-Suite 的 draft-07 夹具

-- 夹具随仓库提供（test/fixtures，MIT 许可证，取自上游 pi-schema）。cabal test 的工作目录是包根，
-- 也可以用环境变量 BAIZE_JSON_SCHEMA_SUITE 指向别处的 fixtures 目录。
fixtureCandidates :: [FilePath]
fixtureCandidates = ["test/fixtures"]

findFixtures :: IO (Maybe FilePath)
findFixtures = do
  fromEnv <- lookupEnv "BAIZE_JSON_SCHEMA_SUITE"
  firstExisting (maybe id (:) fromEnv fixtureCandidates)
  where
    firstExisting [] = pure Nothing
    firstExisting (dir : rest) = do
      found <- readJsonFile (dir <> "/json-schema-test-suite/tests/draft7/type.json")
      maybe (firstExisting rest) (const (pure (Just dir))) found

readJsonFile :: FilePath -> IO (Maybe Value)
readJsonFile path = do
  bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure case bytes of
    Right b -> either (const Nothing) Just (A.eitherDecodeStrict b)
    Left _ -> Nothing

draft7Files :: [String]
draft7Files =
  [ "additionalItems", "additionalProperties", "allOf", "anyOf", "boolean_schema", "const", "contains", "default"
  , "definitions", "dependencies", "enum", "exclusiveMaximum", "exclusiveMinimum", "format", "if-then-else"
  , "infinite-loop-detection", "items", "maximum", "maxItems", "maxLength", "maxProperties", "minimum", "minItems"
  , "minLength", "minProperties", "multipleOf", "not", "oneOf", "pattern", "patternProperties", "properties"
  , "propertyNames", "ref", "refRemote", "required", "type", "uniqueItems"
  , "optional/bignum", "optional/content", "optional/cross-draft", "optional/ecmascript-regex", "optional/float-overflow"
  , "optional/id", "optional/non-bmp-regex", "optional/unknownKeyword"
  , "optional/format/date", "optional/format/date-time", "optional/format/ecmascript-regex", "optional/format/email"
  , "optional/format/hostname", "optional/format/idn-email", "optional/format/ipv4", "optional/format/ipv6"
  , "optional/format/iri", "optional/format/iri-reference", "optional/format/json-pointer", "optional/format/regex"
  , "optional/format/relative-json-pointer", "optional/format/time", "optional/format/unknown", "optional/format/uri"
  , "optional/format/uri-reference", "optional/format/uri-template"
  ]

-- 不跑的文件：idn-hostname 需要 IDNA 的码点表与 NFC 规范化，没有实现。
skippedFiles :: [String]
skippedFiles = ["optional/format/idn-hostname"]

-- 已知会失败的用例（文件 > 分组 > 用例）。前五条上游也失败。
knownFailures :: [String]
knownFailures =
  [ -- 跨草案的 $ref 按本次编译的草案求值（上游同样）。
    "optional/cross-draft > refs to future drafts are processed as future drafts > missing bar is invalid"
  , -- contentMediaType 与 contentEncoding 只是注解（上游同样）。
    "optional/content > validation of string-encoded content based on media type > an invalid JSON document"
  , "optional/content > validation of binary string-encoding > an invalid base64 string (% is not a valid character)"
  , "optional/content > validation of binary-encoded media type documents > a validly-encoded invalid JSON document"
  , "optional/content > validation of binary-encoded media type documents > an invalid base64 string that is valid JSON"
  , -- PCRE 1 不支持变宽的后行断言（ES2018 支持）。
    "optional/format/ecmascript-regex > ECMA 262 lookbehind is valid, including variable width > a variable-width lookbehind (ES2018)"
  , -- 需要 RFC 5893 的 Bidi 规则，没有实现。
    "optional/format/hostname > validation of A-label (punycode) host names > Arabic-Indic digits mixed with Extended Arabic-Indic digits"
  ]

remoteFiles :: [String]
remoteFiles =
  [ "baseUriChangeFolder/folderInteger.json", "baseUriChangeFolderInSubschema/folderInteger.json", "baseUriChange/folderInteger.json"
  , "draft7/detached-ref.json", "draft7/ignore-dependentRequired.json", "draft7/locationIndependentIdentifier.json"
  , "draft7/name.json", "draft7/ref-and-definitions.json", "draft7/subSchemas.json"
  , "integer.json", "nested/foo-ref-string.json", "nested/string.json"
  , "draft2019-09/dependentRequired.json", "draft2019-09/ignore-prefixItems.json"
  ]

suiteSchemas :: FilePath -> IO [(Text, Value)]
suiteSchemas root = do
  remotes <- forM remoteFiles \name -> fmap (T.pack ("http://localhost:1234/" <> name),) <$> readJsonFile (root <> "/json-schema-test-suite/remotes/" <> name)
  meta <- forM [("http://json-schema.org/draft-07/schema", "draft-07-schema.json"), ("https://json-schema.org/draft/2020-12/schema", "draft2020-12-schema.json")] \(uri, file) ->
    fmap (uri,) <$> readJsonFile (root <> "/meta-schemas/" <> file)
  pure (catMaybes (remotes ++ meta))

-- 一个夹具文件的结果：每个用例的名字与是否通过。
runFixtureFile :: FilePath -> [(Text, Value)] -> String -> IO [(String, Bool)]
runFixtureFile root schemas name = do
  contents <- readJsonFile (root <> "/json-schema-test-suite/tests/draft7/" <> name <> ".json")
  let groups = case contents of
        Just (Array gs) -> V.toList gs
        _ -> []
      options =
        defaultCompileOptions
          { optDraft = Draft7
          , optSchemas = schemas
          , optFormats = if "optional/format/" `isPrefixOf` name then Just standardFormats else Nothing
          }
  pure
    [ (name <> " > " <> text description <> " > " <> text testDescription, passed)
    | Object g <- groups
    , let description = KeyMap.lookup "description" g
          schema = maybe Null id (KeyMap.lookup "schema" g)
          compiled = compileSchema options schema
    , Just (Array cases) <- [KeyMap.lookup "tests" g]
    , Object t <- V.toList cases
    , let testDescription = KeyMap.lookup "description" t
          value = maybe Null id (KeyMap.lookup "data" t)
          valid = KeyMap.lookup "valid" t == Just (Bool True)
          passed = case compiled of
            Right v ->
              let ok = checkValue v value
               in ok == valid && null (validationErrors v value) == ok
            Left _ -> False
    ]
  where
    text (Just (String s)) = T.unpack s
    text _ = "?"

suiteTests :: TestTree
suiteTests =
  testGroup
    "JSON-Schema-Test-Suite draft-07"
    ( [testCaseInfo name (fileTest name) | name <- draft7Files, name `notElem` skippedFiles]
        ++ [testCaseInfo "汇总" summary]
    )
  where
    fileTest name = do
      found <- findFixtures
      case found of
        -- 夹具随仓库提供，找不到说明工作目录或仓库有问题：失败，而不是悄悄跳过。
        Nothing -> assertFailure "未找到夹具目录 test/fixtures（可用 BAIZE_JSON_SCHEMA_SUITE 指定）"
        Just root -> do
          schemas <- suiteSchemas root
          results <- runFixtureFile root schemas name
          let failed = [n | (n, False) <- results]
              unexpected = filter (`notElem` knownFailures) failed
              fixed = [n | (n, True) <- results, n `elem` knownFailures]
          unless (null unexpected) $ assertFailure ("意外的失败：\n" <> unlines unexpected)
          unless (null fixed) $ assertFailure ("已知失败的用例通过了，请从清单里去掉：\n" <> unlines fixed)
          pure ("通过 " <> show (length results - length failed) <> "/" <> show (length results))
    summary = do
      found <- findFixtures
      case found of
        Nothing -> assertFailure "未找到夹具目录 test/fixtures"
        Just root -> do
          schemas <- suiteSchemas root
          results <- concat <$> mapM (runFixtureFile root schemas) (filter (`notElem` skippedFiles) draft7Files)
          let core = [r | r@(n, _) <- results, not ("optional/" `isPrefixOf` n)]
              passedOf rs = length (filter snd rs)
          pure
            ( "核心 "
                <> show (passedOf core)
                <> "/"
                <> show (length core)
                <> "，含可选 "
                <> show (passedOf results)
                <> "/"
                <> show (length results)
                <> "；跳过文件："
                <> show skippedFiles
            )
