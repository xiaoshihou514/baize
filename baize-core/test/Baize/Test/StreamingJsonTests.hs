-- 增量 JSON 解析的测试，移植上游 test/streaming-json.test.ts。
--
-- 上游关于增量变更报告（JsonChange）、复制额度与快照复制的用例没有移植：这里的解析器不报告
-- 变更，快照是不可变的值，不需要复制额度。差分模糊测试改写成 QuickCheck 性质，参考实现是
-- 上游参考实现的直译。
module Baize.Test.StreamingJsonTests (tests) where

import Baize.Json (ToolArguments (..), jsonList, parseJsonWithRepair, parseToolCallArguments)
import Baize.StreamingJson
import Control.Exception (evaluate)
import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "StreamingJson"
    [ differentialTests
    , stringTests
    , vectorTests
    , malformedTests
    , scaleTests
    , argumentsTests
    ]

-- 读入与快照的辅助函数

-- 把文本整段读入一个新解析器后的快照。
snapshotOf :: Text -> Maybe A.Value
snapshotOf text = jsonSnapshot (appendJson text emptyStreamingJsonParser)

-- 按给定长度切分文本；长度用完后按最后一个长度继续切。
splitBy :: [Int] -> Text -> [Text]
splitBy sizes text
  | T.null text = []
  | otherwise =
      let size = max 1 (case sizes of [] -> 1; (s : _) -> s)
          rest = case sizes of [_] -> sizes; [] -> []; (_ : more) -> more
          (piece, remaining) = T.splitAt size text
       in piece : splitBy rest remaining

-- 逐段读入，返回每段之后已读的文本与快照。
streamPieces :: [Text] -> [(Text, Maybe A.Value)]
streamPieces = go emptyStreamingJsonParser ""
  where
    go _ _ [] = []
    go parser readSoFar (piece : pieces) =
      let parser' = appendJson piece parser
          readSoFar' = readSoFar <> piece
       in (readSoFar', jsonSnapshot parser') : go parser' readSoFar' pieces

-- 按长度切分后逐段读入，返回最后的快照。
finalSnapshot :: Int -> Text -> Maybe A.Value
finalSnapshot size text = case streamPieces (splitBy [size] text) of
  [] -> Nothing
  steps -> snd (last steps)

-- aeson 对完整文本的解析，对应上游的 JSON.parse。
decodeText :: Text -> Maybe A.Value
decodeText = A.decodeStrict . TE.encodeUtf8

-- 从 JSON 文本构造期望值，便于书写。
json :: String -> A.Value
json text = fromMaybe (error ("测试里的 JSON 写错了：" <> text)) (A.decodeStrict (TE.encodeUtf8 (T.pack text)))

-- 强制求值整个快照，用来检查解析器不抛异常。
forceValue :: Maybe A.Value -> IO ()
forceValue value = do
  _ <- evaluate (BL.length (A.encode value))
  pure ()

-- 参考实现：上游测试里的递归下降读取，直译过来。它与增量解析器独立编写，二者互相检查。
-- 它只读合法 JSON 的前缀（字符串里也可以有原始控制字符与无效转义）。

data Reading = Reading
  { rValue :: A.Value
  , rComplete :: Bool
  , rRest :: String
  }

referenceSnapshot :: Text -> Maybe A.Value
referenceSnapshot text = rValue <$> readValue (skipSpace (T.unpack text))

skipSpace :: String -> String
skipSpace = dropWhile (`elem` (" \t\n\r" :: String))

readValue :: String -> Maybe Reading
readValue [] = Nothing
readValue input@(c : rest) = case c of
  '"' -> let (value, complete, back) = readString rest in Just (Reading (A.String value) complete back)
  '{' -> Just (readObject rest)
  '[' -> Just (readArray rest)
  _ -> readScalar input

-- 读一个字符串（开头的引号已读过）：值、是否结束、余下的文本。
readString :: String -> (Text, Bool, String)
readString = go []
  where
    done acc = T.pack (reverse acc)
    go acc [] = (done acc, False, [])
    go acc ('"' : rest) = (done acc, True, rest)
    go acc ('\\' : rest) = case rest of
      [] -> (done acc, False, [])
      (next : more)
        | Just decoded <- lookup next simple -> go (decoded : acc) more
        | next == 'u' ->
            let available = take 4 more
                hex = takeWhile isHexDigit available
             in if
                  | length hex == 4 -> go (chr (foldl (\n d -> n * 16 + digitToInt d) 0 hex) : acc) (drop 4 more)
                  | null (drop (length hex) more) -> (done acc, False, [])
                  -- 不是四位十六进制数字：转义保留为文本，下一个字符按普通字符读。
                  | otherwise -> go (reverse ("\\u" <> hex) <> acc) (drop (length hex) more)
        -- 无效转义：反斜杠保留为文本，下一个字符按普通字符读。
        | otherwise -> go ('\\' : acc) rest
    go acc (c : rest) = go (c : acc) rest
    simple = [('"', '"'), ('\\', '\\'), ('/', '/'), ('b', '\b'), ('f', '\f'), ('n', '\n'), ('r', '\r'), ('t', '\t')]

readObject :: String -> Reading
readObject input = case skipSpace input of
  [] -> partial KeyMap.empty
  ('}' : rest) -> Reading (A.Object KeyMap.empty) True rest
  start -> loop KeyMap.empty start
  where
    partial members = Reading (A.Object members) False []
    loop members text = case text of
      ('"' : keyText) ->
        let (key, keyComplete, afterKey) = readString keyText
         in if not keyComplete
              then partial members
              else case skipSpace afterKey of
                [] -> partial members
                (_colon : afterColon) -> case readValue (skipSpace afterColon) of
                  Nothing -> partial members
                  Just member ->
                    let members' = KeyMap.insert (Key.fromText key) (rValue member) members
                     in if not (rComplete member)
                          then partial members'
                          else case skipSpace (rRest member) of
                            [] -> partial members'
                            ('}' : rest) -> Reading (A.Object members') True rest
                            (_comma : afterComma) -> case skipSpace afterComma of
                              [] -> partial members'
                              next -> loop members' next
      _ -> error ("参考实现只读合法 JSON：" <> text)

readArray :: String -> Reading
readArray input = case skipSpace input of
  [] -> partial []
  (']' : rest) -> Reading (A.toJSON ([] :: [A.Value])) True rest
  start -> loop [] start
  where
    partial :: [A.Value] -> Reading
    partial items = Reading (A.toJSON (reverse items)) False []
    loop items text = case readValue text of
      Nothing -> partial items
      Just element ->
        let items' = rValue element : items
         in if not (rComplete element)
              then partial items'
              else case skipSpace (rRest element) of
                [] -> partial items'
                (']' : rest) -> Reading (A.toJSON (reverse items')) True rest
                (_comma : afterComma) -> case skipSpace afterComma of
                  [] -> partial items'
                  next -> loop items' next

-- 数字或字面量。在文本末尾时：字面量的前缀、数字、或指数还没有数字的数字。
readScalar :: String -> Maybe Reading
readScalar input
  | not (null rest) = Just (Reading (decodeToken token) True rest)
  | Just value <- lookup True [(token `isPrefixOf` literal, value) | (literal, value) <- literals] = pending value
  | Just number@A.Number {} <- A.decodeStrict (B8.pack token) = pending number
  | (mantissa, marker) <- break (`elem` ("eE" :: String)) token
  , marker `elem` ["e", "E", "e+", "e-", "E+", "E-"]
  , Just number@A.Number {} <- A.decodeStrict (B8.pack mantissa) =
      pending number
  | otherwise = Nothing
  where
    (token, rest) = break (`elem` (" \t\n\r,:{}[]\"" :: String)) input
    pending value = Just (Reading value False [])
    literals = [("true", A.Bool True), ("false", A.Bool False), ("null", A.Null)]
    decodeToken text = fromMaybe (error ("参考实现只读合法 JSON：" <> text)) (A.decodeStrict (B8.pack text))

-- 随机文档：与上游的生成器同样的形状。

stringPieces :: [Text]
stringPieces = ["a", "b", "x y", " ", "\n", "\t", "\\", "\"", "/", "é", "😀", "\x01", "\x1f", "\x2028", "{", "]", ","]

genString :: Gen Text
genString = do
  count <- chooseInt (0, 5)
  T.concat <$> vectorOf count (elements stringPieces)

genScalar :: Gen A.Value
genScalar =
  oneof
    [ A.String <$> genString
    , A.Number . fromIntegral <$> chooseInt (-1000, 999)
    , A.toJSON <$> choose (0, 100 :: Double)
    , pure (A.Number 1e21)
    , pure (A.Number (-5e-8))
    , pure (A.Number 0)
    , pure (A.Bool True)
    , pure (A.Bool False)
    , pure A.Null
    ]

genValue :: Int -> Gen A.Value
genValue depth = do
  roll <- choose (0, 1 :: Double)
  if
    | depth > 3 || roll < 0.3 -> genScalar
    | roll < 0.65 -> do
        count <- chooseInt (0, 3)
        members <- vectorOf count ((,) <$> genString <*> genValue (depth + 1))
        pure (A.Object (KeyMap.fromList [(Key.fromText key, value) | (key, value) <- members]))
    | otherwise -> do
        count <- chooseInt (0, 3)
        A.toJSON <$> vectorOf count (genValue (depth + 1))

genDocumentValue :: Gen A.Value
genDocumentValue =
  frequency
    [ (4, (\path args -> A.object ["path" A..= path, "args" A..= args]) <$> genString <*> genValue 0)
    , (1, genValue 0)
    ]

-- 把值写成 JSON 文本；『spaced』时在允许的位置插入随机空白。负零写成 "-0"。
render :: Bool -> A.Value -> Gen Text
render spaced value = case value of
  A.Array items -> do
    parts <- mapM (render spaced) (foldr (:) [] items)
    joined <- joinWith parts
    open <- space
    close <- space
    pure ("[" <> open <> joined <> close <> "]")
  A.Object members -> do
    parts <- mapM member (KeyMap.toList members)
    joined <- joinWith parts
    open <- space
    close <- space
    pure ("{" <> open <> joined <> close <> "}")
  _ -> pure (encodeText value)
  where
    space = if spaced then elements ["", "", " ", "\n  ", "\t", "\r\n"] else pure ""
    member (key, item) = do
      front <- space
      back <- space
      rendered <- render spaced item
      pure (encodeText (A.String (Key.toText key)) <> front <> ":" <> back <> rendered)
    joinWith [] = pure ""
    joinWith [single] = pure single
    joinWith (first : more) = do
      front <- space
      back <- space
      rest <- joinWith more
      pure (first <> front <> "," <> back <> rest)

encodeText :: A.Value -> Text
encodeText = TE.decodeUtf8 . BL.toStrict . A.encode

genDocument :: Bool -> Gen Text
genDocument spaced = genDocumentValue >>= render spaced

-- 切分方式：上游的 1、2、3、7 与随机长度。
genChunking :: Gen (String, [Int])
genChunking =
  oneof
    [ elements [("1", [1]), ("2", [2]), ("3", [3]), ("7", [7])]
    , (\sizes -> ("随机", sizes)) <$> listOf1 (chooseInt (1, 12))
    ]

-- 差分测试

differentialTests :: TestTree
differentialTests =
  testGroup
    "与参考实现对照"
    [ testProperty "每读一段之后的快照都等于参考实现，任意切分、带随意空白" $
        forAllShow (genDocument True) show \text ->
          forAllShow genChunking fst \(_, sizes) ->
            conjoin
              [ counterexample (show readSoFar) (snapshot === referenceSnapshot readSoFar)
              | (readSoFar, snapshot) <- streamPieces (splitBy sizes text)
              ]
    , testProperty "紧凑文档的每个前缀都等于参考实现" $
        forAllShow (genDocument False) show \text ->
          conjoin
            [ counterexample (show readSoFar) (snapshot === referenceSnapshot readSoFar)
            | (readSoFar, snapshot) <- streamPieces (splitBy [1] text)
            ]
    , testProperty "完整文档的结果与 aeson 直接解析相同，与切分方式无关" $
        forAllShow (oneof [genDocument True, genDocument False]) show \text ->
          forAllShow genChunking fst \(_, sizes) ->
            snd (last (streamPieces (splitBy sizes text))) === decodeText text
    , testProperty "任意两种切分方式在每个相同的已读前缀上给出相同的快照" $
        forAllShow (genDocument True) show \text ->
          forAll (listOf1 (chooseInt (1, 12))) \sizes ->
            let byPieces = streamPieces (splitBy sizes text)
             in conjoin [snapshot === snapshotOf readSoFar | (readSoFar, snapshot) <- byPieces]
    , testProperty "原始控制字符与无效转义按修复后的完整解析读取，流式时保持可见" $
        let malformed = ["\n", "\t", "\x00", "\\d", "\\x41", "\\u12", "\\uZZZZ", "\\u00e9", "\\\\", "\\q", "a", " ", "é"]
         in forAllShow (T.concat <$> vectorOf 6 (elements malformed)) show \content ->
              forAll (chooseInt (0, 300)) \round' ->
                let text = "{\"path\":\"p\",\"content\":\"" <> content <> "\",\"n\":" <> T.pack (show round') <> "}"
                 in counterexample (show text) $
                      (finalSnapshot 1 text === either (const Nothing) Just (parseJsonWithRepair text))
                        .&&. conjoin
                          [ counterexample (show readSoFar) (snapshot === referenceSnapshot readSoFar)
                          | (readSoFar, snapshot) <- streamPieces (splitBy [1] text)
                          ]
    ]

-- 字符串

stringTests :: TestTree
stringTests =
  testGroup
    "字符串"
    [ testCase "转义在完整之前不显示，任意切分位置都如此" $
        forM_
          [ ("{\"a\":\"x\\u00e9y\"}", "xéy")
          , ("{\"a\":\"x\\ny\"}", "x\ny")
          , ("{\"a\":\"x\\\\y\"}", "x\\y")
          , ("{\"a\":\"x\\\"y\"}", "x\"y")
          , ("{\"a\":\"x\\/y\"}", "x/y")
          ]
          \(text, value) -> forM_ [0 .. T.length text] \split -> do
            let (front, back) = T.splitAt split text
                parser = appendJson front emptyStreamingJsonParser
            assertEqual (show front) (referenceSnapshot front) (jsonSnapshot parser)
            jsonSnapshot (appendJson back parser) @?= Just (A.object ["a" A..= (value :: Text)])
    , testCase "跨段的代理项对被拼成一个字符，转义的与原始的都一样" $
        forM_ ["{\"a\":\"\\ud83d\\ude00!\"}", "{\"a\":\"😀!\"}"] \text ->
          forM_ [0 .. T.length text] \split -> do
            let (front, back) = T.splitAt split text
                parser = appendJson front emptyStreamingJsonParser
            forceValue (jsonSnapshot parser)
            assertEqual (show split) (Just (json "{\"a\":\"😀!\"}")) (jsonSnapshot (appendJson back parser))
    , testCase "低半部分还没到的高代理项先不显示" $
        -- 上游显示孤立的高代理项；Text 存不下它，所以它像未完成的转义一样暂不显示。
        snapshotOf "{\"a\":\"x\\ud83d" @?= Just (json "{\"a\":\"x\"}")
    , testCase "孤立的代理项显示为 U+FFFD" $ do
        snapshotOf "{\"a\":\"\\ud83d\"}" @?= Just (A.object ["a" A..= ("\xFFFD" :: Text)])
        snapshotOf "{\"a\":\"\\ud83dx" @?= Just (A.object ["a" A..= ("\xFFFDx" :: Text)])
        snapshotOf "{\"a\":\"\\ude00!\"}" @?= Just (A.object ["a" A..= ("\xFFFD!" :: Text)])
        snapshotOf "{\"a\":\"\\ud83d\\ud83d\\ude00\"}" @?= Just (A.object ["a" A..= ("\xFFFD😀" :: Text)])
    , testCase "未结束的字符串保留末尾的空白" $
        snapshotOf "{\"code\":\"x\t\t  " @?= Just (A.object ["code" A..= ("x\t\t  " :: Text)])
    , testCase "流式读取时原始控制字符与无效转义保持可见" $
        snapshotOf "{\"a\":\"x\ny \\d \\u12\"" @?= Just (A.object ["a" A..= ("x\ny \\d \\u12" :: Text)])
    , testCase "无效的 \\u 转义保留为文本，不丢字段（#10868）" $ do
        finalSnapshot 1 "{\"path\":\"a.tex\",\"content\":\"\\usepackage{x}\",\"mode\":\"w\"}"
          @?= Just (A.object ["path" A..= ("a.tex" :: Text), "content" A..= ("\\usepackage{x}" :: Text), "mode" A..= ("w" :: Text)])
        finalSnapshot 3 "{\"text\":\"caf\\u00e9 \\url\"}" @?= Just (A.object ["text" A..= ("café \\url" :: Text)])
        snapshotOf "{\"text\":\"ab\\u00" @?= Just (A.object ["text" A..= ("ab" :: Text)])
    , testCase "__proto__ 是普通的成员" $ do
        let text = "{\"__proto__\":{\"polluted\":true},\"b\":{\"__proto__\":\"x\"}}"
        forM_ [0 .. T.length text] \split -> do
          let (front, back) = T.splitAt split text
          jsonSnapshot (appendJson back (appendJson front emptyStreamingJsonParser)) @?= decodeText text
    , testCase "重复的键取最后一个值" $
        finalSnapshot 1 "{\"a\":1,\"b\":2,\"a\":\"three\"}" @?= Just (json "{\"a\":\"three\",\"b\":2}")
    ]

-- 移植自其他部分 JSON 解析器公开测试集的输入与期望值

vectors :: [(Text, Maybe A.Value)]
vectors =
  -- partial-json（MIT）
  [ ("\"", Just (A.String ""))
  , ("[\"", Just (json "[\"\"]"))
  , ("{\"\": \"", Just (json "{\"\":\"\"}"))
  , ("n", Just A.Null)
  , ("t", Just (A.Bool True))
  , ("f", Just (A.Bool False))
  , ("0", Just (json "0"))
  , ("-1.25e+4", Just (json "-1.25e4"))
  , ("-1.25e+", Just (json "-1.25"))
  , ("-1.25e", Just (json "-1.25"))
  , -- 与 partial-json 的差别：无效转义保持可见，Infinity 与 NaN 不是 JSON，被丢弃。
    ("\" \\x12", Just (A.String " \\x12"))
  , ("I", Nothing)
  , ("-I", Nothing)
  , ("N", Nothing)
  , -- Vercel AI SDK 的 fixJson（Apache-2.0）：期望值是它修复后文本的解析结果。
    ("", Nothing)
  , ("nul", Just A.Null)
  , ("fals", Just (A.Bool False))
  , ("12.2", Just (json "12.2"))
  , ("-12", Just (json "-12"))
  , ("-", Nothing)
  , ("2.5e", Just (json "2.5"))
  , ("2.5e-", Just (json "2.5"))
  , ("2.5e3", Just (json "2.5e3"))
  , ("-2.5e3", Just (json "-2.5e3"))
  , ("2.5E", Just (json "2.5"))
  , ("2.5E-", Just (json "2.5"))
  , ("2.5E3", Just (json "2.5e3"))
  , ("-2.5E3", Just (json "-2.5e3"))
  , ("12.34e", Just (json "12.34"))
  , ("5e", Just (json "5"))
  , ("\"abc", Just (A.String "abc"))
  , ("\"value with \\\"quoted\\\" text and \\\\ escape", Just (A.String "value with \"quoted\" text and \\ escape"))
  , ("\"value with \\", Just (A.String "value with "))
  , ("\"\\u", Just (A.String ""))
  , ("\"\\u12", Just (A.String ""))
  , ("\"text \\u00", Just (A.String "text "))
  , ("{\"a\":\"\\u12", Just (json "{\"a\":\"\"}"))
  , ("\"value with unicode <\"", Just (A.String "value with unicode <"))
  , ("[", Just (json "[]"))
  , ("[[1], [2", Just (json "[[1],[2]]"))
  , ("[[\"1\"], [\"2", Just (json "[[\"1\"],[\"2\"]]"))
  , ("[[false], [nu", Just (json "[[false],[null]]"))
  , ("[[[]], [[]", Just (json "[[[]],[[]]]"))
  , ("[[{}], [{", Just (json "[[{}],[{}]]"))
  , ("[1, ", Just (json "[1]"))
  , ("[[], 123", Just (json "[[],123]"))
  , ("{\"key\":", Just (json "{}"))
  , ("{\"a\": {\"b\": 1}, \"c\": {\"d\": 2", Just (json "{\"a\":{\"b\":1},\"c\":{\"d\":2}}"))
  , ("{\"a\": {\"b\": \"1\"}, \"c\": {\"d\": 2", Just (json "{\"a\":{\"b\":\"1\"},\"c\":{\"d\":2}}"))
  , ("{\"a\": {\"b\": false}, \"c\": {\"d\": 2", Just (json "{\"a\":{\"b\":false},\"c\":{\"d\":2}}"))
  , ("{\"a\": {\"b\": []}, \"c\": {\"d\": 2", Just (json "{\"a\":{\"b\":[]},\"c\":{\"d\":2}}"))
  , ("{\"a\": {\"b\": {}}, \"c\": {\"d\": 2", Just (json "{\"a\":{\"b\":{}},\"c\":{\"d\":2}}"))
  , ("{\"ke", Just (json "{}"))
  , ("{\"k1\": 1, \"k2", Just (json "{\"k1\":1}"))
  , ("{\"k1\": 1, \"k2\":", Just (json "{\"k1\":1}"))
  , ("{\"key\": \"value\"  ", Just (json "{\"key\":\"value\"}"))
  , ("{\"a\": {\"b\": {}", Just (json "{\"a\":{\"b\":{}}}"))
  , ("[1, [2, 3, [", Just (json "[1,[2,3,[]]]"))
  , ("[false, [true, [", Just (json "[false,[true,[]]]"))
  , ("{\"key\": {\"subKey\":", Just (json "{\"key\":{}}"))
  , ("{\"key\": 123, \"key2\": {\"subKey\":", Just (json "{\"key\":123,\"key2\":{}}"))
  , ("{\"key\": null, \"key2\": {\"subKey\":", Just (json "{\"key\":null,\"key2\":{}}"))
  , ("{\"key\": [1, 2, {", Just (json "{\"key\":[1,2,{}]}"))
  , ("[1, 2, {\"key\": \"value\",", Just (json "[1,2,{\"key\":\"value\"}]"))
  , ("{\"a\": {\"b\": [\"c\", {\"d\": \"e\",", Just (json "{\"a\":{\"b\":[\"c\",{\"d\":\"e\"}]}}"))
  , ("{\"a\": {\"b\": {\"c\": {\"d\":", Just (json "{\"a\":{\"b\":{\"c\":{}}}}"))
  , ("{\"a\": 1, \"b\": [", Just (json "{\"a\":1,\"b\":[]}"))
  , ("{\"a\": 1, \"b\": {", Just (json "{\"a\":1,\"b\":{}}"))
  , ("{\"a\": 1, \"b\": \"", Just (json "{\"a\":1,\"b\":\"\"}"))
  ,
    ( "{\n  \"a\": [\n    {\n      \"a1\": \"v1\",\n      \"a2\": \"v2\",\n      \"a3\": \"v3\"\n    }\n  ],\n  \"b\": [\n    {\n      \"b1\": \"n"
    , Just (json "{\"a\":[{\"a1\":\"v1\",\"a2\":\"v2\",\"a3\":\"v3\"}],\"b\":[{\"b1\":\"n\"}]}")
    )
  , ("{\"type\":\"div\",\"children\":[{\"type\":\"Card\",\"props\":{}", Just (json "{\"type\":\"div\",\"children\":[{\"type\":\"Card\",\"props\":{}}]}"))
  , -- 与 fixJson 的差别：在小数点后截断的数字被省略。
    ("12.", Nothing)
  , ("12.e", Nothing)
  ]

vectorTests :: TestTree
vectorTests =
  testGroup
    "移植的测试向量"
    [ testCase ("读取 " <> show input) $
        forM_ [max 1 (T.length input), 1, 2] \size -> assertEqual ("分段长度 " <> show size) expected (finalSnapshot size input)
    | (input, expected) <- vectors
    ]

-- 畸形文本

malformedInputs :: [Text]
malformedInputs =
  [ "{\"a\":1 \"b\":2}"
  , "{\"a\" 1, \"b\": 2}"
  , "{a:1, 'b': 2}"
  , "{\"a\":1,,\"b\":2,}"
  , "[1 2, , 3,]"
  , "{\"a\":[1,2}, \"b\":3]"
  , "]]]}}}{"
  , "{\"a\":NaN,\"b\":Infinity,\"c\":-Infinity,\"d\":undefined,\"e\":1}"
  , "{\"a\":01,\"b\":1.,\"c\":.5,\"d\":+1,\"e\":0x10,\"f\":1e}"
  , "{\"a\":\"x\"} trailing garbage {\"b\":2}"
  , "{\"a\": tru, \"b\": nulll, \"c\": falsey}"
  , "{\"a\":{\"b\":{\"c\":"
  , "{\"a\\\": 1}"
  , "\"unterminated \\"
  , "// comment\n{\"a\":1}"
  , "\x00{\x01\"a\"\x02:\x03\&1}"
  , "{\"a\":\"x\"}}}]]]"
  ]

malformedTests :: TestTree
malformedTests =
  testGroup
    "畸形文本"
    [ testCase "从不抛异常，各种切分方式读出相同的值" $
        forM_ malformedInputs \text -> forM_ [1, 2, 3, 7] \size -> do
          let steps = streamPieces (splitBy [size] text)
          mapM_ (forceValue . snd) steps
          assertEqual (show text) (snapshotOf text) (snd (last steps))
    , testCase "容忍缺逗号与缺冒号，丢弃无效位置的值" $ do
        snapshotOf "{\"a\":1 \"b\":2}" @?= Just (json "{\"a\":1,\"b\":2}")
        snapshotOf "{\"a\" 1, \"b\": 2}" @?= Just (json "{\"a\":1,\"b\":2}")
        snapshotOf "[1 2, , 3,]" @?= Just (json "[1,2,3]")
        snapshotOf "{\"a\":NaN,\"b\":Infinity,\"e\":1}" @?= Just (json "{\"e\":1}")
        snapshotOf "{\"a\":\"x\"} trailing garbage {\"b\":2}" @?= Just (json "{\"a\":\"x\"}")
    , testCase "无效位置的值与根值之后的文本都被忽略" $ do
        let parser = appendJson "{\"a\":1 2, \"b\" \"x\"}" emptyStreamingJsonParser
        jsonSnapshot parser @?= Just (json "{\"a\":1,\"b\":\"x\"}")
        jsonSnapshot (appendJson "{\"c\":3}" parser) @?= Just (json "{\"a\":1,\"b\":\"x\"}")
    , testCase "未知的单词与畸形数字被丢弃，合法的成员保留" $ do
        snapshotOf "{\"a\": tru, \"b\": nulll, \"c\": falsey}" @?= Just (json "{}")
        snapshotOf "{\"a\":01,\"b\":1.,\"c\":.5,\"d\":+1,\"e\":0x10,\"f\":1e}" @?= Just (json "{}")
        snapshotOf "{\"a\":01,\"g\":2}" @?= Just (json "{\"g\":2}")
    , testCase "未结束的字面量前缀显示其值，变成未知单词后不再显示" $ do
        snapshotOf "{\"a\":tr" @?= Just (json "{\"a\":true}")
        snapshotOf "{\"a\":trx" @?= Just (json "{}")
        snapshotOf "{\"a\":nul" @?= Just (json "{\"a\":null}")
    , testCase "多余的闭合符与根值之前的垃圾被跳过" $ do
        snapshotOf "]]]}}}{" @?= Just (json "{}")
        snapshotOf "x {\"a\":1}" @?= Just (json "{\"a\":1}")
        snapshotOf "{\"a\":\"x\"}}}]]]" @?= Just (json "{\"a\":\"x\"}")
    , testProperty "随机损坏的合法文档也从不让解析器抛异常" $
        forAll (genDocument True) \text ->
          forAll (vectorOf 3 corruption) \edits ->
            let corrupted = foldl applyEdit text edits
             in ioProperty do
                  mapM_ (forceValue . snd) (streamPieces (splitBy [4] corrupted))
                  pure (snd (last ((corrupted, Nothing) : streamPieces (splitBy [4] corrupted))) === snapshotOf corrupted)
    ]
  where
    corruption = (,,) <$> choose (0, 1 :: Double) <*> arbitrary <*> elements ["\"", "\\", "{", "}", "[", "]", ",", ":", "x", "1", "-", "\n", "t"]
    applyEdit text (position, delete, noise) =
      let at = floor (position * fromIntegral (T.length text)) :: Int
          (front, back) = T.splitAt at text
       in if delete then front <> T.drop 1 back else front <> noise <> back

-- 规模：深嵌套、大文本与大的开放数组

scaleTests :: TestTree
scaleTests =
  testGroup
    "规模"
    [ testCase "二十万层的嵌套不靠递归读取" $ do
        let depth = 200_000
            text = T.replicate depth "[" <> "1" <> T.replicate depth "]"
            parser = foldl (flip appendJson) emptyStreamingJsonParser (splitBy [7] text)
            dig :: Int -> A.Value -> Maybe A.Value
            dig 0 value = Just value
            dig n value | Just (first : _) <- jsonList value = dig (n - 1) first
            dig _ _ = Nothing
        (jsonSnapshot parser >>= dig depth) @?= Just (json "1")
    , testCase "每段都取快照时，两千层的嵌套与参考实现一致" $ do
        let depth = 2_000
            text = T.replicate depth "{\"a\":[" <> "1" <> T.replicate depth "]}"
            steps = streamPieces (splitBy [7] text)
        mapM_ (forceValue . snd) steps
        snd (last steps) @?= decodeText text
    , testCase "一整段读入很大的参数，结果与 aeson 相同" $ do
        let content = T.concat [T.pack ("const line" <> show line <> " = \"value " <> show line <> "\"; // \\ done\n") | line <- [0 :: Int .. 10_000]]
            text = encodeText (A.object ["path" A..= ("/src/file.ts" :: Text), "content" A..= content])
        snapshotOf text @?= decodeText text
    , testCase "很大的开放数组逐段读入，预览只增不减，最后与 aeson 相同" $ do
        let text = encodeText (A.object ["items" A..= [0 :: Int .. 9_999]])
            itemCount = \case
              Just (A.Object members) | Just items <- KeyMap.lookup "items" members >>= jsonList -> length items
              _ -> 0
            counts = map (itemCount . snd) (streamPieces (splitBy [16] text))
        assertBool "预览的元素数不减少" (and (zipWith (<=) counts (drop 1 counts)))
        snapshotOf text @?= decodeText text
    ]

-- 工具调用参数流

argumentsTests :: TestTree
argumentsTests =
  testGroup
    "ToolCallArgumentsStream"
    [ testCase "部分参数显示为对象，结束时做一次完整解析" $ do
        let (first, s1) = appendArguments "  " newToolCallArguments
        first @?= KeyMap.empty
        let (second, s2) = appendArguments "{\"path\":\"a.ts\",\"content\":\"x" s1
        second @?= objectOf "{\"path\":\"a.ts\",\"content\":\"x\"}"
        let (third, s3) = appendArguments "y" s2
        third @?= objectOf "{\"path\":\"a.ts\",\"content\":\"xy\"}"
        let (fourth, s4) = appendArguments "" s3
        fourth @?= third
        argumentsText s4 @?= "  {\"path\":\"a.ts\",\"content\":\"xy"
        let unfinished = finishArguments s4
            expected = parseToolCallArguments (Just "  {\"path\":\"a.ts\",\"content\":\"xy")
        toolArguments unfinished @?= toolArguments expected
        toolArgumentsError unfinished @?= toolArgumentsError expected
        assertBool "未结束的参数报告错误" (toolArgumentsError unfinished /= Nothing)
        let (_, s5) = appendArguments "\"}" s4
            finished = finishArguments s5
        toolArguments finished @?= objectOf "{\"path\":\"a.ts\",\"content\":\"xy\"}"
        toolArgumentsError finished @?= Nothing
    , testCase "数字与字面量逐字到达时部分参数随之更新，字面量前缀即显示" $ do
        let steps = scanl (\(_, stream) piece -> appendArguments piece stream) (KeyMap.empty, newToolCallArguments) ["{\"n\":1", "2", "3", ",\"t\":t", "ru", "e}"]
        map fst (drop 1 steps)
          @?= map objectOf ["{\"n\":1}", "{\"n\":12}", "{\"n\":123}", "{\"n\":123,\"t\":true}", "{\"n\":123,\"t\":true}", "{\"n\":123,\"t\":true}"]
    , testCase "非对象的根值显示为还没有参数" $ do
        let (partial, s1) = appendArguments "[1,2" newToolCallArguments
        partial @?= KeyMap.empty
        let (_, s2) = appendArguments "]" s1
        assertBool "错误说明参数必须是对象" (maybe False ("Tool arguments must be a JSON object" `T.isPrefixOf`) (toolArgumentsError (finishArguments s2)))
    , testCase "用提供商的完整文本替换，返回缺的那一段" $ do
        let (_, s1) = appendArguments "{\"a\":\"x" newToolCallArguments
            (delta, arguments, s2) = replaceArguments "{\"a\":\"xyz\"}" s1
        delta @?= Just "yz\"}"
        arguments @?= objectOf "{\"a\":\"xyz\"}"
        let (delta', arguments', s3) = replaceArguments "{\"b\":2}" s2
        delta' @?= Nothing
        arguments' @?= objectOf "{\"b\":2}"
        argumentsText s3 @?= "{\"b\":2}"
    , testCase "完整文本与已收到的相同时，缺的那一段为空" $ do
        let (_, s1) = appendArguments "{\"a\":1}" newToolCallArguments
            (delta, arguments, s2) = replaceArguments "{\"a\":1}" s1
        delta @?= Just ""
        arguments @?= objectOf "{\"a\":1}"
        argumentsText s2 @?= "{\"a\":1}"
    , testProperty "任意切分逐段追加，最后的部分参数等于 aeson 解析的对象" $
        forAll (genDocumentValue >>= \value -> (,) value <$> render True value) \(value, text) ->
          forAll (listOf1 (chooseInt (1, 12))) \sizes ->
            let final = foldl (\(_, stream) piece -> appendArguments piece stream) (KeyMap.empty, newToolCallArguments) (splitBy sizes text)
                expected = case value of
                  A.Object members -> members
                  _ -> KeyMap.empty
             in fst final === expected .&&. argumentsText (snd final) === text
    ]
  where
    objectOf text = case json text of
      A.Object members -> members
      _ -> error "不是对象"
