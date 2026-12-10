-- 提供商侧约束采样：严格 JSON Schema 的转换与语法约束工具，对应上游 api/constrained-sampling.ts。
--
-- 与上游的差异：
--   * 上游用异常表示「这个 schema 不能转成严格模式」，这里用 Either 与『UnsupportedStrictSchema』；
--   * 语法工具输入的流式 JSON 缓冲是不可变值，每次追加或关闭返回新缓冲与一段文本；
--   * aeson 的对象按键的字典序保存，所以严格 schema 里补全的 required 列表按字典序排列，
--     上游按属性的声明顺序。
module Baize.ConstrainedSampling
  ( -- * 严格 JSON Schema
    UnsupportedStrictSchema (..)
  , UnsupportedStrictSchemaKeywordCheck
  , makeStrictJsonSchema
  , makeStrictJsonSchemaWith
  , prefersJsonSchemaStrictSampling
  , getJsonSchemaToolParameters
  , resolveJsonSchemaStrictSampling
    -- * 语法约束
  , GrammarConstrainedSampling (..)
  , resolveGrammarConstrainedSampling
  , createGrammarToolInputProperties
  , getGrammarToolInput
    -- * 语法工具输入的流式 JSON
  , GrammarToolInputJsonBuffer
  , emptyGrammarToolInputJsonBuffer
  , grammarToolInput
  , grammarToolInputClosed
  , appendGrammarToolInputJsonDelta
  , closeGrammarToolInputJson
  ) where

import Baize.Json (JsonObject, JsonValue)
import Baize.Types (ConstrainedSampling (..), GrammarFormat (..), Strictness (..), Tool (..))
import Baize.Validation.JsText (jsStringLiteral, jsonStringify)
import Control.Monad (forM, unless, when)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

-- | 提供商的严格模式不接受这个 schema，附带原因（如 "allOf schemas are unsupported"）。
newtype UnsupportedStrictSchema = UnsupportedStrictSchema {unsupportedReason :: Text}
  deriving (Eq, Show)

-- | 提供商的严格模式是否拒绝这个关键字取这个值。
type UnsupportedStrictSchemaKeywordCheck = Text -> JsonValue -> Bool

unsupportedStrictSchemaKeys :: [Text]
unsupportedStrictSchemaKeys =
  [ "$ref"
  , "$defs"
  , "definitions"
  , "allOf"
  , "oneOf"
  , "patternProperties"
  , "dependentSchemas"
  , "dependencies"
  , "unevaluatedProperties"
  , "propertyNames"
  , "contains"
  , "prefixItems"
  , "not"
  , "if"
  , "then"
  , "else"
  ]

lookupKey :: Text -> JsonObject -> Maybe JsonValue
lookupKey k = KeyMap.lookup (Key.fromText k)

typeNames :: JsonObject -> [JsonValue]
typeNames schema = case lookupKey "type" schema of
  Just (String t) -> [String t]
  Just (Array ts) -> V.toList ts
  _ -> []

isStructuredSchema :: JsonValue -> Bool
isStructuredSchema (Object schema) =
  String "object" `elem` typeNames schema
    || String "array" `elem` typeNames schema
    || isJust (lookupKey "properties" schema)
    || isJust (lookupKey "items" schema)
isStructuredSchema _ = False

schemaAllowsNull :: JsonValue -> Bool
schemaAllowsNull (Object schema) =
  lookupKey "type" schema == Just (String "null")
    || (case lookupKey "type" schema of Just (Array ts) -> Null `V.elem` ts; _ -> False)
    || lookupKey "const" schema == Just Null
    || (case lookupKey "enum" schema of Just (Array vs) -> Null `V.elem` vs; _ -> False)
    || (case lookupKey "anyOf" schema of Just (Array vs) -> any schemaAllowsNull (V.toList vs); _ -> False)
schemaAllowsNull _ = False

unsupported :: Text -> Either UnsupportedStrictSchema a
unsupported = Left . UnsupportedStrictSchema

-- 一个节点的严格形式：对象节点补全 required 与 additionalProperties: false，
-- 可选且不接受 null 的属性改为「它或 null」。
makeNodeStrict :: Maybe UnsupportedStrictSchemaKeywordCheck -> JsonValue -> Either UnsupportedStrictSchema JsonObject
makeNodeStrict isUnsupportedKeyword value = case value of
  Object schema -> do
    mapM_ (\k -> when (isJust (lookupKey k schema)) (unsupported (k <> " schemas are unsupported"))) unsupportedStrictSchemaKeys
    case isUnsupportedKeyword of
      Just check ->
        mapM_
          (\(k, v) -> when (check (Key.toText k) v) (unsupported (Key.toText k <> ": " <> jsonStringify v <> " is unsupported")))
          (KeyMap.toList schema)
      Nothing -> pure ()
    -- OpenAI 的严格模式拒绝没有 type 的节点；只有 enum 的节点算有类型，只有 const 的不算。
    when (all (\k -> not (isJust (lookupKey k schema))) ["type", "anyOf", "enum"]) $
      unsupported "schemas without a type are unsupported"
    withAnyOf <- case lookupKey "anyOf" schema of
      Nothing -> pure schema
      Just (Array variants)
        | not (V.null variants) -> do
            strictVariants <- forM (V.toList variants) \variant -> do
              when (isStructuredSchema variant) (unsupported "object and array unions are unsupported")
              Object <$> makeNodeStrict isUnsupportedKeyword variant
            pure (KeyMap.insert "anyOf" (Array (V.fromList strictVariants)) schema)
      Just _ -> unsupported "anyOf must contain at least one schema"
    withItems <- case lookupKey "items" withAnyOf of
      Nothing -> pure withAnyOf
      Just (Array _) -> unsupported "tuple schemas are unsupported"
      Just items -> do
        strictItems <- makeNodeStrict isUnsupportedKeyword items
        pure (KeyMap.insert "items" (Object strictItems) withAnyOf)
    let isObjectSchema = lookupKey "type" withItems == Just (String "object")
    when (isJust (lookupKey "properties" withItems) && not isObjectSchema) $
      unsupported "properties require type object"
    if not isObjectSchema then pure withItems else strictObject withItems
  _ -> unsupported "boolean schemas are unsupported"
  where
    strictObject schema = do
      case lookupKey "additionalProperties" schema of
        Just (Bool False) -> pure ()
        Just _ -> unsupported "schema-valued or true additionalProperties is unsupported"
        Nothing -> pure ()
      properties <- case lookupKey "properties" schema of
        Nothing -> pure KeyMap.empty
        Just (Object props) -> pure props
        Just _ -> unsupported "object properties must be a schema map"
      required <- case lookupKey "required" schema of
        Nothing -> pure []
        Just (Array keys) | Just names <- mapM textOf (V.toList keys) -> pure names
        Just _ -> unsupported "object required must be a string array"
      let propertyNames = map Key.toText (KeyMap.keys properties)
      unless (all (`elem` propertyNames) required) $
        unsupported "required contains an unknown property"
      strictProperties <- forM (KeyMap.toList properties) \(k, property) -> do
        strict <- makeNodeStrict isUnsupportedKeyword property
        pure
          ( k
          , if Key.toText k `elem` required || schemaAllowsNull property
              then Object strict
              else Object (KeyMap.singleton "anyOf" (Array (V.fromList [Object strict, Object (KeyMap.singleton "type" (String "null"))])))
          )
      let withProperties =
            if isJust (lookupKey "properties" schema)
              then KeyMap.insert "properties" (Object (KeyMap.fromList strictProperties)) schema
              else schema
      pure
        ( KeyMap.insert "additionalProperties" (Bool False)
            (KeyMap.insert "required" (Array (V.fromList (map String propertyNames))) withProperties)
        )
    textOf (String t) = Just t
    textOf _ = Nothing

-- | 把工具的 schema 转成提供商约束采样要求的严格子集。原 schema 不变。
makeStrictJsonSchema :: JsonObject -> Either UnsupportedStrictSchema JsonObject
makeStrictJsonSchema = makeStrictJsonSchemaWith Nothing

-- | 同上，另由提供商拒绝它的严格模式不接受的额外关键字。
makeStrictJsonSchemaWith :: Maybe UnsupportedStrictSchemaKeywordCheck -> JsonObject -> Either UnsupportedStrictSchema JsonObject
makeStrictJsonSchemaWith isUnsupportedKeyword schema = do
  strict <- makeNodeStrict isUnsupportedKeyword (Object schema)
  if lookupKey "type" strict /= Just (String "object")
    then unsupported "root schema must have type object"
    else pure strict

-- | 工具是否只在可能时要求严格的 JSON Schema 采样（strict: prefer）。
prefersJsonSchemaStrictSampling :: Tool -> Bool
prefersJsonSchemaStrictSampling tool = toolConstrainedSampling tool == Just (JsonSchemaStrict StrictPrefer)

-- | 发给提供商的参数 schema：严格模式时是它的严格形式。
getJsonSchemaToolParameters :: Tool -> Bool -> Either UnsupportedStrictSchema JsonObject
getJsonSchemaToolParameters tool strict
  | strict = makeStrictJsonSchema (toolParameters tool)
  | otherwise = Right (toolParameters tool)

-- | 一个 JSON Schema 工具是否以严格模式发送：Right True 表示严格，Right False 表示不严格。
-- 要求（require）严格却做不到时失败。『isUnsupportedKeyword』让提供商拒绝它的严格模式
-- 不接受的额外关键字，这样 prefer 的工具退回非严格。
resolveJsonSchemaStrictSampling :: Tool -> Bool -> Maybe UnsupportedStrictSchemaKeywordCheck -> Either Text Bool
resolveJsonSchemaStrictSampling tool supportsStrictMode isUnsupportedKeyword = case toolConstrainedSampling tool of
  Just (JsonSchemaStrict strictness)
    | supportsStrictMode -> case makeStrictJsonSchemaWith isUnsupportedKeyword (toolParameters tool) of
        Right _ -> Right True
        Left (UnsupportedStrictSchema reason)
          | strictness == StrictRequire ->
              Left ("Tool \"" <> toolName tool <> "\" requires JSON-schema constrained sampling, but " <> reason <> ".")
          | otherwise -> Right False
    | strictness == StrictRequire ->
        Left ("Tool \"" <> toolName tool <> "\" requires JSON-schema constrained sampling, but strict tools are unsupported.")
    | otherwise -> Right False
  _ -> Right False

-- | 一个语法约束工具发给提供商的形式。
data GrammarConstrainedSampling = GrammarConstrainedSampling
  { grammarFormat :: !GrammarFormat
  , grammarDefinition :: !Text
  , grammarInputProperty :: !Text
  -- ^ 工具参数里承载语法输入的那个字符串属性。
  }
  deriving (Eq, Show)

-- | 一个工具的语法约束。工具不要求语法约束或提供商不支持时为 Nothing；
-- 要求了却给不出可用的变体或参数 schema 不合要求时失败。
resolveGrammarConstrainedSampling :: Tool -> Bool -> Either Text (Maybe GrammarConstrainedSampling)
resolveGrammarConstrainedSampling tool supportsOpenAIGrammarTools = case toolConstrainedSampling tool of
  Just (GrammarConstrained variants)
    | not supportsOpenAIGrammarTools -> Right Nothing
    | otherwise -> do
        let usable format = case lookup format variants of
              Just definition | not (T.null (T.strip definition)) -> Just definition
              _ -> Nothing
        (format, definition) <- case (usable OpenAILark, usable OpenAIRegex) of
          (Just lark, _) -> Right (OpenAILark, lark)
          (Nothing, Just regex) -> Right (OpenAIRegex, regex)
          (Nothing, Nothing) -> Left (cannotUse "no supported grammar variant was provided")
        inputProperty <- either (Left . cannotUse) Right (inferGrammarInputProperty tool)
        Right (Just (GrammarConstrainedSampling format definition inputProperty))
  _ -> Right Nothing
  where
    cannotUse reason = "Tool \"" <> toolName tool <> "\" cannot use grammar constrained sampling: " <> reason <> "."

inferGrammarInputProperty :: Tool -> Either Text Text
inferGrammarInputProperty tool = do
  let schema = toolParameters tool
  when (lookupKey "type" schema /= Just (String "object")) $
    Left "grammar constrained sampling requires an object parameter schema"
  inputProperty <- case lookupKey "required" schema of
    Just (Array names) | [String name] <- V.toList names -> Right name
    _ -> Left "grammar constrained sampling requires exactly one required string property"
  property <- case lookupKey "properties" schema of
    Just (Object properties) | Just p <- lookupKey inputProperty properties, p /= Null, p /= Bool False -> Right p
    _ -> Left ("grammar constrained sampling requires a properties entry for " <> inputProperty)
  case property of
    Object p | lookupKey "type" p == Just (String "string") -> Right inputProperty
    _ -> Left ("grammar constrained sampling property " <> inputProperty <> " must have type string")

-- | 各语法约束工具的名字到它的输入属性。
createGrammarToolInputProperties :: [Tool] -> Bool -> Either Text (Map Text Text)
createGrammarToolInputProperties tools supportsOpenAIGrammarTools = do
  resolved <- forM tools \tool -> fmap (\g -> (toolName tool, grammarInputProperty g)) <$> resolveGrammarConstrainedSampling tool supportsOpenAIGrammarTools
  pure (Map.fromList [entry | Just entry <- resolved])

-- | 语法工具调用的输入：参数里那个字符串属性。
getGrammarToolInput :: Text -> JsonObject -> Text -> Either Text Text
getGrammarToolInput toolName' arguments inputProperty = case lookupKey inputProperty arguments of
  Just (String input) -> Right input
  _ -> Left ("Grammar tool call \"" <> toolName' <> "\" requires argument \"" <> inputProperty <> "\" to be a string.")

-- | 流式语法工具输入与它的 JSON 参数文本之间的缓冲。输入按块倒序保存，追加只花费与增量成正比的时间。
data GrammarToolInputJsonBuffer = GrammarToolInputJsonBuffer
  { gbChunks :: ![Text]
  , gbStarted :: !Bool
  , gbClosed :: !Bool
  }

-- | 还没有输入的缓冲。
emptyGrammarToolInputJsonBuffer :: GrammarToolInputJsonBuffer
emptyGrammarToolInputJsonBuffer = GrammarToolInputJsonBuffer [] False False

-- | 到目前为止的输入。
grammarToolInput :: GrammarToolInputJsonBuffer -> Text
grammarToolInput = T.concat . reverse . gbChunks

-- | 缓冲是否已经关闭。
grammarToolInputClosed :: GrammarToolInputJsonBuffer -> Bool
grammarToolInputClosed = gbClosed

-- | 追加一段输入，返回新缓冲与 JSON 参数文本里对应的一段；空增量没有文本。
appendGrammarToolInputJsonDelta :: GrammarToolInputJsonBuffer -> Text -> Text -> Either Text (GrammarToolInputJsonBuffer, Maybe Text)
appendGrammarToolInputJsonDelta buffer inputProperty inputDelta
  | gbClosed buffer = Left (changedAfterClose inputProperty)
  | T.null inputDelta = Right (buffer, Nothing)
  | otherwise =
      let (start, started) = jsonStart buffer inputProperty
       in Right (started {gbChunks = inputDelta : gbChunks buffer}, Just (start <> escapedBody inputDelta))

-- | 关闭输入，返回新缓冲与 JSON 参数文本的其余部分。『finalInput』是提供商给出的完整输入，
-- 必须接续已经流出的输入。以同样的输入再次关闭时没有文本。
closeGrammarToolInputJson :: GrammarToolInputJsonBuffer -> Text -> Maybe Text -> Either Text (GrammarToolInputJsonBuffer, Maybe Text)
closeGrammarToolInputJson buffer inputProperty finalInput
  | gbClosed buffer = case finalInput of
      Just final | final /= grammarToolInput buffer -> Left (changedAfterClose inputProperty)
      _ -> Right (buffer, Nothing)
  | otherwise = do
      let streamed = grammarToolInput buffer
      rest <- case finalInput of
        Nothing -> Right ""
        Just final -> case T.stripPrefix streamed final of
          Just suffix -> Right suffix
          Nothing -> Left ("grammar tool input for property \"" <> inputProperty <> "\" changed non-monotonically")
      let (start, started) = jsonStart buffer inputProperty
          input = maybe streamed id finalInput
      Right (started {gbChunks = [input], gbClosed = True}, Just (start <> escapedBody rest <> "\"}"))

changedAfterClose :: Text -> Text
changedAfterClose inputProperty = "grammar tool input for property \"" <> inputProperty <> "\" changed after it was closed"

-- JSON 参数文本的开头，只给一次。
jsonStart :: GrammarToolInputJsonBuffer -> Text -> (Text, GrammarToolInputJsonBuffer)
jsonStart buffer inputProperty
  | gbStarted buffer = ("", buffer)
  | otherwise = ("{" <> jsStringLiteral inputProperty <> ":\"", buffer {gbStarted = True})

-- 字符串的 JSON 字面量去掉两端的引号。
escapedBody :: Text -> Text
escapedBody = T.dropEnd 1 . T.drop 1 . jsStringLiteral
