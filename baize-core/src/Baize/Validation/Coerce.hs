-- 宽松的类型转换，对应上游 pi-schema 的 coerce.ts：把类型松散的值（模型发来的工具参数）
-- 变成 schema 最可能想要的值，然后再校验。
--
-- 三遍，按顺序：
--   1. 可选的 null：可选属性的 null 若不被它的 schema 接受，就当作省略，删掉；
--   2. 移植自 TypeBox 1.3.27 Value.Convert 的转换规则，按 JSON Schema 的结构（$ref、const、enum、
--      anyOf/oneOf、allOf、type、items/prefixItems、properties/patternProperties）进行：
--      null 对字符串变成 "null"，"3.5" 对整数变成 3，单个值包成一项的数组，联合取第一个能转换通过的分支；
--   3. 按 type（也包括类型数组）的原始类型转换，同 Ajv 的 coerceTypes：第 2 遍剩下的，
--      例如类型数组 ["integer", "null"]，或者 null 对应的 ""。
-- 转换不了的值原样保留，由校验报告。
--
-- 与上游的差异：上游以对象身份识别重入与记忆化；这里以（schema 节点的位置，值的路径）加上值的相等来识别。
-- JavaScript 才有的 bigint 与 undefined 没有 JSON 形式，对这两种类型不做转换。
module Baize.Validation.Coerce
  ( coerceValue
  , parseValue
  ) where

import Baize.Validation.JsText (jsNumberText, jsStringToNumber, jsTrim)
import Baize.Validation.Regex (regexTest)
import Baize.Validation.Schema
import Baize.Validation.Uri (defaultBase)
import Control.Monad (foldM, forM)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Scientific (Scientific)
import qualified Data.Scientific as Sci
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

-- | 把值朝 schema 转换。转换不了的部分原样保留。
coerceValue :: Validator -> Value -> Value
coerceValue validator value =
  let env = validatorEnv validator
      root = validatorRoot validator
      withoutNulls = dropOptionalNulls env defaultBase root value
      (converted, _) = runState (convert env defaultBase root withoutNulls "") (ConvertState [] 0 Map.empty)
   in coerceTypes env defaultBase root converted

-- | 先转换再校验：有效时是转换后的值，否则是转换后的值的错误。
parseValue :: Validator -> Value -> Either [ValidationError] Value
parseValue validator = validateValue validator . coerceValue validator

-- 第 1 遍：可选的 null

dropOptionalNulls :: Env -> Text -> Node -> Value -> Value
dropOptionalNulls env base node value = case nodeValue node of
  s@(Object _) ->
    let b = baseFor env node base
     in case value of
          Array items ->
            Array (V.imap (\i item -> maybe item (\n -> dropOptionalNulls env b n item) (itemSchemaAt node i)) items)
          Object o ->
            let properties = memberNodes node "properties"
                declared = Set.fromList (map fst properties)
                patterns = [(r, n) | (p, n) <- memberNodes node "patternProperties", Just r <- [regexFor env p]]
                additional = case childNode node "additionalProperties" of
                  Just n | isObjectValue (nodeValue n) -> Just n
                  _ -> Nothing
                hasProperties = maybe False isObjectValue (field "properties" s)
                required = Set.fromList [k | String k <- maybe [] V.toList (arrayOf (field "required" s))]
                isRef n = isJust (textField "$ref" (nodeValue n))
                declaredStep acc (k, n) = case KeyMap.lookup (Key.fromText k) o of
                  Nothing -> acc
                  Just x
                    | x == Null && not (Set.member k required) && not (isRef n) && not (passes env b n Null) ->
                        KeyMap.delete (Key.fromText k) acc
                    | otherwise -> KeyMap.insert (Key.fromText k) (dropOptionalNulls env b n x) acc
                -- 模式属性与附加属性的值也去掉它们自己的可选 null；这些键本身不是可选属性，保留。
                memberStep acc key =
                  let k = Key.toText key
                      matching = [n | (r, n) <- patterns, regexTest r k]
                      afterPatterns = foldl (\a n -> adjustKey (dropOptionalNulls env b n) key a) acc matching
                      matched = Set.member k declared || not (null matching)
                   in case (matched, additional, KeyMap.lookup key o) of
                        (False, Just n, Just x) -> KeyMap.insert key (dropOptionalNulls env b n x) afterPatterns
                        _ -> afterPatterns
                afterDeclared = foldl declaredStep o properties
                afterMembers =
                  if null patterns && isNothing additional
                    then afterDeclared
                    else foldl memberStep afterDeclared (KeyMap.keys o)
             in if null patterns && isNothing additional && not hasProperties then value else Object afterMembers
          _ -> value
  _ -> value
  where
    arrayOf (Just (Array a)) = Just a
    arrayOf _ = Nothing

-- 修改对象里一个已有的成员；成员不存在时不变。
adjustKey :: (Value -> Value) -> Key.Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustKey f key o = case KeyMap.lookup key o of
  Just x -> KeyMap.insert key (f x) o
  Nothing -> o

-- 第 2 遍：TypeBox 的转换规则

-- 正在经过重入点（$ref 或把单个值包成数组）转换的（节点，路径，值），作为栈；
-- 本次调用里切断重入的次数；$ref 目标按（节点，路径）记住的结果。
data ConvertState = ConvertState
  { csEntered :: ![(Loc, Text, Value)]
  , csCuts :: !Int
  , csMemo :: !(Map (Loc, Text) [(Value, Value)])
  }

type Convert = State ConvertState

convert :: Env -> Text -> Node -> Value -> Text -> Convert Value
convert env base node value path = case nodeValue node of
  s@(Object _) ->
    let b = baseFor env node base
     in case textField "$ref" s of
          Just r -> case resolveRef env r b of
            Right (Resolved target tb) | isObjectValue (nodeValue target) -> reenter env target tb value path True
            _ -> pure value
          Nothing -> convertNode env b node value path
  _ -> pure value

-- 在重入点转换：同一（节点，值）已经在栈上时原样返回，免得递归的 schema 遇到哪个分支都不接受的值时无限转换。
reenter :: Env -> Node -> Text -> Value -> Text -> Bool -> Convert Value
reenter env node base value path memoize = do
  st <- getState
  let loc = nodeLoc node
      key = (loc, path)
  if any (\(l, p, x) -> l == loc && p == path && x == value) (csEntered st)
    then do
      putState st {csCuts = csCuts st + 1}
      pure value
    else case (if memoize then Map.lookup key (csMemo st) >>= lookup value else Nothing) of
      Just known -> pure known
      Nothing -> do
        let cutsBefore = csCuts st
        putState st {csEntered = (loc, path, value) : csEntered st}
        result <- convert env base node value path
        modifyState \s -> s {csEntered = drop 1 (csEntered s)}
        after <- getState
        -- 经过切断算出的结果依赖栈的状态，不记住。
        if memoize && csCuts after == cutsBefore
          then putState after {csMemo = Map.insertWith (++) key [(value, result)] (csMemo after)}
          else pure ()
        pure result

-- 一个节点的转换：取 const、enum、联合、allOf、type 中第一个出现的关键字。
convertNode :: Env -> Text -> Node -> Value -> Text -> Convert Value
convertNode env b node value path
  | Just literal <- field "const" s = pure (fromMaybe value (convertLiteral literal value))
  | Just values <- arrayValues "enum" = pure (convertEnum env b node values value)
  | Just branches <- arrayNodes node "anyOf" = convertUnion env b node branches value path
  | Just branches <- arrayNodes node "oneOf" = convertUnion env b node branches value path
  | Just members <- arrayNodes node "allOf" = do
      next <- foldM (\acc m -> convert env b m acc path) value members
      convertMembers env b node next path
  | otherwise = case field "type" s of
      Just (String "string") -> pure (maybe value String (tryString value))
      Just (String "number") -> pure (maybe value Number (tryNumber value))
      Just (String "integer") -> pure (maybe value (Number . truncateNumber) (tryNumber value))
      Just (String "boolean") -> pure (maybe value Bool (tryBoolean value))
      Just (String "null") -> pure (maybe value (const Null) (tryNull value))
      Just (String "array") -> convertArray env b node value path
      Just (String "object") -> convertObject env b node value path
      Nothing
        | has' "properties" || has' "patternProperties" -> convertObject env b node value path
        | has' "items" || has' "prefixItems" -> convertArray env b node value path
        | otherwise -> pure value
      _ -> pure value
  where
    s = nodeValue node
    has' k = isJust (field k s)
    arrayValues k = case field k s of
      Just (Array a) -> Just (V.toList a)
      _ -> Nothing

-- 枚举是它各个值的联合：成员原样保留，否则取输入能转换成的第一个值。
convertEnum :: Env -> Text -> Node -> [Value] -> Value -> Value
convertEnum env b node values value
  | any (strictEquals value) values = value
  | otherwise = go values
  where
    go [] = value
    go (member : rest) = case convertLiteral member value of
      Just candidate | passes env b node candidate -> candidate
      _ -> go rest

-- 已有一个分支接受的值保留；否则取第一个转换结果被整个联合接受的分支。节点自己声明的属性
-- 先转换进每个候选再校验，免得一个分支因为之后才转换的兄弟属性被丢弃。
convertUnion :: Env -> Text -> Node -> [Node] -> Value -> Text -> Convert Value
convertUnion env b node branches value path
  | any (\n -> passes env b n value) branches = convertMembers env b node value path
  | otherwise = go branches
  where
    go [] = convertMembers env b node value path
    go (branch : rest) = do
      converted <- convert env b branch value path
      candidate <- convertMembers env b node converted path
      if passes env b node candidate then pure candidate else go rest

-- 联合或交叉节点自己声明的对象成员。
convertMembers :: Env -> Text -> Node -> Value -> Text -> Convert Value
convertMembers env b node value path
  | any (\k -> isJust (field k (nodeValue node))) ["properties", "patternProperties", "additionalProperties"] =
      convertObject env b node value path
  | otherwise = pure value

convertArray :: Env -> Text -> Node -> Value -> Text -> Convert Value
convertArray env b node value path = case prefix of
  -- 元组转换各项，从不把单个值包成数组。
  Just ps -> case value of
    Array a -> do
      let rest = case arrayNodes node "items" of
            Just _ -> Nothing
            Nothing -> childNode node "items"
      Array <$> V.imapM (\i item -> maybe (pure item) (\n -> convert env b n item (at i)) (nth i ps rest)) a
    _ -> pure value
  Nothing -> case value of
    Array a -> case childNode node "items" of
      Nothing -> pure value
      Just items -> Array <$> V.imapM (\i item -> convert env b items item (at i)) a
    _ -> case childNode node "items" of
      -- 被包起来的单个值以同一个值交给项的 schema 转换：一个重入点。
      Just items | isObjectValue (nodeValue items) -> (\x -> Array (V.singleton x)) <$> reenter env items b value path False
      _ -> pure (Array (V.singleton value))
  where
    prefix = case arrayNodes node "items" of
      Just ps -> Just ps
      Nothing -> arrayNodes node "prefixItems"
    at i = path <> "/" <> T.pack (show i)
    nth i ps rest = case drop i ps of
      n : _ -> Just n
      [] -> rest

convertObject :: Env -> Text -> Node -> Value -> Text -> Convert Value
convertObject env b node value path = case value of
  Object o -> do
    let properties = Map.fromList (memberNodes node "properties")
        patterns = [(r, n) | (p, n) <- memberNodes node "patternProperties", Just r <- [regexFor env p]]
        additional = case childNode node "additionalProperties" of
          Just n | isObjectValue (nodeValue n) -> Just n
          _ -> Nothing
    members <- forM (KeyMap.toList o) \(key, x) -> do
      let k = Key.toText key
          at = pointerAppend path k
          matching = [n | (r, n) <- patterns, regexTest r k]
      afterDeclared <- maybe (pure x) (\n -> convert env b n x at) (Map.lookup k properties)
      afterPatterns <- foldM (\acc n -> convert env b n acc at) afterDeclared matching
      final <-
        if Map.member k properties || not (null matching)
          then pure afterPatterns
          else maybe (pure afterPatterns) (\n -> convert env b n afterPatterns at) additional
      pure (key, final)
    pure (Object (KeyMap.fromList members))
  _ -> pure value

-- 字面量（const、枚举值）：另一种类型的值恰好能转换成它时取它。转换了才是 Just。
convertLiteral :: Value -> Value -> Maybe Value
convertLiteral literal value
  | strictEquals literal value = Nothing
  | otherwise =
      let result = case literal of
            String _ -> String <$> tryString value
            Number _ -> Number <$> tryNumber value
            Bool _ -> Bool <$> tryBoolean value
            _ -> Nothing
       in case result of
            Just converted | strictEquals converted literal -> Just converted
            _ -> Nothing

-- JavaScript 的 ===：原始值按值比较，对象与数组从不相等（JSON 里两个不同位置的对象不是同一个）。
strictEquals :: Value -> Value -> Bool
strictEquals a b = case (a, b) of
  (Object _, _) -> False
  (Array _, _) -> False
  _ -> a == b

finite :: Scientific -> Bool
finite n = not (isInfinite (Sci.toRealFloat n :: Double))

fromDouble :: Double -> Scientific
fromDouble = Sci.fromFloatDigits

-- Math.trunc。
truncateNumber :: Scientific -> Scientific
truncateNumber n
  | Sci.isInteger n = n
  | otherwise = fromInteger (truncate n)

tryString :: Value -> Maybe Text
tryString value = case value of
  Bool True -> Just "true"
  Bool False -> Just "false"
  Number n | finite n -> Just (jsNumberText n)
  Null -> Just "null"
  String t -> Just t
  _ -> Nothing

safeInteger :: Integer -> Bool
safeInteger i = abs i <= 9007199254740991

tryNumber :: Value -> Maybe Scientific
tryNumber value = case value of
  Bool b -> Just (if b then 1 else 0)
  Number n | finite n -> Just n
  Null -> Just 0
  String t -> case jsStringToNumber t of
    Just d | not (isInfinite d) -> Just (fromDouble d)
    _
      | T.toLower t == "false" -> Just 0
      | T.toLower t == "true" -> Just 1
      | otherwise -> case bigIntOfString t of
          Just i | safeInteger i -> Just (fromInteger i)
          _ -> Nothing
  _ -> Nothing

-- TypeBox 的 TryBigInt 对字符串：『12n』、『12.5』（截断）或『12』。
bigIntOfString :: Text -> Maybe Integer
bigIntOfString t
  | Just body <- T.stripSuffix "n" t, integerText body = Just (read (T.unpack (T.dropWhile (== '+') body)))
  | (whole, fraction) <- T.breakOn "." t
  , not (T.null fraction)
  , integerText whole
  , T.length fraction > 1
  , T.all (`elem` ['0' .. '9']) (T.drop 1 fraction) =
      Just (read (T.unpack whole))
  | integerText t = Just (read (T.unpack t))
  | otherwise = Nothing
  where
    integerText s =
      let digits = fromMaybe s (T.stripPrefix "-" s)
       in not (T.null digits)
            && T.all (`elem` ['0' .. '9']) digits
            && (digits == "0" || T.head digits /= '0')

tryBoolean :: Value -> Maybe Bool
tryBoolean value = case value of
  Bool b -> Just b
  Number n
    | n == 0 -> Just False
    | n == 1 -> Just True
    | otherwise -> Nothing
  Null -> Just False
  String t
    | T.toLower t == "false" || t == "0" -> Just False
    | T.toLower t == "true" || t == "1" -> Just True
    | otherwise -> Nothing
  _ -> Nothing

tryNull :: Value -> Maybe ()
tryNull value = case value of
  Bool False -> Just ()
  Number n | n == 0 -> Just ()
  Null -> Just ()
  String t
    | T.toLower t `elem` ["undefined", "null"] || t == "" || t == "0" -> Just ()
  _ -> Nothing

-- 第 3 遍：按类型的原始转换

coerceTypes :: Env -> Text -> Node -> Value -> Value
coerceTypes env base node value = case nodeValue node of
  s@(Object _) ->
    let b = baseFor env node base
        afterAllOf = foldl (\next m -> coerceTypes env b m next) value (fromMaybe [] (arrayNodes node "allOf"))
        afterAnyOf = maybe afterAllOf (\ns -> coerceUnion env b ns afterAllOf) (arrayNodes node "anyOf")
        afterOneOf = maybe afterAnyOf (\ns -> coerceUnion env b ns afterAnyOf) (arrayNodes node "oneOf")
        types = typesOf s
        matchesUnionMember = length types > 1 && any (matchesType afterOneOf) types
        primitive
          | not (null types) && not matchesUnionMember = firstCoercion types afterOneOf
          | otherwise = afterOneOf
        withProperties = case primitive of
          Object o | "object" `elem` types -> Object (coerceProperties env b node o)
          other -> other
     in case withProperties of
          Array a | "array" `elem` types -> Array (V.imap (\i item -> maybe item (\n -> if isObjectValue (nodeValue n) then coerceTypes env b n item else item) (itemSchemaAt node i)) a)
          other -> other
  _ -> value
  where
    firstCoercion [] v = v
    firstCoercion (t : ts) v = maybe (firstCoercion ts v) id (coercePrimitive v t)

coerceUnion :: Env -> Text -> [Node] -> Value -> Value
coerceUnion env b branches value
  | any (\n -> passes env b n value) branches = value
  | otherwise = go branches
  where
    go [] = value
    go (n : rest) =
      let coerced = coerceTypes env b n value
       in if passes env b n coerced then coerced else go rest

coerceProperties :: Env -> Text -> Node -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
coerceProperties env b node o =
  let properties = memberNodes node "properties"
      declared = Set.fromList (map fst properties)
      patterns = [(r, n) | (p, n) <- memberNodes node "patternProperties", Just r <- [regexFor env p]]
      additional = case childNode node "additionalProperties" of
        Just n | isObjectValue (nodeValue n) -> Just n
        _ -> Nothing
      declaredStep acc (k, n) = adjustKey (coerceTypes env b n) (Key.fromText k) acc
      memberStep acc key =
        let k = Key.toText key
            matching = [n | (r, n) <- patterns, regexTest r k]
            afterPatterns = foldl (\a n -> adjustKey (coerceTypes env b n) key a) acc matching
         in if Set.member k declared || not (null matching)
              then afterPatterns
              else maybe afterPatterns (\n -> adjustKey (coerceTypes env b n) key afterPatterns) additional
   in foldl memberStep (foldl declaredStep o properties) (KeyMap.keys o)

typesOf :: Value -> [Text]
typesOf s = case field "type" s of
  Just (String t) -> [t]
  Just (Array ts) -> [t | String t <- V.toList ts]
  _ -> []

matchesType :: Value -> Text -> Bool
matchesType value t = case (t, value) of
  ("number", Number n) -> finite n
  ("integer", Number n) -> Sci.isInteger n
  ("boolean", Bool _) -> True
  ("string", String _) -> True
  ("null", Null) -> True
  ("array", Array _) -> True
  ("object", Object _) -> True
  _ -> False

-- 一个原始值朝一个类型的转换；转换了才是 Just。
coercePrimitive :: Value -> Text -> Maybe Value
coercePrimitive value t = case t of
  _ | t == "number" || t == "integer" -> case value of
    Null -> Just (Number 0)
    String s
      | jsTrim s /= ""
      , Just d <- jsStringToNumber s
      , not (isInfinite d)
      , t == "number" || d == fromInteger (truncate d) ->
          Just (Number (fromDouble d))
    Bool b -> Just (Number (if b then 1 else 0))
    _ -> Nothing
  "boolean" -> case value of
    Null -> Just (Bool False)
    String "true" -> Just (Bool True)
    Number 1 -> Just (Bool True)
    String "false" -> Just (Bool False)
    Number 0 -> Just (Bool False)
    _ -> Nothing
  "string" -> case value of
    Null -> Just (String "")
    Number n -> Just (String (jsNumberText n))
    Bool b -> Just (String (if b then "true" else "false"))
    _ -> Nothing
  "null" -> case value of
    String "" -> Just Null
    Number 0 -> Just Null
    Bool False -> Just Null
    _ -> Nothing
  _ -> Nothing
