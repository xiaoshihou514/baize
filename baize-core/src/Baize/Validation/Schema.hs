-- JSON Schema 校验器，对应上游 pi-schema 的 compile()、校验与错误说明（compiler.ts、checks.ts、
-- resolver.ts、explain.ts）。
--
-- 与上游的结构差异：上游把 schema 编译成闭包；这里在编译时只做一遍检查（每个可达的子 schema
-- 都是对象或布尔值、每个 $ref 能解析、每个正则能编译）并预编译正则，校验时直接解释 schema 的 JSON。
-- 上游按对象身份区分 schema 节点；这里按节点在文档里的位置（文档的 URI 与 JSON Pointer）区分。
--
-- 支持的方言是 draft 2020-12（默认）与 draft-07。不支持的部分：
--   * $dynamicRef 当作普通的 $ref 解析，不跟踪动态作用域；
--   * JavaScript 才有的值（bytes、bigint、undefined 类型）在 JSON 里不存在，这些类型从不匹配；
--   * 用自定义元 schema 关掉词汇表。
module Baize.Validation.Schema
  ( -- * 选项
    Draft (..)
  , UnresolvedRefs (..)
  , CompileOptions (..)
  , defaultCompileOptions
    -- * 校验
  , ValidationError (..)
  , Validator
  , compileSchema
  , checkValue
  , validationErrors
  , validateValue
    -- * 供类型转换使用的内部接口
  , Env
  , Loc
  , Node (..)
  , Resolved (..)
  , validatorEnv
  , validatorRoot
  , baseFor
  , passes
  , resolveRef
  , childNode
  , memberNodes
  , arrayNodes
  , itemSchemaAt
  , regexFor
  , field
  , textField
  , isObjectValue
  , pointerAppend
  , State
  , runState
  , getState
  , putState
  , modifyState
  ) where

import Baize.Validation.JsText (jsNumberText, jsonStringify)
import Baize.Validation.Regex (JsRegex, compileJsRegex, regexTest)
import Baize.Validation.Uri (defaultBase, documentOf, percentDecode, resolveUri)
import Control.Monad (foldM, forM)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Either (isLeft)
import Data.List (elemIndex, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Ratio (denominator)
import Data.Scientific (Scientific)
import qualified Data.Scientific as Sci
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

-- 选项

-- | 适用的草案语义。
data Draft = Draft7 | Draft202012
  deriving (Eq, Show)

-- | 一个指向不存在之处的 $ref 怎么处理。
data UnresolvedRefs
  = ThrowUnresolved
  -- ^ 编译失败（上游的默认值 "throw"）。
  | RejectUnresolved
  -- ^ 当作 false 编译：只有那一处的值失败，错误是 "unresolved reference"。
  deriving (Eq, Show)

-- | 编译选项，对应上游的 CompileOptions（coerce 选项不需要：类型转换总是可用）。
data CompileOptions = CompileOptions
  { optDraft :: !Draft
  , optFormats :: !(Maybe (Map Text (Text -> Bool)))
  -- ^ 要检查的格式。Nothing 时 format 只是注解，与 draft 2020-12 的规定一致。
  , optSchemas :: ![(Text, Value)]
  -- ^ 其他文档，按 URI 登记，供跨文档的 $ref 使用。
  , optUnresolvedRefs :: !UnresolvedRefs
  }

-- | draft 2020-12、不检查格式、没有其他文档、未解析的引用让编译失败。
defaultCompileOptions :: CompileOptions
defaultCompileOptions = CompileOptions Draft202012 Nothing [] ThrowUnresolved

-- | 值的一处失败：位置（JSON Pointer，空串表示值本身）、失败的关键字与说明。
data ValidationError = ValidationError
  { errorPath :: !Text
  , errorKeyword :: !Text
  , errorMessage :: !Text
  }
  deriving (Eq, Show)

-- 节点与环境

-- | schema 节点在文档里的位置：文档的键与反向存放的路径段。
data Loc = Loc !Text ![Text]
  deriving (Eq, Ord, Show)

-- | 一个 schema 节点：它的 JSON 与位置。
data Node = Node
  { nodeValue :: !Value
  , nodeLoc :: !Loc
  }

-- | 一次编译的全部信息：文档、按位置的基址、资源与锚点、预编译的正则。
data Env = Env
  { envDraft :: !Draft
  , envFormats :: !(Maybe (Map Text (Text -> Bool)))
  , envDocs :: !(Map Text Value)
  , envBaseOf :: !(Map Loc Text)
  , envResources :: !(Map Text Loc)
  , envAnchors :: !(Map Text Loc)
  , envReject :: !Bool
  , envRegexes :: !(Map Text JsRegex)
  }

-- | 编译好的 schema。
data Validator = Validator
  { validatorEnv :: !Env
  , validatorRoot :: !Node
  }

-- | 一个引用的目标，以及目标所在的基址。
data Resolved = Resolved
  { resolvedNode :: !Node
  , resolvedBase :: !Text
  }

-- JSON 的读取

field :: Text -> Value -> Maybe Value
field k (Object o) = KeyMap.lookup (Key.fromText k) o
field _ _ = Nothing

has :: Text -> Value -> Bool
has k = isJust . field k

textField :: Text -> Value -> Maybe Text
textField k v = case field k v of
  Just (String t) -> Just t
  _ -> Nothing

numberField :: Text -> Value -> Maybe Scientific
numberField k v = case field k v of
  Just (Number n) -> Just n
  _ -> Nothing

arrayField :: Text -> Value -> Maybe [Value]
arrayField k v = case field k v of
  Just (Array a) -> Just (V.toList a)
  _ -> Nothing

isObjectValue :: Value -> Bool
isObjectValue Object {} = True
isObjectValue _ = False

-- | 节点的一个成员。
childNode :: Node -> Text -> Maybe Node
childNode (Node v (Loc doc path)) k = (\x -> Node x (Loc doc (k : path))) <$> field k v

-- | 节点的某个对象成员（如 properties）的各项，按键序。成员不是对象时为空。
memberNodes :: Node -> Text -> [(Text, Node)]
memberNodes node k = case childNode node k of
  Just (Node (Object o) (Loc doc path)) ->
    [(Key.toText key, Node v (Loc doc (Key.toText key : path))) | (key, v) <- KeyMap.toList o]
  _ -> []

-- | 节点的某个数组成员（如 allOf）的各项。成员不是数组时为 Nothing。
arrayNodes :: Node -> Text -> Maybe [Node]
arrayNodes node k = case childNode node k of
  Just (Node (Array a) (Loc doc path)) ->
    Just [Node v (Loc doc (T.pack (show i) : path)) | (i, v) <- zip [0 :: Int ..] (V.toList a)]
  _ -> Nothing

-- | 数组第 i 项的 schema：元组（prefixItems，或 draft-07 的 items 数组）的前缀，其后是 items。
itemSchemaAt :: Node -> Int -> Maybe Node
itemSchemaAt node i = case arrayNodes node "items" of
  Just items -> lookupIndex i items
  Nothing -> case arrayNodes node "prefixItems" of
    Just prefix | i < length prefix -> lookupIndex i prefix
    _ -> childNode node "items"
  where
    lookupIndex n xs = case drop n xs of
      x : _ -> Just x
      [] -> Nothing

-- | JSON Pointer 加上一段，按规则转义『~』与『/』。
pointerAppend :: Text -> Text -> Text
pointerAppend path key = path <> "/" <> T.replace "/" "~1" (T.replace "~" "~0" key)

-- 一个只为记忆化而写的最小状态单子。

newtype State s a = State {runState :: s -> (a, s)}

instance Functor (State s) where
  fmap f (State g) = State \s -> let (a, s') = g s in (f a, s')

instance Applicative (State s) where
  pure a = State (a,)
  State f <*> State g = State \s -> let (h, s1) = f s; (a, s2) = g s1 in (h a, s2)

instance Monad (State s) where
  State g >>= k = State \s -> let (a, s1) = g s in runState (k a) s1

getState :: State s s
getState = State \s -> (s, s)

putState :: s -> State s ()
putState s = State (const ((), s))

modifyState :: (s -> s) -> State s ()
modifyState f = State \s -> ((), f s)

-- 编译

-- | 编译一个 schema。schema 畸形（可达的子 schema 不是对象或布尔值）、正则写错，
-- 或者（在 ThrowUnresolved 时）一个 $ref 指向不存在之处时失败。
compileSchema :: CompileOptions -> Value -> Either Text Validator
compileSchema options schema = do
  let draft = optDraft options
      registered = [(documentOf (resolveUri uri defaultBase), s) | (uri, s) <- optSchemas options]
      rootLoc = Loc defaultBase []
      root = Node schema rootLoc
      -- 先登记其他文档，再索引根 schema：同一个 URI 以根 schema 里的为准。
      indexDoc acc (key, s) =
        indexNode draft key (Node s (Loc key [])) acc {ixResources = Map.insert key (Loc key []) (ixResources acc)}
      ixRegistered = foldl' indexDoc emptyIndex registered
      ix = indexNode draft defaultBase root ixRegistered {ixResources = Map.insert defaultBase rootLoc (ixResources ixRegistered)}
      env0 =
        Env
          { envDraft = draft
          , envFormats = optFormats options
          , envDocs = Map.insert defaultBase schema (Map.fromList registered)
          , envBaseOf = ixBaseOf ix
          , envResources = ixResources ix
          , envAnchors = ixAnchors ix
          , envReject = optUnresolvedRefs options == RejectUnresolved
          , envRegexes = Map.empty
          }
  visited <- visit env0 defaultBase root (Visit Set.empty Map.empty)
  pure (Validator env0 {envRegexes = visitRegexes visited} root)

data Index = Index
  { ixBaseOf :: !(Map Loc Text)
  , ixResources :: !(Map Text Loc)
  , ixAnchors :: !(Map Text Loc)
  }

emptyIndex :: Index
emptyIndex = Index Map.empty Map.empty Map.empty

-- 只走装着子 schema 的关键字：enum、const 或未知关键字里的 $id 不命名任何东西。
indexNode :: Draft -> Text -> Node -> Index -> Index
indexNode draft base node ix = case nodeValue node of
  v@(Object _)
    | not (Map.member loc (ixBaseOf ix)) ->
        let refOnly = draft == Draft7 && isJust (textField "$ref" v)
            (b, ix1) = case textField "$id" v of
              Just i
                | not refOnly ->
                    if draft == Draft7 && "#" `T.isPrefixOf` i
                      then (base, ix {ixAnchors = Map.insert (documentOf base <> i) loc (ixAnchors ix)})
                      else
                        let uri = resolveUri i base
                            doc = documentOf uri
                            withResource = ix {ixResources = Map.insert doc loc (ixResources ix)}
                         in ( doc
                            , if T.length uri > T.length doc + 1
                                then withResource {ixAnchors = Map.insert uri loc (ixAnchors withResource)}
                                else withResource
                            )
              _ -> (base, ix)
            ix2 = ix1 {ixBaseOf = Map.insert loc b (ixBaseOf ix1)}
            anchor k acc = case textField k v of
              Just a -> acc {ixAnchors = Map.insert (b <> "#" <> a) loc (ixAnchors acc)}
              Nothing -> acc
            ix3 = if draft == Draft7 then ix2 else foldr anchor ix2 ["$anchor", "$dynamicAnchor"]
         in if refOnly then ix2 else foldl' (\acc n -> indexNode draft b n acc) ix3 (indexedChildren node)
  _ -> ix
  where
    loc = nodeLoc node

indexedChildren :: Node -> [Node]
indexedChildren node =
  mapMaybe (childNode node) singleKeywords
    ++ concatMap (map snd . memberNodes node) mapKeywords
    ++ concatMap (fromMaybe [] . arrayNodes node) arrayKeywords
  where
    singleKeywords =
      [ "additionalProperties"
      , "propertyNames"
      , "contains"
      , "not"
      , "if"
      , "then"
      , "else"
      , "unevaluatedProperties"
      , "unevaluatedItems"
      , "additionalItems"
      , "contentSchema"
      , "items"
      ]
    mapKeywords = ["properties", "patternProperties", "$defs", "definitions", "dependentSchemas", "dependencies"]
    arrayKeywords = ["allOf", "anyOf", "oneOf", "prefixItems", "items"]

data Visit = Visit
  { visitSeen :: !(Set Loc)
  , visitRegexes :: !(Map Text JsRegex)
  }

-- 从根出发走遍校验会用到的每个子 schema（经过 $ref），报告编译期的错误并预编译正则。
visit :: Env -> Text -> Node -> Visit -> Either Text Visit
visit env base node st = case nodeValue node of
  Bool _ -> Right st
  Object _
    | Set.member (nodeLoc node) (visitSeen st) -> Right st
    | otherwise -> do
        let b = baseFor env node base
            st1 = st {visitSeen = Set.insert (nodeLoc node) (visitSeen st)}
        st2 <- foldM addRegex st1 (patternSources env node)
        kids <- compiledChildren env b node
        foldM (\s (n, nb) -> visit env nb n s) st2 kids
  other -> Left ("A schema must be an object or a boolean, got " <> jsonStringify other)

addRegex :: Visit -> Text -> Either Text Visit
addRegex st source
  | Map.member source (visitRegexes st) = Right st
  | otherwise = case compileJsRegex source of
      Right r -> Right st {visitRegexes = Map.insert source r (visitRegexes st)}
      Left message -> Left ("Invalid regular expression: /" <> source <> "/: " <> message)

patternSources :: Env -> Node -> [Text]
patternSources env node
  | envDraft env == Draft7 && isJust (textField "$ref" v) = []
  | otherwise = maybe [] pure (textField "pattern" v) ++ map fst (memberNodes node "patternProperties")
  where
    v = nodeValue node

-- 校验时会进入的子 schema 与它们的基址。
compiledChildren :: Env -> Text -> Node -> Either Text [(Node, Text)]
compiledChildren env b node
  | draft7, Just r <- textField "$ref" v = refTarget r
  | otherwise = do
      refs <- concat <$> mapM refTarget (mapMaybe (`textField` v) refKeywords)
      pure (map (,b) plainChildren ++ refs)
  where
    v = nodeValue node
    draft7 = envDraft env == Draft7
    refKeywords = if draft7 then ["$ref"] else ["$ref", "$dynamicRef"]
    refTarget r = case resolveRef env r b of
      Right (Resolved n tb) -> Right [(n, tb)]
      Left e -> Left e
    single k = maybe [] pure (childNode node k)
    elems k = fromMaybe [] (arrayNodes node k)
    members k = map snd (memberNodes node k)
    notTrue = filter (\n -> nodeValue n /= Bool True)
    itemChildren = case arrayNodes node "items" of
      Just prefix -> prefix ++ notTrue (single "additionalItems")
      Nothing -> (if draft7 then [] else elems "prefixItems") ++ notTrue (single "items")
    conditional
      | has "if" v && (has "then" v || has "else" v) = single "if" ++ single "then" ++ single "else"
      | otherwise = []
    dependencySchemas = [n | (_, n) <- memberNodes node "dependencies", not (isArray (nodeValue n))]
    plainChildren =
      members "properties"
        ++ members "patternProperties"
        ++ notTrue (single "additionalProperties")
        ++ single "propertyNames"
        ++ dependencySchemas
        ++ (if draft7 then [] else members "dependentSchemas")
        ++ itemChildren
        ++ single "contains"
        ++ elems "allOf"
        ++ elems "anyOf"
        ++ elems "oneOf"
        ++ single "not"
        ++ conditional
        ++ (if draft7 then [] else single "unevaluatedProperties" ++ single "unevaluatedItems")

isArray :: Value -> Bool
isArray Array {} = True
isArray _ = False

-- 引用

-- | 节点的基址：它的 $id 改变父节点的基址，除非 draft-07 让这个 $id 失效。已索引的节点用索引的基址。
baseFor :: Env -> Node -> Text -> Text
baseFor env node base = case Map.lookup (nodeLoc node) (envBaseOf env) of
  Just indexed -> indexed
  Nothing -> case textField "$id" v of
    Nothing -> base
    Just i
      | envDraft env == Draft7 && (isJust (textField "$ref" v) || "#" `T.isPrefixOf` i) -> base
      | otherwise -> documentOf (resolveUri i base)
  where
    v = nodeValue node

-- | 一个引用的目标。指向不存在之处时：RejectUnresolved 下是 false，否则失败。
resolveRef :: Env -> Text -> Text -> Either Text Resolved
resolveRef env ref base = case findRef env ref base of
  Right r -> Right r
  Left e
    | envReject env -> Right (Resolved (Node (Bool False) (Loc ("unresolved:" <> ref) [])) base)
    | otherwise -> Left e

-- 这个引用是否指向不存在之处（只在 RejectUnresolved 下有意义）。
isUnresolved :: Env -> Text -> Text -> Bool
isUnresolved env ref base = envReject env && isLeft (findRef env ref base)

findRef :: Env -> Text -> Text -> Either Text Resolved
findRef env ref base = do
  let uri = resolveUri ref base
      doc = documentOf uri
      rawFragment = if T.length uri > T.length doc then T.drop (T.length doc + 1) uri else ""
  fragment <- maybe (Left ("Unresolved $ref " <> ref <> " (malformed fragment)")) Right (percentDecode rawFragment)
  rootLoc <- maybe (Left ("Unresolved $ref " <> ref <> " (no schema registered for " <> doc <> ")")) Right (Map.lookup doc (envResources env))
  root <- maybe (Left ("Unresolved $ref " <> ref)) Right (nodeAt env rootLoc)
  if
    | T.null fragment -> Right (Resolved root doc)
    | "/" `T.isPrefixOf` fragment -> pointer root doc fragment
    | otherwise -> case Map.lookup (doc <> "#" <> fragment) (envAnchors env) of
        Nothing -> Left ("Unresolved $ref " <> ref <> " (no anchor " <> fragment <> " in " <> doc <> ")")
        Just loc -> case nodeAt env loc of
          Just n -> Right (Resolved n (fromMaybe doc (Map.lookup loc (envBaseOf env))))
          Nothing -> Left ("Unresolved $ref " <> ref)
  where
    pointer root doc fragment = go root doc (drop 1 (T.splitOn "/" fragment))
      where
        go n b [] = Right (Resolved n b)
        go n b (raw : rest) = case step n (T.replace "~0" "~" (T.replace "~1" "/" raw)) of
          Nothing -> Left ("Unresolved $ref #" <> fragment <> " in " <> doc)
          Just n' -> go n' (fromMaybe b (Map.lookup (nodeLoc n') (envBaseOf env))) rest

-- 一个位置上的节点。
nodeAt :: Env -> Loc -> Maybe Node
nodeAt env (Loc doc path) = do
  root <- Map.lookup doc (envDocs env)
  foldM step (Node root (Loc doc [])) (reverse path)

-- 进入对象的成员或数组的一项（JavaScript 的 Object.hasOwn 对数组接受规范的下标）。
step :: Node -> Text -> Maybe Node
step n@(Node v (Loc doc path)) key = case v of
  Object _ -> childNode n key
  Array a
    | Just i <- canonicalIndex key, i < V.length a -> Just (Node (a V.! i) (Loc doc (key : path)))
  _ -> Nothing
  where
    canonicalIndex k
      | k == "0" = Just 0
      | not (T.null k) && T.all isDigit k && T.head k /= '0' && T.length k < 10 = Just (read (T.unpack k))
      | otherwise = Nothing

-- | 正则原文的编译结果。编译时没见过的原文当场编译，编译不了时为 Nothing。
regexFor :: Env -> Text -> Maybe JsRegex
regexFor env source = case Map.lookup source (envRegexes env) of
  Just r -> Just r
  Nothing -> either (const Nothing) Just (compileJsRegex source)

-- 校验

-- | 值是否有效。
checkValue :: Validator -> Value -> Bool
checkValue (Validator env root) = passes env defaultBase root

-- | 值是否通过一个节点。『base』是父节点的基址。
passes :: Env -> Text -> Node -> Value -> Bool
passes env base node v = case nodeValue node of
  Bool accepted -> accepted
  s@(Object _)
    | envDraft env == Draft7, Just r <- textField "$ref" s -> refPasses env b r v
    | envDraft env /= Draft7 && (has "unevaluatedProperties" s || has "unevaluatedItems" s) -> unevaluatedPasses env b node v
    | otherwise -> plainPasses env b node v
  _ -> False
  where
    b = baseFor env node base

refPasses :: Env -> Text -> Text -> Value -> Bool
refPasses env b r v = case resolveRef env r b of
  Right (Resolved n tb) -> passes env tb n v
  Left _ -> False

plainPasses :: Env -> Text -> Node -> Value -> Bool
plainPasses env b node v =
  typePasses s v
    && stringPasses env s v
    && numberPasses s v
    && objectPasses env b node v
    && arrayPasses env b node v
    && inPlacePasses env b node v
  where
    s = nodeValue node

typePasses :: Value -> Value -> Bool
typePasses s v = case field "type" s of
  Nothing -> True
  Just (String t) -> typeMatches t v
  Just (Array ts) -> any (\case String t -> typeMatches t v; _ -> False) (V.toList ts)
  Just _ -> False

typeMatches :: Text -> Value -> Bool
typeMatches t v = case (t, v) of
  ("string", String _) -> True
  ("number", Number _) -> True
  ("integer", Number n) -> Sci.isInteger n
  ("boolean", Bool _) -> True
  ("null", Null) -> True
  ("array", Array _) -> True
  ("object", Object _) -> True
  _ -> False

stringPasses :: Env -> Value -> Value -> Bool
stringPasses env s v = case v of
  String t ->
    let n = fromIntegral (T.length t) :: Scientific
     in maybe True (n >=) (numberField "minLength" s)
          && maybe True (n <=) (numberField "maxLength" s)
          && maybe True (\p -> maybe True (`regexTest` t) (regexFor env p)) (textField "pattern" s)
          && maybe True ($ t) (formatCheck env s)
  _ -> True

formatCheck :: Env -> Value -> Maybe (Text -> Bool)
formatCheck env s = do
  formats <- envFormats env
  name <- textField "format" s
  Map.lookup name formats

numberPasses :: Value -> Value -> Bool
numberPasses s v = case v of
  Number n ->
    maybe True (n >=) (numberField "minimum" s)
      && maybe True (n <=) (numberField "maximum" s)
      && maybe True (n >) (numberField "exclusiveMinimum" s)
      && maybe True (n <) (numberField "exclusiveMaximum" s)
      && maybe True (isMultiple n) (numberField "multipleOf" s)
  _ -> True

-- 是否倍数：按十进制精确计算（浮点里 0.0075 / 0.0001 是 74.99999999999999）。除数为 0 时不是。
isMultiple :: Scientific -> Scientific -> Bool
isMultiple v d
  | d == 0 = False
  | extreme v || extreme d =
      let q = (Sci.toRealFloat v / Sci.toRealFloat d) :: Double
       in not (isInfinite q || isNaN q) && q == fromInteger (truncate q)
  | otherwise = denominator (toRational v / toRational d) == 1
  where
    extreme x = abs (Sci.base10Exponent x) > 1000

requiredKeys :: Value -> [Text]
requiredKeys s = [k | String k <- fromMaybe [] (arrayField "required" s)]

objectPasses :: Env -> Text -> Node -> Value -> Bool
objectPasses env b node v = case v of
  Object o ->
    let present k = KeyMap.member (Key.fromText k) o
        value k = KeyMap.lookup (Key.fromText k) o
        properties = memberNodes node "properties"
        declared = Set.fromList (map fst properties)
        patterns = [(r, n) | (p, n) <- memberNodes node "patternProperties", Just r <- [regexFor env p]]
        additional = case childNode node "additionalProperties" of
          Just n | nodeValue n /= Bool True -> Just n
          _ -> Nothing
        memberOk (k, x) =
          let matching = [n | (r, n) <- patterns, regexTest r k]
           in all (\n -> passes env b n x) matching
                && (Set.member k declared || not (null matching) || maybe True (\n -> passes env b n x) additional)
        count = fromIntegral (KeyMap.size o) :: Scientific
        dependencyOk (k, n)
          | not (present k) = True
          | Array list <- nodeValue n = all (\case String r -> present r; _ -> True) (V.toList list)
          | otherwise = passes env b n v
        dependentRequiredOk (k, n) = case nodeValue n of
          Array list | present k -> all (\case String r -> present r; _ -> True) (V.toList list)
          _ -> True
        dependentSchemaOk (k, n) = not (present k) || passes env b n v
        draft7 = envDraft env == Draft7
     in all present (requiredKeys s)
          && all (\(k, n) -> maybe True (passes env b n) (value k)) properties
          && all memberOk [(Key.toText k, x) | (k, x) <- KeyMap.toList o]
          && maybe True (\n -> all (\k -> passes env b n (String (Key.toText k))) (KeyMap.keys o)) (childNode node "propertyNames")
          && maybe True (count >=) (numberField "minProperties" s)
          && maybe True (count <=) (numberField "maxProperties" s)
          && all dependencyOk (memberNodes node "dependencies")
          && (draft7 || all dependentRequiredOk (memberNodes node "dependentRequired"))
          && (draft7 || all dependentSchemaOk (memberNodes node "dependentSchemas"))
  _ -> True
  where
    s = nodeValue node

-- 元组前缀与其后各项的 schema（前缀，其余）。
arrayParts :: Env -> Node -> ([Node], Maybe Node)
arrayParts env node = case arrayNodes node "items" of
  Just prefix -> (prefix, childNode node "additionalItems")
  Nothing ->
    let prefix = if envDraft env == Draft7 then [] else fromMaybe [] (arrayNodes node "prefixItems")
     in (prefix, childNode node "items")

arrayPasses :: Env -> Text -> Node -> Value -> Bool
arrayPasses env b node v = case v of
  Array a ->
    let items = V.toList a
        (prefix, rest) = arrayParts env node
        len = fromIntegral (V.length a) :: Scientific
        itemOk (i, x) = case drop i prefix of
          n : _ -> passes env b n x
          [] -> maybe True (\n -> passes env b n x) rest
        (minContains, maxContains) = containsBounds env s
        containsOk = case childNode node "contains" of
          Nothing -> True
          Just n ->
            let matching = fromIntegral (length (filter (passes env b n) items)) :: Scientific
             in matching >= minContains && maybe True (matching <=) maxContains
     in all itemOk (zip [0 ..] items)
          && maybe True (len >=) (numberField "minItems" s)
          && maybe True (len <=) (numberField "maxItems" s)
          && containsOk
          && (field "uniqueItems" s /= Just (Bool True) || unique items)
  _ -> True
  where
    s = nodeValue node

containsBounds :: Env -> Value -> (Scientific, Maybe Scientific)
containsBounds env s
  | envDraft env == Draft7 = (1, Nothing)
  | otherwise = (fromMaybe 1 (numberField "minContains" s), numberField "maxContains" s)

unique :: [Value] -> Bool
unique xs = length (nub xs) == length xs

inPlacePasses :: Env -> Text -> Node -> Value -> Bool
inPlacePasses env b node v =
  maybe True (elem v) (arrayField "enum" s)
    && maybe True (== v) (field "const" s)
    && maybe True (all (\n -> passes env b n v)) (arrayNodes node "allOf")
    && maybe True (any (\n -> passes env b n v)) (arrayNodes node "anyOf")
    && maybe True (\ns -> length (filter (\n -> passes env b n v) ns) == 1) (arrayNodes node "oneOf")
    && maybe True (\n -> not (passes env b n v)) (childNode node "not")
    && conditionalOk
    && maybe True (\r -> refPasses env b r v) (textField "$ref" s)
    && (envDraft env == Draft7 || maybe True (\r -> refPasses env b r v) (textField "$dynamicRef" s))
  where
    s = nodeValue node
    conditionalOk = case childNode node "if" of
      Just cond
        | has "then" s || has "else" s ->
            let branch = if passes env b cond v then childNode node "then" else childNode node "else"
             in maybe True (\n -> passes env b n v) branch
      _ -> True

-- unevaluatedProperties 与 unevaluatedItems（只在 draft 2020-12 里）

-- 一次求值标注过的属性与数组项。
data Annotations = Annotations
  { annAllProps :: !Bool
  , annProps :: !(Set Text)
  , annAllItems :: !Bool
  , annItems :: !Int
  -- ^ 从下标 0 起连续标注过的项数。
  , annIndexes :: !(Set Int)
  }

instance Semigroup Annotations where
  Annotations a1 p1 b1 n1 i1 <> Annotations a2 p2 b2 n2 i2 =
    Annotations (a1 || a2) (Set.union p1 p2) (b1 || b2) (max n1 n2) (Set.union i1 i2)

instance Monoid Annotations where
  mempty = Annotations False Set.empty False 0 Set.empty

unevaluatedPasses :: Env -> Text -> Node -> Value -> Bool
unevaluatedPasses env b node v =
  plainPasses env b node v && unevaluatedOk
  where
    ann = collectAnnotations False env b node v
    unevaluatedOk = case v of
      Object o -> case childNode node "unevaluatedProperties" of
        Just n
          | not (annAllProps ann) ->
              all
                (\(k, x) -> Set.member (Key.toText k) (annProps ann) || passes env b n x)
                (KeyMap.toList o)
        _ -> True
      Array a -> case childNode node "unevaluatedItems" of
        Just n
          | not (annAllItems ann) ->
              all
                (\(i, x) -> i < annItems ann || Set.member i (annIndexes ann) || passes env b n x)
                (zip [0 ..] (V.toList a))
        _ -> True
      _ -> True

-- 节点（假定有效）对值标注的属性与项。『includeOwn』为 False 时不计节点自己的 unevaluated 关键字。
collectAnnotations :: Bool -> Env -> Text -> Node -> Value -> Annotations
collectAnnotations includeOwn env base node v = case nodeValue node of
  s@(Object _) -> own s <> inPlace s
  _ -> mempty
  where
    b = baseFor env node base
    child n = if passes env b n v then collectAnnotations True env b n v else mempty
    own s = case v of
      Object o ->
        let keys = map Key.toText (KeyMap.keys o)
            declared = Set.fromList [k | (k, _) <- memberNodes node "properties", k `elem` keys]
            patterns = [r | (p, _) <- memberNodes node "patternProperties", Just r <- [regexFor env p]]
            matched = Set.fromList [k | k <- keys, any (`regexTest` k) patterns]
            allProps = has "additionalProperties" s || (includeOwn && has "unevaluatedProperties" s)
         in mempty {annAllProps = allProps, annProps = Set.union declared matched}
      Array a ->
        let (prefix, rest) = arrayParts env node
            len = V.length a
            containsIndexes = case childNode node "contains" of
              Just n -> Set.fromList [i | (i, x) <- zip [0 ..] (V.toList a), passes env b n x]
              Nothing -> Set.empty
            allItems = isJust rest || (includeOwn && has "unevaluatedItems" s)
         in mempty {annAllItems = allItems, annItems = min len (length prefix), annIndexes = containsIndexes}
      _ -> mempty
    inPlace s =
      mconcat (map child (fromMaybe [] (arrayNodes node "allOf")))
        <> mconcat (map child (fromMaybe [] (arrayNodes node "anyOf")))
        <> mconcat (map child (fromMaybe [] (arrayNodes node "oneOf")))
        <> conditional
        <> mconcat (map refAnnotations (mapMaybe (`textField` s) ["$ref", "$dynamicRef"]))
        <> mconcat [child n | (k, n) <- memberNodes node "dependentSchemas", has k v]
      where
        conditional = case childNode node "if" of
          Just cond
            | passes env b cond v -> collectAnnotations True env b cond v <> maybe mempty child (childNode node "then")
            | otherwise -> maybe mempty child (childNode node "else")
          Nothing -> mempty
    refAnnotations r = case resolveRef env r b of
      Right (Resolved n tb) | passes env tb n v -> collectAnnotations True env tb n v
      _ -> mempty

-- 错误说明

-- | 值为什么无效：每个失败的关键字一条，有效时为空。
validationErrors :: Validator -> Value -> [ValidationError]
validationErrors validator@(Validator env root) v
  | checkValue validator v = []
  | otherwise =
      let (errs, _) = runState (walk env defaultBase root v "") Map.empty
       in if null errs then [ValidationError "" "schema" "invalid"] else errs

-- | 有效时是值本身，否则是它的错误。不做类型转换。
validateValue :: Validator -> Value -> Either [ValidationError] Value
validateValue validator v
  | checkValue validator v = Right v
  | otherwise = Left (validationErrors validator v)

-- $ref 目标的错误按（目标位置，值的路径）记住：一个递归的联合会对每个分支说明同一批子值，
-- 不记住就随深度指数增长。同一次调用里，路径确定了值。
type ExplainMemo = Map (Loc, Text) [ValidationError]

walk :: Env -> Text -> Node -> Value -> Text -> State ExplainMemo [ValidationError]
walk env base node v path = case nodeValue node of
  Bool True -> pure []
  Bool False -> pure [ValidationError path "false" "no value is allowed here"]
  s@(Object _)
    | passes env b node v -> pure []
    | envDraft env == Draft7, Just r <- textField "$ref" s -> walkRef env b r v path
    | Just typeError <- typeFailure s v -> pure [typeError]
    | otherwise -> do
        let local = enumErrors s ++ constErrors s ++ stringErrors env s v path ++ numberErrors s v path
        objectErrs <- case v of
          Object o -> walkObject env b node o path
          _ -> pure []
        arrayErrs <- case v of
          Array a -> walkArray env b node (V.toList a) path
          _ -> pure []
        allOfErrs <- concat <$> mapM (\n -> walk env b n v path) (fromMaybe [] (arrayNodes node "allOf"))
        anyOfErrs <- maybe (pure []) (\ns -> walkUnion env b ns v path False) (arrayNodes node "anyOf")
        oneOfErrs <- maybe (pure []) (\ns -> walkUnion env b ns v path True) (arrayNodes node "oneOf")
        let notErrs = case childNode node "not" of
              Just n | passes env b n v -> [ValidationError path "not" "must not match the schema in not"]
              _ -> []
        ifErrs <- case childNode node "if" of
          Just cond ->
            let branch = if passes env b cond v then childNode node "then" else childNode node "else"
             in maybe (pure []) (\n -> walk env b n v path) branch
          Nothing -> pure []
        refErrs <- maybe (pure []) (\r -> walkRef env b r v path) (textField "$ref" s)
        let soFar = local ++ objectErrs ++ arrayErrs ++ allOfErrs ++ anyOfErrs ++ oneOfErrs ++ notErrs ++ ifErrs ++ refErrs
            unevaluated =
              if null soFar && envDraft env /= Draft7 && (has "unevaluatedProperties" s || has "unevaluatedItems" s)
                then walkUnevaluated env b node v path
                else pure []
        unevaluatedErrs <- unevaluated
        let dynamic =
              [ ValidationError path "$dynamicRef" "does not match the dynamically referenced schema"
              | null soFar && null unevaluatedErrs && envDraft env /= Draft7 && has "$dynamicRef" s
              ]
        pure (soFar ++ unevaluatedErrs ++ dynamic)
  _ -> pure []
  where
    b = baseFor env node base
    enumErrors s = case arrayField "enum" s of
      Just values | v `notElem` values -> [ValidationError path "enum" ("expected one of " <> listValues values)]
      _ -> []
    constErrors s = case field "const" s of
      Just c | c /= v -> [ValidationError path "const" ("expected " <> jsonStringify c)]
      _ -> []
    typeFailure s value = case field "type" s of
      Nothing -> Nothing
      Just t ->
        let types = case t of
              Array ts -> V.toList ts
              other -> [other]
            matches = any (\case String name -> typeMatches name value; _ -> False) types
         in if matches
              then Nothing
              else Just (ValidationError path "type" ("expected " <> T.intercalate " or " (map joinElement types) <> ", got " <> typeName value))

-- Array.prototype.join 对一项的写法：null 写成空串。
joinElement :: Value -> Text
joinElement value = case value of
  String t -> t
  Number n -> jsNumberText n
  Bool True -> "true"
  Bool False -> "false"
  Null -> ""
  Array a -> T.intercalate "," (map joinElement (V.toList a))
  Object _ -> "[object Object]"

typeName :: Value -> Text
typeName value = case value of
  Null -> "null"
  Array _ -> "array"
  Number n -> if Sci.isInteger n then "integer" else "number"
  String _ -> "string"
  Bool _ -> "boolean"
  Object _ -> "object"

-- 枚举的错误列出允许的值；很长的列表（数千个值）截断，让消息保持可读。
listValues :: [Value] -> Text
listValues values
  | length values <= 20 = jsonStringify (Array (V.fromList values))
  | otherwise =
      let listed = jsonStringify (Array (V.fromList (take 20 values)))
       in T.dropEnd 1 listed <> ", ... and " <> T.pack (show (length values - 20)) <> " more]"

walkRef :: Env -> Text -> Text -> Value -> Text -> State ExplainMemo [ValidationError]
walkRef env base ref v path
  | isUnresolved env ref base = pure [ValidationError path "$ref" ("unresolved reference " <> ref)]
  | otherwise = case resolveRef env ref base of
      Left _ -> pure [ValidationError path "$ref" ("unresolved reference " <> ref)]
      Right (Resolved target tb)
        | not (isObjectValue (nodeValue target)) || not (isContainer v) -> walk env tb target v path
        | otherwise -> do
            memo <- getState
            let key = (nodeLoc target, path)
            case Map.lookup key memo of
              Just known -> pure known
              Nothing -> do
                errs <- walk env tb target v path
                modifyState (Map.insert key errs)
                pure errs
  where
    isContainer x = case x of
      Object _ -> True
      Array _ -> True
      _ -> False

stringErrors :: Env -> Value -> Value -> Text -> [ValidationError]
stringErrors env s v path = case v of
  String t ->
    let n = fromIntegral (T.length t) :: Scientific
     in [ValidationError path "minLength" ("expected at least " <> jsNumberText m <> " characters") | Just m <- [numberField "minLength" s], n < m]
          ++ [ValidationError path "maxLength" ("expected at most " <> jsNumberText m <> " characters") | Just m <- [numberField "maxLength" s], n > m]
          ++ [ ValidationError path "pattern" ("expected to match " <> p)
             | Just p <- [textField "pattern" s]
             , Just r <- [regexFor env p]
             , not (regexTest r t)
             ]
          ++ [ ValidationError path "format" ("expected format " <> name)
             | Just check <- [formatCheck env s]
             , Just name <- [textField "format" s]
             , not (check t)
             ]
  _ -> []

numberErrors :: Value -> Value -> Text -> [ValidationError]
numberErrors s v path = case v of
  Number n ->
    [ValidationError path "minimum" ("expected >= " <> jsNumberText m) | Just m <- [numberField "minimum" s], n < m]
      ++ [ValidationError path "maximum" ("expected <= " <> jsNumberText m) | Just m <- [numberField "maximum" s], n > m]
      ++ [ValidationError path "exclusiveMinimum" ("expected > " <> jsNumberText m) | Just m <- [numberField "exclusiveMinimum" s], n <= m]
      ++ [ValidationError path "exclusiveMaximum" ("expected < " <> jsNumberText m) | Just m <- [numberField "exclusiveMaximum" s], n >= m]
      ++ [ValidationError path "multipleOf" ("expected a multiple of " <> jsNumberText m) | Just m <- [numberField "multipleOf" s], not (isMultiple n m)]
  _ -> []

walkObject :: Env -> Text -> Node -> KeyMap.KeyMap Value -> Text -> State ExplainMemo [ValidationError]
walkObject env b node o path = do
  let s = nodeValue node
      present k = KeyMap.member (Key.fromText k) o
      value k = KeyMap.lookup (Key.fromText k) o
      properties = memberNodes node "properties"
      declared = Set.fromList (map fst properties)
      requiredErrs = [ValidationError (pointerAppend path k) "required" "missing" | k <- requiredKeys s, not (present k)]
  propertyErrs <- concat <$> forM properties \(k, n) -> maybe (pure []) (\x -> walk env b n x (pointerAppend path k)) (value k)
  memberErrs <- concat <$> forM (KeyMap.toList o) \(key, x) -> do
    let k = Key.toText key
        at = pointerAppend path k
        matching = [n | (p, n) <- memberNodes node "patternProperties", Just r <- [regexFor env p], regexTest r k]
        matched = Set.member k declared || not (null matching)
    patternErrs <- concat <$> mapM (\n -> walk env b n x at) matching
    additionalErrs <- case childNode node "additionalProperties" of
      Just n
        | not matched -> case nodeValue n of
            Bool False -> pure [ValidationError at "additionalProperties" "unknown field"]
            _ -> walk env b n x at
      _ -> pure []
    let nameErrs = case childNode node "propertyNames" of
          Just n | not (passes env b n (String k)) -> [ValidationError at "propertyNames" "invalid property name"]
          _ -> []
    pure (patternErrs ++ additionalErrs ++ nameErrs)
  let count = fromIntegral (KeyMap.size o) :: Scientific
      countErrs =
        [ValidationError path "minProperties" ("expected at least " <> jsNumberText m <> " properties") | Just m <- [numberField "minProperties" s], count < m]
          ++ [ValidationError path "maxProperties" ("expected at most " <> jsNumberText m <> " properties") | Just m <- [numberField "maxProperties" s], count > m]
      -- dependentRequired 与 dependencies 合并，同名时以 dependencies 为准。
      dependencies =
        Map.toList
          ( Map.union
              (Map.fromList (memberNodes node "dependencies"))
              (if envDraft env == Draft7 then Map.empty else Map.fromList (memberNodes node "dependentRequired"))
          )
  dependencyErrs <- concat <$> forM dependencies \(k, n) ->
    if not (present k)
      then pure []
      else case nodeValue n of
        Array list ->
          pure
            [ ValidationError (pointerAppend path r) "dependentRequired" ("required when " <> k <> " is present")
            | String r <- V.toList list
            , not (present r)
            ]
        _ -> walk env b n (Object o) path
  dependentSchemaErrs <-
    if envDraft env == Draft7
      then pure []
      else concat <$> forM (memberNodes node "dependentSchemas") \(k, n) ->
        if present k then walk env b n (Object o) path else pure []
  pure (requiredErrs ++ propertyErrs ++ memberErrs ++ countErrs ++ dependencyErrs ++ dependentSchemaErrs)

walkArray :: Env -> Text -> Node -> [Value] -> Text -> State ExplainMemo [ValidationError]
walkArray env b node items path = do
  let s = nodeValue node
      (prefix, rest) = arrayParts env node
      len = fromIntegral (length items) :: Scientific
  itemErrs <- concat <$> forM (zip [0 :: Int ..] items) \(i, x) ->
    case drop i prefix of
      n : _ -> walk env b n x (path <> "/" <> T.pack (show i))
      [] -> maybe (pure []) (\n -> walk env b n x (path <> "/" <> T.pack (show i))) rest
  let lengthErrs =
        [ValidationError path "minItems" ("expected at least " <> jsNumberText m <> " items") | Just m <- [numberField "minItems" s], len < m]
          ++ [ValidationError path "maxItems" ("expected at most " <> jsNumberText m <> " items") | Just m <- [numberField "maxItems" s], len > m]
      uniqueErrs = [ValidationError path "uniqueItems" "expected unique items" | field "uniqueItems" s == Just (Bool True), not (unique items)]
      (minContains, maxContains) = containsBounds env s
      containsErrs = case childNode node "contains" of
        Just n ->
          let matching = fromIntegral (length (filter (passes env b n) items)) :: Scientific
           in [ ValidationError path "contains" (containsMessage minContains maxContains)
              | matching < minContains || maybe False (matching >) maxContains
              ]
        Nothing -> []
  pure (itemErrs ++ lengthErrs ++ uniqueErrs ++ containsErrs)

containsMessage :: Scientific -> Maybe Scientific -> Text
containsMessage lo hi = case hi of
  Nothing -> "expected at least " <> jsNumberText lo <> " matching " <> plural lo
  Just h
    | lo == 0 -> "expected at most " <> jsNumberText h <> " matching " <> plural h
    | otherwise -> "expected between " <> jsNumberText lo <> " and " <> jsNumberText h <> " matching items"
  where
    plural n = if n == 1 then "item" else "items"

walkUnion :: Env -> Text -> [Node] -> Value -> Text -> Bool -> State ExplainMemo [ValidationError]
walkUnion env b branches v path exactlyOne
  | matches == 1 || (not exactlyOne && matches > 0) = pure []
  | matches > 1 = pure [ValidationError path keyword "matches more than one alternative"]
  | Just (key, values) <- tagOf env b branches, Object o <- v =
      case KeyMap.lookup (Key.fromText key) o >>= (`elemIndex` values) of
        Nothing -> pure [ValidationError (pointerAppend path key) keyword ("expected one of " <> listValues values)]
        Just i -> walk env b (branches !! i) v path
  | otherwise = do
      -- 对象归咎于声明了它最多属性的分支（最可能是它要匹配的那个），其次是第一条错误最深的分支。
      candidates <- forM branches \n -> do
        errs <- walk env b n v path
        pure (errs, declaredKeys n)
      let pick best (errs, declared) = case errs of
            [] -> best
            first : _ -> case best of
              Nothing -> Just (errs, declared)
              Just (bestErrs@(bestFirst : _), bestDeclared)
                | declared > bestDeclared || (declared == bestDeclared && T.length (errorPath first) > T.length (errorPath bestFirst)) ->
                    Just (errs, declared)
                | otherwise -> Just (bestErrs, bestDeclared)
              Just ([], _) -> Just (errs, declared)
      pure case foldl pick Nothing candidates of
        Just (errs, _) -> errs
        Nothing -> [ValidationError path keyword "matches no alternative"]
  where
    matches = length (filter (\n -> passes env b n v) branches)
    keyword = if exactlyOne then "oneOf" else "anyOf"
    declaredKeys n = case v of
      Object o ->
        let target = throughRef env b n
            declared = Set.fromList (map fst (memberNodes target "properties"))
         in length (filter (\k -> Set.member (Key.toText k) declared) (KeyMap.keys o))
      _ -> 0 :: Int

-- 分支若有 $ref，取它的目标；解析不了时取 false。
throughRef :: Env -> Text -> Node -> Node
throughRef env b n = case textField "$ref" (nodeValue n) of
  Just r -> case resolveRef env r (baseFor env n b) of
    Right (Resolved target _) -> target
    Left _ -> Node (Bool False) (nodeLoc n)
  Nothing -> n

-- 带标签的联合：每个分支的同一个属性都有一个不同的原始常量。
tagOf :: Env -> Text -> [Node] -> Maybe (Text, [Value])
tagOf env b branches = case map (throughRef env b) branches of
  first : _ | Just (Object _) <- field "properties" (nodeValue first) -> pick (map fst (memberNodes first "properties"))
    where
      resolved = map (throughRef env b) branches
      pick [] = Nothing
      pick (key : keys) =
        let values = map (tagValue key) resolved
         in if all isPrimitive values && length (nub values) == length values
              then Just (key, mapMaybe id values)
              else pick keys
      tagValue key n = field "properties" (nodeValue n) >>= field key >>= \tag -> case tag of
        Object _ -> field "const" tag
        _ -> Nothing
      isPrimitive m = case m of
        Just (Object _) -> False
        Just (Array _) -> False
        Just _ -> True
        Nothing -> False
  _ -> Nothing

walkUnevaluated :: Env -> Text -> Node -> Value -> Text -> State ExplainMemo [ValidationError]
walkUnevaluated env b node v path = do
  let ann = collectAnnotations False env b node v
  propErrs <- case (v, childNode node "unevaluatedProperties") of
    (Object o, Just n) | not (annAllProps ann) ->
      concat <$> forM (KeyMap.toList o) \(key, x) -> do
        let k = Key.toText key
            at = pointerAppend path k
        if Set.member k (annProps ann)
          then pure []
          else case nodeValue n of
            Bool False -> pure [ValidationError at "unevaluatedProperties" "unknown field"]
            _ -> walk env b n x at
    _ -> pure []
  itemErrs <- case (v, childNode node "unevaluatedItems") of
    (Array a, Just n) | not (annAllItems ann) ->
      concat <$> forM (drop (annItems ann) (zip [0 :: Int ..] (V.toList a))) \(i, x) -> do
        let at = path <> "/" <> T.pack (show i)
        if Set.member i (annIndexes ann)
          then pure []
          else case nodeValue n of
            Bool False -> pure [ValidationError at "unevaluatedItems" "unexpected item"]
            _ -> walk env b n x at
    _ -> pure []
  pure (propErrs ++ itemErrs)
