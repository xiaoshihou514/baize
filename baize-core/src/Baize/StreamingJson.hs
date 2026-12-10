-- 增量、宽容的 JSON 解析，对应上游 utils/streaming-json.ts。
--
-- 它读取分段到达的 JSON 文本（例如流式传来的工具调用参数），『jsonSnapshot』返回到目前为止
-- 读到的值。不完整文本的规则与上游一致：
--
--   * 未结束的字符串显示已读到的字符；未结束的转义在完整之前不显示；
--   * 未结束的容器显示已读到的成员与元素；
--   * 键或值尚未开始的成员被省略；
--   * 未结束的字面量在它是 true、false、null 的前缀时显示其值；未结束的数字在已读到的数字
--     构成合法数字时显示其值（没有数字的指数被忽略）。
--
-- 畸形文本被宽容地读取：字符串里的原始控制字符被保留，无效的转义保持为字面文本，
-- 缺逗号与冒号被容忍，无效位置的值与未知单词被丢弃，根值之后的文本被忽略。解析器从不抛异常。
--
-- 与上游的一处结构差别：上游的解析器原地修改容器，所以每次快照都要复制仍然开放的那条路径，
-- 为此设计了一套"复制额度"。这里的容器是不可变的持久结构，快照就是当前工作值的惰性视图，
-- 不需要复制，也就不需要那套额度，也不需要报告增量变更。
module Baize.StreamingJson
  ( StreamingJsonParser
  , emptyStreamingJsonParser
  , appendJson
  , jsonSnapshot
  , ToolCallArgumentsStream
  , newToolCallArguments
  , appendArguments
  , replaceArguments
  , finishArguments
  , argumentsText
  , isJsonNumber
  ) where

import Baize.Json (JsonObject, JsonValue, ToolArguments (..), parseToolCallArguments)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (chr, isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V

-- 值在父容器里的位置；无效位置的值没有位置，它被读取但被丢弃。
data Slot
  = SlotRoot
  -- ^ 根值。
  | SlotMember !Text
  -- ^ 对象的一个成员。
  | SlotElement !Int
  -- ^ 数组的一个元素。
  deriving (Eq, Show)

-- 正在构建的容器。
data Container = ObjectContainer !JsonObject | ArrayContainer !(Seq JsonValue)

-- 开放容器的对象成员的阶段。
data Phase = PhaseKey | PhaseColon | PhaseValue | PhaseComma
  deriving (Eq, Show)

-- 一个开放的对象或数组。容器在关闭之前只存在于这里；快照看到的是它的视图。
data Frame = Frame
  { frSlot :: Maybe Slot
  -- ^ 这个容器在其父容器里的位置；无效位置时为 Nothing。
  , frContainer :: !Container
  , frKey :: Maybe Text
  -- ^ 对象：最后读到的键，下一个成员的值放在它名下。
  , frPhase :: !Phase
  }

-- 一个未结束的字符串。
data OpenString = OpenString
  { osIsKey :: !Bool
  -- ^ 是对象的键（True）还是值（False）。
  , osSlot :: Maybe Slot
  -- ^ 值字符串的位置。
  , osChunks :: [Text]
  -- ^ 已读到的字符，反序。
  , osEscape :: !Text
  -- ^ 读到的转义：空串表示没有，否则是一个反斜杠加至多五个字符。
  , osHighSurrogate :: Maybe Int
  -- ^ 已解码、还在等低半部分的高代理项。Text 不能存孤立的代理项，所以它在配对之前不显示；
  -- 等不到低半部分时显示为 U+FFFD，与 aeson 对完整文本的处理一致。
  }

openStringText :: OpenString -> Text
openStringText open = T.concat (reverse (osChunks open))

-- 增量 JSON 解析器。
data StreamingJsonParser = StreamingJsonParser
  { sjRoot :: Maybe JsonValue
  -- ^ 已经结束的根值。
  , sjDone :: !Bool
  -- ^ 根值已结束，之后的文本被忽略。
  , sjStack :: [Frame]
  -- ^ 开放的容器，最内层在前。
  , sjString :: Maybe OpenString
  , sjScalar :: !Text
  -- ^ 未结束的数字或字面量；空串表示没有。
  , sjScalarSlot :: Maybe Slot
  , sjDirty :: !Bool
  -- ^ 自上次快照以来值变过。
  }

-- | 还没有读到任何文本的解析器。
emptyStreamingJsonParser :: StreamingJsonParser
emptyStreamingJsonParser =
  StreamingJsonParser
    { sjRoot = Nothing
    , sjDone = False
    , sjStack = []
    , sjString = Nothing
    , sjScalar = ""
    , sjScalarSlot = Nothing
    , sjDirty = False
    }

-- | 读入下一段文本。耗时与文本长度成线性。
appendJson :: Text -> StreamingJsonParser -> StreamingJsonParser
appendJson text parser = T.foldl' step parser text
  where
    step p c
      | sjDone p = p
      | Just _ <- sjString p = stringChar c p
      | not (T.null (sjScalar p)) = scalarChar c p
      | otherwise = structural c p

-- 简单转义的解码。
simpleEscapes :: [(Char, Text)]
simpleEscapes =
  [ ('"', "\"")
  , ('\\', "\\")
  , ('/', "/")
  , ('b', "\b")
  , ('f', "\f")
  , ('n', "\n")
  , ('r', "\r")
  , ('t', "\t")
  ]

-- 给开放的字符串追加一段已解码的文本。等配对的高代理项先显示为 U+FFFD。
appendString :: Text -> StreamingJsonParser -> StreamingJsonParser
appendString value parser
  | T.null value = parser
  | otherwise = case sjString parser of
      Nothing -> parser
      Just open ->
        let open' = flushHighSurrogate open
         in parser
              { sjString = Just open' {osChunks = value : osChunks open'}
              , sjDirty = sjDirty parser || showsValue open
              }

-- 值字符串的变化会改变快照；键与无效位置的字符串不会。
showsValue :: OpenString -> Bool
showsValue open = not (osIsKey open) && osSlot open /= Nothing

-- 没等到低半部分的高代理项显示为 U+FFFD。
flushHighSurrogate :: OpenString -> OpenString
flushHighSurrogate open = case osHighSurrogate open of
  Nothing -> open
  Just _ -> open {osChunks = T.singleton replacementChar : osChunks open, osHighSurrogate = Nothing}

replacementChar :: Char
replacementChar = '\xFFFD'

-- 一个 \u 转义解码出的 UTF-16 码元：代理项两两配成一个字符。
appendCodeUnit :: Int -> StreamingJsonParser -> StreamingJsonParser
appendCodeUnit code parser = case sjString parser of
  Nothing -> parser
  Just open
    | isHigh code ->
        let open' = flushHighSurrogate open
         in parser {sjString = Just open' {osHighSurrogate = Just code}, sjDirty = sjDirty parser || showsValue open}
    | isLow code, Just high <- osHighSurrogate open ->
        let combined = chr (0x10000 + (high - 0xD800) * 0x400 + (code - 0xDC00))
         in appendString (T.singleton combined) (parser {sjString = Just open {osHighSurrogate = Nothing}})
    | isLow code -> appendString (T.singleton replacementChar) parser
    | otherwise -> appendString (T.singleton (chr code)) parser
  where
    isHigh c = c >= 0xD800 && c <= 0xDBFF
    isLow c = c >= 0xDC00 && c <= 0xDFFF

-- 字符串里的一个普通字符。
plainStringChar :: Char -> StreamingJsonParser -> StreamingJsonParser
plainStringChar c parser = case c of
  '"' -> endString parser
  '\\' -> case sjString parser of
    Just open -> parser {sjString = Just open {osEscape = "\\"}}
    Nothing -> parser
  _ -> appendString (T.singleton c) parser

-- 字符串里的一个字符。
stringChar :: Char -> StreamingJsonParser -> StreamingJsonParser
stringChar c parser = case sjString parser of
  Nothing -> parser
  Just open
    | T.null (osEscape open) -> plainStringChar c parser
    | osEscape open == "\\" -> afterBackslash c open parser
    | isHexDigit c -> hexDigit c open parser
    -- \u 之后没有四个十六进制数字：它保留为文本，这个字符按普通字符读取。
    | otherwise -> plainStringChar c (appendString (osEscape open) (parser {sjString = Just open {osEscape = ""}}))

-- 反斜杠之后的一个字符。
afterBackslash :: Char -> OpenString -> StreamingJsonParser -> StreamingJsonParser
afterBackslash c open parser = case lookup c simpleEscapes of
  Just decoded -> appendString decoded (parser {sjString = Just open {osEscape = ""}})
  Nothing
    | c == 'u' -> parser {sjString = Just open {osEscape = "\\u"}}
    -- 无效的转义：反斜杠保留为文本，这个字符按普通字符读取。
    | otherwise -> plainStringChar c (appendString "\\" (parser {sjString = Just open {osEscape = ""}}))

-- \u 之后的一个十六进制数字；凑满四位时解码成一个字符。
hexDigit :: Char -> OpenString -> StreamingJsonParser -> StreamingJsonParser
hexDigit c open parser =
  let escape' = osEscape open <> T.singleton c
   in if T.length escape' < 6
        then parser {sjString = Just open {osEscape = escape'}}
        else appendCodeUnit (hexValue (T.drop 2 escape')) (parser {sjString = Just open {osEscape = ""}})

hexValue :: Text -> Int
hexValue = T.foldl' (\acc c -> acc * 16 + digitValue c) 0
  where
    digitValue ch
      | isDigit ch = fromEnum ch - fromEnum '0'
      | ch >= 'a' = fromEnum ch - fromEnum 'a' + 10
      | otherwise = fromEnum ch - fromEnum 'A' + 10

-- 字符串结束。
endString :: StreamingJsonParser -> StreamingJsonParser
endString parser = case sjString parser of
  Nothing -> parser
  Just open0 ->
    let open = flushHighSurrogate open0
        text = openStringText open
        cleared = parser {sjString = Nothing}
     in if osIsKey open
          then case sjStack cleared of
            (frame : rest) -> cleared {sjStack = frame {frKey = Just text, frPhase = PhaseColon} : rest}
            [] -> cleared
          else valueEnded (place (osSlot open) (A.String text) cleared)

-- 容器外面的一个结构字符。
structural :: Char -> StreamingJsonParser -> StreamingJsonParser
structural c parser = case c of
  ' ' -> parser
  '\t' -> parser
  '\n' -> parser
  '\r' -> parser
  '"' -> startString parser
  '{' -> openContainer (ObjectContainer KeyMap.empty) parser
  '[' -> openContainer (ArrayContainer Seq.empty) parser
  '}' -> closeContainer parser
  ']' -> closeContainer parser
  ':' -> case sjStack parser of
    (frame@Frame {frPhase = PhaseColon} : rest) -> parser {sjStack = frame {frPhase = PhaseValue} : rest}
    _ -> parser
  ',' -> case sjStack parser of
    (frame@Frame {frContainer = ArrayContainer _} : rest) -> parser {sjStack = frame {frPhase = PhaseValue} : rest}
    (frame : rest) -> parser {sjStack = frame {frPhase = PhaseKey} : rest}
    [] -> parser
  _ ->
    let slot = valueSlot parser
     in parser {sjScalar = T.singleton c, sjScalarSlot = slot, sjDirty = sjDirty parser || slot /= Nothing}

-- 数字或字面量里的一个字符：遇到分隔符就结束这个标量，再按结构字符处理分隔符。
scalarChar :: Char -> StreamingJsonParser -> StreamingJsonParser
scalarChar c parser
  | isDelimiter c = structural c (endScalar parser)
  | otherwise = parser {sjScalar = sjScalar parser <> T.singleton c, sjDirty = sjDirty parser || sjScalarSlot parser /= Nothing}

isDelimiter :: Char -> Bool
isDelimiter c = c `elem` (" \t\n\r,:{}[]\"" :: String)

-- 现在开始的值放在哪里；这个位置不放值时为 Nothing。
valueSlot :: StreamingJsonParser -> Maybe Slot
valueSlot parser = case sjStack parser of
  [] -> if sjRootIsSet then Nothing else Just SlotRoot
  (frame : _) -> case frContainer frame of
    ArrayContainer elements -> Just (SlotElement (Seq.length elements))
    ObjectContainer _ -> case frKey frame of
      -- 缺冒号被容忍：{"a" 1} 读成 {"a": 1}。
      Just key | frPhase frame `elem` [PhaseValue, PhaseColon] -> Just (SlotMember key)
      _ -> Nothing
  where
    sjRootIsSet = sjRoot parser /= Nothing || sjDone parser

-- 字符串开始。对象里处在键的位置上的字符串是键。
startString :: StreamingJsonParser -> StreamingJsonParser
startString parser = parser {sjString = Just open, sjDirty = sjDirty parser || showsValue open}
  where
    isKeyPosition = case sjStack parser of
      (frame@Frame {frContainer = ObjectContainer _} : _)
        | frPhase frame `elem` [PhaseKey, PhaseComma] -> True
      _ -> False
    open =
      if isKeyPosition
        then OpenString {osIsKey = True, osSlot = Nothing, osChunks = [], osEscape = "", osHighSurrogate = Nothing}
        else
          OpenString
            { osIsKey = False
            , osSlot = valueSlot parser
            , osChunks = []
            , osEscape = ""
            , osHighSurrogate = Nothing
            }

-- 容器打开。
openContainer :: Container -> StreamingJsonParser -> StreamingJsonParser
openContainer container parser =
  parser
    { sjStack =
        Frame
          { frSlot = slot
          , frContainer = container
          , frKey = Nothing
          , frPhase = case container of
              ArrayContainer _ -> PhaseValue
              ObjectContainer _ -> PhaseKey
          }
          : sjStack parser
    , sjDirty = sjDirty parser || slot /= Nothing
    }
  where
    slot = valueSlot parser

-- 容器关闭。外面没有开放容器的多余闭合符被忽略。
closeContainer :: StreamingJsonParser -> StreamingJsonParser
closeContainer parser = case sjStack parser of
  [] -> parser
  (frame : rest) ->
    valueEnded (place (frSlot frame) (containerValue (frContainer frame)) parser {sjStack = rest})

containerValue :: Container -> JsonValue
containerValue = \case
  ObjectContainer object -> A.Object object
  ArrayContainer elements -> A.Array (V.fromList (toList elements))

-- 把一个结束的值放进它当前的位置；无效位置的值被丢弃。
place :: Maybe Slot -> JsonValue -> StreamingJsonParser -> StreamingJsonParser
place Nothing _ parser = parser
place (Just SlotRoot) value parser = parser {sjRoot = Just value, sjDirty = True}
place (Just slot) value parser = case sjStack parser of
  [] -> parser
  (frame : rest) ->
    parser
      { sjStack = frame {frContainer = setSlot (frContainer frame) (Just slot) value} : rest
      , sjDirty = True
      }

-- 一个值结束了：容器里的值之后期待逗号；根值结束之后忽略余下的文本。
valueEnded :: StreamingJsonParser -> StreamingJsonParser
valueEnded parser = case sjStack parser of
  [] -> case sjRoot parser of
    Just _ -> parser {sjDone = True}
    Nothing -> parser
  (frame : rest) -> parser {sjStack = frame {frPhase = PhaseComma} : rest}

-- 完整的数字或字面量的值；其他单词被丢弃。
scalarValue :: Text -> Maybe JsonValue
scalarValue token
  | token == "true" = Just (A.Bool True)
  | token == "false" = Just (A.Bool False)
  | token == "null" = Just A.Null
  | isJsonNumber token = numberValue token
  | otherwise = Nothing

numberValue :: Text -> Maybe JsonValue
numberValue token = case A.decodeStrict (TE.encodeUtf8 token) of
  Just number@A.Number {} -> Just number
  _ -> Nothing

-- 数字：-?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)?
isJsonNumber :: Text -> Bool
isJsonNumber input
  | T.null integer = False
  -- 0 之后不能再有整数位。
  | T.isPrefixOf "0" integer && T.length integer > 1 = False
  | otherwise = fractional (T.drop (T.length integer) unsigned)
  where
    unsigned = case T.uncons input of
      Just ('-', rest) -> rest
      _ -> input
    integer = T.takeWhile isDigit unsigned
    -- 小数部分：点之后必须有数字。
    fractional rest = case T.uncons rest of
      Just ('.', more)
        | not (T.null (T.takeWhile isDigit more)) ->
            withExponent (T.drop (T.length (T.takeWhile isDigit more)) more)
      _ -> withExponent rest
    -- 指数部分：e 或 E、可选的正负号、至少一位数字，之后不能再有字符。
    withExponent rest = case T.uncons rest of
      Nothing -> True
      Just (marker, more)
        | marker == 'e' || marker == 'E' ->
            let unsignedExponent = case T.uncons more of
                  Just (sign, evenMore) | sign == '+' || sign == '-' -> evenMore
                  _ -> more
                digits = T.takeWhile isDigit unsignedExponent
             in not (T.null digits) && T.null (T.drop (T.length digits) unsignedExponent)
      _ -> False

-- 未结束的标量显示的值。
pendingScalarValue :: Text -> Maybe JsonValue
pendingScalarValue token
  -- 字面量：读到的字符是它的前缀时显示它的值。
  | Just value <- lookup True [(token `T.isPrefixOf` literal, value) | (literal, value) <- literals] = Just value
  | isJsonNumber token = numberValue token
  -- 没有数字的指数被忽略：显示底数。
  | (candidate, rest) <- T.break (\c -> c == 'e' || c == 'E') token
  , rest `elem` ["e", "E", "e+", "e-", "E+", "E-"]
  , isJsonNumber candidate =
      numberValue candidate
  | otherwise = Nothing
  where
    literals = [("true", A.Bool True), ("false", A.Bool False), ("null", A.Null)]

-- | 到目前为止读到的值；还没有值开始时为 Nothing。结果是一个不会变化的纯值。
jsonSnapshot :: StreamingJsonParser -> Maybe JsonValue
jsonSnapshot parser = case sjStack parser of
  -- 没有开放的容器：已经结束的根值，或者根的位置上尚未结束的值。
  [] -> case pending of
    Just (SlotRoot, value) -> Just value
    _ -> sjRoot parser
  -- 从最内层向外，把子容器的视图放进父容器。
  (innermost : outer) -> case foldl' step (Just (frSlot innermost, containerValue (applyPending innermost))) outer of
    Just (Just SlotRoot, value) -> Just value
    _ -> sjRoot parser
  where
    pending = innermostPending parser
    -- 最内层开放容器里尚未结束的值放进容器的视图。
    applyPending frame = case pending of
      Just (slot, value) -> setSlot (frContainer frame) (Just slot) value
      Nothing -> frContainer frame
    -- 子容器的视图放进父容器，得到父容器的视图。
    step (Just (childSlot, childValue)) frame =
      Just (frSlot frame, containerValue (setSlot (frContainer frame) childSlot childValue))
    step Nothing _ = Nothing

-- 最内层开放容器里尚未结束的值：一个值字符串，或一个标量。
innermostPending :: StreamingJsonParser -> Maybe (Slot, JsonValue)
innermostPending parser = case sjString parser of
  Just open
    | not (osIsKey open)
    , Just slot <- osSlot open ->
        Just (slot, A.String (openStringText open))
  _ -> pendingScalar parser

-- 未结束的标量：太长的不显示，这样快照保持便宜。
pendingScalar :: StreamingJsonParser -> Maybe (Slot, JsonValue)
pendingScalar parser
  | Just slot <- sjScalarSlot parser
  , not (T.null token)
  , T.length token <= 64
  , Just value <- pendingScalarValue token =
      Just (slot, value)
  | otherwise = Nothing
  where
    token = sjScalar parser

-- 标量结束。
endScalar :: StreamingJsonParser -> StreamingJsonParser
endScalar parser =
  let token = sjScalar parser
      slot = sjScalarSlot parser
      cleared = parser {sjScalar = "", sjScalarSlot = Nothing}
   in valueEnded (case scalarValue token of
        Just value -> place slot value cleared
        Nothing -> cleared)

-- 把一个值放进容器的某个位置；位置与容器不配（包括没有位置）时容器不变。
setSlot :: Container -> Maybe Slot -> JsonValue -> Container
setSlot container slot value = case (container, slot) of
  (ObjectContainer object, Just (SlotMember key)) ->
    ObjectContainer (KeyMap.insert (Key.fromText key) value object)
  (ArrayContainer elements, Just (SlotElement index))
    | index == Seq.length elements -> ArrayContainer (elements Seq.|> value)
    | index < Seq.length elements -> ArrayContainer (Seq.update index value elements)
  _ -> container

-- | 一次流式工具调用的参数：收到的原文，加上用于部分参数的解析器。
-- 提供商为每次调用在自己的流状态里保存一个，不放在内容块上，所以原文不会进入部分消息或转录。
data ToolCallArgumentsStream = ToolCallArgumentsStream
  { tasChunks :: [Text]
  -- ^ 收到的参数原文，反序。
  , tasParser :: !StreamingJsonParser
  , tasArguments :: !JsonObject
  -- ^ 最近一次的部分参数。
  }

-- | 还没有收到文本的参数流。
newToolCallArguments :: ToolCallArgumentsStream
newToolCallArguments = ToolCallArgumentsStream [] emptyStreamingJsonParser KeyMap.empty

-- | 到目前为止收到的参数原文。
argumentsText :: ToolCallArgumentsStream -> Text
argumentsText stream = T.concat (reverse (tasChunks stream))

-- | 追加一段参数原文，返回部分参数。参数变了时它是一个新对象。
appendArguments :: Text -> ToolCallArgumentsStream -> (JsonObject, ToolCallArgumentsStream)
appendArguments delta stream = partialOf stream {tasChunks = if T.null delta then tasChunks stream else delta : tasChunks stream, tasParser = appendJson delta (tasParser stream)}

-- | 接受提供商发来的完整参数原文。它接续已收到的文本时，返回缺的那一段作为『Just』，
-- 否则从头开始，返回『Nothing』。两种情况都返回这份文本的部分参数。
replaceArguments :: Text -> ToolCallArgumentsStream -> (Maybe Text, JsonObject, ToolCallArgumentsStream)
replaceArguments text stream
  | argumentsText stream `T.isPrefixOf` text =
      let delta = T.drop (T.length (argumentsText stream)) text
          (arguments, stream') = appendArguments delta stream
       in (Just delta, arguments, stream')
  | otherwise =
      let (arguments, stream') = appendArguments text newToolCallArguments
       in (Nothing, arguments, stream')

-- 最终的参数：对完整原文做一次完整解析，它能报告畸形参数。
finishArguments :: ToolCallArgumentsStream -> ToolArguments
finishArguments = parseToolCallArguments . Just . argumentsText

-- 部分参数：解析器的值变了才重新取快照。
-- 工具参数是一个对象；其他任何部分值都显示为还没有参数。
partialOf :: ToolCallArgumentsStream -> (JsonObject, ToolCallArgumentsStream)
partialOf stream
  | not (sjDirty (tasParser stream)) = (tasArguments stream, stream)
  | otherwise =
      let parser = tasParser stream
          snapshot = jsonSnapshot parser
          arguments = case snapshot of
            Just (A.Object object) -> object
            _ -> KeyMap.empty
       in (arguments, stream {tasParser = parser {sjDirty = False}, tasArguments = arguments})
