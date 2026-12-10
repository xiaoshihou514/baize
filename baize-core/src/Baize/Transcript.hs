-- 转录：系统消息的归一化与回放，对应上游 utils/transcript.ts。
--
-- 上游用品牌字段保证只有 normalizeContext 能造出 TranscriptContext；这里的构造子不导出，
-- 只有『normalizeContext』与『deriveTranscript』能造出它，而后者也需要一个已有的转录。
module Baize.Transcript
  ( createInitialSystemMessage
  , normalizeContext
  , getInitialSystemMessage
  , withoutInitialSystemMessage
  , systemMessagesOf
  , getCurrentTools
  , getCurrentSystemMessage
  , getCurrentSystemPrompt
  , collapseSystemMessages
  , resolveTranscript
  , toToolDeclaration
  , declarationsEqual
  , ToolStateChanges (..)
  , getToolStateChanges
  , getDeclaredTools
  , hasToolRedefinitions
  , hasNonAdditiveToolChanges
  , TranscriptToolSupport (..)
  , TranscriptTools (..)
  , resolveTranscriptTools
  ) where

import Baize.Text (getSystemMessageText, systemContentText)
import Baize.Types
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | 有序键值表，语义同 JavaScript 的 Map：已有的键原位更新，新键加在末尾。
setEntry :: Eq k => k -> v -> [(k, v)] -> [(k, v)]
setEntry key value entries = case lookup key entries of
  Just _ -> map (\(k, v) -> if k == key then (key, value) else (k, v)) entries
  Nothing -> entries ++ [(key, value)]

-- | 从有序键值表里删除一个键。
deleteEntry :: Eq k => k -> [(k, v)] -> [(k, v)]
deleteEntry key = filter ((/= key) . fst)

-- | 转录开头的系统消息，如果第一条是的话。
getInitialSystemMessage :: [Message] -> Maybe SystemMessage
getInitialSystemMessage (MSystem message : _) = Just message
getInitialSystemMessage _ = Nothing

-- | 去掉开头的系统消息，供把提示放在消息列表之外的 API 使用。
withoutInitialSystemMessage :: [Message] -> [Message]
withoutInitialSystemMessage messages = case getInitialSystemMessage messages of
  Just _ -> drop 1 messages
  Nothing -> messages

-- | 转录里的全部系统消息，按出现顺序。
systemMessagesOf :: [Message] -> [SystemMessage]
systemMessagesOf messages = [message | MSystem message <- messages]

-- | 按顺序应用转录里的每次工具增减之后可用的工具。
getCurrentTools :: [Message] -> [Tool]
getCurrentTools messages = map snd (foldl' apply [] (systemMessagesOf messages))
  where
    apply :: [(Text, Tool)] -> SystemMessage -> [(Text, Tool)]
    apply tools message =
      let removed = foldl' (flip deleteEntry) tools (map refName (smToolsRemoved message))
       in foldl' (\acc tool -> setEntry (toolName tool) tool acc) removed (smToolsAdded message)

-- | 把每条系统消息回放成一条开头的系统消息，带着当前的提示与工具。
-- 后来的『smContent』追加在基础提示之后，『smSections』按名字修补，工具由『getCurrentTools』解析。
getCurrentSystemMessage :: [Message] -> Maybe SystemMessage
getCurrentSystemMessage messages
  | Nothing <- firstTimestamp, null tools = Nothing
  | otherwise =
      Just
        SystemMessage
          { smContent = SystemText (T.intercalate "\n\n" contentTexts)
          , smSections = [(name, Just value) | (name, value) <- sections]
          , smToolsAdded = tools
          , smToolsRemoved = []
          , smTimestamp = fromMaybe 0 firstTimestamp
          }
  where
    systems = systemMessagesOf messages
    contentTexts =
      [value | message <- systems, let value = systemContentText (smContent message), not (T.null value)]
    sections = foldl' patchSections [] systems
    -- 逐条回放片段：Nothing 删除，Just 替换或追加。
    patchSections acc message = foldl' step acc (smSections message)
      where
        step entries (name, Nothing) = deleteEntry name entries
        step entries (name, Just sectionText) = setEntry name sectionText entries
    firstTimestamp = case systems of
      [] -> Nothing
      (message : _) -> Just (smTimestamp message)
    tools = getCurrentTools messages

-- | 回放全部系统消息之后当前的系统提示文字。
getCurrentSystemPrompt :: [Message] -> Text
getCurrentSystemPrompt messages = maybe "" getSystemMessageText (getCurrentSystemMessage messages)

-- | 为不支持对话中途系统消息的 API 重建转录：回放出的系统消息开头，后面的系统消息全部丢弃。
collapseSystemMessages :: TranscriptContext -> TranscriptContext
collapseSystemMessages context = deriveTranscript rebuild context
  where
    rebuild messages = case getCurrentSystemMessage messages of
      Just headMessage -> MSystem headMessage : nonSystem messages
      Nothing -> nonSystem messages
    nonSystem = filter ((/= "system") . messageRole)

-- | 模型原生接受后面的系统消息时原样保留，否则折叠它们。
resolveTranscript :: Bool -> TranscriptContext -> TranscriptContext
resolveTranscript supportsMidConvoSystemMessages context
  | supportsMidConvoSystemMessages = context
  | otherwise = collapseSystemMessages context

-- | 转录比较与持久化之前，去掉工具上可执行的和只用于显示的字段。
-- 上游靠一次 JSON 往返去掉模式对象的内部标记；Haskell 的工具本来就是纯数据，恒等即可。
toToolDeclaration :: Tool -> Tool
toToolDeclaration = id

-- | 两个工具是否向模型声明了同一个接口。
declarationsEqual :: Tool -> Tool -> Bool
declarationsEqual left right = toToolDeclaration left == toToolDeclaration right

-- | 两个完整工具状态之间的变化。定义变了的工具算作先移除后加入。
data ToolStateChanges = ToolStateChanges
  { toolsAdded :: [Tool]
  , toolsRemoved :: [ToolReference]
  }

-- 这个工具在另一组里没有同名者，或者同名者的定义不同。
differsFrom :: [Tool] -> Tool -> Bool
differsFrom otherTools tool = case filter ((== toolName tool) . toolName) otherTools of
  [] -> True
  (other : _) -> not (declarationsEqual tool other)

-- 定义变了的工具算作先移除后加入。
getToolStateChanges :: [Tool] -> [Tool] -> ToolStateChanges
getToolStateChanges previous current =
  ToolStateChanges
    { toolsAdded = map toToolDeclaration (filter (differsFrom previous) current)
    , toolsRemoved = map (ToolReference . toolName) (filter (differsFrom current) previous)
    }

-- | 转录的工具状态引用到的全部定义，按首次声明的顺序；同名的后一次声明替换前一次。
getDeclaredTools :: [Message] -> [Tool]
getDeclaredTools messages = map snd (foldl' step [] (systemMessagesOf messages))
  where
    step acc message = foldl' (\entries tool -> setEntry (toolName tool) tool entries) acc (smToolsAdded message)

-- | 是否有工具名被以不同的定义声明了两次。只能按名字引用先前声明的工具的传输无法回放这样的历史。
--
-- 已弃用：没有内置传输需要它了，Anthropic 用内联的 tool_definition 块表达重定义。保留以兼容。
hasToolRedefinitions :: [Message] -> Bool
hasToolRedefinitions messages = go [] (systemMessagesOf messages)
  where
    -- declared 保存每个名字的第一次声明。
    go _ [] = False
    go declared (message : rest) =
      let conflicts =
            [ ()
            | tool <- smToolsAdded message
            , Just earlier <- [lookup (toolName tool) declared]
            , not (declarationsEqual tool earlier)
            ]
          declared' =
            foldl'
              (\acc tool -> if any ((== toolName tool) . fst) acc then acc else acc ++ [(toolName tool, tool)])
              declared
              (smToolsAdded message)
       in not (null conflicts) || go declared' rest

-- | 工具历史里是否有只做新增的传输无法回放的移除或同名重声明。
hasNonAdditiveToolChanges :: [Message] -> Bool
hasNonAdditiveToolChanges messages = findLastNonAdditiveToolChange (systemMessagesOf messages) >= 0

-- 最后一条带有移除或同名重声明的系统消息的下标，没有时为 -1。
findLastNonAdditiveToolChange :: [SystemMessage] -> Int
findLastNonAdditiveToolChange messages = go 0 [] (-1) messages
  where
    go _ _ lastChange [] = lastChange
    go index declared lastChange (message : rest) =
      let afterRemoval = if null (smToolsRemoved message) then lastChange else index
          step (names, change) tool =
            -- 移除之后又以同名声明的工具也算重声明：Kimi K3 会忽略它（2026 年 10 月验证）。
            (toolName tool : names, if toolName tool `elem` names then index else change)
          (declared', lastChange') = foldl' step (declared, afterRemoval) (smToolsAdded message)
       in go (index + 1) declared' lastChange' rest

-- | 传输在第一次请求之后如何表达工具变化。
data TranscriptToolSupport
  = ToolSupportNone
  -- ^ 只有顶层工具列表，它总是装着当前的工具。
  | ToolSupportAdditions
  -- ^ 后面的消息可以新增工具，但不能移除或重定义。
  | ToolSupportChanges
  -- ^ 每个工具（包括最初的）都在它出现的地方声明，同名的后一次声明替换前一次。移除无法在线上表达。
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 顶层请求字段里的工具，以及其工具变化已被它吸收的开头系统消息数。
data TranscriptTools = TranscriptTools
  { requestTools :: [Tool]
  , foldedSystemMessages :: Int
  }

-- | 在顶层请求字段与就地变更之间拆分工具声明。
--
-- ToolSupportChanges 时顶层列表为空，每条系统消息就地声明自己的工具；
-- ToolSupportAdditions 时，到最后一次移除或重定义为止的工具状态进顶层列表，之后的新增留在原处，
-- 这样缓存前缀只在移除时失效一次；ToolSupportNone 时顶层列表就是当前的工具集。
resolveTranscriptTools :: [Message] -> TranscriptToolSupport -> TranscriptTools
resolveTranscriptTools messages support = case support of
  ToolSupportNone ->
    TranscriptTools {requestTools = getCurrentTools messages, foldedSystemMessages = length systems}
  ToolSupportChanges -> TranscriptTools {requestTools = [], foldedSystemMessages = 0}
  ToolSupportAdditions ->
    let folded = max (maybe 0 (const 1) (getInitialSystemMessage messages)) (findLastNonAdditiveToolChange systems + 1)
     in TranscriptTools
          { requestTools = getCurrentTools (map MSystem (take folded systems))
          , foldedSystemMessages = folded
          }
  where
    systems = systemMessagesOf messages
