-- 文本相关的小工具，对应上游 utils/text.ts。
module Baize.Text
  ( contentText
  , systemContentText
  , userContentText
  , assistantContentText
  , getSystemMessageText
  , renderSystemMessageUpdate
  , utf16Length
  , sanitizeSurrogates
  , truncateText
  ) where

import Baize.Types
import Data.Text (Text)
import qualified Data.Text as T

-- | 从一列内容块里取出文本并用分隔符连接。只取文本块，其余块被跳过。
contentText :: (block -> Maybe Text) -> [block] -> Text -> Text
contentText textOf content separator = T.intercalate separator [value | Just value <- map textOf content]

-- | 系统消息的文字：字符串原样返回，文本块用换行连接。
systemContentText :: SystemContent -> Text
systemContentText (SystemText value) = value
systemContentText (SystemTextBlocks blocks) = contentText (Just . txText) blocks "\n"

-- | 用户消息或工具结果的文字。
userContentText :: [UserContentBlock] -> Text
userContentText content = contentText ofText content "\n"
  where
    ofText (UText block) = Just (txText block)
    ofText UImage {} = Nothing

-- | 助手消息的文字。
assistantContentText :: [AssistantContent] -> Text
assistantContentText content = contentText ofText content "\n"
  where
    ofText (AText block) = Just (txText block)
    ofText AThinking {} = Nothing
    ofText AToolCall {} = Nothing

-- | 把一条系统消息渲染成完整的提示：内容在前，各片段按声明顺序在后。
getSystemMessageText :: SystemMessage -> Text
getSystemMessageText message =
  T.intercalate "\n\n" (filter (not . T.null) parts)
  where
    parts = systemContentText (smContent message) : [value | (_, Just value) <- smSections message]

-- | 渲染对话中途的一条系统消息，供原生接受系统消息的 API 使用。
-- 片段的变更按名字标出，模型才能把它与最初的提示对应起来。
-- 这个格式只在请求时使用，版本之间可能变化。
renderSystemMessageUpdate :: SystemMessage -> Text
renderSystemMessageUpdate message = T.intercalate "\n\n" parts
  where
    parts =
      filter (not . T.null) [systemContentText (smContent message)]
        ++ [ case value of
               Nothing -> "Removed system prompt section \"" <> name <> "\"."
               Just sectionText -> "Updated system prompt section \"" <> name <> "\":\n\n" <> sectionText
           | (name, value) <- smSections message
           ]

-- | 文本的 UTF-16 码元数，即 JavaScript 的 string.length。
-- 需要与上游的计数保持一致的地方（遥测的字符数、估算）用它，而不是码点数。
utf16Length :: Text -> Int
utf16Length = T.foldl' (\n c -> n + if c > '\xFFFF' then 2 else 1) 0

-- | 去掉不成对的代理项。Haskell 的 Text 按构造不可能含有它们（解码时已被替换），
-- 所以这里是恒等函数；保留名字是为了与上游的调用点一一对应。
sanitizeSurrogates :: Text -> Text
sanitizeSurrogates = id

-- | 把文本截断到给定的 UTF-16 码元数，超出时附上被截掉的字符数。
-- 对应上游的 truncateErrorText。
truncateText :: Text -> Int -> Text
truncateText value maxLength
  | utf16Length value <= maxLength = value
  | otherwise = T.take maxLength value <> "... [truncated " <> T.pack (show (utf16Length value - maxLength)) <> " chars]"
