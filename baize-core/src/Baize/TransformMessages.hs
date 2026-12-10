-- 发给提供商之前的消息变换，对应上游 api/transform-messages.ts。
--
--   * 不支持图片的模型：图片换成占位文字；
--   * 来自另一个模型的助手消息：丢掉思考块、文本签名与思考签名，工具调用 id 归一化；
--   * 孤立的工具调用（没有工具结果）：补一条合成的错误结果；
--   * 出错或被取消的助手消息：整条不回放。
module Baize.TransformMessages
  ( transformMessages
  , transformMessagesWithSource
  , SplitErrorToolResult (..)
  , splitErrorToolResultImages
  ) where

import Baize.ModelSchema (Modality (..))
import Baize.Types
import Data.List (mapAccumL)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

nonVisionUserImagePlaceholder :: Text
nonVisionUserImagePlaceholder = "(image omitted: model does not support images)"

nonVisionToolImagePlaceholder :: Text
nonVisionToolImagePlaceholder = "(tool image omitted: model does not support images)"

errorToolImagePlaceholder :: Text
errorToolImagePlaceholder = "(image attached after the tool results)"

-- | 一个出错的工具结果拆成纯文本的结果与放到全部工具结果之后的图片。
data SplitErrorToolResult = SplitErrorToolResult
  { splitContent :: [UserContentBlock]
  -- ^ 把每一段连续图片换成说明之后的结果内容。
  , splitCaption :: Text
  -- ^ 点明工具调用的文字，放在『splitImages』之前。
  , splitImages :: [ImageContent]
  }

-- | 把出错工具结果里的图片拆出来，给拒绝在错误结果里放图片的 API（Anthropic 与 Bedrock 上的 Claude）。
-- 返回的内容作为工具结果发送，说明与图片在同一用户消息里放在这一轮的全部工具结果之后。
-- 不需要拆分的结果返回 Nothing。
splitErrorToolResultImages :: ToolResultMessage -> Maybe SplitErrorToolResult
splitErrorToolResultImages message
  | not (trIsError message) = Nothing
  | null images = Nothing
  | otherwise =
      Just
        SplitErrorToolResult
          { splitContent = replaceImagesWithPlaceholder errorToolImagePlaceholder (trContent message)
          , splitCaption = "Images from the error result of tool call " <> trToolCallId message <> " (" <> trToolName message <> "):"
          , splitImages = images
          }
  where
    images = [image | UImage image <- trContent message]

-- 把每一段连续的图片换成一条占位文字。
replaceImagesWithPlaceholder :: Text -> [UserContentBlock] -> [UserContentBlock]
replaceImagesWithPlaceholder placeholder = go False
  where
    go _ [] = []
    go previousWasPlaceholder (block : rest) = case block of
      UImage _
        | previousWasPlaceholder -> go True rest
        | otherwise -> UText (TextContent placeholder Nothing) : go True rest
      UText textBlock -> block : go (txText textBlock == placeholder) rest

-- 模型不支持图片时，把用户消息与工具结果里的图片换成占位文字。
downgradeUnsupportedImages :: [Modality] -> [Message] -> [Message]
downgradeUnsupportedImages input messages
  | ImageModality `elem` input = messages
  | otherwise = map downgrade messages
  where
    downgrade = \case
      MUser message@UserMessage {umContent = UserBlocks blocks} ->
        MUser message {umContent = UserBlocks (replaceImagesWithPlaceholder nonVisionUserImagePlaceholder blocks)}
      MToolResult message ->
        MToolResult message {trContent = replaceImagesWithPlaceholder nonVisionToolImagePlaceholder (trContent message)}
      other -> other

-- 请求的模型与产生这条助手消息的模型是否相同。
isSameModel :: Text -> Text -> Text -> AssistantMessage -> Bool
isSameModel provider api modelId message =
  amProvider message == provider && amApi message == api && amModel message == modelId

-- 第一遍：图片降级、思考块与签名的取舍、工具调用 id 的归一化。
-- 返回工具调用 id 到归一化 id 的映射与变换后的消息。
firstPass :: [Modality] -> Text -> Text -> Text -> Maybe (AssistantMessage -> Text -> Text) -> [Message] -> [Message]
firstPass input provider api modelId normalizeToolCallId messages =
  snd (mapAccumL transform Map.empty (downgradeUnsupportedImages input messages))
  where
    transform idMap = \case
      MToolResult message
        | Just normalized <- Map.lookup (trToolCallId message) idMap ->
            (idMap, MToolResult message {trToolCallId = normalized})
      MAssistant message ->
        let sameModel = isSameModel provider api modelId message
            (idMap', content) = mapAccumL (transformBlock message sameModel) idMap (amContent message)
         in (idMap', MAssistant message {amContent = concat content})
      other -> (idMap, other)

    transformBlock source sameModel idMap = \case
      -- 另一个模型的思考被丢弃：签名与加密推理只对产生它们的模型有效，而可读的思考作为纯文本
      -- 发过去会让新模型把它当成回复的一部分。
      AThinking block
        | not sameModel -> (idMap, [])
        -- 被屏蔽或带签名的块即使思考文字为空也保留（OpenAI 的加密推理），回放需要它们。
        | thRedacted block || maybe False (not . T.null) (thSignature block) -> (idMap, [AThinking block])
        | T.null (T.strip (thText block)) -> (idMap, [])
        | otherwise -> (idMap, [AThinking block])
      AText block
        | sameModel -> (idMap, [AText block])
        | otherwise -> (idMap, [AText block {txSignature = Nothing}])
      AToolCall call ->
        let unsigned = if sameModel then call else call {tcThoughtSignature = Nothing}
         in case normalizeToolCallId of
              Just normalize
                | not sameModel ->
                    let normalizedId = normalize source (tcId call)
                     in if normalizedId == tcId call
                          then (idMap, [AToolCall unsigned])
                          else (Map.insert (tcId call) normalizedId idMap, [AToolCall unsigned {tcId = normalizedId}])
              _ -> (idMap, [AToolCall unsigned])

-- 给一条没有得到结果的工具调用合成一条错误结果。
syntheticToolResult :: Int -> ToolCall -> Message
syntheticToolResult timestamp call =
  MToolResult
    ToolResultMessage
      { trToolCallId = tcId call
      , trToolName = tcName call
      , trContent = [UText (TextContent "No result provided" Nothing)]
      , trDetails = Nothing
      , trUsage = Nothing
      , trNestedCalls = Nothing
      , trIsError = True
      , trTimestamp = timestamp
      , trDurationMs = Nothing
      }

-- 第二遍：给没有结果的工具调用补合成的结果，丢掉出错与被取消的助手消息。
--
-- pending 是上一条助手消息的全部工具调用，answered 是其中已经见到结果的 id；held 是夹在工具调用
-- 与结算之间的系统消息：系统消息对工具调用的计数是透明的，扣住它放到结果之后，它就不会让稍后才
-- 得到回答的调用多出一条结果。
--
-- 收到结果时不能把调用从 pending 里删掉：只要还没结算，后面的系统消息就都得扣住，
-- 否则它会越过先前被扣住的系统消息，打乱系统消息之间的顺序。
secondPass :: Int -> [Message] -> [Message]
secondPass timestamp = go [] Set.empty []
  where
    go pending answered held = \case
      [] -> closePending pending answered held
      message : rest -> case message of
        MAssistant assistant
          -- 出错与被取消的助手消息是不完整的一轮，不回放：可能带着不完整的内容，
          -- 回放会引起 API 错误（例如 OpenAI 的 "reasoning without following item"）。
          | amStopReason assistant `elem` [StopError, StopAborted] ->
              closePending pending answered held ++ go [] Set.empty [] rest
          | otherwise ->
              let toolCalls = [call | AToolCall call <- amContent assistant]
               in closePending pending answered held ++ message : go toolCalls Set.empty [] rest
        MToolResult result -> message : go pending (Set.insert (trToolCallId result) answered) held rest
        MSystem _
          | not (null pending) -> go pending answered (held ++ [message]) rest
        -- 新的用户消息打断了工具流程：给孤立的调用补结果。
        MUser _ -> closePending pending answered held ++ message : go [] Set.empty [] rest
        _ -> message : go pending answered held rest

    -- 结算未得到结果的调用：每条得到一条合成的结果，然后放出被扣住的系统消息。
    closePending pending answered held =
      [syntheticToolResult timestamp call | call <- pending, not (tcId call `Set.member` answered)] ++ held

-- | 把消息列表变成可以发给模型的形态。
--
-- 参数依次是模型的输入模态、提供商、API、模型 id，以及可选的工具调用 id 归一化函数：
-- 它把来自其他模型的工具调用 id 改写成提供商接受的形式，对应的工具结果随之改写。
-- 最后的参数是合成结果使用的时间戳（Unix 毫秒）。
transformMessages :: [Modality] -> Text -> Text -> Text -> Maybe (Text -> Text) -> Int -> [Message] -> [Message]
transformMessages input provider api modelId normalizeToolCallId =
  transformMessagesWithSource input provider api modelId (fmap const normalizeToolCallId)

-- | 同『transformMessages』，但归一化函数还收到产生这次工具调用的助手消息，
-- 对应上游 normalizeToolCallId 的第三个参数 source：有的 API 按来源的提供商与 API 决定改写方式。
transformMessagesWithSource :: [Modality] -> Text -> Text -> Text -> Maybe (AssistantMessage -> Text -> Text) -> Int -> [Message] -> [Message]
transformMessagesWithSource input provider api modelId normalizeToolCallId timestamp messages =
  secondPass timestamp (firstPass input provider api modelId normalizeToolCallId messages)
