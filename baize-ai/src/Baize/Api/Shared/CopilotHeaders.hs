-- GitHub Copilot 的动态请求头，对应上游 api/github-copilot-headers.ts。
-- Anthropic、OpenAI Chat Completions 与 Responses 三个适配器在 Copilot 上共用。
module Baize.Api.Shared.CopilotHeaders
  ( CopilotInitiator (..)
  , inferCopilotInitiator
  , hasCopilotVisionInput
  , buildCopilotDynamicHeaders
  ) where

import Baize.Types
import Data.Text (Text)

-- | 请求由谁发起：用户，或者智能体（助手或工具消息之后的跟进）。
data CopilotInitiator = InitiatorUser | InitiatorAgent
  deriving (Eq, Show)

-- | Copilot 要求 X-Initiator 表明请求的发起者：最后一条消息不是用户消息时是智能体。
inferCopilotInitiator :: [Message] -> CopilotInitiator
inferCopilotInitiator messages = case reverse messages of
  (MUser _ : _) -> InitiatorUser
  [] -> InitiatorUser
  _ -> InitiatorAgent

-- | 消息里是否有图片。Copilot 要求带图片的请求发送 Copilot-Vision-Request。
hasCopilotVisionInput :: [Message] -> Bool
hasCopilotVisionInput = any $ \case
  MUser UserMessage {umContent = UserBlocks blocks} -> any isImage blocks
  MToolResult result -> any isImage (trContent result)
  _ -> False
  where
    isImage UImage {} = True
    isImage UText {} = False

-- | Copilot 的动态请求头。
buildCopilotDynamicHeaders :: [Message] -> Bool -> [(Text, Text)]
buildCopilotDynamicHeaders messages hasImages =
  [ ("X-Initiator", case inferCopilotInitiator messages of InitiatorUser -> "user"; InitiatorAgent -> "agent")
  , ("Openai-Intent", "conversation-edits")
  ]
    ++ [("Copilot-Vision-Request", "true") | hasImages]
