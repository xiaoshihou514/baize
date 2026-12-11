{-# LANGUAGE DataKinds #-}

-- 白泽的转录到 Chat Completions 消息与工具的转换，对应上游 openai-completions.ts 的
-- convertMessages、convertTools 与 Anthropic 格式的提示缓存标记。
module Baize.Api.OpenAICompletions.Messages
  ( convertMessages
  , convertMessagesAt
  , convertTools
  , normalizeToolCallId
  , cacheControlFor
  , applyAnthropicCacheControl
  ) where

import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Api.OpenAICompletions.Compat
import Baize.Api.OpenAICompletions.Reasoning
import Baize.Compat (CacheControlFormat (..))
import Baize.ConstrainedSampling
import Baize.Errors (failWith)
import Baize.Hash (shortHash)
import Baize.Json (JsonObject, JsonValue)
import Baize.ModelSchema (CacheRetention (..), Modality (..))
import Baize.Text (getSystemMessageText, renderSystemMessageUpdate)
import Baize.Time (nowMillis)
import Baize.Transcript (TranscriptToolSupport (..), TranscriptTools (..), resolveTranscript, resolveTranscriptTools)
import Baize.TransformMessages (transformMessages)
import Baize.Types
import Baize.Validation.JsText (jsTrim, jsonStringify)
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 由键值对构造请求体里的对象。
obj :: [(A.Key, JsonValue)] -> JsonObject
obj = KeyMap.fromList

-- 工具结果之后补的助手消息。
toolResultsBridge :: JsonObject
toolResultsBridge = obj ["role" .= ("assistant" :: Text), "content" .= ("I have processed the tool results." :: Text)]

textPart :: Text -> JsonValue
textPart text = A.object ["type" .= ("text" :: Text), "text" .= text]

imagePart :: ImageContent -> JsonValue
imagePart image =
  A.object
    [ "type" .= ("image_url" :: Text)
    , "image_url" .= A.object ["url" .= ("data:" <> icMimeType image <> ";base64," <> icData image)]
    ]

-- | 把转录换成 Chat Completions 的消息。第四个参数是语法约束工具的名字到其输入属性。
-- 工具或语法工具的参数不合要求时以上游的消息失败。
convertMessages :: Model 'OpenAICompletions -> TranscriptContext -> ResolvedCompat -> Map Text Text -> IO [JsonObject]
convertMessages model context compat grammarToolInputProperties = do
  now <- nowMillis
  either failWith pure (convertMessagesAt now model context compat grammarToolInputProperties)

-- | 同『convertMessages』，给定合成工具结果使用的时间戳。
convertMessagesAt :: Int -> Model 'OpenAICompletions -> TranscriptContext -> ResolvedCompat -> Map Text Text -> Either Text [JsonObject]
convertMessagesAt now model context compat grammarToolInputProperties = go 0 Nothing 0 transformed
  where
    fields = modelFields model
    normalized = transcriptMessages (resolveTranscript (rcSupportsMidConvoSystemMessages compat) context)
    transformed =
      transformMessages (mfInput fields) (mfProvider fields) (modelApiText model) (mfId fields) (Just (normalizeToolCallId (mfProvider fields))) now normalized
    transcriptTools =
      resolveTranscriptTools
        normalized
        (if rcSupportsMidConvoSystemMessages compat && rcSupportsMidConvoToolAdditions compat then ToolSupportAdditions else ToolSupportNone)
    instructionRole :: Text
    instructionRole = if mfReasoning fields && rcSupportsDeveloperRole compat then "developer" else "system"

    -- 下标 i 是变换后消息的位置；lastRole 是上一条产生了输出的消息的角色。
    go :: Int -> Maybe Text -> Int -> [Message] -> Either Text [JsonObject]
    go _ _ _ [] = Right []
    go i lastRole systemIndex (message : rest) = do
      -- 有些提供商不接受紧跟在工具结果之后的用户消息：插一条合成的助手消息衔接。
      let bridge = case message of
            MUser _ | rcRequiresAssistantAfterToolResult compat, lastRole == Just "toolResult" -> [toolResultsBridge]
            _ -> []
      (bridge ++) <$> case message of
        MSystem system -> do
          -- transformMessages 保持系统消息的顺序，所以它们的位置与转录一致。
          let added = if systemIndex >= foldedSystemMessages transcriptTools then smToolsAdded system else []
          toolMessage <-
            if null added
              then Right []
              else (\tools -> [obj ["role" .= ("system" :: Text), "tools" .= tools]]) <$> convertTools added compat
          let text = if i == 0 then getSystemMessageText system else renderSystemMessageUpdate system
              textMessage = [obj ["role" .= instructionRole, "content" .= text] | not (T.null text)]
          ((toolMessage ++ textMessage) ++) <$> go (i + 1) (Just "system") (systemIndex + 1) rest
        MUser user -> case umContent user of
          UserText text -> (obj ["role" .= ("user" :: Text), "content" .= text] :) <$> go (i + 1) (Just "user") systemIndex rest
          UserBlocks blocks ->
            let parts =
                  [ case block of
                      UText textBlock -> textPart (txText textBlock)
                      UImage image -> imagePart image
                  | block <- blocks
                  , case block of
                      UText textBlock -> not (T.null (txText textBlock))
                      UImage _ -> True
                  ]
             in if null parts
                  then go (i + 1) lastRole systemIndex rest
                  else (obj ["role" .= ("user" :: Text), "content" .= parts] :) <$> go (i + 1) (Just "user") systemIndex rest
        MAssistant assistant ->
          convertAssistant model compat grammarToolInputProperties assistant >>= \case
            -- 既没有内容也没有工具调用的助手消息（例如没有得到内容就被取消的回复）不发送。
            Nothing -> go (i + 1) lastRole systemIndex rest
            Just converted -> (converted :) <$> go (i + 1) (Just "assistant") systemIndex rest
        MToolResult _ ->
          let (results, remaining) = span isToolResult (message : rest)
              toolResults = [result | MToolResult result <- results]
              converted = map (convertToolResult compat) toolResults
              images =
                if ImageModality `elem` mfInput fields
                  then concat [[imagePart image | UImage image <- trContent result] | result <- toolResults]
                  else []
              imageMessages
                | null images = []
                | otherwise =
                    [toolResultsBridge | rcRequiresAssistantAfterToolResult compat]
                      ++ [obj ["role" .= ("user" :: Text), "content" .= (textPart "Attached image(s) from tool result:" : images)]]
              nextRole = if null images then "toolResult" else "user"
           in ((converted ++ imageMessages) ++) <$> go (i + length results) (Just nextRole) systemIndex remaining
        MCustom role _ -> go (i + 1) (Just role) systemIndex rest

    isToolResult = \case
      MToolResult _ -> True
      _ -> False

-- 一条工具结果。有些提供商要求工具结果带 name。
convertToolResult :: ResolvedCompat -> ToolResultMessage -> JsonObject
convertToolResult compat result =
  obj
    ( ["role" .= ("tool" :: Text), "content" .= text, "tool_call_id" .= trToolCallId result]
        ++ ["name" .= trToolName result | rcRequiresToolResultName compat, not (T.null (trToolName result))]
    )
  where
    textResult = T.intercalate "\n" [txText block | UText block <- trContent result]
    hasImages = not (null [() | UImage _ <- trContent result])
    -- 总是发送文字：只有图片时用占位文字。
    text
      | not (T.null (jsTrim textResult)) = textResult
      | hasImages = "(see attached image)"
      | otherwise = "(no tool output)"

-- 一条助手消息；没有内容也没有工具调用时为 Nothing。
convertAssistant :: Model 'OpenAICompletions -> ResolvedCompat -> Map Text Text -> AssistantMessage -> Either Text (Maybe JsonObject)
convertAssistant model compat grammarToolInputProperties assistant = do
  toolCallValues <- mapM toolCallValue toolCalls
  let replayMembers = case replay of
        Just (SignatureDetails details) -> ["reasoning_details" .= map reasoningDetailValue details]
        Just (SignatureOpaque _ opaque) -> ["reasoning_opaque" .= opaque]
        _ -> []
      reasoningContentFill =
        [ "reasoning_content" .= ("" :: Text)
        | rcRequiresReasoningContentOnAssistantMessages compat
        , mfReasoning (modelFields model)
        , fmap fst reasoningMember /= Just "reasoning_content"
        ]
      members =
        ["role" .= ("assistant" :: Text), "content" .= content]
          ++ [Key.fromText name .= value | Just (name, value) <- [reasoningMember]]
          ++ ["tool_calls" .= toolCallValues | not (null toolCalls)]
          ++ replayMembers
          ++ reasoningContentFill
      hasContent = case content of
        String s -> not (T.null s)
        Array parts -> not (null parts)
        _ -> False
  pure (if not hasContent && null toolCalls then Nothing else Just (obj members))
  where
    blocks = amContent assistant
    -- 有的提供商不接受 null 内容，这时用空串。
    initialContent = if rcRequiresAssistantAfterToolResult compat || rcRequiresNonNullAssistantContent compat then String "" else Null
    textParts = [txText block | AText block <- blocks, not (T.null (jsTrim (txText block)))]
    assistantText = T.concat textParts
    thinkingBlocks = [block | AThinking block <- blocks]
    toolCalls = [call | AToolCall call <- blocks]
    replay = resolveReasoningReplay thinkingBlocks toolCalls
    nonEmptyThinking = [thText block | block <- thinkingBlocks, not (T.null (jsTrim (thText block)))]
    -- 内容总是作为字符串发送（Chat Completions 的标准形式）：发送 {type: "text"} 数组会让有些模型
    -- （例如 NVIDIA NIM 上的 DeepSeek V3.2）在输出里照搬这种结构。
    plainContent = if T.null assistantText then initialContent else String assistantText
    (content, reasoningMember)
      | null nonEmptyThinking = (plainContent, Nothing)
      -- 思考作为纯文本发送，不加标签，免得模型模仿标签。
      | rcRequiresThinkingAsText compat = (A.toJSON (textPart (T.intercalate "\n\n" nonEmptyThinking) : map textPart textParts), Nothing)
      | otherwise =
          ( plainContent
          , -- reasoning_details 是推理字段的结构化替代。
            case replayField >>= adjustField of
              Just field -> Just (reasoningFieldName field, String (T.intercalate "\n" nonEmptyThinking))
              Nothing -> Nothing
          )
    replayField = case replay of
      Just (SignatureField field) -> Just field
      Just (SignatureOpaque field _) -> field
      _ -> Nothing
    adjustField field
      | modelProviderOf model == "opencode-go" && field == FieldReasoning = Just FieldReasoningContent
      | otherwise = Just field
    toolCallValue call = case Map.lookup (tcName call) grammarToolInputProperties of
      Just property -> do
        input <- getGrammarToolInput (tcName call) (tcArguments call) property
        pure
          ( A.object
              [ "id" .= tcId call
              , "type" .= ("custom" :: Text)
              , "custom" .= A.object ["name" .= tcName call, "input" .= input]
              ]
          )
      Nothing ->
        pure
          ( A.object
              ( [ "id" .= tcId call
                , "type" .= ("function" :: Text)
                , "function" .= A.object ["name" .= tcName call, "arguments" .= jsonStringify (Object (tcArguments call))]
                ]
                  ++ ["extra_content" .= extra | Just extra <- [tcThoughtSignature call >>= replayGoogleToolSignature (modelBaseUrlOf model)]]
              )
          )

-- 一条助手消息的推理回放数据：第一个 reasoning_details（旧会话里是工具调用上的加密细节），
-- 否则最后一个 Copilot reasoning_opaque，否则第一个有文字的思考块的推理字段。
resolveReasoningReplay :: [ThinkingContent] -> [ToolCall] -> Maybe CompletionsThinkingSignature
resolveReasoningReplay thinkingBlocks toolCalls
  | Just details <- find isDetails signatures = Just details
  | not (null legacyDetails) = Just (SignatureDetails legacyDetails)
  | Just opaque <- find isOpaque (reverse signatures) = Just opaque
  | otherwise = case [signature | (block, signature) <- zip thinkingBlocks decoded, not (T.null (jsTrim (thText block)))] of
      (Just field@(SignatureField _) : _) -> Just field
      _ -> Nothing
  where
    decoded = map (decodeThinkingSignature . thSignature) thinkingBlocks
    signatures = [signature | Just signature <- decoded]
    legacyDetails = mapMaybe (decodeLegacyToolCallReasoningDetail . tcThoughtSignature) toolCalls
    isDetails = \case
      SignatureDetails _ -> True
      _ -> False
    isOpaque = \case
      SignatureOpaque _ _ -> True
      _ -> False

-- | 把工具换成 Chat Completions 的工具定义：语法约束工具是 custom 工具，其余是 function 工具。
-- 只有提供商支持严格模式时才带 strict 字段，有的提供商拒绝未知字段。
convertTools :: [Tool] -> ResolvedCompat -> Either Text [JsonObject]
convertTools tools compat = mapM convert tools
  where
    convert tool =
      resolveGrammarConstrainedSampling tool (rcSupportsOpenAIGrammarTools compat) >>= \case
        Just grammar ->
          Right
            ( obj
                [ "type" .= ("custom" :: Text)
                , "custom"
                    .= A.object
                      [ "name" .= toolName tool
                      , "description" .= toolDescription tool
                      , "format"
                          .= A.object
                            [ "type" .= ("grammar" :: Text)
                            , "grammar" .= A.object ["syntax" .= grammarSyntax (grammarFormat grammar), "definition" .= grammarDefinition grammar]
                            ]
                      ]
                ]
            )
        Nothing -> do
          strict <- resolveJsonSchemaStrictSampling tool (rcSupportsStrictMode compat) Nothing
          parameters <- either (Left . unsupportedReason) Right (getJsonSchemaToolParameters tool strict)
          Right
            ( obj
                [ "type" .= ("function" :: Text)
                , "function"
                    .= A.object
                      ( ["name" .= toolName tool, "description" .= toolDescription tool, "parameters" .= parameters]
                          ++ ["strict" .= strict | rcSupportsStrictMode compat]
                      )
                ]
            )
    grammarSyntax :: GrammarFormat -> Text
    grammarSyntax = \case
      OpenAILark -> "lark"
      OpenAIRegex -> "regex"

-- | 重放进 Chat Completions 的工具调用 id。
--
-- OpenAI Responses 的 id 形如 {call_id}|{id}，后半可长达 400 多个字符并含 +、/、= 等字符
-- （来自 github-copilot、openai-codex、opencode）。同一轮的多个调用可能共用 call_id 而 item id 不同，
-- Chat Completions 要求 id 互不相同，所以保留 item 部分；只保留允许的字符，并截到 40 个字符（OpenAI 的上限）。
normalizeToolCallId :: Text -> Text -> Text
normalizeToolCallId provider callId = case T.breakOn "|" callId of
  (before, after)
    | not (T.null after) ->
        let base = sanitize before
            item = sanitize (T.drop 1 after)
            combined = if T.null item then base else base <> "_" <> item
         in if T.length combined <= 40
              then combined
              else
                let hash = T.take 8 (shortHash callId)
                 in T.take (max 1 (40 - T.length hash - 1)) base <> "_" <> hash
  _
    | provider == "openai" -> takeUtf16 40 callId
    | otherwise -> callId
  where
    -- 正则 /[^a-zA-Z0-9_-]/g 按 UTF-16 码元替换：BMP 之外的字符变成两个下划线。
    sanitize = T.concatMap \c ->
      if isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'
        then T.singleton c
        else if ord c > 0xFFFF then "__" else "_"

-- 按 UTF-16 码元截断，对应 string.slice(0, n)；不会把代理对拆开时与之相同。
takeUtf16 :: Int -> Text -> Text
takeUtf16 limit text = T.pack (go 0 (T.unpack text))
  where
    go _ [] = []
    go used (c : rest)
      | used + width c > limit = []
      | otherwise = c : go (used + width c) rest
    width c = if ord c > 0xFFFF then 2 else 1

-- | Anthropic 格式的缓存标记：只在 compat 选了这个格式且缓存未关闭时有。
cacheControlFor :: ResolvedCompat -> CacheRetention -> Maybe JsonValue
cacheControlFor compat retention = case rcCacheControlFormat compat of
  Just CacheControlAnthropic
    | retention /= CacheNone ->
        Just
          ( A.object
              ( ["type" .= ("ephemeral" :: Text)]
                  ++ ["ttl" .= ("1h" :: Text) | retention == CacheLong, rcSupportsLongCacheRetention compat]
              )
          )
  _ -> Nothing

-- | 打上 Anthropic 格式的缓存标记：第一条指令消息、最后一个工具、最后一条能放标记的对话消息。
applyAnthropicCacheControl :: JsonValue -> [JsonObject] -> Maybe [JsonObject] -> ([JsonObject], Maybe [JsonObject])
applyAnthropicCacheControl cacheControl messages tools =
  (markLastConversationMessage (markSystemPrompt messages), markLastTool <$> tools)
  where
    roleOf message = KeyMap.lookup "role" message
    isRole names message = maybe False (`elem` map String names) (roleOf message)
    -- 只看第一条 system 或 developer 消息，即使它放不下标记。
    markSystemPrompt = \case
      [] -> []
      message : rest
        | isRole ["system", "developer"] message -> maybe message id (markTextContent message) : rest
        | otherwise -> message : markSystemPrompt rest
    markLastConversationMessage list = reverse (markFirst (reverse list))
    markFirst = \case
      [] -> []
      message : rest
        | isRole ["user", "assistant", "tool"] message, Just marked <- markTextContent message -> marked : rest
        | otherwise -> message : markFirst rest
    markLastTool list = case reverse list of
      [] -> []
      lastTool : earlier -> reverse (KeyMap.insert "cache_control" cacheControl lastTool : earlier)
    -- 字符串内容换成带标记的文本块；数组内容给最后一个文本块加标记。放不下时为 Nothing。
    markTextContent message = case KeyMap.lookup "content" message of
      Just (String text)
        | not (T.null text) ->
            Just (KeyMap.insert "content" (A.toJSON [A.object ["type" .= ("text" :: Text), "text" .= text, "cache_control" .= cacheControl]]) message)
      Just (Array parts) ->
        let reversed = reverse (foldr (:) [] parts)
            (marked, found) = markLastText reversed
         in if found then Just (KeyMap.insert "content" (A.toJSON (reverse marked)) message) else Nothing
      _ -> Nothing
    markLastText = \case
      [] -> ([], False)
      part@(Object fields) : rest
        | KeyMap.lookup "type" fields == Just (String "text") -> (Object (KeyMap.insert "cache_control" cacheControl fields) : rest, True)
        | otherwise -> let (rest', found) = markLastText rest in (part : rest', found)
      part : rest -> let (rest', found) = markLastText rest in (part : rest', found)
