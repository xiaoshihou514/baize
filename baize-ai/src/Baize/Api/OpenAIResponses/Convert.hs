{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

-- Responses 系列（OpenAI、Azure、Codex）共用的输入与工具转换，对应上游
-- api/openai-responses-shared.ts 的前半部分：把转录渲染成 Responses API 的 input 条目，
-- 把工具渲染成请求的 tools。
--
-- 输入条目直接写成 JSON 值，与上游 SDK 的类型一一对应；它们原样进入请求体，Codex 的
-- WebSocket 续接也拿它们比较前缀。
module Baize.Api.OpenAIResponses.Convert
  ( -- * 目标模型
    ResponsesTarget (..)
  , responsesTargetOf
    -- * 工具
  , ToolsOptions (..)
  , defaultToolsOptions
  , convertResponsesTools
    -- * 消息
  , EffortBaseline (..)
  , ConvertOptions (..)
  , defaultConvertOptions
  , getResponsesToolSupport
  , PreparedPrompt (..)
  , prepareResponsesPrompt
  , convertResponsesMessages
    -- * 文本签名与标识
  , TextSignature (..)
  , parseTextSignature
  , encodeTextSignatureV1
  ) where

import Baize.Compat (CompatFor, OpenAIResponsesCompat (..))
import Baize.ConstrainedSampling
import Baize.Hash (shortHash)
import Baize.Json (JsonObject, JsonValue, jsonLookup, objectFromList)
import Baize.ModelSchema (Modality (..))
import Baize.Text (getSystemMessageText, renderSystemMessageUpdate, sanitizeSurrogates, utf16Length)
import Baize.Transcript (TranscriptToolSupport (..), TranscriptTools (..), resolveTranscript, resolveTranscriptTools)
import Baize.TransformMessages (transformMessagesWithSource)
import Baize.Types
import Baize.Validation.JsText (jsStringLiteral, jsTrim, jsonStringify)
import Control.Monad (foldM)
import qualified Data.Aeson as A
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- 目标模型

-- | 转换时用到的目标模型信息。三个 Responses API 的模型都能给出它。
data ResponsesTarget = ResponsesTarget
  { targetProvider :: !Text
  , targetApi :: !Text
  , targetModelId :: !Text
  , targetInput :: [Modality]
  , targetReasoning :: !Bool
  , targetSupportsDeveloperRole :: !Bool
  -- ^ compat.supportsDeveloperRole，默认 True。
  }

-- | 取出一个 Responses 系列模型的目标信息。
responsesTargetOf :: CompatFor api ~ OpenAIResponsesCompat => Model api -> ResponsesTarget
responsesTargetOf model =
  ResponsesTarget
    { targetProvider = modelProviderOf model
    , targetApi = modelApiText model
    , targetModelId = modelIdOf model
    , targetInput = modelInputOf model
    , targetReasoning = mfReasoning (modelFields model)
    , targetSupportsDeveloperRole = fromMaybe True (modelCompat model >>= orSupportsDeveloperRole)
    }

-- JSON 小工具

obj :: [(Text, JsonValue)] -> JsonValue
obj = A.Object . objectFromList

str :: Text -> JsonValue
str = A.String

-- 工具

-- | 工具转换的设置，对应上游的 ConvertResponsesToolsOptions。
data ToolsOptions = ToolsOptions
  { toolsDefaultStrict :: Maybe Bool
  -- ^ 没有约束采样的函数工具的 strict 值；Nothing 表示发送 null（Codex）。上游默认 false。
  , toolsSupportsStrictMode :: !Bool
  -- ^ 为 False 时不发送 strict 字段。默认 True。
  , toolsSupportsGrammarTools :: !Bool
  -- ^ 是否把语法约束工具发成 custom 工具。默认 False。
  , toolsSearchResult :: !Bool
  -- ^ 作为 tool_search_output 的结果发送：每个工具带 defer_loading。
  }

-- | 上游不给设置时的默认值。
defaultToolsOptions :: ToolsOptions
defaultToolsOptions =
  ToolsOptions
    { toolsDefaultStrict = Just False
    , toolsSupportsStrictMode = True
    , toolsSupportsGrammarTools = False
    , toolsSearchResult = False
    }

-- | 把工具转换成请求的 tools 条目。工具要求的约束采样无法满足时失败。
convertResponsesTools :: ToolsOptions -> [Tool] -> Either Text [JsonValue]
convertResponsesTools options = traverse convertTool
  where
    deferLoading = [("defer_loading", A.Bool True) | toolsSearchResult options]
    convertTool tool = do
      grammar <- resolveGrammarConstrainedSampling tool (toolsSupportsGrammarTools options)
      case grammar of
        Just sampling ->
          Right . obj $
            [ ("type", "custom")
            , ("name", str (toolName tool))
            , ("description", str (toolDescription tool))
            , ( "format"
              , obj
                  [ ("type", "grammar")
                  , ("syntax", str (grammarSyntax (grammarFormat sampling)))
                  , ("definition", str (grammarDefinition sampling))
                  ]
              )
            ]
              ++ deferLoading
        Nothing -> do
          constrained <- resolveJsonSchemaStrictSampling tool (toolsSupportsStrictMode options) Nothing
          -- 上游的 resolveJsonSchemaStrictSampling 只返回 true 或 undefined，undefined 时用默认值。
          let strict = if constrained then Just True else toolsDefaultStrict options
          parameters <- either (Left . unsupportedReason) Right (getJsonSchemaToolParameters tool (strict == Just True))
          Right . obj $
            [ ("type", "function")
            , ("name", str (toolName tool))
            , ("description", str (toolDescription tool))
            , ("parameters", A.Object parameters)
            ]
              ++ deferLoading
              ++ [("strict", maybe A.Null A.Bool strict) | toolsSupportsStrictMode options]
    grammarSyntax OpenAILark = "lark"
    grammarSyntax OpenAIRegex = "regex"

-- 消息

-- | 请求的推理努力等级的起点。
data EffortBaseline
  = EffortBaselineNone
  -- ^ 每个 configuration_update 条目都放进 input。
  | EffortBaselineInitial
  -- ^ 第一个等级作为请求的 reasoning.effort，之后只在等级变化处放条目（Codex）。
  deriving (Eq, Show)

-- | 消息转换的设置，对应上游的 ConvertResponsesMessagesOptions。
data ConvertOptions = ConvertOptions
  { convGrammarToolInputProperties :: Map.Map Text Text
  -- ^ 语法约束工具的名字到它的输入属性。
  , convSupportsMidConvoSystemMessages :: !Bool
  -- ^ 后来的系统消息原地发送；否则折进开头的提示。
  , convSupportsAdditionalTools :: !Bool
  , convSupportsToolSearch :: !Bool
  , convToolOptions :: ToolsOptions
  , convConfigurationUpdateEffort :: Maybe Text
  -- ^ 正在生成的回复的努力等级。设置时等级以 configuration_update 条目发送，而不是改变
  -- reasoning.effort（那会让提示缓存失效）：每条带有记录等级的早先回复之前放一个，末尾放一个。
  , convEffortBaseline :: !EffortBaseline
  }

-- | 全部取默认值的设置。
defaultConvertOptions :: ConvertOptions
defaultConvertOptions =
  ConvertOptions
    { convGrammarToolInputProperties = Map.empty
    , convSupportsMidConvoSystemMessages = False
    , convSupportsAdditionalTools = False
    , convSupportsToolSearch = False
    , convToolOptions = defaultToolsOptions
    , convConfigurationUpdateEffort = Nothing
    , convEffortBaseline = EffortBaselineNone
    }

-- | 传输如何表达工具变化。
--
-- additional_tools 条目会累积：后来的条目新增工具并替换同名定义，但不能替换顶层工具，
-- 也不能移除工具。所以像 Codex 那样，每个工具都在 additional_tools 条目里声明，移除以文字告知。
-- 合成的 tool search 只能新增工具。没有对话中途的系统消息时没有地方锚定变化。
getResponsesToolSupport :: Bool -> Bool -> Bool -> TranscriptToolSupport
getResponsesToolSupport supportsMidConvoSystemMessages supportsAdditionalTools supportsToolSearch
  | supportsMidConvoSystemMessages && supportsAdditionalTools = ToolSupportChanges
  | supportsToolSearch = ToolSupportAdditions
  | otherwise = ToolSupportNone

-- 第二个及以后的 additional_tools 条目之前的说明。没有它，宣布过移除之后模型会把最新的条目
-- 当作完整的工具集；重申仍不可用的工具让小模型不再调用它们。
renderIncrementalToolsNotice :: [Text] -> Text
renderIncrementalToolsNotice unavailable
  | null unavailable = notice
  | otherwise = notice <> "\nStill unavailable: " <> T.intercalate ", " unavailable <> "."
  where
    notice =
      "This is an incremental tools update. Previously declared tools remain available unless explicitly marked unavailable. A tool declared again here is available again, and its latest definition replaces the earlier one."

renderToolRemovalNotice :: [Text] -> Text
renderToolRemovalNotice names =
  "The following tools are no longer available. Do not call them:\n" <> T.intercalate "\n" ["- " <> name | name <- names]

-- | 一次请求的 input、顶层 tools 与请求的起始努力等级。
data PreparedPrompt = PreparedPrompt
  { promptInput :: [JsonValue]
  , promptTools :: [JsonValue]
  , promptEffortBaseline :: Maybe Text
  -- ^ 起点为 EffortBaselineInitial 时，第一个努力等级。
  }

-- | 渲染回放用的 input 条目，Codex 的 WebSocket 续接用它。组装请求用『prepareResponsesPrompt』。
convertResponsesMessages :: ResponsesTarget -> TranscriptContext -> Set.Set Text -> ConvertOptions -> Either Text [JsonValue]
convertResponsesMessages target context allowedToolCallProviders options =
  renderedInput <$> renderResponsesTranscript target context allowedToolCallProviders options

-- | 把由转录得出的工具声明与努力等级变化一致地放进 input 与顶层请求字段。
prepareResponsesPrompt :: ResponsesTarget -> TranscriptContext -> Set.Set Text -> ConvertOptions -> Either Text PreparedPrompt
prepareResponsesPrompt target context allowedToolCallProviders options = do
  rendered <- renderResponsesTranscript target context allowedToolCallProviders options
  tools <- convertResponsesTools (convToolOptions options) (renderedRequestTools rendered)
  pure
    PreparedPrompt
      { promptInput = renderedInput rendered
      , promptTools = tools
      , promptEffortBaseline = renderedEffortBaseline rendered
      }

data Rendered = Rendered
  { renderedInput :: [JsonValue]
  , renderedRequestTools :: [Tool]
  , renderedEffortBaseline :: Maybe Text
  }

-- 渲染过程的状态。
data RenderState = RenderState
  { rsItems :: [JsonValue]
  -- ^ 反序的 input 条目。
  , rsMsgIndex :: !Int
  , rsSourceIndex :: !Int
  , rsSystemIndex :: !Int
  , rsDeclaredAdditionalTools :: !Bool
  , rsUnavailable :: [Text]
  -- ^ 宣布过移除、之后没再声明的工具，按加入的顺序。
  , rsEffortBaseline :: Maybe Text
  , rsPreviousEffort :: Maybe Text
  }

push :: JsonValue -> RenderState -> RenderState
push item st = st {rsItems = item : rsItems st}

renderResponsesTranscript :: ResponsesTarget -> TranscriptContext -> Set.Set Text -> ConvertOptions -> Either Text Rendered
renderResponsesTranscript target context allowedToolCallProviders options = do
  let normalized = transcriptMessages (resolveTranscript (convSupportsMidConvoSystemMessages options) context)
      transformed =
        transformMessagesWithSource
          (targetInput target)
          (targetProvider target)
          (targetApi target)
          (targetModelId target)
          (Just normalizeToolCallId)
          0
          normalized
      toolSupport =
        getResponsesToolSupport
          (convSupportsMidConvoSystemMessages options)
          (convSupportsAdditionalTools options)
          (convSupportsToolSearch options)
      transcriptTools = resolveTranscriptTools normalized toolSupport
      instructionRole :: Text
      instructionRole = if targetReasoning target && targetSupportsDeveloperRole target then "developer" else "system"
      initial = RenderState [] 0 0 0 False [] Nothing Nothing
  final <- foldM (step toolSupport transcriptTools instructionRole) initial transformed
  let finished = case convConfigurationUpdateEffort options of
        Just effort -> pushConfigurationUpdate effort final
        Nothing -> final
  pure
    Rendered
      { renderedInput = reverse (rsItems finished)
      , renderedRequestTools = requestTools transcriptTools
      , renderedEffortBaseline = rsEffortBaseline finished
      }
  where
    grammarProperties = convGrammarToolInputProperties options

    normalizeToolCallId :: AssistantMessage -> Text -> Text
    normalizeToolCallId source toolCallId
      | not (targetProvider target `Set.member` allowedToolCallProviders) = normalizeIdPart toolCallId
      | not ("|" `T.isInfixOf` toolCallId) = normalizeIdPart toolCallId
      | otherwise =
          let (callId, itemId) = splitToolCallId toolCallId
              itemIdText = fromMaybe "" itemId
              isForeignToolCall = amProvider source /= targetProvider target || amApi source /= targetApi target
              candidate = if isForeignToolCall then buildForeignResponsesItemId itemIdText else normalizeIdPart itemIdText
              -- Responses API 要求条目 id 以 "fc" 开头。
              normalizedItemId = if "fc_" `T.isPrefixOf` candidate then candidate else normalizeIdPart ("fc_" <> candidate)
           in normalizeIdPart callId <> "|" <> normalizedItemId

    pushConfigurationUpdate :: Text -> RenderState -> RenderState
    pushConfigurationUpdate effort st = case convEffortBaseline options of
      EffortBaselineInitial
        | rsPreviousEffort st == Just effort -> st
        | otherwise ->
            let st' = st {rsPreviousEffort = Just effort}
             in case rsEffortBaseline st' of
                  Nothing -> st' {rsEffortBaseline = Just effort}
                  Just _ -> push (configurationUpdate effort) st'
      EffortBaselineNone -> push (configurationUpdate effort) st

    configurationUpdate effort = obj [("type", "configuration_update"), ("reasoning", obj [("effort", str effort)])]

    -- 工具新增。返回新的状态；不需要锚定时原样返回。
    appendSystemToolAdditions toolSupport instructionRole message seed st0 = do
      let tools = smToolsAdded message
          names = map toolName tools
          st = st0 {rsUnavailable = filter (`notElem` names) (rsUnavailable st0)}
      if null tools
        then Right st
        else case toolSupport of
          ToolSupportChanges -> do
            converted <- convertResponsesTools (convToolOptions options) tools
            let withNotice =
                  if rsDeclaredAdditionalTools st
                    then push (obj [("role", str instructionRole), ("content", str (renderIncrementalToolsNotice (rsUnavailable st)))]) st
                    else st
            Right . push (obj [("type", "additional_tools"), ("role", "developer"), ("tools", A.toJSON converted)]) $
              withNotice {rsDeclaredAdditionalTools = True}
          ToolSupportAdditions -> do
            converted <- convertResponsesTools (convToolOptions options) {toolsSearchResult = True} tools
            let callId = "pi_tool_load_" <> shortHash (seed <> ":" <> T.intercalate "," names)
                searchCall =
                  obj
                    [ ("type", "tool_search_call")
                    , ("call_id", str callId)
                    , ("execution", "client")
                    , ("status", "completed")
                    , ("arguments", obj [("query", str (T.intercalate " " names)), ("limit", A.toJSON (length names))])
                    ]
                searchOutput =
                  obj
                    [ ("type", "tool_search_output")
                    , ("call_id", str callId)
                    , ("execution", "client")
                    , ("status", "completed")
                    , ("tools", A.toJSON converted)
                    ]
            Right (push searchOutput (push searchCall st))
          ToolSupportNone -> Right st

    step toolSupport transcriptTools instructionRole st message = do
      let isLeadingSystemMessage = rsSourceIndex st == 0 && messageRole message == "system"
          st0 = st {rsSourceIndex = rsSourceIndex st + 1}
      result <- case message of
        MSystem system -> Just <$> renderSystem toolSupport transcriptTools instructionRole isLeadingSystemMessage system st0
        MUser user -> Right (renderUser user st0)
        MAssistant assistant -> renderAssistant assistant st0
        MToolResult result -> Just <$> renderToolResult result st0
        MCustom {} -> Right (Just st0)
      -- 上游用 continue 跳过的消息不推进 msgIndex。
      pure $ case result of
        Nothing -> st0
        Just st'
          | isLeadingSystemMessage -> st'
          | otherwise -> st' {rsMsgIndex = rsMsgIndex st' + 1}

    renderSystem toolSupport transcriptTools instructionRole isLeading message st = do
      -- transformMessages 保持系统消息的顺序，所以它们的位置与转录一致。
      let anchorsToolChanges = rsSystemIndex st >= foldedSystemMessages transcriptTools
          st1 = st {rsSystemIndex = rsSystemIndex st + 1}
      st2 <-
        if anchorsToolChanges
          then appendSystemToolAdditions toolSupport instructionRole message ("system:" <> T.pack (show (rsMsgIndex st))) st1
          else Right st1
      let base = if isLeading then getSystemMessageText message else renderSystemMessageUpdate message
          -- 重定义是同名的移除加新增，只宣布真正的移除。
          added = map toolName (smToolsAdded message)
          removed = [refName ref | ref <- smToolsRemoved message, refName ref `notElem` added]
          parts = base : [renderToolRemovalNotice removed | anchorsToolChanges, not (null removed)]
          st3 =
            if anchorsToolChanges
              then st2 {rsUnavailable = foldl' (\acc name -> if name `elem` acc then acc else acc ++ [name]) (rsUnavailable st2) removed}
              else st2
          content = T.intercalate "\n\n" (filter (not . T.null) parts)
      pure $
        if T.null content
          then st3
          else push (obj [("role", str instructionRole), ("content", str (sanitizeSurrogates content))]) st3

    renderUser message st = case umContent message of
      UserText value -> Just (push (obj [("role", "user"), ("content", A.toJSON [inputText value])]) st)
      UserBlocks [] -> Nothing
      UserBlocks blocks -> Just (push (obj [("role", "user"), ("content", A.toJSON (map userBlock blocks))]) st)
      where
        userBlock (UText block) = inputText (txText block)
        userBlock (UImage image) = inputImage image

    renderAssistant message st = do
      let isSameProviderAndApi = amProvider message == targetProvider target && amApi message == targetApi target
          isSameModel = isSameProviderAndApi && amModel message == targetModelId target
          isDifferentModel = isSameProviderAndApi && amModel message /= targetModelId target
      (_, reversedOutput) <- foldM (renderBlock isSameModel isDifferentModel (rsMsgIndex st)) (0 :: Int, []) (amContent message)
      let output = reverse reversedOutput
      if null output
        then Right Nothing
        else do
          let st' = case (convConfigurationUpdateEffort options, amProviderThinkingLevel message) of
                (Just _, Just level) | isSameModel -> pushConfigurationUpdate level st
                _ -> st
          Right (Just (foldl' (flip push) st' output))

    renderBlock isSameModel isDifferentModel msgIndex (textBlockIndex, acc) = \case
      AThinking block -> case thSignature block of
        Just signature | not (T.null signature) -> case A.eitherDecodeStrict (TE.encodeUtf8 signature) of
          Right item -> Right (textBlockIndex, item : acc)
          Left err -> Left ("Invalid reasoning item in thinking signature: " <> T.pack err)
        _ -> Right (textBlockIndex, acc)
      AText block -> do
        let parsed = parseTextSignature (txSignature block)
            fallbackMessageId
              | textBlockIndex == 0 = "msg_pi_" <> T.pack (show msgIndex)
              | otherwise = "msg_pi_" <> T.pack (show msgIndex) <> "_" <> T.pack (show textBlockIndex)
            -- OpenAI 要求 id 至多 64 个字符。
            messageId = case sigId <$> parsed of
              Just candidate
                | T.null candidate -> fallbackMessageId
                | utf16Length candidate > 64 -> "msg_" <> shortHash candidate
                | otherwise -> candidate
              Nothing -> fallbackMessageId
            item =
              obj $
                [ ("type", "message")
                , ("role", "assistant")
                , ("content", A.toJSON [obj [("type", "output_text"), ("text", str (sanitizeSurrogates (txText block))), ("annotations", A.toJSON ([] :: [JsonValue]))]])
                , ("status", "completed")
                , ("id", str messageId)
                ]
                  ++ [("phase", str phase) | Just phase <- [parsed >>= sigPhase]]
        Right (textBlockIndex + 1, item : acc)
      AToolCall call -> do
        let (callId, itemIdRaw) = splitToolCallId (tcId call)
            customInputProperty = Map.lookup (tcName call) grammarProperties
            itemIdPrefix = if isJust customInputProperty then "ctc_" else "fc_"
            -- 来自同一提供商另一个模型的消息不带条目 id，避免 OpenAI 校验它与 rs_ 推理条目的配对；
            -- 与回放类型不符的 id 也丢掉：function_call 的 id 是 fc_*，custom_tool_call 的是 ctc_*。
            itemId = case itemIdRaw of
              Just candidate | not isDifferentModel, itemIdPrefix `T.isPrefixOf` candidate -> Just candidate
              _ -> Nothing
            -- 总是以 completed 回放：OpenAI 返回的工具调用带这个状态，缺了它，Codex WebSocket
            -- 断开后重发的完整历史与服务端保存的不一致，GPT-6.2 起会丢弃其后的推理（#12367）。
            replayed =
              [("id", str value) | Just value <- [itemId]]
                ++ [ ("call_id", str callId)
                   , ("name", str (tcName call))
                   , ("status", "completed")
                   ]
                ++ [("namespace", str namespace) | isSameModel, Just namespace <- [tcNamespace call]]
        item <- case customInputProperty of
          Just property -> do
            input <- getGrammarToolInput (tcName call) (tcArguments call) property
            Right (obj ([("type", "custom_tool_call")] ++ replayed ++ [("input", str (sanitizeSurrogates input))]))
          Nothing ->
            Right (obj ([("type", "function_call")] ++ replayed ++ [("arguments", str (jsonStringify (A.Object (tcArguments call))))]))
        Right (textBlockIndex, item : acc)

    renderToolResult message st = do
      let (callId, _) = splitToolCallId (trToolCallId message)
          output = convertToolResultOutput (targetInput target) (trContent message)
          kind :: Text
          kind = if Map.member (trToolName message) grammarProperties then "custom_tool_call_output" else "function_call_output"
      Right (push (obj [("type", str kind), ("call_id", str callId), ("output", output)]) st)

-- 工具结果的输出：纯文字，或者模型接受图片时的文字与图片条目。
convertToolResultOutput :: [Modality] -> [UserContentBlock] -> JsonValue
convertToolResultOutput input content
  | null images || ImageModality `notElem` input =
      str . sanitizeSurrogates $
        if hasText
          then textResult
          else if not (null images) then "(see attached image)" else "(no tool output)"
  | otherwise =
      A.toJSON $
        [inputText textResult | hasText] ++ map inputImage images
  where
    textResult = T.intercalate "\n" [txText block | UText block <- content]
    images = [image | UImage image <- content]
    hasText = not (T.null (jsTrim textResult))

inputText :: Text -> JsonValue
inputText value = obj [("type", "input_text"), ("text", str (sanitizeSurrogates value))]

inputImage :: ImageContent -> JsonValue
inputImage image =
  obj
    [ ("type", "input_image")
    , ("detail", "auto")
    , ("image_url", str ("data:" <> icMimeType image <> ";base64," <> icData image))
    ]

-- 工具调用 id 按第一个竖线拆成调用 id 与条目 id，对应上游的 id.split("|") 取前两段。
splitToolCallId :: Text -> (Text, Maybe Text)
splitToolCallId toolCallId = case T.splitOn "|" toolCallId of
  (callId : itemId : _) -> (callId, Just itemId)
  _ -> (toolCallId, Nothing)

-- 把 id 的一段清理成 [a-zA-Z0-9_-]，至多 64 个字符，去掉末尾的下划线。
-- 上游的正则按 UTF-16 码元匹配，所以补充平面的字符变成两个下划线。
normalizeIdPart :: Text -> Text
normalizeIdPart part = T.dropWhileEnd (== '_') (T.take 64 (T.concatMap sanitize part))
  where
    sanitize c
      | isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-' = T.singleton c
      | ord c > 0xFFFF = "__"
      | otherwise = "_"

-- 来自其他提供商或 API 的条目 id 换成确定的短哈希。
buildForeignResponsesItemId :: Text -> Text
buildForeignResponsesItemId itemId = T.take 64 ("fc_" <> shortHash itemId)

-- 文本签名与标识

-- | 文本块签名里的消息 id 与阶段。
data TextSignature = TextSignature
  { sigId :: !Text
  , sigPhase :: Maybe Text
  -- ^ "commentary" 或 "final_answer"。
  }
  deriving (Eq, Show)

-- | 解析文本签名：第 1 版是 JSON {v: 1, id, phase?}；更早的签名就是 id 本身。
parseTextSignature :: Maybe Text -> Maybe TextSignature
parseTextSignature Nothing = Nothing
parseTextSignature (Just signature)
  | T.null signature = Nothing
  | "{" `T.isPrefixOf` signature
  , Right (A.Object parsed) <- A.eitherDecodeStrict (TE.encodeUtf8 signature)
  , jsonLookup "v" parsed == Just (A.Number 1)
  , Just (A.String messageId) <- jsonLookup "id" parsed =
      Just (TextSignature messageId (knownPhase parsed))
  | otherwise = Just (TextSignature signature Nothing)
  where
    knownPhase :: JsonObject -> Maybe Text
    knownPhase parsed = case jsonLookup "phase" parsed of
      Just (A.String phase) | phase `elem` ["commentary", "final_answer"] -> Just phase
      _ -> Nothing

-- | 第 1 版文本签名。键的顺序与上游的 JSON.stringify 一致：v、id、phase。
encodeTextSignatureV1 :: Text -> Maybe Text -> Text
encodeTextSignatureV1 messageId phase =
  "{\"v\":1,\"id\":"
    <> jsStringLiteral messageId
    <> maybe "" (\value -> ",\"phase\":" <> jsStringLiteral value) (phase >>= nonEmpty)
    <> "}"
  where
    nonEmpty value = if T.null value then Nothing else Just value
