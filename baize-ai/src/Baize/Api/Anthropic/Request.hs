{-# LANGUAGE DataKinds #-}

-- Anthropic Messages 的请求体，对应上游 api/anthropic-messages.ts 的 buildParams、convertMessages、
-- convertTools、getBetaFeatures 与 insertThinkingLevelMessages。
--
-- 这里只有纯函数：给定模型、转录与选项，算出发往 POST /v1/messages 的 JSON 请求体。请求体里带着
-- betas 字段，与上游交给 SDK 的 params 相同；发送时再把它移到 anthropic-beta 请求头。
module Baize.Api.Anthropic.Request
  ( -- * 兼容性
    AnthropicCompat (..)
  , anthropicCompat
    -- * 缓存标记
  , CacheControl (..)
  , cacheControlFor
  , cacheControlValue
    -- * 工具名与工具调用 id
  , claudeCodeVersion
  , toClaudeCodeName
  , fromClaudeCodeName
  , normalizeToolCallId
    -- * 线格式文本
  , effortText
  , effortFromText
  , thinkingDisplayText
    -- * 消息转换
  , ConvertSettings (..)
  , WireMessage (..)
  , WireContent (..)
  , ConvertedMessage (..)
  , convertMessages
  , wireMessageValue
    -- * 请求体
  , BuildInput (..)
  , BuiltParams (..)
  , buildParams
  , deferredToolPlaceholder
  ) where

import Baize.Api (ApiKind (AnthropicMessages))
import Baize.Compat
import Baize.ConstrainedSampling
  ( UnsupportedStrictSchema (..)
  , UnsupportedStrictSchemaKeywordCheck
  , getJsonSchemaToolParameters
  , prefersJsonSchemaStrictSampling
  , resolveJsonSchemaStrictSampling
  )
import Baize.Json
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..))
import Baize.Options
import Baize.Text (getSystemMessageText, renderSystemMessageUpdate, sanitizeSurrogates)
import Baize.Transcript (getCurrentTools, getInitialSystemMessage)
import Baize.TransformMessages (SplitErrorToolResult (..), splitErrorToolResultImages, transformMessages)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (find, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- 兼容性

-- | 解析好默认值的兼容性设置，对应上游的 getAnthropicCompat。
data AnthropicCompat = AnthropicCompat
  { acEagerToolInputStreaming :: !Bool
  , acLongCacheRetention :: !Bool
  , acSessionAffinityHeaders :: !Bool
  , acSessionAffinityFormat :: Maybe SessionAffinityFormat
  , acCacheControlOnTools :: !Bool
  , acTemperature :: !Bool
  , acAllowEmptySignature :: !Bool
  , acStrictTools :: !Bool
  , acMidConvoSystemMessages :: !Bool
  , acMidConvoToolChanges :: !Bool
  , acMessageThreads :: !Bool
  , acForceAdaptiveThinking :: !Bool
  -- ^ compat.forceAdaptiveThinking 显式为 true。
  , acMidConvoEffort :: !Bool
  -- ^ compat.supportsMidConvoEffort 显式为 true。
  , acAllowedFallbackModels :: [AnthropicAllowedFallbackModel]
  }

-- | 由模型的兼容性覆盖与网址得出各开关。
anthropicCompat :: Model 'AnthropicMessages -> AnthropicCompat
anthropicCompat model =
  AnthropicCompat
    { acEagerToolInputStreaming = flag anSupportsEagerToolInputStreaming True
    , acLongCacheRetention = flag anSupportsLongCacheRetention True
    , acSessionAffinityHeaders = flag anSendSessionAffinityHeaders isOpenRouter
    , acSessionAffinityFormat = case compat >>= anSessionAffinityFormat of
        Just format -> Just format
        Nothing -> if isOpenRouter then Just SAFOpenRouter else Nothing
    , acCacheControlOnTools = flag anSupportsCacheControlOnTools True
    , acTemperature = flag anSupportsTemperature True
    , acAllowEmptySignature = flag anAllowEmptySignature False
    , acStrictTools = flag anSupportsStrictTools False
    , acMidConvoSystemMessages = flag anSupportsMidConvoSystemMessages False
    , acMidConvoToolChanges = flag anSupportsMidConvoToolChanges False
    , -- 丢弃未知请求字段的网关会把 continue 悄悄变成没有先前对话的请求，所以默认只在 Anthropic
      -- 自己的端点上使用消息线程。
      acMessageThreads = flag anSupportsMessageThreads ("api.anthropic.com" `T.isInfixOf` baseUrl)
    , acForceAdaptiveThinking = (compat >>= anForceAdaptiveThinking) == Just True
    , acMidConvoEffort = (compat >>= anSupportsMidConvoEffort) == Just True
    , acAllowedFallbackModels = fromMaybe [] (compat >>= anAllowedFallbackModels)
    }
  where
    compat = modelCompat model
    baseUrl = modelBaseUrlOf model
    isOpenRouter = modelProviderOf model == "openrouter" || "openrouter.ai" `T.isInfixOf` baseUrl
    flag field fallback = fromMaybe fallback (compat >>= field)

-- 缓存标记

-- | 提示缓存的断点标记：{type: "ephemeral"}，长保留时带 ttl: "1h"。
newtype CacheControl = CacheControl {ccLongTtl :: Bool}
  deriving (Eq, Show)

-- | 缓存保留偏好对应的标记；none 时不加标记。
cacheControlFor :: AnthropicCompat -> CacheRetention -> Maybe CacheControl
cacheControlFor compat = \case
  CacheNone -> Nothing
  CacheShort -> Just (CacheControl False)
  CacheLong -> Just (CacheControl (acLongCacheRetention compat))

-- | 标记的线格式。
cacheControlValue :: CacheControl -> JsonValue
cacheControlValue (CacheControl long) =
  A.Object (objectFromList ([("type", "ephemeral")] ++ [("ttl", "1h") | long]))

-- 工具名与工具调用 id

-- | 用 OAuth 令牌时模仿的 Claude Code 版本。
claudeCodeVersion :: Text
claudeCodeVersion = "2.1.322"

-- Claude Code 2.x 的工具名（规范大小写）。
claudeCodeTools :: [Text]
claudeCodeTools =
  [ "Read"
  , "Write"
  , "Edit"
  , "Bash"
  , "Grep"
  , "Glob"
  , "AskUserQuestion"
  , "EnterPlanMode"
  , "ExitPlanMode"
  , "KillShell"
  , "NotebookEdit"
  , "Skill"
  , "Task"
  , "TaskOutput"
  , "TodoWrite"
  , "WebFetch"
  , "WebSearch"
  ]

-- | 与某个 Claude Code 工具名只差大小写时换成它的规范写法，否则原样返回。
toClaudeCodeName :: Text -> Text
toClaudeCodeName name = fromMaybe name (find ((== T.toLower name) . T.toLower) claudeCodeTools)

-- | 把回复里的工具名换回当前工具里只差大小写的那个名字；没有这样的工具时原样返回。
fromClaudeCodeName :: [Tool] -> Text -> Text
fromClaudeCodeName tools name = maybe name toolName (find ((== T.toLower name) . T.toLower . toolName) tools)

-- | 把工具调用 id 改写成 Anthropic 接受的形式：[a-zA-Z0-9_-]，至多 64 个字符。
-- 上游的正则按 UTF-16 码元替换，所以 BMP 之外的字符变成两个下划线。
normalizeToolCallId :: Text -> Text
normalizeToolCallId = T.take 64 . T.concatMap replace
  where
    replace c
      | isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-' = T.singleton c
      | c > '\xFFFF' = "__"
      | otherwise = "_"

-- 线格式文本

-- | 努力等级的线格式。
effortText :: AnthropicEffort -> Text
effortText = \case
  EffortLow -> "low"
  EffortMedium -> "medium"
  EffortHigh -> "high"
  EffortXhigh -> "xhigh"
  EffortMax -> "max"

-- | 解析努力等级；不认识的值为 Nothing。
effortFromText :: Text -> Maybe AnthropicEffort
effortFromText value = find ((== value) . effortText) [minBound .. maxBound]

-- | 思考内容返回形式的线格式。
thinkingDisplayText :: AnthropicThinkingDisplay -> Text
thinkingDisplayText = \case
  ThinkingSummarized -> "summarized"
  ThinkingOmitted -> "omitted"

-- 消息转换

-- | 消息转换的设置。
data ConvertSettings = ConvertSettings
  { csOAuth :: !Bool
  -- ^ 工具名换成 Claude Code 的写法。
  , csCacheControl :: Maybe CacheControl
  -- ^ 加在最后一条用户或系统消息上的缓存标记。
  , csAllowEmptySignature :: !Bool
  , csManagedProvider :: Maybe Text
  -- ^ 按消息设定努力等级时，只回放这个提供商的助手消息的等级。
  , csToolDefinitions :: Maybe ([Tool] -> Either Text [JsonObject])
  -- ^ 原生工具变更时把系统消息的新增工具转成 tool_addition 块；否则为 Nothing。
  }

-- | 发往线上的一条消息。
data WireMessage = WireMessage
  { wmRole :: !Text
  , wmContent :: !WireContent
  , wmEffort :: Maybe AnthropicEffort
  -- ^ 努力标记消息的 output_config.effort。
  }

-- | 消息内容：字符串或块列表。
data WireContent = WireText !Text | WireBlocks ![JsonObject]

-- | 一条转换好的消息，以及它作为助手回复时当时使用的努力等级。
data ConvertedMessage = ConvertedMessage
  { cmMessage :: !WireMessage
  , cmAssistantEffort :: Maybe AnthropicEffort
  }

-- | 消息的线格式。
wireMessageValue :: WireMessage -> JsonValue
wireMessageValue message =
  A.Object . objectFromList $
    [ ("role", A.String (wmRole message))
    , ( "content"
      , case wmContent message of
          WireText value -> A.String value
          WireBlocks blocks -> A.toJSON (map A.Object blocks)
      )
    ]
      ++ [("output_config", A.object [("effort", A.String (effortText effort))]) | Just effort <- [wmEffort message]]

-- 由键值表造一个块。
block :: [(Text, JsonValue)] -> JsonObject
block = objectFromList

textBlock :: Text -> JsonObject
textBlock value = block [("type", "text"), ("text", A.String (sanitizeSurrogates value))]

imageBlock :: ImageContent -> JsonObject
imageBlock image =
  block
    [ ("type", "image")
    , ("source", A.object [("type", "base64"), ("media_type", A.String (icMimeType image)), ("data", A.String (icData image))])
    ]

-- 工具结果的内容：只有文本时是用换行连接的字符串，有图片时是块列表（只有图片时补一段占位文字）。
contentValue :: [UserContentBlock] -> JsonValue
contentValue content
  | not (any isImage content) = A.String (sanitizeSurrogates (T.intercalate "\n" [txText t | UText t <- content]))
  | otherwise =
      let blocks = map convert content
          withText = if any isText content then blocks else textBlock "(see attached image)" : blocks
       in A.toJSON (map A.Object withText)
  where
    isImage UImage {} = True
    isImage UText {} = False
    isText = not . isImage
    convert (UText t) = textBlock (txText t)
    convert (UImage image) = imageBlock image

blankText :: Text -> Bool
blankText = T.null . T.strip

-- | 把变换过的消息转成线上的消息。
--
-- 后来的系统消息被扣住，放到下一条实际发送的助手消息之前（或转录末尾）：Anthropic 要求
-- tool_result 紧跟它的 tool_use，夹在中间的系统消息会被拒绝；转换后为空的助手消息被丢弃，
-- 扣过它们才不会让更新落到用户消息之前。结果是放在用户消息之前的更新在线上出现在它之后。
convertMessages :: ConvertSettings -> [Message] -> Either Text [ConvertedMessage]
convertMessages settings messages = addCacheControl <$> go messages [] []
  where
    -- acc 是反序的已发送消息，pending 是按序扣住的系统消息。
    go [] acc pending = Right (reverse acc ++ pending)
    go (message : rest) acc pending = case message of
      MSystem system -> do
        blocks <- systemBlocks system
        go rest acc (if null blocks then pending else pending ++ [plain (WireMessage "system" (WireBlocks blocks) Nothing)])
      MUser user -> go rest (maybe acc (\m -> plain m : acc) (userMessage user)) pending
      MAssistant assistant -> case assistantBlocks assistant of
        [] -> go rest acc pending
        blocks ->
          let converted = ConvertedMessage (WireMessage "assistant" (WireBlocks blocks) Nothing) (assistantEffort assistant)
           in go rest (converted : reverse pending ++ acc) []
      MToolResult _ ->
        let (results, rest') = span isToolResult (message : rest)
         in go rest' (plain (toolResultsMessage [r | MToolResult r <- results]) : acc) pending
      MCustom _ _ -> go rest acc pending

    plain wire = ConvertedMessage wire Nothing
    isToolResult MToolResult {} = True
    isToolResult _ = False
    claudeName name = if csOAuth settings then toClaudeCodeName name else name

    systemBlocks system = do
      let rendered = renderSystemMessageUpdate system
          textBlocks = [textBlock rendered | not (T.null rendered)]
      toolBlocks <- case csToolDefinitions settings of
        Nothing -> Right []
        Just convertDefinitions -> do
          let added = smToolsAdded system
              -- 同名的新定义替换旧定义，不需要移除。
              redefined = Set.fromList (map toolName added)
              removals =
                [ block [("type", "tool_removal"), ("tool", A.object [("type", "tool_reference"), ("name", A.String (claudeName (refName ref)))])]
                | ref <- smToolsRemoved system
                , not (refName ref `Set.member` redefined)
                ]
          definitions <- convertDefinitions added
          let additions =
                [ block [("type", "tool_addition"), ("tool", A.object [("type", "tool_definition"), ("definition", A.Object definition)])]
                | definition <- definitions
                ]
          Right (removals ++ additions)
      Right (textBlocks ++ toolBlocks)

    userMessage user = case umContent user of
      UserText value
        | blankText value -> Nothing
        | otherwise -> Just (WireMessage "user" (WireText (sanitizeSurrogates value)) Nothing)
      UserBlocks content ->
        case [converted | item <- content, Just converted <- [userBlock item]] of
          [] -> Nothing
          blocks -> Just (WireMessage "user" (WireBlocks blocks) Nothing)
    userBlock = \case
      UText t
        | blankText (txText t) -> Nothing
        | otherwise -> Just (textBlock (txText t))
      UImage image -> Just (imageBlock image)

    assistantBlocks assistant = mapMaybe assistantBlock (amContent assistant)
    assistantBlock = \case
      AText t
        | blankText (txText t) -> Nothing
        | otherwise -> Just (textBlock (txText t))
      AThinking thinking
        -- 被屏蔽的思考：把不透明载荷作为 redacted_thinking 回传。
        | thRedacted thinking -> Just (block ([("type", "redacted_thinking")] ++ [("data", A.String s) | Just s <- [thSignature thinking]]))
        | blankText (thText thinking) && not hasSignature -> Nothing
        -- 签名缺失（例如流被中断）时转成纯文本；有的兼容提供商发出并接受空签名，标记过的模型保留思考块。
        | not hasSignature ->
            Just $
              if csAllowEmptySignature settings
                then thinkingBlock ""
                else textBlock (thText thinking)
        | otherwise -> Just (thinkingBlock (fromMaybe "" (thSignature thinking)))
        where
          hasSignature = maybe False (not . blankText) (thSignature thinking)
          thinkingBlock signature =
            block [("type", "thinking"), ("thinking", A.String (sanitizeSurrogates (thText thinking))), ("signature", A.String signature)]
      AToolCall call ->
        Just (block [("type", "tool_use"), ("id", A.String (tcId call)), ("name", A.String (claudeName (tcName call))), ("input", A.Object (tcArguments call))])

    assistantEffort assistant = do
      provider <- csManagedProvider settings
      if amApi assistant == "anthropic-messages" && amProvider assistant == provider
        then amProviderThinkingLevel assistant >>= effortFromText
        else Nothing

    -- 连续的工具结果放进同一条用户消息（z.ai 的 Anthropic 端点需要）。Anthropic 拒绝出错结果里
    -- 除文本以外的内容，所以它们的图片放在这一轮全部工具结果之后。
    toolResultsMessage results =
      let converted = map convertResult results
       in WireMessage "user" (WireBlocks (map fst converted ++ concatMap snd converted)) Nothing
    convertResult result = case splitErrorToolResultImages result of
      Nothing -> (toolResultBlock result (trContent result), [])
      Just split ->
        ( toolResultBlock result (splitContent split)
        , textBlock (splitCaption split) : map imageBlock (splitImages split)
        )
    toolResultBlock result content =
      block
        [ ("type", "tool_result")
        , ("tool_use_id", A.String (trToolCallId result))
        , ("content", contentValue content)
        , ("is_error", A.Bool (trIsError result))
        ]

    -- 在最后一条用户或系统消息上加缓存标记，缓存对话历史。
    addCacheControl converted = case (csCacheControl settings, reverse converted) of
      (Just cacheControl, lastMessage : earlier)
        | wmRole (cmMessage lastMessage) `elem` ["user", "system"] ->
            reverse (lastMessage {cmMessage = (cmMessage lastMessage) {wmContent = marked cacheControl (wmContent (cmMessage lastMessage))}} : earlier)
      _ -> converted
    marked cacheControl = \case
      WireText value -> WireBlocks [block [("type", "text"), ("text", A.String value), ("cache_control", cacheControlValue cacheControl)]]
      WireBlocks blocks -> case reverse blocks of
        lastBlock : earlier
          | jsonLookup "type" lastBlock `elem` map (Just . A.String) ["text", "image", "tool_result", "tool_addition", "tool_removal"] ->
              WireBlocks (reverse (KeyMap.insert "cache_control" (cacheControlValue cacheControl) lastBlock : earlier))
        _ -> WireBlocks blocks

-- 在每条带等级的历史助手消息之前插入它当时的努力标记，并在末尾加上本次的标记。
insertThinkingLevelMessages :: AnthropicEffort -> [ConvertedMessage] -> [WireMessage]
insertThinkingLevelMessages activeEffort converted =
  concatMap withMarker converted ++ [marker activeEffort]
  where
    withMarker message = maybe [] (pure . marker) (cmAssistantEffort message) ++ [cmMessage message]
    marker effort = WireMessage "system" (WireBlocks []) (Just effort)

-- 工具定义

-- 工具转换的设置。
data ToolSettings = ToolSettings
  { tsOAuth :: !Bool
  , tsEagerInputStreaming :: !Bool
  , tsStrictTools :: !Bool
  , tsDisablePreferredStrict :: !Bool
  }

-- Anthropic 的严格工具对整个请求返回 400 的关键字。
-- https://platform.claude.com/docs/en/build-with-claude/structured-outputs#json-schema-limitations
anthropicStrictUnsupportedKeywords :: Set.Set Text
anthropicStrictUnsupportedKeywords =
  Set.fromList
    [ "minimum"
    , "maximum"
    , "exclusiveMinimum"
    , "exclusiveMaximum"
    , "multipleOf"
    , "maxItems"
    , "uniqueItems"
    , "minContains"
    , "maxContains"
    , "minProperties"
    , "maxProperties"
    ]

anthropicStrictStringFormats :: Set.Set Text
anthropicStrictStringFormats =
  Set.fromList ["date-time", "time", "date", "duration", "email", "hostname", "uri", "ipv4", "ipv6", "uuid"]

isAnthropicStrictUnsupportedKeyword :: UnsupportedStrictSchemaKeywordCheck
isAnthropicStrictUnsupportedKeyword key value
  | key `Set.member` anthropicStrictUnsupportedKeywords = True
  | key == "minItems" = value /= A.Number 0 && value /= A.Number 1
  | key == "format" = case value of
      A.String format -> not (format `Set.member` anthropicStrictStringFormats)
      _ -> True
  | otherwise = False

-- 一个工具是否以严格模式发送。会话里严格工具被拒绝过时，prefer 的工具直接按非严格发送。
toolIsStrict :: ToolSettings -> Tool -> Either Text Bool
toolIsStrict settings tool
  | tsDisablePreferredStrict settings && prefersJsonSchemaStrictSampling tool = Right False
  | otherwise = resolveJsonSchemaStrictSampling tool (tsStrictTools settings) (Just isAnthropicStrictUnsupportedKeyword)

-- 把工具转成 Anthropic 的工具定义；缓存标记加在最后一个工具上。
convertTools :: ToolSettings -> Maybe CacheControl -> [Tool] -> Either Text [JsonObject]
convertTools settings cacheControl tools = mapM convert (zip [1 :: Int ..] tools)
  where
    convert (position, tool) = do
      strict <- toolIsStrict settings tool
      parameters <- either (Left . unsupportedReason) Right (getJsonSchemaToolParameters tool strict)
      -- 保留声明的方言（嵌套关键字按它解读）、给属性 $ref 用的共享定义与 additionalProperties；
      -- 其余根关键字不发送：Anthropic 对根上的 anyOf/oneOf/allOf 返回 400。
      let legacy =
            objectFromList $
              [ ("type", "object")
              , ("properties", fromMaybe (A.Object mempty) (jsonLookup "properties" parameters))
              , ("required", fromMaybe (A.toJSON ([] :: [Text])) (jsonLookup "required" parameters))
              ]
                ++ [(key, value) | key <- ["additionalProperties", "$schema", "$defs", "definitions"], Just value <- [jsonLookup key parameters]]
          inputSchema = if strict then KeyMap.union legacy parameters else legacy
          name = if tsOAuth settings then toClaudeCodeName (toolName tool) else toolName tool
      Right . objectFromList $
        [("name", A.String name), ("description", A.String (toolDescription tool))]
          ++ [("eager_input_streaming", A.Bool True) | tsEagerInputStreaming settings]
          ++ [("strict", A.Bool True) | strict]
          ++ [("input_schema", A.Object inputSchema)]
          ++ [("cache_control", cacheControlValue c) | Just c <- [cacheControl], position == length tools]

-- | 原生工具变更时总是声明的延迟工具。Anthropic 为对话中途的工具变更加入隐藏的提示脚手架；
-- 从第一次请求起就声明这个占位，脚手架就留在缓存前缀里，第一次工具变更不会让缓存失效。
-- 它从不被激活，模型也看不到它。
deferredToolPlaceholder :: JsonObject
deferredToolPlaceholder =
  objectFromList
    [ ("name", "__pi_deferred_placeholder__")
    , ("description", "Reserved placeholder. Never available. Never call this.")
    , ("input_schema", A.object [("type", "object"), ("properties", A.object []), ("required", A.toJSON ([] :: [Text]))])
    , ("defer_loading", A.Bool True)
    ]

-- Beta 特性

fineGrainedToolStreamingBeta, interleavedThinkingBeta, serverSideFallbackBeta, midConversationOutputConfigBeta, thinkingBindingControlsBeta, inlineToolsBeta, messageThreadsBeta :: Text
fineGrainedToolStreamingBeta = "fine-grained-tool-streaming-2025-05-14"
interleavedThinkingBeta = "interleaved-thinking-2025-05-14"
serverSideFallbackBeta = "server-side-fallback-2026-07-01"
midConversationOutputConfigBeta = "mid-conversation-output-config-2026-07-01"
thinkingBindingControlsBeta = "thinking-binding-controls-2026-08-01"
inlineToolsBeta = "inline-tools-2026-09-15"
messageThreadsBeta = "message-threads-2026-08-12"

-- 请求的 beta 特性。模型或请求的请求头里显式给了 anthropic-beta 时用它（null 表示一个都不要）。
betaFeatures :: BuildInput -> Bool -> [Text]
betaFeatures input nativeToolChanges =
  case configured of
    Just Nothing -> []
    Just (Just value) -> nub (filter (not . T.null) (map T.strip (T.splitOn "," value)))
    Nothing ->
      nub $
        ["claude-code-20250219" | biOAuth input]
          ++ ["oauth-2025-04-20" | biOAuth input]
          ++ [fineGrainedToolStreamingBeta | not (null (getCurrentTools (biMessages input))), not (acEagerToolInputStreaming compat)]
          ++ [ interleavedThinkingBeta
             | mfReasoning fields
             , aeThinkingEnabled extra == Just True
             , fromMaybe True (aeInterleavedThinking extra)
             , not (acForceAdaptiveThinking compat)
             ]
          ++ [serverSideFallbackBeta | not (null (acAllowedFallbackModels compat))]
          ++ concat [[midConversationOutputConfigBeta, thinkingBindingControlsBeta] | acMidConvoEffort compat]
          ++ [inlineToolsBeta | nativeToolChanges]
          ++ [messageThreadsBeta | biMessageThreads input]
  where
    compat = biCompat input
    fields = modelFields (biModel input)
    extra = streamExtra (biOptions input)
    entries =
      [(name, Just value) | (name, value) <- mfHeaders fields]
        ++ maybe [] providerHeaderEntries (prHeaders (streamBase (biOptions input)))
    configured = case [value | (name, value) <- entries, T.toLower name == "anthropic-beta"] of
      [] -> Nothing
      values -> Just (last values)

-- 请求体

-- | 构造请求体所需的全部输入。
data BuildInput = BuildInput
  { biModel :: Model 'AnthropicMessages
  , biCompat :: AnthropicCompat
  , biMessages :: [Message]
  -- ^ 解析过系统消息的转录。
  , biOAuth :: !Bool
  , biOptions :: ApiStreamOptions 'AnthropicMessages
  , biCacheControl :: Maybe CacheControl
  , biDisablePreferredStrict :: !Bool
  -- ^ prefer 的工具不带严格 schema 发送：本次请求或本会话被 Anthropic 拒绝过。
  , biMessageThreads :: !Bool
  -- ^ 会话使用消息线程，发送线程 beta。
  , biTimestamp :: !Int
  -- ^ 合成工具结果的时间戳。
  }

-- | 构造出的请求体。
data BuiltParams = BuiltParams
  { bpParams :: JsonObject
  , bpHasPreferredStrictTools :: !Bool
  -- ^ 有按 prefer 以严格模式发送的工具，被拒绝时可以退回非严格。
  , bpProviderThinkingLevel :: Maybe AnthropicEffort
  -- ^ 最后一个努力标记的等级，记在回复上，之后的请求据此回放。
  }

-- | 构造请求体。要求严格采样却做不到的工具让构造失败。
buildParams :: BuildInput -> Either Text BuiltParams
buildParams input = do
  let model = biModel input
      fields = modelFields model
      compat = biCompat input
      options = biOptions input
      extra = streamExtra options
      cacheControl = biCacheControl input
      initialSystem = getInitialSystemMessage (biMessages input)
      initialSystemText = maybe "" getSystemMessageText initialSystem
      transformed =
        transformMessages (mfInput fields) (mfProvider fields) "anthropic-messages" (mfId fields) (Just normalizeToolCallId) (biTimestamp input) (biMessages input)
      conversation = if isJust initialSystem then drop 1 transformed else transformed
      toolSettings =
        ToolSettings
          { tsOAuth = biOAuth input
          , tsEagerInputStreaming = acEagerToolInputStreaming compat
          , tsStrictTools = acStrictTools compat
          , tsDisablePreferredStrict = biDisablePreferredStrict input
          }
      -- 原生工具变更：顶层工具列表固定不变，后来的工具都在 tool_addition 块里按值定义。
      -- Anthropic 拒绝全部延迟的工具列表，所以需要至少一个最初的工具来锚定占位。
      initialTools = maybe [] smToolsAdded initialSystem
      nativeToolChanges = acMidConvoSystemMessages compat && acMidConvoToolChanges compat && not (null initialTools)
      thinkingDisabled =
        mfReasoning fields
          && aeThinkingEnabled extra == Just False
          && maybe True (\levels -> Map.lookup MTLOff levels /= Just Nothing) (mfThinkingLevelMap fields)
      -- 关闭思考时努力等级不能在消息之间变化，所以 off 不发努力标记。
      effortMessages = acMidConvoEffort compat && not thinkingDisabled
      activeEffort = fromMaybe EffortHigh (aeEffort extra)
      toolCacheControl = if acCacheControlOnTools compat then cacheControl else Nothing
      requestTools = if nativeToolChanges then initialTools else getCurrentTools (biMessages input)
      inlineTools = if nativeToolChanges then concat [smToolsAdded system | MSystem system <- conversation] else []
  converted <-
    convertMessages
      ConvertSettings
        { csOAuth = biOAuth input
        , csCacheControl = cacheControl
        , csAllowEmptySignature = acAllowEmptySignature compat
        , csManagedProvider = if effortMessages then Just (mfProvider fields) else Nothing
        , csToolDefinitions = if nativeToolChanges then Just (convertTools toolSettings Nothing) else Nothing
        }
      conversation
  toolDefinitions <- convertTools toolSettings toolCacheControl requestTools
  strictFlags <- mapM (\tool -> (&& prefersJsonSchemaStrictSampling tool) <$> toolIsStrict toolSettings tool) (requestTools ++ inlineTools)
  let betas = betaFeatures input nativeToolChanges
      wireMessages = if effortMessages then insertThinkingLevelMessages activeEffort converted else map cmMessage converted
      cacheField = [("cache_control", cacheControlValue c) | Just c <- [cacheControl]]
      systemBlock value = A.Object (objectFromList ([("type", "text"), ("text", A.String value)] ++ cacheField))
      -- OAuth 令牌必须带上 Claude Code 的身份。
      system
        | biOAuth input =
            Just (systemBlock "You are Claude Code, Anthropic's official CLI for Claude." : [systemBlock (sanitizeSurrogates initialSystemText) | not (T.null initialSystemText)])
        | not (T.null initialSystemText) = Just [systemBlock (sanitizeSurrogates initialSystemText)]
        | otherwise = Nothing
      -- 温度与扩展思考不兼容，Claude Opus 4.7 起也不支持。
      temperature = case streamTemperature options of
        Just value
          | aeThinkingEnabled extra /= Just True
          , not (acMidConvoEffort compat)
          , acTemperature compat ->
              Just value
        _ -> Nothing
      tools
        | nativeToolChanges = Just (toolDefinitions ++ [deferredToolPlaceholder])
        | null requestTools = Nothing
        | otherwise = Just toolDefinitions
      display = A.String (thinkingDisplayText (fromMaybe ThinkingSummarized (aeThinkingDisplay extra)))
      effortConfig effort = A.object [("effort", A.String (effortText effort))]
      (thinking, outputConfig)
        -- 不发努力等级，用模型的默认值。Anthropic 拒绝关闭思考时的 block_binding。
        | thinkingDisabled = (Just (A.object [("type", "disabled")]), Nothing)
        -- 按消息设定努力的模型用自适应思考，前缀不符的块被丢弃，而不是持续返回 400。
        -- 顶层的努力是缓存的提示的一部分，所以固定为 low：组织可以限制努力的上限，并拒绝
        -- 带有高于上限的任何等级的请求。
        | effortMessages =
            ( Just (A.object [("type", "adaptive"), ("display", display), ("block_binding", A.object [("prefix_mismatch_behavior", "drop_block")])])
            , Just (effortConfig EffortLow)
            )
        | mfReasoning fields && aeThinkingEnabled extra == Just True =
            if acForceAdaptiveThinking compat
              then (Just (A.object [("type", "adaptive"), ("display", display)]), effortConfig <$> aeEffort extra)
              else
                ( Just
                    ( A.object
                        [ ("type", "enabled")
                        , ("budget_tokens", A.toJSON (case aeThinkingBudgetTokens extra of Just budget | budget /= 0 -> budget; _ -> 1024))
                        , ("display", display)
                        ]
                    )
                , Nothing
                )
        | otherwise = (Nothing, Nothing)
      metadata = do
        object <- streamMetadata options
        userId <- jsonLookup "user_id" object >>= jsonText
        Just (A.object [("user_id", A.String userId)])
      toolChoice = toolChoiceValue <$> aeToolChoice extra
      fallbacks = case acAllowedFallbackModels compat of
        [] -> Nothing
        allowed -> Just (A.toJSON [A.object [("model", A.String (afmModel fallback))] | fallback <- allowed])
      params =
        objectFromList $
          [ ("model", A.String (mfId fields))
          , ("messages", A.toJSON (map wireMessageValue wireMessages))
          , ("max_tokens", A.toJSON (fromMaybe (mfMaxTokens fields) (streamMaxTokens options)))
          , ("stream", A.Bool True)
          ]
            ++ [("betas", A.toJSON betas) | not (null betas)]
            ++ [("system", A.toJSON blocks) | Just blocks <- [system]]
            ++ [("temperature", A.toJSON value) | Just value <- [temperature]]
            ++ [("tools", A.toJSON (map A.Object definitions)) | Just definitions <- [tools]]
            ++ [("thinking", value) | Just value <- [thinking]]
            ++ [("output_config", value) | Just value <- [outputConfig]]
            ++ [("metadata", value) | Just value <- [metadata]]
            ++ [("tool_choice", value) | Just value <- [toolChoice]]
            ++ [("fallbacks", value) | Just value <- [fallbacks]]
  Right
    BuiltParams
      { bpParams = params
      , bpHasPreferredStrictTools = or strictFlags
      , bpProviderThinkingLevel = if effortMessages then Just activeEffort else Nothing
      }

-- 工具选择的线格式。
toolChoiceValue :: NamedToolChoice -> JsonValue
toolChoiceValue = \case
  ChoiceAuto -> A.object [("type", "auto")]
  ChoiceAny -> A.object [("type", "any")]
  ChoiceNone -> A.object [("type", "none")]
  ChoiceTool name -> A.object [("type", "tool"), ("name", A.String name)]
