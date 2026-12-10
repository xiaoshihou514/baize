{-# LANGUAGE DataKinds #-}

-- ConverseStream 的请求体：消息、系统提示、工具配置与思考设置，对应上游
-- api/bedrock-converse-stream.ts 里 convertMessages、buildSystemPrompt、convertToolConfig 与
-- buildAdditionalModelRequestFields。
--
-- 线格式按 AWS 的 Converse API 文档（API_runtime_ConverseStream）：SDK 把字节字段（图片、加密推理）
-- 编成 base64 字符串，文档类型（工具输入、附加字段）原样作为 JSON 发送。
module Baize.Api.Bedrock.Request
  ( -- * 模型特征
    isAnthropicClaudeModel
  , modelMatchCandidates
  , supportsAdaptiveThinking
  , supportsPromptCaching
    -- * 请求体
  , convertMessages
  , buildSystemPrompt
  , ToolConfig (..)
  , convertToolConfig
  , buildAdditionalModelRequestFields
  , normalizeToolCallId
  , sanitizeBedrockDocument
  , decodeRedactedContent
  , emptyTextPlaceholder
  ) where

import Baize.Api (ApiKind (BedrockConverseStream))
import Baize.Compat (BedrockCompat (..))
import Baize.ConstrainedSampling (getJsonSchemaToolParameters, prefersJsonSchemaStrictSampling, resolveJsonSchemaStrictSampling)
import Baize.Json (JsonObject, JsonValue, jsonMembers, objectFromList)
import Baize.ModelSchema (CacheRetention (..), ModelThinkingLevel (..), ThinkingLevel (..))
import Baize.Options (BedrockExtra (..), BedrockThinkingDisplay (..), NamedToolChoice (..), ThinkingBudgets (..))
import Baize.Text (sanitizeSurrogates)
import Baize.TransformMessages (SplitErrorToolResult (..), splitErrorToolResultImages, transformMessages)
import Baize.Transcript (withoutInitialSystemMessage)
import Baize.Types
import qualified Data.Aeson as A
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as Base64
import Data.Char (isAlphaNum, isAscii, isSpace)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- 模型特征

-- | 模型 id 与名字的小写形式，以及把空白、下划线、点与冒号换成连字符的形式。
-- 同时看名字是为了支持 ARN 里不含模型名的应用推理配置。
modelMatchCandidates :: Model 'BedrockConverseStream -> [Text]
modelMatchCandidates model = concatMap variants values
  where
    values = modelIdOf model : [modelNameOf model | not (T.null (modelNameOf model))]
    variants value = let lower = T.toLower value in [lower, hyphenate lower]
    -- 每一段连续的分隔符换成一个连字符，与上游的 /[\s_.:]+/g 替换相同。
    hyphenate = T.pack . collapse . T.unpack
    collapse = \case
      [] -> []
      c : rest
        | separator c -> '-' : collapse (dropWhile separator rest)
        | otherwise -> c : collapse rest
    separator c = isSpace c || c `elem` ("_.:" :: String)

anyCandidate :: Model 'BedrockConverseStream -> [Text] -> Bool
anyCandidate model needles = any (\candidate -> any (`T.isInfixOf` candidate) needles) (modelMatchCandidates model)

-- | 是否是 Bedrock 上的 Anthropic Claude 模型。
isAnthropicClaudeModel :: Model 'BedrockConverseStream -> Bool
isAnthropicClaudeModel model =
  any (`T.isInfixOf` modelId) ["anthropic.claude", "anthropic/claude"]
    || any (`T.isInfixOf` name) ["anthropic.claude", "anthropic/claude", "claude"]
  where
    modelId = T.toLower (modelIdOf model)
    name = T.toLower (modelNameOf model)

-- | 是否支持自适应思考（Opus 4.6+、Sonnet 4.6 与 Claude 5 系列）。
supportsAdaptiveThinking :: Model 'BedrockConverseStream -> Bool
supportsAdaptiveThinking model =
  anyCandidate model ["opus-4-6", "opus-4-7", "opus-4-8", "opus-5", "sonnet-4-6", "sonnet-5", "haiku-5", "fable-5"]

-- 是否原生支持 xhigh 努力等级。
supportsNativeXhighEffort :: Model 'BedrockConverseStream -> Bool
supportsNativeXhighEffort model = anyCandidate model ["opus-4-7", "opus-4-8", "opus-5", "sonnet-5", "haiku-5", "fable-5"]

-- 是否接受 thinking.block_binding。Opus 4.6 与 Sonnet 4.6 以 "Extra inputs are not permitted" 拒绝它。
supportsThinkingBlockBinding :: Model 'BedrockConverseStream -> Bool
supportsThinkingBlockBinding = supportsNativeXhighEffort

-- | 是否支持提示缓存：Claude 3.5 Haiku、3.7 Sonnet、4.x 与 5 系列。
-- 名字里看不出模型的应用推理配置可以用 AWS_BEDROCK_FORCE_CACHE=1（第二个参数）强制打开缓存点。
supportsPromptCaching :: Model 'BedrockConverseStream -> Bool -> Bool
supportsPromptCaching model forceCache
  | not (anyCandidate model ["claude"]) = forceCache
  | otherwise =
      anyCandidate model ["fable-5", "opus-5", "sonnet-5", "haiku-5", "-4-", "claude-3-7-sonnet", "claude-3-5-haiku"]

-- 消息

-- | 空内容的占位文字：Bedrock 拒绝空的内容数组与空白文本块。
emptyTextPlaceholder :: Text
emptyTextPlaceholder = "<empty>"

-- 一个文本块。
textBlock :: Text -> JsonValue
textBlock text = A.object [("text", A.String text)]

-- 非空白的文本块。
nonBlankTextBlock :: Text -> Maybe JsonValue
nonBlankTextBlock text
  | T.null (T.strip sanitized) = Nothing
  | otherwise = Just (textBlock sanitized)
  where
    sanitized = sanitizeSurrogates text

requiredTextBlock :: Text -> JsonValue
requiredTextBlock = fromMaybe (textBlock emptyTextPlaceholder) . nonBlankTextBlock

-- 图片块的内容：格式与 base64 字节。
imageValue :: ImageContent -> Either Text JsonValue
imageValue image = do
  format <- case icMimeType image of
    "image/jpeg" -> Right "jpeg"
    "image/jpg" -> Right "jpeg"
    "image/png" -> Right "png"
    "image/gif" -> Right "gif"
    "image/webp" -> Right "webp"
    other -> Left ("Unknown image type: " <> other)
  pure (A.object [("format", A.String format), ("source", A.object [("bytes", A.String (icData image))])])

imageBlock :: ImageContent -> Either Text JsonValue
imageBlock image = (\value -> A.object [("image", value)]) <$> imageValue image

-- | 工具调用 id 只能含字母、数字、下划线与连字符，最长 64 个字符。
normalizeToolCallId :: Text -> Text
normalizeToolCallId = T.take 64 . T.map (\c -> if isAscii c && (isAlphaNum c || c == '_' || c == '-') then c else '_')

-- | 去掉对象里名字为空的属性（递归）。Bedrock 拒绝空的属性名。
sanitizeBedrockDocument :: JsonValue -> JsonValue
sanitizeBedrockDocument = \case
  A.Array values -> A.Array (fmap sanitizeBedrockDocument values)
  A.Object object -> A.Object (sanitizeObject object)
  other -> other

sanitizeObject :: JsonObject -> JsonObject
sanitizeObject object = objectFromList [(key, sanitizeBedrockDocument value) | (key, value) <- jsonMembers object, not (T.null key)]

-- | 解码保存的加密推理载荷，返回规范的 base64。会话里存的是 base64；
-- 手改或外部产生的会话可能带着不是 base64 的签名，这时丢掉这个块而不是让整个请求失败。
-- 与浏览器的 atob 一样宽容：忽略空白，允许省略末尾的填充。
decodeRedactedContent :: Maybe Text -> Maybe Text
decodeRedactedContent = \case
  Nothing -> Nothing
  Just signature ->
    let compact = T.filter (not . isSpace) signature
        padded = compact <> T.replicate ((4 - T.length compact `mod` 4) `mod` 4) "="
     in case Base64.decode (TE.encodeUtf8 padded) of
          Right bytes | not (B.null bytes) -> Just (TE.decodeUtf8 (Base64.encode bytes))
          _ -> Nothing

-- 工具结果的内容；空时是占位文字。
toolResultContent :: [UserContentBlock] -> Either Text [JsonValue]
toolResultContent blocks = do
  converted <- traverse convert blocks
  pure (case catMaybes converted of [] -> [textBlock emptyTextPlaceholder]; values -> values)
  where
    convert = \case
      UImage image -> Just <$> imageBlock image
      UText text -> Right (nonBlankTextBlock (txText text))

cachePointBlock :: CacheRetention -> JsonValue
cachePointBlock retention =
  A.object [("cachePoint", A.object (("type", "default") : [("ttl", "1h") | retention == CacheLong]))]

message :: Text -> [JsonValue] -> JsonValue
message role content = A.object [("role", A.String role), ("content", A.toJSON content)]

-- | 把转录（去掉开头的系统消息）转成 Converse 的消息。
--
-- 参数：模型、缓存保留、是否加缓存点（保留不是 none 且模型支持缓存）、合成工具结果的时间戳与消息。
-- 未知图片类型时返回 Left。
convertMessages :: Model 'BedrockConverseStream -> CacheRetention -> Bool -> Int -> [Message] -> Either Text [JsonValue]
convertMessages model retention caching timestamp messages = do
  converted <- go transformed
  pure (if caching && retention /= CacheNone then addCachePoint converted else converted)
  where
    transformed =
      transformMessages
        (modelInputOf model)
        (modelProviderOf model)
        (modelApiText model)
        (modelIdOf model)
        (Just normalizeToolCallId)
        timestamp
        (withoutInitialSystemMessage messages)
    claude = isAnthropicClaudeModel model
    replayReasoning = (modelCompat model >>= bcSupportsReasoningReplay) /= Just False

    go [] = Right []
    go (MToolResult first : rest) = do
      let (results, remaining) = spanToolResults rest
      content <- toolResultsMessage (first : results)
      (message "user" content :) <$> go remaining
    go (MUser user : rest) = do
      content <- userContent (umContent user)
      (message "user" content :) <$> go rest
    go (MAssistant assistant : rest)
      | null (amContent assistant) = go rest
      | otherwise = case concatMap assistantBlock (amContent assistant) of
          [] -> go rest
          blocks -> (message "assistant" blocks :) <$> go rest
    go (_ : rest) = go rest

    spanToolResults = \case
      MToolResult result : rest -> let (results, remaining) = spanToolResults rest in (result : results, remaining)
      other -> ([], other)

    userContent = \case
      UserText text -> Right [requiredTextBlock text]
      UserBlocks blocks -> do
        converted <- traverse userBlock blocks
        pure (case catMaybes converted of [] -> [textBlock emptyTextPlaceholder]; values -> values)
    userBlock = \case
      UText text -> Right (nonBlankTextBlock (txText text))
      UImage image -> Just <$> imageBlock image

    assistantBlock = \case
      AText text -> maybe [] pure (nonBlankTextBlock (txText text))
      AToolCall call ->
        [ A.object
            [ ( "toolUse"
              , A.object
                  [ ("toolUseId", A.String (tcId call))
                  , ("name", A.String (tcName call))
                  , ("input", sanitizeBedrockDocument (A.Object (tcArguments call)))
                  ]
              )
            ]
        ]
      AThinking thinking
        | not replayReasoning -> []
        -- 加密推理是不透明的：原样作为 redactedContent 回放，而不是降成推理文字。
        | thRedacted thinking ->
            [ A.object [("reasoningContent", A.object [("redactedContent", A.String payload)])]
            | Just payload <- [decodeRedactedContent (thSignature thinking)]
            ]
        | T.null (T.strip text) -> []
        -- 只有 Claude 接受 reasoningText.signature；其他模型（OpenAI、Qwen、Kimi 等）会拒绝这个字段。
        | claude -> case thSignature thinking of
            -- 签名在思考之后才到；缺少签名的块回放会被拒绝，退成纯文本，与 Anthropic 一致。
            Just signature
              | not (T.null (T.strip signature)) ->
                  [reasoningText [("text", A.String text), ("signature", A.String signature)]]
            _ -> [textBlock text]
        | otherwise -> [reasoningText [("text", A.String text)]]
        where
          text = sanitizeSurrogates (thText thinking)
    reasoningText fields = A.object [("reasoningContent", A.object [("reasoningText", A.object fields)])]

    -- Bedrock 要求一轮的全部工具结果在同一条用户消息里。Claude 拒绝带图片的错误结果，
    -- 所以对 Claude 把这些图片放在全部工具结果之后（#10794）；其他模型保持原位。
    toolResultsMessage results = do
      converted <- traverse toolResult results
      pure (map fst converted ++ concatMap snd converted)
    toolResult result = do
      let split = if claude then splitErrorToolResultImages result else Nothing
      content <- toolResultContent (maybe (trContent result) splitContent split)
      images <- case split of
        Nothing -> Right []
        Just parts -> (textBlock (splitCaption parts) :) <$> traverse imageBlock (splitImages parts)
      pure
        ( A.object
            [ ( "toolResult"
              , A.object
                  [ ("toolUseId", A.String (trToolCallId result))
                  , ("content", A.toJSON content)
                  , ("status", if trIsError result then "error" else "success")
                  ]
              )
            ]
        , images
        )

    -- 支持缓存时在最后一条用户消息末尾加缓存点。
    addCachePoint converted = case reverse converted of
      A.Object lastMessage : before
        | Just (A.String "user") <- lookupKey "role" lastMessage
        , Just (A.Array content) <- lookupKey "content" lastMessage ->
            reverse (A.Object (insertKey "content" (A.Array (content <> pure (cachePointBlock retention))) lastMessage) : before)
      _ -> converted
    lookupKey key object = lookup key (jsonMembers object)
    insertKey key value object = objectFromList ([(k, v) | (k, v) <- jsonMembers object, k /= key] ++ [(key, value)])

-- | 系统提示：文本块，支持缓存时后接缓存点。提示为空时没有系统提示。
buildSystemPrompt :: CacheRetention -> Bool -> Maybe Text -> Maybe [JsonValue]
buildSystemPrompt retention caching = \case
  Just prompt
    | not (T.null prompt) ->
        Just (textBlock (sanitizeSurrogates prompt) : [cachePointBlock retention | caching && retention /= CacheNone])
  _ -> Nothing

-- 工具

-- | 工具配置与其中是否有按 prefer 发送为严格模式的工具。
data ToolConfig = ToolConfig
  { toolConfigValue :: Maybe JsonValue
  , hasPreferredStrictTools :: !Bool
  }

-- | 工具配置。没有工具或工具选择为 none 时没有配置。
--
-- 参数：工具、工具选择、模型是否支持严格模式、是否把 prefer 的工具按非严格发送（之前因严格工具超限被拒）。
-- 要求严格却做不到时返回 Left。
convertToolConfig :: [Tool] -> Maybe NamedToolChoice -> Bool -> Bool -> Either Text ToolConfig
convertToolConfig tools toolChoice supportsStrictMode disablePreferredStrictTools
  | null tools || toolChoice == Just ChoiceNone = Right (ToolConfig Nothing False)
  | otherwise = do
      specs <- traverse toolSpec tools
      let choice = case toolChoice of
            Just ChoiceAuto -> Just (A.object [("auto", A.object [])])
            Just ChoiceAny -> Just (A.object [("any", A.object [])])
            Just (ChoiceTool name) -> Just (A.object [("tool", A.object [("name", A.String name)])])
            _ -> Nothing
      pure
        ToolConfig
          { toolConfigValue = Just (A.object (("tools", A.toJSON (map fst specs)) : maybe [] (\value -> [("toolChoice", value)]) choice))
          , hasPreferredStrictTools = any snd specs
          }
  where
    toolSpec tool = do
      let preferred = prefersJsonSchemaStrictSampling tool
      strict <-
        if disablePreferredStrictTools && preferred
          then Right False
          else resolveJsonSchemaStrictSampling tool supportsStrictMode Nothing
      schema <- either (\_ -> Left ("Tool \"" <> toolName tool <> "\" has an unsupported strict schema")) Right (getJsonSchemaToolParameters tool strict)
      let spec =
            A.object $
              [ ("name", A.String (toolName tool))
              , ("description", A.String (toolDescription tool))
              , ("inputSchema", A.object [("json", A.Object schema)])
              ]
                ++ [("strict", A.Bool True) | strict]
      pure (A.object [("toolSpec", spec)], strict && preferred)

-- 思考设置

thinkingBindingControlsBeta :: Text
thinkingBindingControlsBeta = "thinking-binding-controls-2026-08-01"

thinkingDisplayText :: BedrockThinkingDisplay -> Text
thinkingDisplayText BedrockThinkingSummarized = "summarized"
thinkingDisplayText BedrockThinkingOmitted = "omitted"

-- 模型的思考等级映射里的字符串值。
mappedLevel :: Model 'BedrockConverseStream -> ModelThinkingLevel -> Maybe Text
mappedLevel model level = case mfThinkingLevelMap (modelFields model) >>= Map.lookup level of
  Just (Just value) -> Just value
  _ -> Nothing

-- Claude 自适应思考的努力等级。
mapThinkingLevelToEffort :: Model 'BedrockConverseStream -> ThinkingLevel -> Text
mapThinkingLevelToEffort model level
  | level == TLXhigh && supportsNativeXhighEffort model = "xhigh"
  | Just value <- mappedLevel model (MTLLevel level) = value
  | otherwise = case level of
      TLMinimal -> "low"
      TLLow -> "low"
      TLMedium -> "medium"
      _ -> "high"

-- 按词元计的思考预算；超高与最大钳制到高，自定义预算只覆盖到高。
thinkingBudget :: ThinkingLevel -> Maybe ThinkingBudgets -> Int
thinkingBudget level budgets = case level of
  TLMinimal -> pick budgetMinimal 1024
  TLLow -> pick budgetLow 2048
  TLMedium -> pick budgetMedium 8192
  _ -> pick budgetHigh 16384
  where
    pick field fallback = fromMaybe fallback (budgets >>= field)

-- OpenAI GPT（GPT-5.x、GPT-6）用嵌套的 reasoning.effort，不接受 minimal。
openAIGptEffort :: ThinkingLevel -> Text
openAIGptEffort = \case
  TLMinimal -> "low"
  TLLow -> "low"
  TLMedium -> "medium"
  TLHigh -> "high"
  TLXhigh -> "xhigh"
  TLMax -> "max"

-- gpt-oss 用扁平的 reasoning_effort，只接受 low、medium 与 high。
openAIGptOssEffort :: ThinkingLevel -> Text
openAIGptOssEffort = \case
  TLMinimal -> "low"
  TLLow -> "low"
  TLMedium -> "medium"
  _ -> "high"

-- | additionalModelRequestFields 里的思考设置。第二个参数是目标是否为 GovCloud：
-- GovCloud 的 Converse 还不接受 Claude 的 thinking.display 与 block_binding。
buildAdditionalModelRequestFields :: Model 'BedrockConverseStream -> Bool -> BedrockExtra -> Maybe JsonValue
buildAdditionalModelRequestFields model govCloud extra
  | not (mfReasoning (modelFields model)) = Nothing
  -- 其他家族（Kimi K3、GLM 5.3）用扁平的 reasoning_effort。Converse 不校验它，所以只发模型的
  -- thinkingLevelMap 列出的值；关闭也发，否则 Kimi K3.1 之类的模型会按最高等级推理。
  -- Nova 与 Grok 也落到这里，但目录里没有映射，于是什么都不发。
  | not claude && not openAIGpt =
      (\effort -> A.object [("reasoning_effort", A.String effort)]) <$> mappedLevel model (maybe MTLOff MTLLevel (beReasoning extra))
  | otherwise = case beReasoning extra of
      Nothing -> Nothing
      Just level
        | claude -> Just (claudeFields level)
        | anyCandidate model ["gpt-oss"] -> Just (A.object [("reasoning_effort", A.String (openAIGptOssEffort level))])
        | otherwise ->
            Just (A.object [("reasoning", A.object [("effort", A.String (fromMaybe (openAIGptEffort level) (mappedLevel model (MTLLevel level))))])])
  where
    claude = isAnthropicClaudeModel model
    openAIGpt = anyCandidate model ["gpt-"]
    adaptive = supportsAdaptiveThinking model
    display = if govCloud then Nothing else Just (thinkingDisplayText (fromMaybe BedrockThinkingSummarized (beThinkingDisplay extra)))
    -- 回放的带签名思考块绑定在产生它们时的系统提示与工具上；任一改变后 Bedrock 会以 400 拒绝回放，
    -- 除非丢弃过时的块，与 Anthropic 提供商一致。GovCloud 上与 display 一同跳过。
    blockBinding = not govCloud && supportsThinkingBlockBinding model
    displayField = maybe [] (\value -> [("display", A.String value)]) display
    claudeFields level
      | adaptive =
          A.object $
            [ ( "thinking"
              , A.object $
                  [("type", "adaptive")]
                    ++ displayField
                    ++ [("block_binding", A.object [("prefix_mismatch_behavior", "drop_block")]) | blockBinding]
              )
            , ("output_config", A.object [("effort", A.String (mapThinkingLevelToEffort model level))])
            ]
              ++ [("anthropic_beta", A.toJSON [thinkingBindingControlsBeta]) | blockBinding]
      | otherwise =
          A.object $
            ( "thinking"
            , A.object ([("type", "enabled"), ("budget_tokens", A.toJSON (thinkingBudget level (beThinkingBudgets extra)))] ++ displayField)
            )
              : [("anthropic_beta", A.toJSON ["interleaved-thinking-2025-05-14" :: Text]) | fromMaybe True (beInterleavedThinking extra)]

