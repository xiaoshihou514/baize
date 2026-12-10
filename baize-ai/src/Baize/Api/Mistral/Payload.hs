{-# LANGUAGE DataKinds #-}

-- Mistral 聊天请求体，对应上游 api/mistral-conversations.ts 的 buildChatPayload、toChatMessages、
-- toFunctionTools 与 toMistralWirePayload。
--
-- 上游先按 Mistral SDK 的驼峰字段（maxTokens、toolCalls、imageUrl…）组装请求体，交给 onPayload 钩子，
-- 再改写成线上的蛇形字段（max_tokens、tool_calls、image_url…）。钩子看到的是 SDK 形式，
-- 也可以加入 SDK 形式的字段（topP、responseFormat…），所以这里保留同样的两步。
module Baize.Api.Mistral.Payload
  ( buildChatPayload
  , toChatMessages
  , toMistralWirePayload
  , reasoningEffortText
  , reasoningEffortFromText
  ) where

import Baize.Api (ApiKind (MistralConversations))
import Baize.Compat (MistralConversationsCompat (..))
import Baize.ConstrainedSampling (UnsupportedStrictSchema (..), getJsonSchemaToolParameters, resolveJsonSchemaStrictSampling)
import Baize.Json
import Baize.ModelSchema (CacheRetention (..), Modality (..))
import Baize.Options
import Baize.Text (getSystemMessageText, renderSystemMessageUpdate, sanitizeSurrogates)
import Baize.Transcript (getCurrentTools)
import Baize.Types
import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | 推理努力等级的线格式。
reasoningEffortText :: MistralReasoningEffort -> Text
reasoningEffortText = \case
  MistralEffortNone -> "none"
  MistralEffortLow -> "low"
  MistralEffortMedium -> "medium"
  MistralEffortHigh -> "high"
  MistralEffortMax -> "max"

-- | 由线格式读回推理努力等级。
reasoningEffortFromText :: Text -> Maybe MistralReasoningEffort
reasoningEffortFromText text = lookup text [(reasoningEffortText effort, effort) | effort <- [minBound .. maxBound]]

-- 工具选择的 SDK 形式。
toolChoiceValue :: MistralToolChoice -> JsonValue
toolChoiceValue = \case
  MistralAuto -> "auto"
  MistralNone -> "none"
  MistralAny -> "any"
  MistralRequired -> "required"
  MistralFunction name -> A.object ["type" .= ("function" :: Text), "function" .= A.object ["name" .= name]]

-- 提示模式的线格式。
promptModeValue :: MistralPromptMode -> JsonValue
promptModeValue MistralPromptReasoning = "reasoning"

-- | SDK 形式的请求体。第一组消息是解析过的转录（用来取当前的工具），第二组是变换后要发送的消息。
-- 工具要求严格采样却做不到时返回 Left 与上游相同的消息。
buildChatPayload ::
  Model 'MistralConversations ->
  [Message] ->
  [Message] ->
  ApiStreamOptions 'MistralConversations ->
  Either Text JsonValue
buildChatPayload model contextMessages messages options = do
  let currentTools = getCurrentTools contextMessages
      compat = modelCompat model
      -- 严格工具需要显式开启：Mistral Large 4 在严格的工具调用之前可能沉默好几分钟（#12148）。
      supportsStrictMode = fromMaybe False (compat >>= mcSupportsStrictMode)
      extra = streamExtra options
  tools <- if null currentTools then pure Nothing else Just <$> traverse (toFunctionTool supportsStrictMode) currentTools
  pure . A.Object . objectFromList $
    [ ("model", A.String (modelIdOf model))
    , ("stream", A.Bool True)
    , ("messages", A.toJSON (toChatMessages (ImageModality `elem` modelInputOf model) messages))
    ]
      ++ catMaybes
        [ ("tools",) . A.toJSON <$> tools
        , ("temperature",) . A.toJSON <$> streamTemperature options
        , ("maxTokens",) . A.toJSON <$> streamMaxTokens options
        , ("toolChoice",) . toolChoiceValue <$> miToolChoice extra
        , ("promptMode",) . promptModeValue <$> miPromptMode extra
        , ("reasoningEffort",) . A.String . reasoningEffortText <$> miReasoningEffort extra
        , if streamCacheRetention options /= Just CacheNone
            then ("promptCacheKey",) . A.String <$> nonEmpty (streamSessionId options)
            else Nothing
        ]
  where
    nonEmpty = \case
      Just value | not (T.null value) -> Just value
      _ -> Nothing

-- 一个函数工具。
toFunctionTool :: Bool -> Tool -> Either Text JsonValue
toFunctionTool supportsStrictMode tool = do
  strict <- resolveJsonSchemaStrictSampling tool supportsStrictMode Nothing
  parameters <- first unsupportedReason (getJsonSchemaToolParameters tool strict)
  pure $
    A.object
      [ "type" .= ("function" :: Text)
      , "function"
          .= A.object
            [ "name" .= toolName tool
            , "description" .= toolDescription tool
            , "parameters" .= parameters
            , "strict" .= strict
            ]
      ]

-- | 把消息换成 SDK 形式的 Mistral 聊天消息。第一个参数表示模型是否接受图片。
toChatMessages :: Bool -> [Message] -> [JsonValue]
toChatMessages supportsImages messages = concat (zipWith convert [0 :: Int ..] messages)
  where
    convert index = \case
      MSystem message ->
        let text = if index == 0 then getSystemMessageText message else renderSystemMessageUpdate message
         in [roleMessage "system" [("content", A.String (sanitizeSurrogates text))] | not (T.null text)]
      MUser message -> case umContent message of
        UserText text -> [roleMessage "user" [("content", A.String (sanitizeSurrogates text))]]
        UserBlocks blocks ->
          let hadImages = any isImage blocks
              chunks = concatMap userChunk blocks
           in if
                | not (null chunks) -> [roleMessage "user" [("content", A.toJSON chunks)]]
                | hadImages && not supportsImages -> [roleMessage "user" [("content", "(image omitted: model does not support images)")]]
                | otherwise -> []
      MAssistant message ->
        let contentParts = concatMap assistantChunk (amContent message)
            toolCalls = [requestToolCall call | AToolCall call <- amContent message]
         in [ roleMessage "assistant" $
                [("prefix", A.Bool False)]
                  ++ [("content", A.toJSON contentParts) | not (null contentParts)]
                  ++ [("toolCalls", A.toJSON toolCalls) | not (null toolCalls)]
            | not (null contentParts) || not (null toolCalls)
            ]
      MToolResult message ->
        let textResult = T.intercalate "\n" [sanitizeSurrogates (txText block) | UText block <- trContent message]
            hasImages = any isImage (trContent message)
            toolText = buildToolResultText textResult hasImages supportsImages (trIsError message)
            images = [imageChunk image | supportsImages, UImage image <- trContent message]
         in [ roleMessage "tool" $
                [ ("toolCallId", A.String (trToolCallId message))
                , ("name", A.String (trToolName message))
                , ("content", A.toJSON (textChunk toolText : images))
                ]
            ]
      MCustom _ _ -> []

    roleMessage :: Text -> [(Text, JsonValue)] -> JsonValue
    roleMessage role fields = A.Object (objectFromList (("role", A.String role) : fields))

    isImage = \case
      UImage _ -> True
      UText _ -> False

    userChunk = \case
      UText block -> [textChunk (sanitizeSurrogates (txText block))]
      UImage image
        | supportsImages -> [imageChunk image]
        | otherwise -> []

    assistantChunk = \case
      AText block
        | not (T.null (T.strip (txText block))) -> [textChunk (sanitizeSurrogates (txText block))]
      AThinking block
        | not (T.null (T.strip (thText block))) ->
            [A.object ["type" .= ("thinking" :: Text), "thinking" .= [textChunk (sanitizeSurrogates (thText block))]]]
      _ -> []

    requestToolCall call =
      A.object
        [ "id" .= tcId call
        , "type" .= ("function" :: Text)
        , "function" .= A.object ["name" .= tcName call, "arguments" .= encodeText (A.Object (tcArguments call))]
        , "index" .= (0 :: Int)
        ]

textChunk :: Text -> JsonValue
textChunk text = A.object ["type" .= ("text" :: Text), "text" .= text]

imageChunk :: ImageContent -> JsonValue
imageChunk image = A.object ["type" .= ("image_url" :: Text), "imageUrl" .= ("data:" <> icMimeType image <> ";base64," <> icData image)]

-- 紧凑的 JSON 文本，对应 JSON.stringify。
encodeText :: JsonValue -> Text
encodeText = TE.decodeUtf8 . BL.toStrict . A.encode

-- 工具结果的文字部分：错误加前缀，图片无法发送或只有图片时给出说明。
buildToolResultText :: Text -> Bool -> Bool -> Bool -> Text
buildToolResultText text hasImages supportsImages isError
  | not (T.null trimmed) =
      errorPrefix <> trimmed <> (if hasImages && not supportsImages then "\n[tool image omitted: model does not support images]" else "")
  | hasImages && supportsImages = errorPrefix <> "(see attached image)"
  | hasImages = errorPrefix <> "(image omitted: model does not support images)"
  | otherwise = errorPrefix <> "(no tool output)"
  where
    trimmed = T.strip text
    errorPrefix = if isError then "[tool error] " else ""

-- | 把 SDK 形式的请求体改写成线上的蛇形字段：顶层选项、消息里的工具调用字段、内容块的 URL 字段，
-- 以及 response_format 里的 json_schema 与 schema。没有出现的字段不动。
toMistralWirePayload :: JsonValue -> JsonValue
toMistralWirePayload = \case
  A.Object payload ->
    A.Object
      . adjustKey "response_format" wireResponseFormat
      . adjustKey "messages" (overArray wireMessage)
      $ remapAll topLevelRenames payload
  other -> other
  where
    topLevelRenames =
      [ ("topP", "top_p")
      , ("maxTokens", "max_tokens")
      , ("randomSeed", "random_seed")
      , ("responseFormat", "response_format")
      , ("toolChoice", "tool_choice")
      , ("presencePenalty", "presence_penalty")
      , ("frequencyPenalty", "frequency_penalty")
      , ("parallelToolCalls", "parallel_tool_calls")
      , ("reasoningEffort", "reasoning_effort")
      , ("promptMode", "prompt_mode")
      , ("promptCacheKey", "prompt_cache_key")
      , ("safePrompt", "safe_prompt")
      ]
    chunkRenames =
      [ ("imageUrl", "image_url")
      , ("documentUrl", "document_url")
      , ("documentName", "document_name")
      , ("fileId", "file_id")
      , ("referenceIds", "reference_ids")
      , ("inputAudio", "input_audio")
      ]
    wireMessage =
      overObject (adjustKey "content" (overArray (overObject (remapAll chunkRenames))) . remapAll [("toolCalls", "tool_calls"), ("toolCallId", "tool_call_id")])
    wireResponseFormat =
      overObject (adjustKey "json_schema" (overObject (remap "schemaDefinition" "schema")) . remap "jsonSchema" "json_schema")

-- 把 source 键改名为 target；没有 source 时不动。与上游一样，source 覆盖已有的 target。
remap :: Text -> Text -> JsonObject -> JsonObject
remap source target object = case KeyMap.lookup (Key.fromText source) object of
  Nothing -> object
  Just value -> KeyMap.insert (Key.fromText target) value (KeyMap.delete (Key.fromText source) object)

remapAll :: [(Text, Text)] -> JsonObject -> JsonObject
remapAll renames object = foldl (\acc (source, target) -> remap source target acc) object renames

adjustKey :: Text -> (JsonValue -> JsonValue) -> JsonObject -> JsonObject
adjustKey key f object = case KeyMap.lookup (Key.fromText key) object of
  Just value -> KeyMap.insert (Key.fromText key) (f value) object
  Nothing -> object

overObject :: (JsonObject -> JsonObject) -> JsonValue -> JsonValue
overObject f = \case
  A.Object object -> A.Object (f object)
  other -> other

overArray :: (JsonValue -> JsonValue) -> JsonValue -> JsonValue
overArray f = \case
  A.Array values -> A.Array (fmap f values)
  other -> other
