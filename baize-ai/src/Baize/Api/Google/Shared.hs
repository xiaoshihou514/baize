{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

-- Google Generative AI、Vertex 与 Interactions 共用的部分，对应上游 api/google-shared.ts。
--
-- 上游用 @google/genai SDK 的类型（Content、Part、ThinkingConfig）描述请求；这里把它们写成
-- 代数数据类型，再编码成 SDK 与 REST 共用的 JSON 形状（字段名都是驼峰式）。
module Baize.Api.Google.Shared
  ( -- * 思考等级
    ResolvedGoogleThinkingLevel (..)
  , resolvedThinkingLevel
  , resolveGoogleThinkingLevel
  , usesGoogleThinkingLevel
  , toGoogleThinkingLevel
  , googleApiThinkingLevelText
  , getGoogleBudget
  , GoogleThinkingConfig (..)
  , thinkingConfigValue
  , getDisabledGoogleThinkingConfig
    -- * 流式内容
  , isThinkingPart
  , retainThoughtSignature
    -- * 消息转换
  , GoogleRole (..)
  , GoogleContent (..)
  , GooglePart (..)
  , GoogleText (..)
  , GoogleFunctionCall (..)
  , GoogleFunctionResponse (..)
  , InlineData (..)
  , FunctionResponseValue (..)
  , contentValue
  , requiresToolCallId
  , getGeminiMajorVersion
  , convertMessages
    -- * 工具
  , convertTools
  , supportsGoogleStrictToolSampling
  , FunctionCallingMode (..)
  , functionCallingModeText
  , mapToolChoice
  , resolveGoogleFunctionCallingMode
    -- * 结束与错误
  , formatGooglePromptBlockError
  , mapStopReason
  , retryOnStatus
  , retryGoogleRequest
  , sdkErrorMessage
  , minifyJsonText
  ) where

import Baize.Abort (Aborted (..))
import Baize.Adapter (AdapterContext (..))
import Baize.Compat (CompatFor, GoogleCompat (..))
import Baize.ConstrainedSampling (UnsupportedStrictSchema (..), getJsonSchemaToolParameters, resolveJsonSchemaStrictSampling)
import Baize.Errors (failWith)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json
import Baize.ModelSchema (Modality (..), ModelThinkingLevel (..), ThinkingLevel (..), thinkingLevelText)
import Baize.Options (GoogleApiThinkingLevel (..), GoogleToolChoice (..), ProviderRequestOptions (..), ThinkingBudgets (..))
import Baize.ProviderRetry (RetryConfig (..), retryProviderRequest)
import Baize.Text (sanitizeSurrogates)
import Baize.Thinking (clampThinkingLevel)
import Baize.Transcript (collapseSystemMessages, withoutInitialSystemMessage)
import Baize.TransformMessages (transformMessages)
import Baize.Types
import Baize.Validation.JsText (jsStringLiteral, jsTrim)
import Baize.Validation.Regex (JsRegex, jsRegex, regexTest)
import Control.Exception
import Control.Monad (guard)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR

-- 思考等级

-- | 解析出的 Google 思考等级：白泽的等级去掉 max。
data ResolvedGoogleThinkingLevel
  = ResolvedMinimal
  | ResolvedLow
  | ResolvedMedium
  | ResolvedHigh
  | ResolvedXhigh
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 解析出的等级对应的白泽等级。
resolvedThinkingLevel :: ResolvedGoogleThinkingLevel -> ThinkingLevel
resolvedThinkingLevel = \case
  ResolvedMinimal -> TLMinimal
  ResolvedLow -> TLLow
  ResolvedMedium -> TLMedium
  ResolvedHigh -> TLHigh
  ResolvedXhigh -> TLXhigh

-- | 把白泽支持的等级或模型专属的映射值解析成标准的 Google 等级。映射值不区分大小写。
resolveGoogleThinkingLevel :: Model api -> ThinkingLevel -> Either Text ResolvedGoogleThinkingLevel
resolveGoogleThinkingLevel model level = case T.toLower resolved of
  "minimal" -> Right ResolvedMinimal
  "low" -> Right ResolvedLow
  "medium" -> Right ResolvedMedium
  "high" -> Right ResolvedHigh
  "xhigh" -> Right ResolvedXhigh
  _ ->
    Left
      ( "Unsupported Google thinking level mapping for "
          <> modelProviderOf model
          <> "/"
          <> modelIdOf model
          <> ": "
          <> thinkingLevelText level
          <> " -> "
          <> mappedText
      )
  where
    mapped = mfThinkingLevelMap (modelFields model) >>= Map.lookup (MTLLevel level)
    resolved = case mapped of
      Just (Just value) -> value
      _ -> thinkingLevelText level
    -- 与上游的 String(mapped) 一致：缺席是 undefined，标为不支持是 null。
    mappedText = case mapped of
      Nothing -> "undefined"
      Just Nothing -> "null"
      Just (Just value) -> value

-- Gemini 3 的 Pro 与 Flash，带或不带次版本号，例如 gemini-3.1-pro-preview。
gemini3LevelPattern :: JsRegex
gemini3LevelPattern = jsRegex "gemini-3(?:\\.\\d+)?-(?:pro|flash)"
{-# NOINLINE gemini3LevelPattern #-}

-- 托管的 Gemma 4 的两种命名：gemma-4-* 与 gemma4-*。
gemma4Pattern :: JsRegex
gemma4Pattern = jsRegex "gemma-?4"
{-# NOINLINE gemma4Pattern #-}

-- | 模型是否用 Gemini 离散的 thinkingLevel 控制，而不是按词元的 thinkingBudget。
-- 支持哪些等级由模型的 thinkingLevelMap 决定，这里只选择线格式。
usesGoogleThinkingLevel :: Model api -> Bool
usesGoogleThinkingLevel model =
  regexTest gemini3LevelPattern modelId
    || fromMaybe 0 (getGeminiMajorVersion modelId) >= 4
    || modelId == "gemini-flash-latest"
    || modelId == "gemini-flash-lite-latest"
    || regexTest gemma4Pattern modelId
  where
    modelId = T.toLower (modelIdOf model)

-- | 解析出的等级对应的 Google API 等级。
toGoogleThinkingLevel :: ResolvedGoogleThinkingLevel -> GoogleApiThinkingLevel
toGoogleThinkingLevel = \case
  ResolvedMinimal -> GoogleMinimal
  ResolvedLow -> GoogleLow
  ResolvedMedium -> GoogleMedium
  ResolvedHigh -> GoogleHigh
  ResolvedXhigh -> GoogleXhigh

-- | Google API 等级的线格式。
googleApiThinkingLevelText :: GoogleApiThinkingLevel -> Text
googleApiThinkingLevelText = \case
  GoogleThinkingUnspecified -> "THINKING_LEVEL_UNSPECIFIED"
  GoogleMinimal -> "MINIMAL"
  GoogleLow -> "LOW"
  GoogleMedium -> "MEDIUM"
  GoogleHigh -> "HIGH"
  GoogleXhigh -> "XHIGH"

-- | 用 thinkingBudget 的 Gemini 模型的词元预算：先用自定义预算，再用按模型的默认值，否则 -1（动态）。
getGoogleBudget :: Model api -> ResolvedGoogleThinkingLevel -> Maybe ThinkingBudgets -> Int
getGoogleBudget model resolved customBudgets =
  case customBudgets >>= customFor of
    Just budget -> budget
    Nothing
      | "2.5-pro" `T.isInfixOf` modelId -> pick (128, 2048, 8192, 32768)
      | "2.5-flash-lite" `T.isInfixOf` modelId -> pick (512, 2048, 8192, 24576)
      | "2.5-flash" `T.isInfixOf` modelId -> pick (128, 2048, 8192, 24576)
      | otherwise -> -1
  where
    modelId = modelIdOf model
    -- 预算只到 high，所以 xhigh 用 high 的预算。
    level = if resolved == ResolvedXhigh then ResolvedHigh else resolved
    customFor budgets = case level of
      ResolvedMinimal -> budgetMinimal budgets
      ResolvedLow -> budgetLow budgets
      ResolvedMedium -> budgetMedium budgets
      _ -> budgetHigh budgets
    pick (minimal, low, medium, high) = case level of
      ResolvedMinimal -> minimal
      ResolvedLow -> low
      ResolvedMedium -> medium
      _ -> high :: Int

-- | 请求的 thinkingConfig。缺席的字段不发送。
data GoogleThinkingConfig = GoogleThinkingConfig
  { tcIncludeThoughts :: Maybe Bool
  , tcThinkingBudget :: Maybe Int
  , tcThinkingLevel :: Maybe GoogleApiThinkingLevel
  }
  deriving (Eq, Show)

-- | thinkingConfig 的 JSON。
thinkingConfigValue :: GoogleThinkingConfig -> JsonValue
thinkingConfigValue config =
  A.Object . objectFromList . catMaybes $
    [ ("includeThoughts",) . A.Bool <$> tcIncludeThoughts config
    , ("thinkingBudget",) . A.toJSON <$> tcThinkingBudget config
    , ("thinkingLevel",) . A.String . googleApiThinkingLevelText <$> tcThinkingLevel config
    ]

-- | 关闭思考的设置。用 thinkingLevel 的模型若不能关闭思考，就用它支持的最低等级。
getDisabledGoogleThinkingConfig :: Model api -> Either Text GoogleThinkingConfig
getDisabledGoogleThinkingConfig model
  | not (usesGoogleThinkingLevel model) = Right budgetZero
  | otherwise = case clampThinkingLevel (mfReasoning fields) (mfThinkingLevelMap fields) MTLOff of
      MTLOff -> Right budgetZero
      MTLLevel fallback -> do
        resolved <- resolveGoogleThinkingLevel model fallback
        Right GoogleThinkingConfig {tcIncludeThoughts = Nothing, tcThinkingBudget = Nothing, tcThinkingLevel = Just (toGoogleThinkingLevel resolved)}
  where
    fields = modelFields model
    budgetZero = GoogleThinkingConfig {tcIncludeThoughts = Nothing, tcThinkingBudget = Just 0, tcThinkingLevel = Nothing}

-- 流式内容

-- | 一个流式的 Gemini part 是否是思考。
--
-- thought: true 是思考内容（思考摘要）的唯一标记。thoughtSignature 是模型内部思考的加密表示，
-- 用于多轮之间保持推理上下文；它可以出现在任何 part 上（文本、函数调用等），并不表示这个 part
-- 是思考。回放时带签名的 part 必须原样保留，不能在 part 之间合并或移动签名。
-- 见 https://ai.google.dev/gemini-api/docs/thought-signatures
isThinkingPart :: JsonObject -> Bool
isThinkingPart part = jsonLookup "thought" part == Just (A.Bool True)

-- | 流式期间保留思考签名：有的后端只在一个块的第一个增量上带签名，这里保留最近的非空签名。
-- 只在同一个块之内生效，不在不同的 part 之间移动签名。
retainThoughtSignature :: Maybe Text -> Maybe Text -> Maybe Text
retainThoughtSignature existing incoming = case incoming of
  Just signature | not (T.null signature) -> Just signature
  _ -> existing

-- 思考签名必须是 base64（Google API 的 TYPE_BYTES）。proto3 的 JSON 映射接受标准与 URL 安全两种
-- base64，有的 Gemini 兼容服务返回 URL 安全的签名。
isValidThoughtSignature :: Text -> Bool
isValidThoughtSignature signature =
  not (T.null signature)
    && T.length signature `mod` 4 == 0
    && not (T.null body)
    && padding `elem` ["", "=", "=="]
  where
    (body, padding) = T.span isBase64Char signature
    isBase64Char c = isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ("+/_-" :: String)

-- 只保留同一提供商与模型的、合法 base64 的签名。
resolveThoughtSignature :: Bool -> Maybe Text -> Maybe Text
resolveThoughtSignature sameProviderAndModel signature = case signature of
  Just value | sameProviderAndModel, isValidThoughtSignature value -> Just value
  _ -> Nothing

-- 消息转换

-- | 一轮对话的角色。
data GoogleRole = RoleUser | RoleModel
  deriving (Eq, Show)

-- | 内联的 base64 数据。
data InlineData = InlineData {inlineMimeType :: !Text, inlineData :: !Text}
  deriving (Eq, Show)

-- | 函数结果：成功放在 output 下，失败放在 error 下。
data FunctionResponseValue = FunctionOutput !Text | FunctionError !Text
  deriving (Eq, Show)

-- | 一个 part。
data GooglePart
  = TextPart !GoogleText
  | InlineDataPart !InlineData
  | FunctionCallPart !GoogleFunctionCall
  | FunctionResponsePart !GoogleFunctionResponse
  deriving (Eq, Show)

-- | 文本或思考 part。
data GoogleText = GoogleText
  { partText :: !Text
  , partThought :: !Bool
  , partThoughtSignature :: Maybe Text
  }
  deriving (Eq, Show)

-- | 函数调用 part。
data GoogleFunctionCall = GoogleFunctionCall
  { callName :: !Text
  , callArgs :: !JsonObject
  , callId :: Maybe Text
  , callThoughtSignature :: Maybe Text
  }
  deriving (Eq, Show)

-- | 函数结果 part。
data GoogleFunctionResponse = GoogleFunctionResponse
  { responseName :: !Text
  , responseValue :: !FunctionResponseValue
  , responseParts :: [InlineData]
  -- ^ Gemini 3 起放在函数结果里的图片。
  , responseId :: Maybe Text
  }
  deriving (Eq, Show)

-- | 一轮对话。
data GoogleContent = GoogleContent {contentRole :: !GoogleRole, contentParts :: [GooglePart]}
  deriving (Eq, Show)

-- | 一轮对话的 JSON，与 SDK 的 Content 和 REST 的 Content 形状相同。
contentValue :: GoogleContent -> JsonValue
contentValue content =
  A.object
    [ ("role", A.String (case contentRole content of RoleUser -> "user"; RoleModel -> "model"))
    , ("parts", A.toJSON (map partValue (contentParts content)))
    ]
  where
    inlineValue inline = A.object [("mimeType", A.String (inlineMimeType inline)), ("data", A.String (inlineData inline))]
    signatureField = fmap (("thoughtSignature",) . A.String)
    partValue = \case
      TextPart (GoogleText text thought signature) ->
        A.Object . objectFromList . catMaybes $
          [Just ("text", A.String text), if thought then Just ("thought", A.Bool True) else Nothing, signatureField signature]
      InlineDataPart inline -> A.object [("inlineData", inlineValue inline)]
      FunctionCallPart (GoogleFunctionCall name args identifier signature) ->
        A.Object . objectFromList . catMaybes $
          [ Just
              ( "functionCall"
              , A.Object . objectFromList . catMaybes $
                  [Just ("name", A.String name), Just ("args", A.Object args), ("id",) . A.String <$> identifier]
              )
          , signatureField signature
          ]
      FunctionResponsePart (GoogleFunctionResponse name value parts identifier) ->
        A.object
          [ ( "functionResponse"
            , A.Object . objectFromList . catMaybes $
                [ Just ("name", A.String name)
                , Just
                    ( "response"
                    , case value of
                        FunctionOutput output -> A.object [("output", A.String output)]
                        FunctionError err -> A.object [("error", A.String err)]
                    )
                , if null parts then Nothing else Just ("parts", A.toJSON [A.object [("inlineData", inlineValue inline)] | inline <- parts])
                , ("id",) . A.String <$> identifier
                ]
            )
          ]

-- | 通过 Google API 访问、要求函数调用与结果带显式 id 的模型。
requiresToolCallId :: Text -> Bool
requiresToolCallId modelId =
  "claude-" `T.isPrefixOf` modelId
    || "gpt-oss-" `T.isPrefixOf` modelId
    || maybe False (>= 3) (getGeminiMajorVersion modelId)

-- | 模型 id 里 Gemini 的主版本号。不锚定开头：有的服务给 id 加前缀，例如 randomprefix-gemini-4-argon。
-- 对应上游的 /gemini(?:-live)?-(\d+)/。
getGeminiMajorVersion :: Text -> Maybe Int
getGeminiMajorVersion modelId = firstJust (map versionAfter (drop 1 (T.splitOn "gemini" (T.toLower modelId))))
  where
    -- 每次出现 "gemini" 之后的文字；回溯规则与正则相同：先试 -live-，再试 -。
    versionAfter rest = firstJust [T.stripPrefix "-live-" rest >>= digits, T.stripPrefix "-" rest >>= digits]
    digits text = case TR.decimal text of
      Right (value, _) -> Just value
      Left _ -> Nothing
    firstJust = foldr (\candidate acc -> maybe acc Just candidate) Nothing

-- Gemini 3 之前的模型不接受函数结果里的图片；不是 Gemini 的模型都接受。
supportsMultimodalFunctionResponse :: Text -> Bool
supportsMultimodalFunctionResponse modelId = maybe True (>= 3) (getGeminiMajorVersion modelId)

-- | 把转录转换成 Gemini 的 contents。Gemini 没有对话中途的系统消息，开头的提示作为
-- systemInstruction 另外发送。最后的参数是合成工具结果使用的时间戳（Unix 毫秒）。
convertMessages :: Model api -> TranscriptContext -> Int -> [GoogleContent]
convertMessages model context timestamp = foldl' step [] transformed
  where
    modelId = modelIdOf model
    includeId = requiresToolCallId modelId
    normalizeToolCallId identifier
      | not includeId = identifier
      | otherwise = T.take 64 (T.map (\c -> if isAsciiAlphaNum c || c == '_' || c == '-' then c else '_') identifier)
    isAsciiAlphaNum c = isAlphaNum c && c < '\x80'
    conversation = withoutInitialSystemMessage (transcriptMessages (collapseSystemMessages context))
    transformed =
      transformMessages (modelInputOf model) (modelProviderOf model) (modelApiText model) modelId (Just normalizeToolCallId) timestamp conversation
    isBlank text = T.null (jsTrim text)

    step contents = \case
      MUser message -> case umContent message of
        UserText text -> contents ++ [GoogleContent RoleUser [TextPart (GoogleText (sanitizeSurrogates text) False Nothing)]]
        UserBlocks blocks
          | null blocks -> contents
          | otherwise -> contents ++ [GoogleContent RoleUser (map userPart blocks)]
      MAssistant message ->
        let sameProviderAndModel = amProvider message == modelProviderOf model && amModel message == modelId
            parts = concatMap (assistantParts sameProviderAndModel) (amContent message)
         in if null parts then contents else contents ++ [GoogleContent RoleModel parts]
      MToolResult message -> toolResultContents contents message
      _ -> contents

    userPart = \case
      UText block -> TextPart (GoogleText (sanitizeSurrogates (txText block)) False Nothing)
      UImage image -> InlineDataPart (InlineData (icMimeType image) (icData image))

    assistantParts sameProviderAndModel = \case
      AText block ->
        let signature = resolveThoughtSignature sameProviderAndModel (txSignature block)
         in -- 空的文本块被跳过，除非它带着思考签名：Gemini 可能把签名放在可见文字为空的 part 上，
            -- 并要求回传；丢掉它会打断推理链，模型会在任务中途以只有思考的 STOP 结束。
            if isBlank (txText block) && not (isJust signature)
              then []
              else [TextPart (GoogleText (sanitizeSurrogates (txText block)) False signature)]
      AThinking block
        -- 只有同一提供商与模型才保留为思考块，否则转成没有标签的纯文本，免得模型模仿标签。
        | sameProviderAndModel ->
            let signature = resolveThoughtSignature sameProviderAndModel (thSignature block)
             in if isBlank (thText block) && not (isJust signature)
                  then []
                  else [TextPart (GoogleText (sanitizeSurrogates (thText block)) True signature)]
        | isBlank (thText block) -> []
        | otherwise -> [TextPart (GoogleText (sanitizeSurrogates (thText block)) False Nothing)]
      AToolCall call ->
        [ FunctionCallPart
            GoogleFunctionCall
            { callName = tcName call
            , callArgs = tcArguments call
            , callId = if includeId then Just (tcId call) else Nothing
            , callThoughtSignature = resolveThoughtSignature sameProviderAndModel (tcThoughtSignature call)
            }
        ]

    toolResultContents contents message =
      let textResult = T.intercalate "\n" [txText block | UText block <- trContent message]
          images
            | ImageModality `elem` modelInputOf model = [InlineData (icMimeType image) (icData image) | UImage image <- trContent message]
            | otherwise = []
          hasText = not (isBlank textResult)
          hasImages = not (null images)
          multimodal = supportsMultimodalFunctionResponse modelId
          value
            | hasText = sanitizeSurrogates textResult
            | hasImages = "(see attached image)"
            | otherwise = ""
          responsePart =
            FunctionResponsePart
              GoogleFunctionResponse
              { responseName = trToolName message
              , responseValue = if trIsError message then FunctionError value else FunctionOutput value
              , responseParts = if hasImages && multimodal then images else []
              , responseId = if includeId then Just (trToolCallId message) else Nothing
              }
          isFunctionResponse = \case
            FunctionResponsePart {} -> True
            _ -> False
          -- Cloud Code Assist 要求全部函数结果在同一个用户轮里：上一轮已是带函数结果的用户轮时并入。
          merged = case reverse contents of
            GoogleContent RoleUser parts : earlier
              | any isFunctionResponse parts -> reverse earlier ++ [GoogleContent RoleUser (parts ++ [responsePart])]
            _ -> contents ++ [GoogleContent RoleUser [responsePart]]
          -- Gemini 3 之前的模型把图片放在单独的用户轮里。
          imageTurn
            | hasImages && not multimodal = [GoogleContent RoleUser (TextPart (GoogleText "Tool result image:" False Nothing) : map InlineDataPart images)]
            | otherwise = []
       in merged ++ imageTurn

-- 工具

-- 只是声明元数据、OpenAPI 不接受的关键字。
jsonSchemaMetaDeclarations :: [Text]
jsonSchemaMetaDeclarations = ["$schema", "$id", "$anchor", "$dynamicAnchor", "$vocabulary", "$comment", "$defs", "definitions"]

-- 递归去掉对象里的元声明。数组原样返回，与上游一致。
sanitizeForOpenApi :: JsonValue -> JsonValue
sanitizeForOpenApi = \case
  A.Object object ->
    A.Object (KeyMap.fromList [(key, sanitizeForOpenApi value) | (key, value) <- KeyMap.toList object, Key.toText key `notElem` jsonSchemaMetaDeclarations])
  other -> other

-- 值是名字到子 schema 的映射的关键字：它们的键不是 schema 关键字。
jsonSchemaNameMaps :: [Text]
jsonSchemaNameMaps = ["properties", "patternProperties", "$defs", "definitions", "dependentSchemas", "dependencies"]

-- 值是子 schema 或子 schema 数组的关键字，不是字面数据。
jsonSchemaSubschemas :: [Text]
jsonSchemaSubschemas =
  [ "additionalProperties"
  , "unevaluatedProperties"
  , "propertyNames"
  , "items"
  , "prefixItems"
  , "additionalItems"
  , "unevaluatedItems"
  , "contains"
  , "allOf"
  , "anyOf"
  , "oneOf"
  , "not"
  , "if"
  , "then"
  , "else"
  , "contentSchema"
  ]

-- 把字符串与数字的 const 改写成只有一个值的 enum：Gemini 在 parametersJsonSchema 里忽略 const，
-- 但遵守 enum。第一个参数表示当前对象是名字映射（它的键是名字，不是关键字）。
rewriteConstAsEnum :: Bool -> JsonValue -> JsonValue
rewriteConstAsEnum isNameMap = \case
  A.Array items -> A.Array (fmap (rewriteConstAsEnum False) items)
  A.Object object ->
    let rewritten = KeyMap.mapWithKey rewriteMember object
        rewriteMember key value
          | isNameMap || Key.toText key `elem` jsonSchemaSubschemas = rewriteConstAsEnum False value
          | Key.toText key `elem` jsonSchemaNameMaps = rewriteConstAsEnum True value
          | otherwise = value
     in A.Object $ case KeyMap.lookup "const" rewritten of
          Just constant
            | not isNameMap
            , not (KeyMap.member "enum" rewritten)
            , isStringOrNumber constant ->
                KeyMap.insert "enum" (A.toJSON [constant]) (KeyMap.delete "const" rewritten)
          _ -> rewritten
  other -> other
  where
    isStringOrNumber = \case
      A.String _ -> True
      A.Number _ -> True
      _ -> False

-- | 把工具转换成 Gemini 的 functionDeclarations。没有工具时为 Nothing。
--
-- 默认用支持完整 JSON Schema（anyOf、oneOf 等）的 parametersJsonSchema；Gemini 在那里忽略 const，
-- 所以字符串与数字的 const 改成单值 enum。第二个参数为 True 时改用旧的 parameters 字段
-- （OpenAPI 3.03 Schema）：Cloud Code Assist 上的 Claude 模型需要它，API 把它翻译成 input_schema。
-- 第三个参数是模型是否支持严格模式。工具要求严格却做不到时失败。
convertTools :: [Tool] -> Bool -> Bool -> Either Text (Maybe [JsonValue])
convertTools [] _ _ = Right Nothing
convertTools tools useParameters supportsStrictMode = do
  declarations <- mapM declaration tools
  Right (Just [A.object [("functionDeclarations", A.toJSON declarations)]])
  where
    declaration tool = do
      strict <- resolveJsonSchemaStrictSampling tool supportsStrictMode Nothing
      parameters <- either (Left . unsupportedReason) Right (getJsonSchemaToolParameters tool strict)
      Right $
        A.object
          [ ("name", A.String (toolName tool))
          , ("description", A.String (toolDescription tool))
          , if useParameters
              then ("parameters", sanitizeForOpenApi (A.Object parameters))
              else ("parametersJsonSchema", rewriteConstAsEnum False (A.Object parameters))
          ]

-- | Gemini 3 起在校验的工具调用模式下强制必填参数。『gcSupportsStrictMode』覆盖按 id 的检测，
-- 例如 id 里没有版本号的 Gemini 模型。
supportsGoogleStrictToolSampling :: (CompatFor api ~ GoogleCompat) => Model api -> Bool
supportsGoogleStrictToolSampling model =
  fromMaybe (maybe False (>= 3) (getGeminiMajorVersion (modelIdOf model))) (modelCompat model >>= gcSupportsStrictMode)

-- | Gemini 的函数调用模式。
data FunctionCallingMode = ModeAuto | ModeNone | ModeAny | ModeValidated
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 函数调用模式的线格式。
functionCallingModeText :: FunctionCallingMode -> Text
functionCallingModeText = \case
  ModeAuto -> "AUTO"
  ModeNone -> "NONE"
  ModeAny -> "ANY"
  ModeValidated -> "VALIDATED"

-- | 工具选择对应的函数调用模式。
mapToolChoice :: GoogleToolChoice -> FunctionCallingMode
mapToolChoice = \case
  GoogleAuto -> ModeAuto
  GoogleNone -> ModeNone
  GoogleAny -> ModeAny

-- | 请求的函数调用模式：none 与 any 原样使用；有工具以严格模式发送时用 VALIDATED；
-- 否则按工具选择，没有选择时不发送。
resolveGoogleFunctionCallingMode :: [Tool] -> Maybe GoogleToolChoice -> Bool -> Either Text (Maybe FunctionCallingMode)
resolveGoogleFunctionCallingMode tools toolChoice supportsStrictMode = do
  strictness <- mapM (\tool -> resolveJsonSchemaStrictSampling tool supportsStrictMode Nothing) tools
  Right $ case toolChoice of
    Just choice | choice `elem` [GoogleNone, GoogleAny] -> Just (mapToolChoice choice)
    _
      | or strictness -> Just ModeValidated
      | otherwise -> mapToolChoice <$> toolChoice

-- 结束与错误

-- | 提示被拦截、响应里没有候选时的错误消息。参数是提供商名（"Google"、"Google Vertex"）与 promptFeedback。
formatGooglePromptBlockError :: Text -> JsonObject -> Text
formatGooglePromptBlockError providerName feedback = T.intercalate ". " (blocked : message ++ ratings)
  where
    field name = jsonLookup name feedback >>= jsonText
    nonEmpty = mfilter' (not . T.null)
    blocked = providerName <> " prompt blocked: " <> fromMaybe "unknown reason" (nonEmpty (field "blockReason"))
    message = maybe [] pure (nonEmpty (field "blockReasonMessage"))
    ratingTexts =
      [ category <> maybe "" (\probability -> " (" <> probability <> ")") (nonEmpty (jsonLookup "probability" rating >>= jsonText))
      | A.Object rating <- fromMaybe [] (jsonLookup "safetyRatings" feedback >>= jsonList)
      , Just category <- [nonEmpty (jsonLookup "category" rating >>= jsonText)]
      ]
    ratings
      | null ratingTexts = []
      | otherwise = ["Safety rating" <> (if length ratingTexts == 1 then "" else "s") <> ": " <> T.intercalate ", " ratingTexts]
    mfilter' p value = case value of
      Just x | p x -> Just x
      _ -> Nothing

-- | 把 Gemini 的 finishReason 映射成停止原因。未知的值是错误。
mapStopReason :: Text -> Either Text StopReason
mapStopReason reason
  | reason == "STOP" = Right StopStop
  -- CONTINUATION：单次请求的词元上限在生成完成之前到达；白泽不用续接令牌继续。
  | reason `elem` ["MAX_TOKENS", "CONTINUATION"] = Right StopLength
  | reason `elem` errorReasons = Right StopError
  | otherwise = Left ("Unhandled stop reason: " <> reason)
  where
    errorReasons =
      [ "BLOCKLIST"
      , "PROHIBITED_CONTENT"
      , "SPII"
      , "SAFETY"
      , "IMAGE_SAFETY"
      , "IMAGE_PROHIBITED_CONTENT"
      , "IMAGE_RECITATION"
      , "IMAGE_OTHER"
      , "RECITATION"
      , "FINISH_REASON_UNSPECIFIED"
      , "OTHER"
      , "LANGUAGE"
      , "MALFORMED_FUNCTION_CALL"
      , "UNEXPECTED_TOOL_CALL"
      , "TOO_MANY_TOOL_CALLS"
      , "NO_IMAGE"
      , "MISSING_THOUGHT_SIGNATURE"
      , "MALFORMED_RESPONSE"
      , "ESCALATION"
      , "PUP_LIMITED_DISABLED"
      , "MODEL_ARMOR"
      ]

-- 不参与重试的失败：在重试逻辑之外原样抛出。
newtype NotRetried = NotRetried SomeException
  deriving (Show)

instance Exception NotRetried

-- | 按共享的重试策略运行请求，但只有带 HTTP 状态的失败参与重试。上游的重试只认带 status 的错误，
-- 连接失败、超时与协议错误都立即抛出；白泽的『retryProviderRequest』还会重试连接错误，这里把它们挡在外面。
retryOnStatus :: RetryConfig -> IO a -> IO a
retryOnStatus config action =
  retryProviderRequest config guarded `catch` \(NotRetried e) -> throwIO e
  where
    guarded =
      action `catch` \(e :: SomeException) ->
        if
          | Just (_ :: HttpStatusError) <- fromException e -> throwIO e
          | Just (_ :: Aborted) <- fromException e -> throwIO e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> throwIO (NotRetried e)

-- | 以共享的重试策略（408、409、429、5xx，指数退避）运行一次 generateContent 请求，对应上游的
-- retryGoogleRequest。SDK 的错误只有状态没有响应头，所以 retry-after 与 x-should-retry 不起作用；
-- 这里照样丢掉响应头。若 429 的错误体带 Google RPC RetryInfo，则服从该延迟和请求设置的上限。
-- 最终的 HTTP 失败以 SDK 的消息格式抛出（见『sdkErrorMessage』）。
-- 每次尝试的状态与响应头已由传输层交给 onResponse，这里不再重复报告。
retryGoogleRequest :: AdapterContext -> IO a -> IO a
retryGoogleRequest adapter request =
  retryOnStatus config (request `catch` \(e :: HttpStatusError) -> throwIO (asSdkError e))
    `catch` \(e :: HttpStatusError) -> failWith (httpErrorBody e)
  where
    options = adapterOptions adapter
    config =
      RetryConfig
        { retryMaxRetries = fromMaybe 0 (prMaxRetries options)
        , retryMaxDelayMs = prMaxRetryDelayMs options
        , retrySignal = adapterSignal adapter
        , retryNoRetryStatuses = []
        , retryOnErrorResponse = \_ -> pure ()
        }
    -- 只把错误体中的合法延迟交给共享重试器；onResponse 看到的仍是真实响应头。
    asSdkError e =
      e
        { httpErrorHeaders = [("retry-after-ms", T.pack (show delay)) | Just delay <- [quotaRetryDelayMs e]]
        , httpErrorBody = sdkErrorMessage e
        }

quotaRetryDelayMs :: HttpStatusError -> Maybe Int
quotaRetryDelayMs e = do
  guard (httpErrorStatus e == 429)
  root <- A.decodeStrict (TE.encodeUtf8 (httpErrorBody e)) >>= jsonValueObject
  err <- jsonLookup "error" root >>= jsonValueObject
  details <- jsonLookup "details" err >>= jsonList
  listToMaybe
    [ delay
    | A.Object detail <- details
    , jsonLookup "@type" detail == Just (A.String "type.googleapis.com/google.rpc.RetryInfo")
    , Just duration <- [jsonLookup "retryDelay" detail >>= jsonText]
    , Just delay <- [durationMillis duration]
    ]
  where
    -- Protobuf Duration 的 JSON 形如 "120s" 或 "0.000001s"。向上取整，避免早于服务端的要求重试。
    durationMillis duration = do
      value <- T.stripSuffix "s" duration
      (seconds, rest) <- either (const Nothing) Just (TR.decimal value :: Either String (Integer, Text))
      millis <- case T.uncons rest of
        Nothing -> Just 0
        Just ('.', fraction) -> do
          guard (not (T.null fraction) && T.length fraction <= 9 && T.all isDigit fraction)
          let (first, more) = T.splitAt 3 (T.justifyLeft 3 '0' fraction)
          (ms, _) <- either (const Nothing) Just (TR.decimal first)
          pure (ms + if T.any (/= '0') more then 1 else 0)
        _ -> Nothing
      -- 共享重试器用 Double 读毫秒、Int 算等待。限制为 Protobuf Duration 的合法范围，
      -- 再留出格式化秒数的空间，避免 32 位平台的 Int 溢出。
      guard (seconds <= 315_576_000_000 && (seconds < 315_576_000_000 || millis == 0))
      pure (fromInteger (min (seconds * 1000 + millis) (toInteger (maxBound :: Int) - 999)))

-- | @google/genai 对非 2xx 响应抛出的 ApiError 的消息：响应是 JSON 时是重新序列化的响应体，
-- 否则是 {"error":{"message":<响应体>,"code":<状态>,"status":<原因短语>}}。
sdkErrorMessage :: HttpStatusError -> Text
sdkErrorMessage e
  | isJson, Right _ <- parseJsonWithRepair (httpErrorBody e) = minifyJsonText (httpErrorBody e)
  | otherwise =
      "{\"error\":{\"message\":"
        <> jsStringLiteral (httpErrorBody e)
        <> ",\"code\":"
        <> T.pack (show (httpErrorStatus e))
        <> ",\"status\":"
        <> jsStringLiteral (httpErrorStatusText e)
        <> "}}"
  where
    isJson = maybe False ("application/json" `T.isInfixOf`) (lookup "content-type" [(T.toLower name, value) | (name, value) <- httpErrorHeaders e])

-- | 去掉 JSON 文本里字符串之外的空白，相当于 JSON.stringify(JSON.parse(text))，但保留键的顺序。
minifyJsonText :: Text -> Text
minifyJsonText = T.pack . go False False . T.unpack
  where
    go _ _ [] = []
    go inString escaped (c : rest)
      | inString && escaped = c : go True False rest
      | inString = c : go (c /= '"') (c == '\\') rest
      | c == '"' = c : go True False rest
      | c `elem` (" \t\n\r" :: String) = go False False rest
      | otherwise = c : go False False rest
