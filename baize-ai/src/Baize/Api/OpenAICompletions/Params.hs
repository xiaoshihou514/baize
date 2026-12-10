{-# LANGUAGE DataKinds #-}

-- Chat Completions 请求体的组装，对应上游 openai-completions.ts 的 buildParams：
-- 消息与工具、提示缓存、最大词元字段、各种思考参数格式、思考预算、路由偏好与采样参数。
module Baize.Api.OpenAICompletions.Params
  ( buildParams
  , effortLevel
  , levelEffort
  ) where

import Baize.Api (ApiKind (OpenAICompletions))
import Baize.Api.OpenAICompletions.Compat
import Baize.Api.OpenAICompletions.Messages
import Baize.Api.Shared.OpenAIPromptCache (clampOpenAIPromptCacheKey)
import Baize.Codec.Compat (thinkingTokenBudgetFieldText)
import Baize.Compat
import Baize.Errors (failWith)
import Baize.Json (JsonObject, JsonValue)
import Baize.ModelSchema
import Baize.Options
import Baize.SimpleOptions (clampThinkingBudgetToAnswerRoom, resolveSamplingParams, thinkingBudgetForLevel)
import Baize.Transcript (TranscriptToolSupport (..), TranscriptTools (..), resolveTranscriptTools)
import Baize.Types
import Control.Monad (guard)
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T

-- | OpenAI 推理努力等级对应的白泽思考等级；none 表示关闭。
effortLevel :: OpenAIReasoningEffort -> Maybe ThinkingLevel
effortLevel = \case
  OpenAIEffortNone -> Nothing
  OpenAIEffortMinimal -> Just TLMinimal
  OpenAIEffortLow -> Just TLLow
  OpenAIEffortMedium -> Just TLMedium
  OpenAIEffortHigh -> Just TLHigh
  OpenAIEffortXhigh -> Just TLXhigh
  OpenAIEffortMax -> Just TLMax

-- | 白泽思考等级对应的 OpenAI 推理努力等级。
levelEffort :: ThinkingLevel -> OpenAIReasoningEffort
levelEffort = \case
  TLMinimal -> OpenAIEffortMinimal
  TLLow -> OpenAIEffortLow
  TLMedium -> OpenAIEffortMedium
  TLHigh -> OpenAIEffortHigh
  TLXhigh -> OpenAIEffortXhigh
  TLMax -> OpenAIEffortMax

-- 思考等级映射里的一项：Nothing 是缺席（undefined），Just Nothing 是 null。
data Mapped = Undefined | MappedNull | MappedText Text

-- | 组装请求体。最后一个参数是语法约束工具的名字到其输入属性。
buildParams ::
  Model 'OpenAICompletions ->
  TranscriptContext ->
  ApiStreamOptions 'OpenAICompletions ->
  ResolvedCompat ->
  CacheRetention ->
  Map Text Text ->
  IO JsonObject
buildParams model context options compat cacheRetention grammarToolInputProperties = do
  convertedMessages <- convertMessages model context compat grammarToolInputProperties
  convertedTools <-
    if null (requestTools transcriptTools)
      then pure Nothing
      else either failWith (pure . Just) (convertTools (requestTools transcriptTools) compat)
  let toolsField = case convertedTools of
        Just tools -> Just tools
        Nothing | rcRequiresToolsWithToolHistory compat && hasToolHistory messages -> Just []
        Nothing -> Nothing
      (finalMessages, finalTools) = case cacheControlFor compat cacheRetention of
        Just cacheControl -> applyAnthropicCacheControl cacheControl convertedMessages toolsField
        Nothing -> (convertedMessages, toolsField)
      base =
        [ "model" .= modelIdOf model
        , "messages" .= finalMessages
        , "stream" .= True
        ]
          ++ ["prompt_cache_key" .= key | cacheRetention /= CacheNone, supportsPromptCacheKey, Just key <- [clampOpenAIPromptCacheKey (streamSessionId options)]]
          ++ ["prompt_cache_retention" .= ("24h" :: Text) | cacheRetention == CacheLong, rcSupportsLongCacheRetention compat]
          ++ ["stream_options" .= A.object ["include_usage" .= True] | rcSupportsUsageInStreaming compat]
          ++ ["store" .= False | rcSupportsStore compat]
          ++ [maxTokensKey .= n | Just n <- [maxTokens]]
          ++ ["temperature" .= t | Just t <- [streamTemperature options]]
          ++ ["tools" .= tools | Just tools <- [finalTools]]
          ++ ["tool_stream" .= True | isJust convertedTools, rcZaiToolStream compat]
          ++ ["tool_choice" .= toolChoiceValue choice | Just choice <- [ocpToolChoice extra]]
          ++ ["priority" .= priority | Just priority <- [rcVllmPriority compat]]
          ++ thinkingMembers
          -- 推理与回答共用 max_tokens：不设上限的推理可能耗尽整个回复，既没有回答也没有工具调用。
          -- 预算字段与思考格式无关：同一个服务可以同时服务 zai、qwen 或 chat-template 模型。
          ++ [Key.fromText (thinkingTokenBudgetFieldText field) .= budget | Just field <- [budgetField], Just budget <- [thinkingBudget]]
          ++ ["provider" .= routing | Just routing <- [rcOpenRouterRouting compat]]
          ++ vercelMembers
      params = foldl (\acc (k, v) -> KeyMap.insert k v acc) KeyMap.empty base
      -- 采样参数最后并入，覆盖同名的请求字段。
      sampling = resolveSamplingParams model (maybe MTLOff MTLLevel effort) (streamSamplingParams options)
  pure (maybe params (`KeyMap.union` params) sampling)
  where
    fields = modelFields model
    extra = streamExtra options
    messages = transcriptMessages context
    effort = ocpReasoningEffort extra >>= effortLevel
    transcriptTools =
      resolveTranscriptTools
        messages
        (if rcSupportsMidConvoSystemMessages compat && rcSupportsMidConvoToolAdditions compat then ToolSupportAdditions else ToolSupportNone)
    promptCacheKeyMode = fromMaybe PCKAuto (rcPromptCacheKeyMode compat)
    supportsPromptCacheKey =
      promptCacheKeyMode == PCKEnabled
        || ( promptCacheKeyMode == PCKAuto
               && ("api.openai.com" `T.isInfixOf` mfBaseUrl fields || (cacheRetention == CacheLong && rcSupportsLongCacheRetention compat))
           )
    maxTokens = case streamMaxTokens options of
      Just n | n /= 0 -> Just n
      _ -> Nothing
    -- max_tokens 已被 OpenAI 弃用，但有的兼容提供商只接受它。
    maxTokensKey = case rcMaxTokensField compat of
      MaxTokens -> "max_tokens"
      MaxCompletionTokens -> "max_completion_tokens"
    budgetField = case rcThinkingTokenBudgetField compat of
      Just field -> Just field
      Nothing | rcSupportsThinkingTokenBudget compat -> Just BudgetFieldTokenBudget
      Nothing -> Nothing
    thinkingBudget = do
      level <- effort
      guard (mfReasoning fields)
      let ceilingTokens = fromMaybe (mfMaxTokens fields) maxTokens
          budget = clampThinkingBudgetToAnswerRoom (thinkingBudgetForLevel level (ocpThinkingBudgets extra)) ceilingTokens
      if budget > 0 then Just budget else Nothing

    mapped :: ModelThinkingLevel -> Mapped
    mapped level = case mfThinkingLevelMap fields >>= Map.lookup level of
      Nothing -> Undefined
      Just Nothing -> MappedNull
      Just (Just value) -> MappedText value
    -- map?.[level] ?? effort
    mappedOr level fallback = case mapped level of
      MappedText value -> value
      _ -> fallback
    -- map?.off !== null
    offAllowed = case mapped MTLOff of
      MappedNull -> False
      _ -> True
    effortText = thinkingLevelText
    supportsEffort = rcSupportsReasoningEffort compat

    thinkingMembers :: [(A.Key, JsonValue)]
    thinkingMembers
      | not (mfReasoning fields) = []
      | otherwise = case rcThinkingFormat compat of
          FormatZai ->
            [ "thinking"
                .= case effort of
                  Just _ -> A.object ["type" .= ("enabled" :: Text), "clear_thinking" .= False]
                  Nothing -> A.object ["type" .= ("disabled" :: Text)]
            ]
              ++ [ "reasoning_effort" .= value
                 | Just level <- [effort]
                 , supportsEffort
                 , Just value <- [case mapped (MTLLevel level) of Undefined -> Just (effortText level); MappedNull -> Nothing; MappedText v -> Just v]
                 ]
          FormatQwen ->
            ["enable_thinking" .= isJust effort]
              ++ ["reasoning_effort" .= mappedOr (MTLLevel level) (effortText level) | Just level <- [effort], supportsEffort]
          FormatQwenChatTemplate ->
            ["chat_template_kwargs" .= A.object ["enable_thinking" .= isJust effort, "preserve_thinking" .= True]]
          FormatChatTemplate ->
            ["chat_template_kwargs" .= values | Just values <- [chatTemplateValues (rcChatTemplateKwargs compat)]]
          FormatBaseten ->
            ["chat_template_args" .= values | Just values <- [chatTemplateValues (rcChatTemplateArgs compat)]]
              ++ [ "reasoning_effort" .= value
                 | supportsEffort
                 , Just value <- [case mapped (maybe MTLOff MTLLevel effort) of Undefined -> effortText <$> effort; MappedNull -> Nothing; MappedText v -> Just v]
                 ]
          FormatDeepSeek -> deepSeekMembers
          FormatAntLing -> deepSeekMembers
          FormatOpenRouter ->
            -- OpenRouter 用嵌套的 reasoning 对象在各提供商之间统一推理设置。
            case effort of
              Just level -> ["reasoning" .= A.object ["effort" .= mappedOr (MTLLevel level) (effortText level)]]
              Nothing
                | offAllowed -> ["reasoning" .= A.object ["effort" .= mappedOr MTLOff "none"]]
                | otherwise -> []
          FormatTogether ->
            ["reasoning" .= A.object ["enabled" .= isJust effort]]
              ++ ["reasoning_effort" .= mappedOr (MTLLevel level) (effortText level) | Just level <- [effort], supportsEffort]
          FormatStringThinking -> case effort of
            Just level -> ["thinking" .= mappedOr (MTLLevel level) (effortText level)]
            Nothing
              | offAllowed -> ["thinking" .= mappedOr MTLOff "none"]
              | otherwise -> []
          FormatOpenAI -> openAIMembers
      where
        deepSeekMembers =
          ( case effort of
              Just _ -> ["thinking" .= A.object ["type" .= ("enabled" :: Text)]]
              Nothing
                | offAllowed -> ["thinking" .= A.object ["type" .= ("disabled" :: Text)]]
                | otherwise -> []
          )
            ++ ["reasoning_effort" .= mappedOr (MTLLevel level) (effortText level) | Just level <- [effort], supportsEffort]
        -- OpenAI 风格的 reasoning_effort。
        openAIMembers
          | not supportsEffort = []
          | otherwise = case effort of
              Just level -> ["reasoning_effort" .= mappedOr (MTLLevel level) (effortText level)]
              Nothing -> case mapped MTLOff of
                MappedText off -> ["reasoning_effort" .= off]
                _ -> []

    -- 聊天模板参数：字面量原样，变量按思考设置取值；取不到值的键省略，全部省略时没有这个字段。
    chatTemplateValues :: Map Text ChatTemplateKwargValue -> Maybe JsonValue
    chatTemplateValues values =
      let resolved = [(Key.fromText key, value) | (key, kwarg) <- Map.toList values, Just value <- [resolveKwarg kwarg]]
       in if null resolved then Nothing else Just (A.object resolved)
    resolveKwarg = \case
      KwargVar var omitWhenOff
        | Nothing <- effort, omitWhenOff == Just True -> Nothing
        | otherwise -> case var of
            VarThinkingEnabled -> Just (Bool (isJust effort))
            VarThinkingBudget -> A.toJSON <$> thinkingBudget
            VarThinkingEffort -> case mapped (maybe MTLOff MTLLevel effort) of
              Undefined -> String . effortText <$> effort
              MappedText value -> Just (String value)
              MappedNull -> Nothing
      literal -> Just (A.toJSON literal)

    vercelMembers = case rcVercelGatewayRouting compat of
      Just routing
        | isJust (vgOnly routing) || isJust (vgOrder routing) ->
            [ "providerOptions"
                .= A.object
                  [ "gateway"
                      .= A.object (["only" .= only | Just only <- [vgOnly routing]] ++ ["order" .= order | Just order <- [vgOrder routing]])
                  ]
            ]
      _ -> []

-- 工具选择的线格式。
toolChoiceValue :: FunctionToolChoice -> JsonValue
toolChoiceValue = \case
  FunctionAuto -> String "auto"
  FunctionNone -> String "none"
  FunctionRequired -> String "required"
  FunctionNamed name -> A.object ["type" .= ("function" :: Text), "function" .= A.object ["name" .= name]]

-- 对话里是否有工具调用或工具结果。经代理访问的 Anthropic 要求这时带上 tools 参数。
hasToolHistory :: [Message] -> Bool
hasToolHistory = any \case
  MToolResult _ -> True
  MAssistant assistant -> not (null [() | AToolCall _ <- amContent assistant])
  _ -> False
