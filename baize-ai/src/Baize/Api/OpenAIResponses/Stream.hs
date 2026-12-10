{-# LANGUAGE DataKinds #-}

-- Responses 系列共用的流事件处理，对应上游 api/openai-responses-shared.ts 的
-- processResponsesStream：把 Responses API 的流事件归一化成白泽的内容块事件，
-- 在终止事件上写入用量、成本、响应标识与停止原因。
--
-- 事件来源是一个拉取动作，每次给出下一个已解析的事件，结束时给出 Nothing。
-- 回复在『ResponsesOutput』里：它记着是否已经发出 start，Codex 的 WebSocket 传输
-- 要等第一个事件到达才发出 start。
module Baize.Api.OpenAIResponses.Stream
  ( -- * 输出
    ResponsesOutput
  , newResponsesOutput
  , startResponsesOutput
  , responsesOutputStarted
  , responsesOutputMessage
  , adjustResponsesOutput
    -- * 处理
  , ResponsesStreamOptions (..)
  , defaultResponsesStreamOptions
  , processResponsesStream
  , applyServiceTierMultiplier
  ) where

import Baize.ConstrainedSampling
  ( GrammarToolInputJsonBuffer
  , appendGrammarToolInputJsonDelta
  , closeGrammarToolInputJson
  , emptyGrammarToolInputJsonBuffer
  , grammarToolInput
  )
import Baize.Api.OpenAIResponses.Convert (encodeTextSignatureV1)
import Baize.Cost (withCalculatedCost)
import Baize.Diagnostic (appendDiagnostic, mkDiagnostic)
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Json
import Baize.Response
import Baize.StreamingJson
import Baize.Time (nowMillis)
import Baize.Types
import Baize.Validation.JsText (jsonStringify)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 输出

-- | 正在生成的回复：写入端，以及发出 start 之后的回复。
data ResponsesOutput = ResponsesOutput
  { outputSink :: Sink 'Pending
  , outputStarted :: IORef (Maybe Response)
  }

-- | 包装一个还没发出 start 的写入端。
newResponsesOutput :: Sink 'Pending -> IO ResponsesOutput
newResponsesOutput sink = ResponsesOutput sink <$> newIORef Nothing

-- | 发出 start（只发一次），返回回复。
startResponsesOutput :: ResponsesOutput -> IO Response
startResponsesOutput output =
  readIORef (outputStarted output) >>= \case
    Just response -> pure response
    Nothing -> do
      response <- startResponse (outputSink output)
      writeIORef (outputStarted output) (Just response)
      pure response

-- | 是否已经发出 start。
responsesOutputStarted :: ResponsesOutput -> IO Bool
responsesOutputStarted output = maybe False (const True) <$> readIORef (outputStarted output)

-- | 当前的回复快照。
responsesOutputMessage :: ResponsesOutput -> IO AssistantMessage
responsesOutputMessage = sinkMessage . outputSink

-- | 修改回复，不发出事件。
adjustResponsesOutput :: ResponsesOutput -> (AssistantMessage -> AssistantMessage) -> IO ()
adjustResponsesOutput = adjustSinkMessage . outputSink

-- 设置

-- | 流处理的设置，对应上游的 OpenAIResponsesStreamOptions。
data ResponsesStreamOptions = ResponsesStreamOptions
  { rsOnProviderStreamEvent :: Maybe (JsonValue -> IO ())
  -- ^ 每个事件在归一化之前交给它。
  , rsServiceTier :: Maybe Text
  -- ^ 请求的服务层级。
  , rsGrammarToolInputProperties :: Map.Map Text Text
  , rsResolveServiceTier :: Maybe (Maybe Text -> Maybe Text -> Maybe Text)
  -- ^ 由响应与请求的层级决定计价的层级；没有时响应的优先。
  , rsApplyServiceTierPricing :: Maybe (Maybe Text -> Usage -> Usage)
  -- ^ 按服务层级调整成本。
  }

-- | 全部未设置。
defaultResponsesStreamOptions :: ResponsesStreamOptions
defaultResponsesStreamOptions = ResponsesStreamOptions Nothing Nothing Map.empty Nothing Nothing

-- | 把成本的各项乘以倍数，总额重新求和。倍数为 1 时不变。
applyServiceTierMultiplier :: Double -> Usage -> Usage
applyServiceTierMultiplier multiplier usage
  | multiplier == 1 = usage
  | otherwise =
      let cost = usageCost usage
          input = costInput cost * multiplier
          output = costOutput cost * multiplier
          cacheRead = costCacheRead cost * multiplier
          cacheWrite = costCacheWrite cost * multiplier
       in usage
            { usageCost =
                cost
                  { costInput = input
                  , costOutput = output
                  , costCacheRead = cacheRead
                  , costCacheWrite = cacheWrite
                  , costTotal = input + output + cacheRead + cacheWrite
                  }
            }

-- 处理

-- 工具调用的流状态：放在输出槽位里，从不放在内容块上，所以不会进入部分消息。
data ToolInput
  = JsonInput !ToolCallArgumentsStream
  -- ^ 函数调用的 JSON 参数。
  | CustomInput !Text !GrammarToolInputJsonBuffer !Text
  -- ^ 语法工具调用的输入：参数属性、缓冲，以及随第一个增量补发的初始输入的 JSON 文本。

-- 一个输出条目对应的内容块。
data Slot
  = ThinkingSlot !Int
  | TextSlot !Int
  | ToolSlot !Int !ToolInput

data StreamState = StreamState
  { ssSlots :: Map.Map (Maybe Int) Slot
  -- ^ 键是 output_index；缺少它的服务端（如 llama.cpp）全部落在 Nothing 上。
  , ssUnfinished :: [Int]
  -- ^ 还没收到 output_item.done 的工具调用的内容下标，按出现顺序。
  , ssReasoningById :: Map.Map Text Int
  , ssSawTerminal :: !Bool
  }

-- | 处理一串 Responses 流事件，结果写进『ResponsesOutput』的回复。
-- 停止原因留在回复里由调用方处理；流在终止事件之前结束、或以未完成的工具调用结束时失败。
processResponsesStream :: IsModel m => m -> ResponsesStreamOptions -> ResponsesOutput -> IO (Maybe JsonValue) -> IO ()
processResponsesStream model options output nextEvent = do
  state <- newIORef (StreamState Map.empty [] Map.empty False)
  let loop =
        nextEvent >>= \case
          Nothing -> pure ()
          Just event -> do
            forM_ (rsOnProviderStreamEvent options) ($ event)
            case event of
              A.Object object -> handleEvent model options output state object
              _ -> pure ()
            loop
  loop
  final <- readIORef state
  unless (ssSawTerminal final) $ failWith "OpenAI Responses stream ended before a terminal response event"
  -- 智能体会执行最终消息里的每个工具调用。没收到 output_item.done 的调用的参数可能被截断或混淆，
  -- 例如不合规的服务端省略 output_index 时，所以拒绝交出它们。
  message <- responsesOutputMessage output
  when (amStopReason message == StopToolUse) $
    case ssUnfinished final of
      (index : _) | (AToolCall call : _) <- drop index (amContent message) ->
        failWith ("OpenAI Responses stream completed with an unfinished tool call: " <> tcName call <> " (" <> tcId call <> ")")
      _ -> pure ()

-- 事件里的字段。
field :: Text -> JsonObject -> Maybe JsonValue
field = jsonLookup

textField :: Text -> JsonObject -> Maybe Text
textField name object = field name object >>= jsonText

objectField :: Text -> JsonObject -> Maybe JsonObject
objectField name object = field name object >>= jsonValueObject

-- JavaScript 的真值：非空字符串。
truthyText :: Text -> JsonObject -> Maybe Text
truthyText name object = case textField name object of
  Just value | not (T.null value) -> Just value
  _ -> Nothing

-- 数字字段，没有或不是数字时为 0，对应 `x || 0`。
numberField :: Text -> Maybe JsonObject -> Int
numberField name object = case object >>= field name of
  Just value | Just n <- jsonDouble value -> truncate n
  _ -> 0

-- 模板字符串里的值：缺少时是 "undefined"。
templateValue :: Maybe JsonValue -> Text
templateValue = \case
  Nothing -> "undefined"
  Just (A.String value) -> value
  Just A.Null -> "null"
  Just (A.Bool b) -> if b then "true" else "false"
  Just other -> jsonStringify other

handleEvent :: IsModel m => m -> ResponsesStreamOptions -> ResponsesOutput -> IORef StreamState -> JsonObject -> IO ()
handleEvent model options output state event = case textField "type" event of
  Just "response.created" ->
    adjustResponsesOutput output (\m -> m {amResponseId = objectField "response" event >>= textField "id"})
  Just "response.output_item.added" -> case objectField "item" event of
    Just item -> void (createSlot item)
    Nothing -> pure ()
  Just "response.reasoning_summary_text.delta" -> withThinking (\index -> appendDelta index appendThinking)
  Just "response.reasoning_summary_part.done" -> withThinking (\index -> startResponsesOutput output >>= \r -> void (appendThinking r index "\n\n"))
  Just "response.reasoning_text.delta" -> withThinking (\index -> appendDelta index appendThinking)
  Just "response.output_text.delta" -> withText (\index -> appendDelta index appendText)
  Just "response.refusal.delta" -> withText (\index -> appendDelta index appendText)
  Just "response.function_call_arguments.delta" ->
    withJsonTool $ \index arguments -> forM_ (textField "delta" event) $ \delta -> do
      let (partial, arguments') = appendArguments delta arguments
      setSlot (ToolSlot index (JsonInput arguments'))
      response <- startResponsesOutput output
      void (appendToolArguments response index delta partial)
  Just "response.function_call_arguments.done" ->
    withJsonTool $ \index arguments -> forM_ (textField "arguments" event) $ \text -> do
      let (delta, partial, arguments') = replaceArguments text arguments
      setSlot (ToolSlot index (JsonInput arguments'))
      response <- startResponsesOutput output
      case delta of
        Just piece | not (T.null piece) -> void (appendToolArguments response index piece partial)
        _ -> void (updateToolCall response index (\call -> call {tcArguments = partial}))
  Just "response.custom_tool_call_input.delta" ->
    withCustomTool $ \index property buffer unsent ->
      forM_ (textField "delta" event) $ \delta -> do
        (buffer', piece) <- either failWith pure (appendGrammarToolInputJsonDelta buffer property delta)
        sendCustomInput index property buffer' unsent piece
  Just "response.custom_tool_call_input.done" ->
    withCustomTool $ \index property buffer unsent -> do
      (buffer', piece) <- either failWith pure (closeGrammarToolInputJson buffer property (textField "input" event))
      sendCustomInput index property buffer' unsent piece
  Just "response.output_item.done" -> forM_ (objectField "item" event) itemDone
  Just "response.completed" -> forM_ (objectField "response" event) finalizeResponse
  Just "response.incomplete" -> forM_ (objectField "response" event) finalizeResponse
  Just "error" ->
    failWith ("Error Code " <> templateValue (field "code" event) <> ": " <> templateValue (field "message" event))
  Just "response.failed" -> do
    modifyIORef' state (\s -> s {ssSawTerminal = True})
    let response = objectField "response" event
    adjustResponsesOutput output (\m -> m {amRawStopReason = response >>= textField "status"})
    let errorObject = response >>= objectField "error"
        details = response >>= objectField "incomplete_details"
        orDefault fallback = \case
          Just value | truthy value -> templateValue (Just value)
          _ -> fallback
    failWith $ case errorObject of
      Just err -> orDefault "unknown" (field "code" err) <> ": " <> orDefault "no message" (field "message" err)
      Nothing -> case details >>= truthyText "reason" of
        Just reason -> "incomplete: " <> reason
        Nothing -> "Unknown error (no error details in response)"
  _ -> pure ()
  where
    outputIndex :: Maybe Int
    outputIndex = field "output_index" event >>= jsonInt

    lookupSlot = Map.lookup outputIndex . ssSlots <$> readIORef state
    setSlot slot = modifyIORef' state (\s -> s {ssSlots = Map.insert outputIndex slot (ssSlots s)})
    deleteSlot = modifyIORef' state (\s -> s {ssSlots = Map.delete outputIndex (ssSlots s)})

    withThinking action = lookupSlot >>= \case
      Just (ThinkingSlot index) -> action index
      _ -> pure ()
    withText action = lookupSlot >>= \case
      Just (TextSlot index) -> action index
      _ -> pure ()
    withJsonTool action = lookupSlot >>= \case
      Just (ToolSlot index (JsonInput arguments)) -> action index arguments
      _ -> pure ()
    withCustomTool action = lookupSlot >>= \case
      Just (ToolSlot index (CustomInput property buffer unsent)) -> action index property buffer unsent
      _ -> pure ()

    appendDelta index append = forM_ (textField "delta" event) $ \delta -> do
      response <- startResponsesOutput output
      void (append response index delta)

    finishToolCall index = modifyIORef' state (\s -> s {ssUnfinished = filter (/= index) (ssUnfinished s)})

    -- 语法工具：把参数写成 {属性: 输入}，有 JSON 文本的增量时发出 toolcall_delta。
    -- 初始输入的 JSON 文本随第一个增量一起补发。
    sendCustomInput index property buffer unsent piece = do
      let arguments = objectFromList [(property, A.String (grammarToolInput buffer))]
          (sent, unsent') = if T.null unsent then (piece, unsent) else (Just (unsent <> fromMaybe "" piece), "")
      setSlot (ToolSlot index (CustomInput property buffer unsent'))
      response <- startResponsesOutput output
      case sent of
        Just text -> void (appendToolArguments response index text arguments)
        Nothing -> void (updateToolCall response index (\call -> call {tcArguments = arguments}))

    applyMessagePhaseStopReason item =
      when (textField "type" item == Just "message" && textField "phase" item == Just "final_answer") $
        adjustResponsesOutput output (\m -> m {amStopReason = StopStop})

    toolCallId item = templateValue (field "call_id" item) <> "|" <> templateValue (field "id" item)

    createSlot :: JsonObject -> IO (Maybe Slot)
    createSlot item = case textField "type" item of
      Just "reasoning" -> do
        response <- startResponsesOutput output
        index <- openThinking response (ThinkingContent "" Nothing False)
        install (ThinkingSlot index)
      Just "message" -> do
        applyMessagePhaseStopReason item
        response <- startResponsesOutput output
        index <- openText response ""
        install (TextSlot index)
      Just "function_call" -> do
        let (arguments, stream) = case truthyText "arguments" item of
              Just initial -> appendArguments initial newToolCallArguments
              Nothing -> (KeyMap.empty, newToolCallArguments)
        response <- startResponsesOutput output
        index <-
          openToolCall
            response
            (ToolCall (toolCallId item) (fromMaybe "" (textField "name" item)) arguments Nothing (textField "namespace" item) Nothing)
        modifyIORef' state (\s -> s {ssUnfinished = ssUnfinished s ++ [index]})
        install (ToolSlot index (JsonInput stream))
      Just "custom_tool_call" -> do
        let name = fromMaybe "" (textField "name" item)
            property = Map.findWithDefault "input" name (rsGrammarToolInputProperties options)
            input = fromMaybe "" (truthyText "input" item)
        (buffer, unsent) <- either failWith pure (appendGrammarToolInputJsonDelta emptyGrammarToolInputJsonBuffer property input)
        response <- startResponsesOutput output
        index <-
          openToolCall
            response
            (ToolCall (toolCallId item) name (objectFromList [(property, A.String input)]) Nothing (textField "namespace" item) Nothing)
        modifyIORef' state (\s -> s {ssUnfinished = ssUnfinished s ++ [index]})
        install (ToolSlot index (CustomInput property buffer (fromMaybe "" unsent)))
      _ -> pure Nothing
      where
        install slot = setSlot slot >> pure (Just slot)

    itemDone item = do
      applyMessagePhaseStopReason item
      slot <- lookupSlot >>= maybe (createSlot item) (pure . Just)
      case (textField "type" item, slot) of
        (Just "reasoning", Just (ThinkingSlot index)) -> do
          let joinTexts name = T.intercalate "\n\n" [fromMaybe "" (jsonValueObject part >>= textField "text") | part <- listField name]
              summaryText = joinTexts "summary"
              contentText = joinTexts "content"
              signature = jsonStringify (A.Object item)
          response <- startResponsesOutput output
          adjustBlock index $ \case
            AThinking block ->
              let thinking
                    | not (T.null summaryText) = summaryText
                    | not (T.null contentText) = contentText
                    | otherwise = thText block
               in AThinking block {thText = thinking, thSignature = Just signature}
            other -> other
          forM_ (textField "id" item) $ \itemId ->
            modifyIORef' state (\s -> s {ssReasoningById = Map.insert itemId index (ssReasoningById s)})
          void (closeThinking response index)
          deleteSlot
        (Just "message", Just (TextSlot index)) -> do
          let partText part
                | textField "type" part == Just "output_text" = fromMaybe "" (textField "text" part)
                | otherwise = fromMaybe "" (textField "refusal" part)
              text = T.concat [partText part | Just part <- map jsonValueObject (listField "content")]
              signature = encodeTextSignatureV1 (templateValue (field "id" item)) (textField "phase" item)
          response <- startResponsesOutput output
          adjustBlock index $ \case
            AText block -> AText block {txText = text, txSignature = Just signature}
            other -> other
          void (closeText response index)
          deleteSlot
        (Just "function_call", Just (ToolSlot index (JsonInput arguments))) -> do
          let arguments' = case truthyText "arguments" item of
                Just text -> let (_, _, replaced) = replaceArguments text arguments in replaced
                Nothing -> arguments
          response <- startResponsesOutput output
          forM_ (textField "namespace" item) $ \namespace ->
            updateToolCall response index (\call -> call {tcNamespace = Just namespace})
          finishToolCall index
          void (closeToolCall response index (finishArguments arguments'))
          deleteSlot
        (Just "custom_tool_call", Just (ToolSlot index (CustomInput property buffer unsent))) -> do
          (buffer', piece) <- either failWith pure (closeGrammarToolInputJson buffer property (textField "input" item))
          sendCustomInput index property buffer' unsent piece
          response <- startResponsesOutput output
          forM_ (textField "namespace" item) $ \namespace ->
            updateToolCall response index (\call -> call {tcNamespace = Just namespace})
          finishToolCall index
          void (closeToolCall response index (ToolArguments (objectFromList [(property, A.String (grammarToolInput buffer'))]) Nothing))
          deleteSlot
        _ -> pure ()
      where
        listField name = maybe [] toList (field name item >>= \case A.Array values -> Just values; _ -> Nothing)

    adjustBlock index f =
      adjustResponsesOutput output (\m -> m {amContent = [if i == index then f block else block | (i, block) <- zip [0 ..] (amContent m)]})

    finalizeResponse response = do
      modifyIORef' state (\s -> s {ssSawTerminal = True})
      backfillReasoningSignatures response
      appendReasoningRemovals output (field "input_transformations" response)
      forM_ (truthyText "id" response) $ \responseId ->
        adjustResponsesOutput output (\m -> m {amResponseId = Just responseId})
      forM_ (objectField "usage" response) $ \usage -> do
        let inputDetails = objectField "input_tokens_details" usage
            cachedTokens = numberField "cached_tokens" inputDetails
            cacheWriteTokens = numberField "cache_write_tokens" inputDetails
        adjustResponsesOutput output $ \m ->
          m
            { amUsage =
                zeroUsage
                  { -- OpenAI 的 input_tokens 含缓存读取与缓存写入，两者都要减去。
                    usageInput = max 0 (numberField "input_tokens" (Just usage) - cachedTokens - cacheWriteTokens)
                  , usageOutput = numberField "output_tokens" (Just usage)
                  , usageCacheRead = cachedTokens
                  , usageCacheWrite = cacheWriteTokens
                  , usageReasoning = Just (numberField "reasoning_tokens" (objectField "output_tokens_details" usage))
                  , usageTotalTokens = numberField "total_tokens" (Just usage)
                  }
            }
      adjustResponsesOutput output (\m -> m {amUsage = withCalculatedCost model (amUsage m)})
      forM_ (rsApplyServiceTierPricing options) $ \pricing -> do
        let responseTier = textField "service_tier" response
            requestTier = rsServiceTier options
            tier = case rsResolveServiceTier options of
              Just resolve -> resolve responseTier requestTier
              Nothing -> maybe requestTier Just responseTier
        adjustResponsesOutput output (\m -> m {amUsage = pricing tier (amUsage m)})
      -- 不完整的回复保留提供商的具体原因，让输出截断与内容过滤可以区分。
      let status = textField "status" response
          incompleteReason = objectField "incomplete_details" response >>= truthyText "reason"
          rawStopReason = case (status, incompleteReason) of
            (_, Just reason) -> Just (templateValue (field "status" response) <> "." <> reason)
            _ -> status
      (stopReason, errorMessage) <- either failWith pure (mapStopReason status incompleteReason)
      adjustResponsesOutput output $ \m ->
        let hasToolCall = any (\case AToolCall {} -> True; _ -> False) (amContent m)
         in m
              { amRawStopReason = rawStopReason
              , amStopReason = if hasToolCall && stopReason == StopStop then StopToolUse else stopReason
              , amErrorMessage = errorMessage
              }

    -- Azure OpenAI 可能在 output_item.done 里省略 reasoning.encrypted_content，只在
    -- response.completed 的 output 里给出。从终止响应补上，store:false 的多轮回放才保持无状态。
    backfillReasoningSignatures response = do
      byId <- ssReasoningById <$> readIORef state
      let items = case field "output" response of
            Just (A.Array values) -> mapMaybe jsonValueObject (toList values)
            _ -> []
      forM_ items $ \item ->
        case (textField "type" item, truthyText "encrypted_content" item, textField "id" item >>= (`Map.lookup` byId)) of
          (Just "reasoning", Just encrypted, Just index) ->
            adjustBlock index $ \case
              AThinking block
                | Just signature <- thSignature block
                , not (T.null signature)
                , Right (A.Object stored) <- parseJsonWithRepair signature
                , maybe True (not . truthy) (jsonLookup "encrypted_content" stored) ->
                    AThinking block {thSignature = Just (jsonStringify (A.Object (KeyMap.insert "encrypted_content" (A.String encrypted) stored)))}
              other -> other
          _ -> pure ()

-- JavaScript 的真值。
truthy :: JsonValue -> Bool
truthy = \case
  A.Null -> False
  A.Bool b -> b
  A.String s -> not (T.null s)
  A.Number n -> n /= 0
  _ -> True

-- 记录 API 对模型隐去的回放推理条目及原因。GPT-6.2 起，OpenAI 会移除先前输入被改动之后的推理
-- （prefix_mismatch），以及在其他组织、终端用户或模型下产生的推理。
--
-- turn_boundary 不记：只用本轮推理的模型每次请求都会报告每个更早轮次的推理条目，这是它们的
-- 常态，记下来会让会话随对话长度平方增长。
appendReasoningRemovals :: ResponsesOutput -> Maybe JsonValue -> IO ()
appendReasoningRemovals output = \case
  Just (A.Array transformations) -> do
    let removals =
          [ objectFromList [(name, value) | name <- ["type", "id", "action", "reason"], Just value <- [jsonLookup name entry]]
          | Just entry <- map jsonValueObject (toList transformations)
          , jsonLookup "type" entry == Just "reasoning"
          , jsonLookup "action" entry == Just "removed"
          , jsonLookup "reason" entry /= Just "turn_boundary"
          ]
    unless (null removals) $ do
      now <- nowMillis
      let diagnostic =
            mkDiagnostic now "openai_input_transformations" Nothing (Just (objectFromList [("transformations", A.toJSON (map A.Object removals))]))
      adjustResponsesOutput output (\m -> m {amDiagnostics = Just (appendDiagnostic diagnostic (fromMaybe [] (amDiagnostics m)))})
  _ -> pure ()

-- 响应状态到停止原因。不完整的回复除输出截断外都是错误，带上提供商的原因。
mapStopReason :: Maybe Text -> Maybe Text -> Either Text (StopReason, Maybe Text)
mapStopReason status incompleteReason = case status of
  Nothing -> Right (StopStop, Nothing)
  Just "" -> Right (StopStop, Nothing)
  Just "completed" -> Right (StopStop, Nothing)
  Just "incomplete"
    | incompleteReason == Just "max_output_tokens" -> Right (StopLength, Nothing)
    | otherwise ->
        Right
          ( StopError
          , Just (maybe "Response incomplete without a provider reason" ("Response incomplete: " <>) incompleteReason)
          )
  Just "failed" -> Right (StopError, Nothing)
  Just "cancelled" -> Right (StopError, Nothing)
  -- 这两个状态不太对劲……
  Just "in_progress" -> Right (StopStop, Nothing)
  Just "queued" -> Right (StopStop, Nothing)
  Just other -> Left ("Unhandled stop reason: " <> other)
