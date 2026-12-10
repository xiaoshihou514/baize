{-# LANGUAGE DataKinds #-}

-- pi-messages API，对应上游 api/pi-messages.ts。各适配器的参考实现。
--
-- 把 pi 自己的消息协议直接发给后端：请求是一次 POST，把 { model, context, options } 发到
-- <baseUrl>/messages；响应是序列化的助手消息事件组成的 SSE 流，以 done 或 error 结束。
-- Radius 网关说这个协议，任何实现了它的后端都可以用，例如 models.json 里 "api": "pi-messages"
-- 的自定义提供商。
module Baize.Api.PiMessages
  ( piMessagesApi
  , streamPiMessages
  , streamPiMessagesSimple
  , PiMessagesResponseError (..)
  ) where

import Baize.Adapter
import Baize.Api (ApiKind (PiMessages))
import Baize.Codec ()
import Baize.Diagnostic
import Baize.Errors (failWith)
import Baize.EventStream
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json
import Baize.ModelSchema (cacheRetentionText, thinkingLevelText)
import Baize.Options
import Baize.Provider (ChatApi (..))
import Baize.Response
import Baize.StreamingJson
import Baize.Time (nowMillis)
import Baize.Types
import Control.Exception
import Control.Monad (unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither, (.:), (.:?))
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

-- | pi-messages 的实现。
piMessagesApi :: ChatApi 'PiMessages
piMessagesApi =
  ChatApi
    { chatStream = streamPiMessages
    , chatStreamSimple = streamPiMessagesSimple
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

-- | 后端以非 2xx 状态拒绝了请求。消息形如 "<状态> <原因>: <消息或响应体>[ (<代码>)]"。
data PiMessagesResponseError = PiMessagesResponseError
  { pmeMessage :: !Text
  , pmeCode :: Maybe Text
  , pmeDetails :: !JsonObject
  -- ^ 写进诊断的细节：状态、网址、错误体或截断的响应体。
  }
  deriving (Show)

instance Exception PiMessagesResponseError where
  displayException = T.unpack . pmeMessage

-- 诊断里的响应体至多保留这么多字符。
maxDiagnosticBodyChars :: Int
maxDiagnosticBodyChars = 8192

-- 由 HTTP 错误构造带诊断细节的错误。
responseError :: Model 'PiMessages -> Text -> HttpStatusError -> IO PiMessagesResponseError
responseError model url statusError = do
  now <- nowMillis
  let body = httpErrorBody statusError
      errorObject = case parseJsonWithRepair body of
        Right (A.Object object) | Just (A.Object inner) <- jsonLookup "error" object -> Just inner
        _ -> Nothing
      message = errorObject >>= jsonLookup "message" >>= jsonText
      code = errorObject >>= jsonLookup "code" >>= jsonText
      formatted =
        T.pack (show (httpErrorStatus statusError))
          <> " "
          <> httpErrorStatusText statusError
          <> ": "
          <> maybe body id message
          <> maybe "" (\c -> " (" <> c <> ")") code
      truncated
        | T.length body > maxDiagnosticBodyChars = T.take maxDiagnosticBodyChars body <> "…"
        | otherwise = body
      details =
        objectFromList $
          [ ("version", A.Number 1)
          , ("provider", A.String (modelProviderOf model))
          , ("model", A.String (modelIdOf model))
          , ("url", A.String url)
          , ("status", A.Number (fromIntegral (httpErrorStatus statusError)))
          , ("statusText", A.String (httpErrorStatusText statusError))
          ]
            ++ maybe [("body", A.String truncated)] (\object -> [("error", A.Object object)]) errorObject
            ++ [("timestampMs", A.Number (fromIntegral now))]
  pure PiMessagesResponseError {pmeMessage = formatted, pmeCode = code, pmeDetails = details}

-- 工具选择的线格式。
toolChoiceValue :: FunctionToolChoice -> JsonValue
toolChoiceValue = \case
  FunctionAuto -> A.String "auto"
  FunctionNone -> A.String "none"
  FunctionRequired -> A.String "required"
  FunctionNamed name -> A.object [("type", A.String "function"), ("function", A.object [("name", A.String name)])]

-- | 以 pi-messages 的完整选项流式请求。
streamPiMessages :: Model 'PiMessages -> TranscriptContext -> ApiStreamOptions 'PiMessages -> IO (EventStream 'Pending)
streamPiMessages model context options =
  runAdapter model (streamBase options) Nothing $ \adapter sink ->
    attachDiagnostics sink $ do
      apiKey <- case prApiKey (streamBase options) of
        Just key | not (T.null key) -> pure key
        _ -> failWith ("No API key provided for provider \"" <> modelProviderOf model <> "\"")
      let extra = streamExtra options
          url = trimTrailingSlashes (modelBaseUrlOf model) <> "/messages" <> (if pmDebug extra == Just True then "?debug=1" else "")
      cacheRetention <- resolveCacheRetention (streamCacheRetention options) (prEnv (streamBase options)) Nothing
      payload <-
        applyPayloadHook adapter $
          A.object
            [ ("model", A.String (modelIdOf model))
            , ("context", A.object [("messages", A.toJSON (transcriptMessages context))])
            , ( "options"
              , A.Object . objectFromList . catMaybes $
                  [ ("temperature",) . A.toJSON <$> streamTemperature options
                  , ("maxTokens",) . A.toJSON <$> streamMaxTokens options
                  , ("reasoning",) . A.String . thinkingLevelText <$> pmReasoning extra
                  , ("cacheRetention",) . A.String . cacheRetentionText <$> cacheRetention
                  , ("sessionId",) . A.String <$> streamSessionId options
                  , ("toolChoice",) . toolChoiceValue <$> pmToolChoice extra
                  ]
              )
            ]
      let headers =
            buildHeaders
              adapter
              [("authorization", "Bearer " <> apiKey), ("accept", "text/event-stream"), ("content-type", "application/json")]
      response <-
        postStreaming adapter "pi-messages" url headers payload `catch` \(statusError :: HttpStatusError) ->
          responseError model url statusError >>= throwIO
      response' <- startResponse sink
      toolArguments <- newIORef IntMap.empty
      finished <- newIORef False
      forEachSseJson response $ \_ value -> do
        observeProviderEvent options (toAnyModel model) value
        done <- handleEvent response' toolArguments value
        when done (writeIORef finished True)
        pure (not done)
      done <- readIORef finished
      unless done $ failWith (modelProviderOf model <> " stream ended without a terminal event")

-- 后端拒绝时把诊断细节记到回复上，再交给通用的错误处理。取消时不记。
attachDiagnostics :: Sink 'Pending -> IO () -> IO ()
attachDiagnostics sink action =
  action `catch` \(e :: PiMessagesResponseError) -> do
    diagnostic <- newDiagnostic "pi_messages_response_failure" (toException e) (Just (pmeDetails e))
    adjustSinkMessage sink (\m -> m {amDiagnostics = Just (appendDiagnostic diagnostic (maybe [] id (amDiagnostics m)))})
    throwIO e

-- | 统一接口：推理等级与工具选择原样发给后端。
streamPiMessagesSimple :: Model 'PiMessages -> TranscriptContext -> SimpleStreamOptions -> IO (EventStream 'Pending)
streamPiMessagesSimple model context options =
  streamPiMessages model context (mapStreamOptions toExtra options)
  where
    toExtra simple =
      PiMessagesExtra
        { pmReasoning = seReasoning simple
        , pmToolChoice =
            ( \case
                ToolChoiceAuto -> FunctionAuto
                ToolChoiceNone -> FunctionNone
            )
              <$> seToolChoice simple
        , pmDebug = Nothing
        }

-- 一个线上事件。返回 True 表示流已结束。
handleEvent :: Response -> IORef (IntMap.IntMap ToolCallArgumentsStream) -> JsonValue -> IO Bool
handleEvent response toolArguments value = do
  event <- either (failWith . ("Invalid pi-messages event: " <>) . T.pack) pure (parseEither parseObject value)
  kind <- either (failWith . T.pack) pure (parseEither (.: "type") event)
  message <- currentMessage response
  let contentCount = length (amContent message)
  -- 下标来自线上：start 事件加的是下一个块，其他事件要有已存在的块。
  index <- case parseEither (.:? "contentIndex") event of
    Right (Just (i :: Int))
      | i < 0 || i > (if "_start" `T.isSuffixOf` kind then contentCount else contentCount - 1) ->
          failWith ("Invalid contentIndex " <> T.pack (show i) <> " in pi-messages " <> kind <> " event")
      | otherwise -> pure i
    Right Nothing
      | kind `elem` ["start", "done", "error"] -> pure 0
      | otherwise -> failWith ("Invalid contentIndex null in pi-messages " <> kind <> " event")
    Left err -> failWith ("Invalid contentIndex in pi-messages " <> kind <> " event: " <> T.pack err)
  let field :: A.FromJSON a => A.Key -> IO a
      field name = either (failWith . T.pack) pure (parseEither (.: name) event)
      optionalField :: A.FromJSON a => A.Key -> IO (Maybe a)
      optionalField name = either (failWith . T.pack) pure (parseEither (.:? name) event)
      replaceBlock f = adjustResponse response (\m -> m {amContent = [if i == index then f b else b | (i, b) <- zip [0 ..] (amContent m)]})
  case kind of
    "start" -> pure False
    "text_start" -> openText response "" >> pure False
    "text_delta" -> field "delta" >>= appendText response index >> pure False
    "text_end" -> do
      content <- field "content"
      signature <- optionalField "contentSignature"
      replaceBlock $ \case
        AText _ -> AText (TextContent content signature)
        other -> other
      _ <- closeText response index
      pure False
    "thinking_start" -> openThinking response (ThinkingContent "" Nothing False) >> pure False
    "thinking_delta" -> field "delta" >>= appendThinking response index >> pure False
    "thinking_end" -> do
      content <- field "content"
      signature <- optionalField "contentSignature"
      redacted <- optionalField "redacted"
      replaceBlock $ \case
        AThinking _ -> AThinking (ThinkingContent content signature (redacted == Just True))
        other -> other
      _ <- closeThinking response index
      pure False
    "toolcall_start" -> do
      callId <- field "id"
      name <- field "toolName"
      _ <- openToolCall response (ToolCall callId name mempty Nothing Nothing Nothing)
      modifyIORef' toolArguments (IntMap.insert index newToolCallArguments)
      pure False
    "toolcall_delta" -> do
      delta <- field "delta"
      streams <- readIORef toolArguments
      case IntMap.lookup index streams of
        Nothing -> pure ()
        Just argumentsStream -> do
          let (partial, argumentsStream') = appendArguments delta argumentsStream
          modifyIORef' toolArguments (IntMap.insert index argumentsStream')
          _ <- appendToolArguments response index delta partial
          pure ()
      pure False
    "toolcall_end" -> do
      call <- field "toolCall"
      modifyIORef' toolArguments (IntMap.delete index)
      _ <- updateToolCall response index (const call)
      _ <- closeToolCall response index (ToolArguments (tcArguments call) (tcArgumentsError call))
      pure False
    "done" -> do
      reason <- field "reason"
      doneReason <- case reason :: Text of
        "stop" -> pure DoneStop
        "length" -> pure DoneLength
        "toolUse" -> pure DoneToolUse
        other -> failWith ("Invalid pi-messages done reason: " <> other)
      finishWith event
      succeed response doneReason
      pure True
    "error" -> do
      reason <- field "reason"
      errorReason <- case reason :: Text of
        "aborted" -> pure ErrorAborted
        _ -> pure ErrorError
      errorMessage <- optionalField "errorMessage"
      finishWith event
      adjustResponse response (\m -> m {amErrorMessage = errorMessage})
      emitError (responseSink response) errorReason
      pure True
    other -> failWith ("Unknown pi-messages event type: " <> other)
  where
    parseObject :: JsonValue -> Parser JsonObject
    parseObject = A.withObject "pi-messages event" pure
    -- 终止事件带的用量、响应标识、实际模型、思考等级与改写摘要。
    finishWith event = do
      let get :: A.FromJSON a => A.Key -> Maybe a
          get name = either (const Nothing) id (parseEither (.:? name) event)
      rewriteDiagnostic <- case KeyMap.lookup "rewrite" event of
        Just (A.Object rewrite) -> do
          now <- nowMillis
          pure (Just (mkDiagnostic now "pi_messages_rewrite" Nothing (Just rewrite)))
        _ -> pure Nothing
      adjustResponse response $ \m ->
        m
          { amUsage = maybe (amUsage m) id (get "usage")
          , amResponseId = get "responseId"
          , amResponseModel = maybe (amResponseModel m) Just (get "responseModel")
          , amProviderThinkingLevel = maybe (amProviderThinkingLevel m) Just (get "providerThinkingLevel")
          , amDiagnostics = case rewriteDiagnostic of
              Nothing -> amDiagnostics m
              Just diagnostic -> Just (appendDiagnostic diagnostic (maybe [] id (amDiagnostics m)))
          }
