-- 各分类 API 共用的部分，对应上游 api/classifier-shared.ts。
module Baize.Api.Shared.Classifier
  ( newClassifierResult
  , runClassifier
  , requiredNumber
  , postClassifierRequest
  , parseClassifierUsage
  , questionToJson
  , questionTypeText
  ) where

import Baize.Api.Shared.JsonOperation
import Baize.Cost (calculateCostFor)
import Baize.Errors (failWith)
import Baize.Http (PostJsonOptions (..), postJsonRequest)
import Baize.Json
import Baize.Options
import Baize.Time (nowMillis)
import Baize.Types
import Control.Exception (SomeException)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef
import Data.Text (Text)

-- | 一个空的、停止原因为 stop 的结果。
newClassifierResult :: ClassifierModel -> IO ClassifierResult
newClassifierResult model = do
  now <- nowMillis
  pure
    ClassifierResult
      { crApi = clfApi model
      , crProvider = clfProvider model
      , crModel = clfId model
      , crAnswers = []
      , crUsage = Nothing
      , crResponseId = Nothing
      , crStopReason = ResultStop
      , crErrorMessage = Nothing
      , crTimestamp = now
      }

-- | 运行一次分类：动作可以随时记下用量与响应标识（请求已计费时，即使答案有误也保留它们），
-- 最后返回答案。失败时答案清空，停止原因按调用方的信号是 aborted 或 error，消息由给定的函数格式化。
runClassifier ::
  ClassifierModel ->
  ClassifierOptions ->
  (SomeException -> Text) ->
  (((ClassifierResult -> ClassifierResult) -> IO ()) -> IO [(Text, ClassifierAnswer)]) ->
  IO ClassifierResult
runClassifier model options formatError action = do
  initial <- newClassifierResult model
  current <- newIORef initial
  catchOperation
    ( do
        answers <- action (modifyIORef' current)
        result <- readIORef current
        pure result {crAnswers = answers}
    )
    ( \e -> do
        result <- readIORef current
        reason <- failureStopReason (classifierBase options)
        pure result {crAnswers = [], crStopReason = reason, crErrorMessage = Just (formatError e)}
    )

-- | 必须是有限数字的字段；否则以 "<名称> returned an invalid <字段>" 失败。
requiredNumber :: Text -> Maybe JsonValue -> Text -> IO Double
requiredNumber label value field = maybe (failWith (label <> " returned an invalid " <> field)) pure (finiteNumber value)

-- | 以 Bearer 认证发出一个分类请求，经过 onPayload/onResponse 钩子与提供商重试；返回解析后的响应体。
-- 『noRetryStatuses』列出通常会重试、这里要立即失败的状态码。
postClassifierRequest :: Text -> Text -> ClassifierModel -> JsonValue -> ClassifierOptions -> [Int] -> IO JsonValue
postClassifierRequest label url model body options noRetry =
  postJsonRequest label url model body (classifierBase options) PostJsonOptions {noRetryStatuses = noRetry, extraHeaders = []}

-- | { input_tokens, output_tokens } 形式的用量，按模型目录计价。用量对象缺失或畸形时是 Nothing，
-- 不让结果失败。input_tokens_details 的 cached_tokens 与 cache_write_tokens 含在 input_tokens 里
-- （与 Responses API 相同），所以从 input 里拆出来。
parseClassifierUsage :: ClassifierModel -> Maybe JsonValue -> Maybe Usage
parseClassifierUsage model raw = do
  value <- raw >>= jsonValueObject
  if not (KeyMap.member "input_tokens" value || KeyMap.member "output_tokens" value)
    then Nothing
    else
      let count field = case finiteNumber field of
            Just number | number > 0 -> number
            _ -> 0
          totalInput = count (jsonLookup "input_tokens" value)
          output = count (jsonLookup "output_tokens" value)
          details = jsonLookup "input_tokens_details" value >>= jsonValueObject
          cacheRead = min (count (details >>= jsonLookup "cached_tokens")) totalInput
          cacheWrite = min (count (details >>= jsonLookup "cache_write_tokens")) (totalInput - cacheRead)
          usage =
            Usage
              { usageInput = tokenCountOf (totalInput - cacheRead - cacheWrite)
              , usageOutput = tokenCountOf output
              , usageCacheRead = tokenCountOf cacheRead
              , usageCacheWrite = tokenCountOf cacheWrite
              , usageCacheWrite1h = Nothing
              , usageReasoning = Nothing
              , usageImageOutput = Nothing
              , usageTotalTokens = tokenCountOf (totalInput + output)
              , usageCost = zeroCostValue
              }
       in Just usage {usageCost = calculateCostFor model usage}

-- | 问题的线格式名称。
questionTypeText :: ClassifierQuestion -> Text
questionTypeText = \case
  ChoiceQuestion {} -> "choice"
  ScoreQuestion {} -> "score"
  BoolQuestion {} -> "bool"

-- | 公开的问题形状：{ type, instructions, criteria }。是非题的 criteria 是 { true, false }。
questionToJson :: ClassifierQuestion -> JsonValue
questionToJson question =
  A.object
    [ ("type", A.String (questionTypeText question))
    , ("instructions", A.String instructions)
    , ("criteria", criteria)
    ]
  where
    (instructions, criteria) = case question of
      ChoiceQuestion text options -> (text, A.Object (objectFromList [(key, A.String description) | (key, description) <- options]))
      ScoreQuestion text levels -> (text, A.toJSON levels)
      BoolQuestion text (whenTrue, whenFalse) -> (text, A.object [("true", A.String whenTrue), ("false", A.String whenFalse)])
