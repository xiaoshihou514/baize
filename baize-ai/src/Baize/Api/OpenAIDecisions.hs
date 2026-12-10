-- OpenAI 的 Decisions API，对应上游 api/openai-decisions.ts。
--
-- POST /v1/decisions，请求体 { model, input, questions }。状态以 JSON 文本发送；有图片时 input 变成
-- 一条用户消息：状态作为 input_text，后面是 input_image 的 data 网址。问题映射到 Decisions 的类型：
-- choice 到 choice，score 到 score，bool 到 predicate。predicate 没有 criteria 字段，所以 true 与 false
-- 的含义附在说明后面。只有 OpenAI API 密钥可用：这个路由拒绝 ChatGPT 登录令牌。
module Baize.Api.OpenAIDecisions (openAIDecisionsApi) where

import Baize.Api.Shared.Classifier
import Baize.Api.Shared.JsonOperation
import Baize.Api.Shared.OpenRouterImages (imageDataUrl)
import Baize.Errors (failWith)
import Baize.Http.Status (HttpStatusError (..))
import Baize.Json
import Baize.Provider (ClassifierApi' (..))
import Baize.Types
import Control.Exception (SomeException, fromException)
import Control.Monad (forM, when)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- 错误消息里的服务名。
label :: Text
label = "OpenAI Decisions"

-- 端点每个请求至多收这么多个图片部件。
maxImages :: Int
maxImages = 128

-- Cloudflare 在 api.openai.com 前面，请求超过约五秒时以 HTML 页面回答 504。大的输入（目前约 60 万词元以上）
-- 会碰到这个限制，重试同样的输入还会碰到，所以 504 不重试。
noRetryStatuses :: [Int]
noRetryStatuses = [504]

-- | 分类的实现。
openAIDecisionsApi :: ClassifierApi'
openAIDecisionsApi = ClassifierApi' $ \model context options ->
  runClassifier model options errorMessage $ \record -> do
    when (clfApi model /= OpenAIDecisions) $
      failWith ("Unsupported classifier API: " <> classifierApiText (clfApi model))
    input <- wireInput context
    let payload =
          A.object
            [ ("model", A.String (clfId model))
            , ("input", input)
            , ("questions", A.toJSON [wireQuestion questionId question | (questionId, question) <- ccQuestions context])
            ]
    body <- postClassifierRequest label (endpointUrl (clfBaseUrl model) "decisions") model payload options noRetryStatuses
    object <- maybe (failWith (label <> " returned an unexpected response")) pure (jsonValueObject body)
    -- 在解析答案之前记下用量：答案畸形或被拒绝的请求也已经计费。
    mapM_ (\usage -> record (\r -> r {crUsage = Just usage})) (parseClassifierUsage model (jsonLookup "usage" object))
    parseAnswers (jsonLookup "answers" object) context

-- predicate 的说明：附上 true 与 false 的含义。
predicateInstructions :: Text -> (Text, Text) -> Text
predicateInstructions instructions (whenTrue, whenFalse) =
  case filter (not . T.null) [if T.null whenTrue then "" else "True means: " <> whenTrue, if T.null whenFalse then "" else "False means: " <> whenFalse] of
    [] -> instructions
    meanings -> instructions <> "\n\n" <> T.intercalate "\n" meanings

-- 一个问题的 Decisions 线格式。空的选项说明省略。
wireQuestion :: Text -> ClassifierQuestion -> JsonValue
wireQuestion name = \case
  ChoiceQuestion instructions criteria ->
    A.object
      [ ("type", A.String "choice")
      , ("name", A.String name)
      , ("instructions", A.String instructions)
      , ( "choices"
        , A.toJSON
            [ A.object (("value", A.String value) : [("description", A.String description) | not (T.null description)])
            | (value, description) <- criteria
            ]
        )
      ]
  ScoreQuestion instructions levels ->
    A.object
      [ ("type", A.String "score")
      , ("name", A.String name)
      , ("instructions", A.String instructions)
      , ("levels", A.toJSON [A.object [("label", A.String level)] | level <- levels])
      ]
  BoolQuestion instructions criteria ->
    A.object [("type", A.String "predicate"), ("name", A.String name), ("instructions", A.String (predicateInstructions instructions criteria))]

-- input：没有图片时是状态的 JSON 文本，有图片时是一条用户消息。
wireInput :: ClassifierContext -> IO JsonValue
wireInput context = do
  let state = TE.decodeUtf8 (BL.toStrict (A.encode (ccState context)))
      images = ccImages context
  if
    | null images -> pure (A.String state)
    | length images > maxImages ->
        failWith (label <> " accepts at most " <> T.pack (show maxImages) <> " images, got " <> T.pack (show (length images)))
    | otherwise ->
        pure $
          A.toJSON
            [ A.object
                [ ("role", A.String "user")
                , ( "content"
                  , A.toJSON
                      ( A.object [("type", A.String "input_text"), ("text", A.String state)]
                          : [A.object [("type", A.String "input_image"), ("image_url", A.String (imageDataUrl image))] | image <- images]
                      )
                  )
                ]
            ]

-- 选择题的各选项概率：[{ value, probability }] 的数组。
choiceProbabilities :: Maybe JsonValue -> Text -> IO [(Text, Double)]
choiceProbabilities value questionId = case value >>= jsonList of
  Nothing -> failWith (label <> " returned invalid probabilities for " <> questionId)
  Just entries -> forM entries $ \entry -> case jsonValueObject entry of
    Just object | Just choice <- jsonLookup "value" object >>= jsonText ->
      (choice,) <$> requiredNumber label (jsonLookup "probability" object) ("probability for " <> questionId <> "." <> choice)
    _ -> failWith (label <> " returned invalid probabilities for " <> questionId)

-- 一个答案。refusal 让整个结果失败。
parseAnswer :: Text -> ClassifierQuestion -> JsonObject -> IO ClassifierAnswer
parseAnswer questionId question answer = do
  let field name = jsonLookup name answer
      answerType = field "type" >>= jsonText
  when (answerType == Just "refusal") $ failWith (label <> " refused to answer " <> questionId)
  case question of
    ChoiceQuestion {} -> case (answerType, field "choice" >>= jsonText) of
      (Just "choice", Just choice) ->
        ChoiceAnswer choice
          <$> choiceProbabilities (field "probabilities") questionId
          <*> requiredNumber label (field "confidence") ("confidence for " <> questionId)
      _ -> failWith (label <> " did not return a choice answer for " <> questionId)
    ScoreQuestion {} -> do
      when (answerType /= Just "score") $ failWith (label <> " did not return a score answer for " <> questionId)
      ScoreAnswer
        <$> requiredNumber label (field "score") ("score for " <> questionId)
        <*> requiredNumber label (field "confidence") ("confidence for " <> questionId)
    BoolQuestion {} -> do
      when (answerType /= Just "predicate") $ failWith (label <> " did not return a predicate answer for " <> questionId)
      BoolAnswer <$> requiredNumber label (field "probability") ("probability for " <> questionId)

-- 答案按名字对应问题，与顺序无关。同名的答案取最后一个。
parseAnswers :: Maybe JsonValue -> ClassifierContext -> IO [(Text, ClassifierAnswer)]
parseAnswers value context = case value >>= jsonList of
  Nothing -> failWith (label <> " returned an unexpected response")
  Just answers -> do
    let byName = Map.fromList (mapMaybe named answers)
        named entry = do
          object <- jsonValueObject entry
          name <- jsonLookup "name" object >>= jsonText
          pure (name, object)
    forM (ccQuestions context) $ \(questionId, question) -> case Map.lookup questionId byName of
      Nothing -> failWith (label <> " did not return an answer for " <> questionId)
      Just answer -> (questionId,) <$> parseAnswer questionId question answer

-- 504 换成说明，而不是网关的 HTML 页面。
errorMessage :: SomeException -> Text
errorMessage e = case fromException e of
  Just statusError
    | httpErrorStatus statusError == 504 ->
        label <> " error (504): the request timed out at the gateway. Very large inputs (above roughly 600K tokens) currently exceed its time limit."
  _ -> formatOperationError (Just (label <> " error")) e
