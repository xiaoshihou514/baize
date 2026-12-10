-- pi-decision API，对应上游 api/pi-decision.ts。
--
-- 把 pi 自己的分类协议直接发给后端：一次 POST，把 { model, context, options } 发到
-- <baseUrl>/decision；200 响应是完整的 { answers, usage?, responseId? }。错误用非 2xx 状态与
-- { error: { message, code?, details? } } 信封，与 pi-messages 相同。
module Baize.Api.PiDecision (piDecisionApi) where

import Baize.Api.Shared.Classifier
import Baize.Api.Shared.JsonOperation
import Baize.Api.Shared.PiUsage (parsePiUsage)
import Baize.Codec ()
import Baize.Errors (failWith)
import Baize.Json
import Baize.ModelSchema (Modality (..))
import Baize.Options (ClassifierOptions (..))
import Baize.Provider (ClassifierApi' (..))
import Baize.Types
import Control.Monad (forM, unless, when)
import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T

-- 错误消息里的服务名。
label :: Text
label = "Pi Decision"

-- | 分类的实现。
piDecisionApi :: ClassifierApi'
piDecisionApi = ClassifierApi' $ \model context options ->
  runClassifier model options (formatOperationError (Just (label <> " error"))) $ \record -> do
    when (clfApi model /= PiDecision) $
      failWith ("Unsupported classifier API: " <> classifierApiText (clfApi model))
    let images = ccImages context
    when (not (null images) && ImageModality `notElem` clfInput model) $
      failWith (label <> " model " <> clfId model <> " does not support image input")
    let requestBody =
          A.Object . objectFromList $
            [ ( "context"
              , A.Object . objectFromList $
                  [("state", A.Object (ccState context))]
                    ++ [("images", A.toJSON images) | not (null images)]
                    ++ [("questions", A.Object (objectFromList [(questionId, questionToJson question) | (questionId, question) <- ccQuestions context]))]
              )
            , ("model", A.String (clfId model))
            ]
              ++ [("options", A.object [("sessionId", A.String sessionId)]) | Just sessionId <- [classifierSessionId options]]
    body <- postClassifierRequest label (endpointUrl (clfBaseUrl model) "decision") model requestBody options []
    object <- maybe (failWith (label <> " returned an unexpected response")) pure (jsonValueObject body)
    case jsonLookup "responseId" object >>= jsonText of
      Just responseId | not (T.null responseId) -> record (\r -> r {crResponseId = Just responseId})
      _ -> pure ()
    mapM_ (\usage -> record (\r -> r {crUsage = Just usage})) (parsePiUsage model (jsonLookup "usage" object))
    parseAnswers (jsonLookup "answers" object) context

-- 必须落在 [0, 1] 里的数字。
requiredUnitInterval :: Maybe JsonValue -> Text -> IO Double
requiredUnitInterval value field = do
  number <- requiredNumber label value field
  when (number < 0 || number > 1) $ failWith (label <> " returned out-of-range " <> field <> ": " <> jsNumberText number)
  pure number

-- 选择题的各选项概率：键必须是问题的选项。
parseProbabilities :: Maybe JsonValue -> Text -> [(Text, Text)] -> IO [(Text, Double)]
parseProbabilities value questionId criteria = case value >>= jsonValueObject of
  Nothing -> failWith (label <> " returned invalid probabilities for " <> questionId)
  Just object -> forM (jsonMembers object) $ \(choice, probability) -> do
    unless (choice `elem` map fst criteria) $
      failWith (label <> " returned unknown choice \"" <> choice <> "\" in probabilities for " <> questionId)
    (choice,) <$> requiredUnitInterval (Just probability) ("probability for " <> questionId <> "." <> choice)

-- 一个答案，按问题的类型校验范围。
parseAnswer :: Text -> ClassifierQuestion -> Maybe JsonValue -> IO ClassifierAnswer
parseAnswer questionId question raw = do
  answer <- maybe (failWith (label <> " returned an invalid answer for " <> questionId)) pure (raw >>= jsonValueObject)
  let field name = jsonLookup name answer
      answerType = field "type" >>= jsonText
  case question of
    ChoiceQuestion _ criteria -> case (answerType, field "choice" >>= jsonText) of
      (Just "choice", Just choice) -> do
        unless (choice `elem` map fst criteria) $
          failWith (label <> " returned unknown choice \"" <> choice <> "\" for " <> questionId)
        ChoiceAnswer choice
          <$> parseProbabilities (field "probabilities") questionId criteria
          <*> requiredUnitInterval (field "confidence") ("confidence for " <> questionId)
      _ -> failWith (label <> " did not return a choice answer for " <> questionId)
    ScoreQuestion _ levels -> do
      when (answerType /= Just "score") $ failWith (label <> " did not return a score answer for " <> questionId)
      score <- requiredNumber label (field "score") ("score for " <> questionId)
      let maxScore = fromIntegral (max 0 (length levels - 1))
      when (score < 0 || score > maxScore) $
        failWith (label <> " returned out-of-range score for " <> questionId <> ": " <> jsNumberText score)
      ScoreAnswer score <$> requiredUnitInterval (field "confidence") ("confidence for " <> questionId)
    BoolQuestion {} -> do
      when (answerType /= Just "bool") $ failWith (label <> " did not return a bool answer for " <> questionId)
      BoolAnswer <$> requiredUnitInterval (field "probability") ("probability for " <> questionId)

-- 每个问题都要有答案。
parseAnswers :: Maybe JsonValue -> ClassifierContext -> IO [(Text, ClassifierAnswer)]
parseAnswers value context = case value >>= jsonValueObject of
  Nothing -> failWith (label <> " returned an unexpected response")
  Just answers -> forM (ccQuestions context) $ \(questionId, question) ->
    case jsonLookup questionId answers of
      Nothing -> failWith (label <> " did not return an answer for " <> questionId)
      Just answer -> (questionId,) <$> parseAnswer questionId question (Just answer)
