-- TypeSafe System One 协议的共用部分，对应上游 api/system-one-shared.ts。
--
-- 几个服务都提供 System One 模型（TypeSafe、OpenRouter、Cloudflare Workers AI），差别在请求的
-- 网址与信封、响应的信封，以及收图片的形式（『SystemOneCompat』的 imageInput）：
--
--   * assets：TypeSafe 的 assets 映射，{ "<image-1>": { type: "image", format, data_base64 } }，
--     名字放在状态之前：state: ["<image-1>", state]。只收 PNG 与 JPEG；
--   * images：Clef 的 images 列表，元素是 data 网址，模型先读图片再读状态。收 PNG、JPEG 与 WebP，至多四张；
--   * state-image-urls：OpenRouter 的形式，data 网址部件放在状态之前：
--     state: [{ type: "image_url", image_url: { url } }, state]。OpenRouter 对所有模型都接受它，并静默丢弃 assets。
module Baize.Api.Shared.SystemOne
  ( SystemOneTransport (..)
  , ResolvedSystemOneCompat (..)
  , classifySystemOne
  ) where

import Baize.Api.Shared.Classifier
import Baize.Api.Shared.JsonOperation
import Baize.Api.Shared.OpenRouterImages (imageDataUrl)
import Baize.Compat (ImageInputMode (..), SystemOneCompat (..))
import Baize.Cost (applyOpenRouterReportedCost)
import Baize.Errors (failWith)
import Baize.Headers (mergeHeaders)
import Baize.Json
import Baize.ModelSchema (Modality (..))
import Baize.Options
import Baize.Types
import Control.Monad (forM, unless, when)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T

-- | 全部字段都已确定的 System One 兼容性设置。
data ResolvedSystemOneCompat = ResolvedSystemOneCompat
  { resolvedImageInput :: !ImageInputMode
  , resolvedSendImageOptInHeader :: !Bool
  }
  deriving (Eq, Show)

-- | 提供 System One 模型的服务之间的差别。
data SystemOneTransport = SystemOneTransport
  { transportApi :: !ClassifierApi
  -- ^ 这个传输实现的分类 API。
  , transportLabel :: !Text
  -- ^ 错误消息里的服务名。
  , transportDetectCompat :: ClassifierModel -> ResolvedSystemOneCompat
  -- ^ 模型没有在 compat 里设置时用的兼容性设置。
  , transportUrl :: ClassifierModel -> Text
  -- ^ 请求的绝对网址。
  , transportPayload :: ClassifierModel -> JsonObject -> JsonValue
  -- ^ 把 System One 请求包进服务的请求信封。
  , transportOutput :: JsonValue -> IO JsonObject
  -- ^ 从服务的响应信封里取出 System One 输出（{ answers, usage }，报告时还有 id）。
  }

-- TypeSafe 实验性图片输入的开启头。
imageOptInHeader :: (Text, Text)
imageOptInHeader = ("TypeSafe-Danger-Zone-Images", "true")

-- Clef 每个请求至多收这么多张图片。
maxDataUrlImages :: Int
maxDataUrlImages = 4

-- 各概率：对象的每个值都必须是有限数字。
probabilities :: Text -> Maybe JsonValue -> Text -> IO [(Text, Double)]
probabilities label value questionId = case value >>= jsonValueObject of
  Nothing -> failWith (label <> " returned invalid probabilities for " <> questionId)
  Just object ->
    forM (jsonMembers object) $ \(key, probability) ->
      (key,) <$> requiredNumber label (Just probability) ("probability for " <> questionId <> "." <> key)

-- 按问题读出答案。线上的是非答案类型是 noul。
parseAnswers :: Text -> Maybe JsonValue -> ClassifierContext -> IO [(Text, ClassifierAnswer)]
parseAnswers label value context = case value >>= jsonValueObject of
  Nothing -> failWith (label <> " returned an unexpected response")
  Just answers ->
    forM (ccQuestions context) $ \(questionId, question) -> do
      answer <- maybe (failWith (label <> " did not return an answer for " <> questionId)) pure (jsonLookup questionId answers >>= jsonValueObject)
      let field name = jsonLookup name answer
          answerType = field "type" >>= jsonText
      (questionId,) <$> case question of
        ChoiceQuestion {} -> case (answerType, field "choice" >>= jsonText) of
          (Just "choice", Just choice) ->
            ChoiceAnswer choice
              <$> probabilities label (field "probabilities") questionId
              <*> requiredNumber label (field "confidence") ("confidence for " <> questionId)
          _ -> failWith (label <> " did not return a choice answer for " <> questionId)
        ScoreQuestion {} -> do
          unless (answerType == Just "score") $ failWith (label <> " did not return a score answer for " <> questionId)
          ScoreAnswer
            <$> requiredNumber label (field "score") ("score for " <> questionId)
            <*> requiredNumber label (field "confidence") ("confidence for " <> questionId)
        BoolQuestion {} -> do
          unless (answerType == Just "noul") $ failWith (label <> " did not return a bool answer for " <> questionId)
          BoolAnswer <$> requiredNumber label (field "noul") ("probability for " <> questionId)

-- 请求里的图片部分：新的状态，以及可选的 assets 与 images。
data WireImages = WireImages
  { wireState :: JsonValue
  , wireAssets :: Maybe JsonObject
  , wireDataUrls :: Maybe [Text]
  }

-- 按服务的形式加入上下文里的图片。
addImages :: Text -> ClassifierModel -> ImageInputMode -> [ImageContent] -> JsonValue -> IO WireImages
addImages label model mode images state = case mode of
  ImageInputImages -> do
    when (length images > maxDataUrlImages) $
      failWith (label <> " accepts at most " <> T.pack (show maxDataUrlImages) <> " images for " <> clfId model <> ", got " <> T.pack (show (length images)))
    urls <- forM images $ \image -> do
      unless (icMimeType image `elem` ["image/png", "image/jpeg", "image/webp"]) $
        failWith (label <> " accepts PNG, JPEG, and WebP images for " <> clfId model <> ", got " <> icMimeType image)
      pure (imageDataUrl image)
    pure WireImages {wireState = state, wireAssets = Nothing, wireDataUrls = Just urls}
  ImageInputStateImageUrls ->
    -- OpenRouter 按实际服务请求的模型校验图片。
    let parts = [A.object [("type", A.String "image_url"), ("image_url", A.object [("url", A.String (imageDataUrl image))])] | image <- images]
     in pure WireImages {wireState = A.toJSON (parts ++ [state]), wireAssets = Nothing, wireDataUrls = Nothing}
  ImageInputAssets -> do
    assets <- forM (zip [1 :: Int ..] images) $ \(index, image) -> do
      format <- case icMimeType image of
        "image/png" -> pure ("png" :: Text)
        "image/jpeg" -> pure "jpeg"
        other -> failWith (label <> " accepts PNG and JPEG images for " <> clfId model <> ", got " <> other)
      pure ("<image-" <> T.pack (show index) <> ">", A.object [("type", A.String "image"), ("format", A.String format), ("data_base64", A.String (icData image))])
    -- 每个 asset 都必须在请求里被引用。名字放在状态之前，Clef 也把图片放在那里。
    pure
      WireImages
        { wireState = A.toJSON (map (A.String . fst) assets ++ [state])
        , wireAssets = Just (objectFromList assets)
        , wireDataUrls = Nothing
        }

-- 公开的问题映射到线格式：是非题的类型写成 noul。
wireQuestions :: ClassifierContext -> JsonObject
wireQuestions context =
  objectFromList
    [ (questionId, case question of
        BoolQuestion {} -> case questionToJson question of
          A.Object object -> A.Object (KeyMap.insert "type" (A.String "noul") object)
          other -> other
        _ -> questionToJson question)
    | (questionId, question) <- ccQuestions context
    ]

-- | 经给定的传输运行一次 System One 分类。从不抛异常。
classifySystemOne :: SystemOneTransport -> ClassifierModel -> ClassifierContext -> ClassifierOptions -> IO ClassifierResult
classifySystemOne transport model context options =
  runClassifier model options (formatOperationError (Just (label <> " error"))) $ \record -> do
    when (clfApi model /= transportApi transport) $
      failWith ("Unsupported classifier API: " <> classifierApiText (clfApi model))
    let state = A.Object (ccState context)
        images = ccImages context
    (wire, effectiveOptions) <-
      if null images
        then pure (WireImages state Nothing Nothing, options)
        else do
          unless (ImageModality `elem` clfInput model) $
            failWith (label <> " does not support image input for " <> clfId model)
          let detected = transportDetectCompat transport model
              overrides = clfCompat model
              mode = maybe (resolvedImageInput detected) id (overrides >>= soImageInput)
              sendHeader = maybe (resolvedSendImageOptInHeader detected) id (overrides >>= soSendImageOptInHeader)
              base = classifierBase options
          wire <- addImages label model mode images state
          pure
            ( wire
            , if sendHeader
                then options {classifierBase = base {prHeaders = mergeHeaders (Just (ProviderHeaders [(fst imageOptInHeader, Just (snd imageOptInHeader))])) (prHeaders base)}}
                else options
            )
    let request =
          objectFromList $
            [("state", wireState wire), ("questions", A.Object (wireQuestions context))]
              ++ catMaybes [("assets",) . A.Object <$> wireAssets wire, ("images",) . A.toJSON <$> wireDataUrls wire]
    body <- postClassifierRequest label (transportUrl transport model) model (transportPayload transport model request) effectiveOptions []
    result <- transportOutput transport body
    case jsonLookup "id" result >>= jsonText of
      Just responseId | not (T.null responseId) -> record (\r -> r {crResponseId = Just responseId})
      _ -> pure ()
    -- 在解析答案之前记下用量：答案畸形的请求也已经计费。
    case parseClassifierUsage model (jsonLookup "usage" result) of
      Just usage -> do
        let reported = case jsonLookup "usage" result >>= jsonValueObject of
              Just usageObject | isOpenRouterModel model -> usage {usageCost = applyOpenRouterReportedCost (usageCost usage) (parseOpenRouterAccounting usageObject)}
              _ -> usage
        record (\r -> r {crUsage = Just reported})
      Nothing -> pure ()
    parseAnswers label (jsonLookup "answers" result) context
  where
    label = transportLabel transport
