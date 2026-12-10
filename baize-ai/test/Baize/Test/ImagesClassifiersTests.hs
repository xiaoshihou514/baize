{-# LANGUAGE DataKinds #-}

-- 图像生成与分类 API 的测试：移植上游 test/ 下 openrouter-images、openrouter-chat-images、pi-image、
-- pi-decision、typesafe-system-one、cloudflare-workers-ai-system-one、llama-cpp-classify、
-- openai-decisions 与 classifier-models 中不访问网络的用例。HTTP 由记录请求的假传输回放。
module Baize.Test.ImagesClassifiersTests (tests) where

import Baize.Abort
import Baize.Api (ApiKind (CustomApi))
import Baize.Api.CloudflareWorkersAISystemOne (cloudflareWorkersAISystemOneApi)
import Baize.Api.LlamaCppClassify
import Baize.Api.OpenAIDecisions (openAIDecisionsApi)
import Baize.Api.OpenRouterChatImages (openRouterChatImagesApi)
import Baize.Api.OpenRouterImages (openRouterImagesApi)
import Baize.Api.PiDecision (piDecisionApi)
import Baize.Api.PiImage (piImageApi)
import Baize.Api.TypesafeSystemOne (typesafeSystemOneApi)
import Baize.Auth
import Baize.Compat (ImageInputMode (..), SystemOneCompat (..))
import Baize.EventStream (streamWith)
import Baize.Fetch
import Baize.Json (JsonObject)
import Baize.ModelSchema
import Baize.Models
import Baize.Options
import Baize.Provider
import Baize.Test.Support (testFields)
import Baize.Types
import Control.Exception (throwIO)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

-- 假传输

-- 假传输记下的一次请求。
data Call = Call
  { callUrl :: Text
  , callHeaders :: [(Text, Text)]
  , callBody :: A.Value
  , callSignal :: AbortSignal
  }

-- 一个假的传输：由请求决定响应，并按顺序记下每个请求。
recordingFetch :: (Call -> IO HttpResponse) -> IO (Fetch, IORef [Call])
recordingFetch respond = do
  calls <- newIORef []
  let fetch = Fetch $ \request -> do
        let call = Call (requestUrl request) (requestHeaders request) (maybe A.Null id (A.decodeStrict (requestBody request))) (requestSignal request)
        modifyIORef' calls (++ [call])
        respond call
  pure (fetch, calls)

-- 对每个请求都给同一个响应。
constantFetch :: IO HttpResponse -> IO (Fetch, IORef [Call])
constantFetch response = recordingFetch (const response)

-- 给定状态、响应头与响应体的响应。
reply :: Int -> [(Text, Text)] -> B.ByteString -> IO HttpResponse
reply status headers body = do
  remaining <- newIORef [body]
  pure
    HttpResponse
      { responseStatusCode = status
      , responseStatusText = ""
      , responseHeaderList = headers
      , responseReadChunk = atomicModifyIORef' remaining $ \case
          [] -> ([], B.empty)
          chunk : rest -> (rest, chunk)
      , responseClose = pure ()
      }

-- 200 的 JSON 响应。
jsonReply :: A.Value -> IO HttpResponse
jsonReply value = reply 200 [("content-type", "application/json")] (BL.toStrict (A.encode value))

-- 给定状态的 JSON 响应。
jsonReplyWith :: Int -> A.Value -> IO HttpResponse
jsonReplyWith status value = reply status [("content-type", "application/json")] (BL.toStrict (A.encode value))

-- 状态与响应头已到、响应体读取失败的响应。
failingBodyReply :: Int -> [(Text, Text)] -> IO HttpResponse
failingBodyReply status headers =
  pure
    HttpResponse
      { responseStatusCode = status
      , responseStatusText = ""
      , responseHeaderList = headers
      , responseReadChunk = throwIO (userError "body stream failed")
      , responseClose = pure ()
      }

-- 传输本身失败。
throwingFetch :: IO (Fetch, IORef [Call])
throwingFetch = recordingFetch (\_ -> throwIO (userError "Request aborted"))

-- 一个已经触发的取消信号。
abortedSignal :: IO AbortSignal
abortedSignal = do
  controller <- newAbortController
  abort (controllerSignal controller)
  pure (controllerSignal controller)

-- 请求头（名字不区分大小写）。
headerOf :: Text -> Call -> Maybe Text
headerOf name call = lookup (T.toLower name) [(T.toLower key, value) | (key, value) <- callHeaders call]

-- JSON 字面量；解析失败时是 null，比较会显示出来。
j :: BL.ByteString -> A.Value
j = maybe A.Null id . A.decode

-- JSON 对象字面量。
obj :: BL.ByteString -> JsonObject
obj text = case j text of
  A.Object object -> object
  _ -> KeyMap.empty

-- 沿着键取 JSON 值。
at :: [Text] -> A.Value -> Maybe A.Value
at [] value = Just value
at (key : rest) (A.Object object) = KeyMap.lookup (Key.fromText key) object >>= at rest
at _ _ = Nothing

hasKey :: Text -> A.Value -> Bool
hasKey key value = isJust (at [key] value)

readCalls :: IORef [Call] -> IO [Call]
readCalls = readIORef

-- 恰好一个请求。
singleCall :: IORef [Call] -> IO Call
singleCall calls =
  readIORef calls >>= \case
    [call] -> pure call
    other -> assertFailure ("期望恰好一个请求，实际 " <> show (length other) <> " 个")

-- 第 n 个请求（从 0 开始）。
nthCall :: Int -> IORef [Call] -> IO Call
nthCall n calls =
  readIORef calls >>= \list -> case drop n list of
    call : _ -> pure call
    [] -> assertFailure ("没有第 " <> show n <> " 个请求")

-- 数值近似相等：差小于 10^-digits / 2，与 vitest 的 toBeCloseTo 相同。
closeTo :: Int -> Double -> Double -> Assertion
closeTo digits expected actual =
  unless (abs (expected - actual) < 10 ** negate (fromIntegral digits) / 2) $
    assertFailure ("期望约为 " <> show expected <> "，实际 " <> show actual)

-- 消息含有片段。
assertContains :: Maybe Text -> Text -> Assertion
assertContains message fragment =
  unless (maybe False (fragment `T.isInfixOf`) message) $
    assertFailure ("消息 " <> show message <> " 不含 " <> show fragment)

-- 选项

requestWith :: Fetch -> ProviderRequestOptions
requestWith fetch = defaultRequestOptions {prApiKey = Just "test", prFetch = Just fetch}

imagesWith :: ProviderRequestOptions -> ImagesOptions
imagesWith base = ImagesOptions {imagesBase = base, imagesAspectRatio = Nothing, imagesSize = Nothing, imagesSessionId = Nothing, imagesMetadata = Nothing}

classifierWith :: ProviderRequestOptions -> ClassifierOptions
classifierWith base = ClassifierOptions {classifierBase = base, classifierTemperature = Nothing, classifierSessionId = Nothing}

-- 模型

costOf :: Double -> Double -> Double -> Double -> ModelCost
costOf input output cacheRead cacheWrite = zeroCost {mcInput = input, mcOutput = output, mcCacheRead = cacheRead, mcCacheWrite = cacheWrite}

imageModelOf :: ImageApi -> Text -> Text -> Text -> [Modality] -> ModelCost -> ImageModel
imageModelOf api provider modelId baseUrl output cost =
  ImageModel
    { imgId = modelId
    , imgName = modelId
    , imgApi = api
    , imgProvider = provider
    , imgBaseUrl = baseUrl
    , imgInput = [TextModality, ImageModality]
    , imgInputLimits = Nothing
    , imgCost = cost
    , imgHeaders = []
    , imgRank = Nothing
    , imgLabel = Nothing
    , imgOutput = output
    }

classifierModelOf :: ClassifierApi -> Text -> Text -> Text -> [Modality] -> ModelCost -> ClassifierModel
classifierModelOf api provider modelId baseUrl input cost =
  ClassifierModel
    { clfId = modelId
    , clfName = modelId
    , clfApi = api
    , clfProvider = provider
    , clfBaseUrl = baseUrl
    , clfInput = input
    , clfInputLimits = Nothing
    , clfCost = cost
    , clfHeaders = []
    , clfRank = Nothing
    , clfLabel = Nothing
    , clfContextWindow = 32000
    , clfCompat = Nothing
    }

-- 答案里的概率按选项名排序，便于比较（JSON 对象的成员顺序不保留）。
sortedAnswer :: ClassifierAnswer -> ClassifierAnswer
sortedAnswer = \case
  answer@ChoiceAnswer {} -> answer {caProbabilities = sortOn fst (caProbabilities answer)}
  other -> other

-- 选择答案的选项与置信度。
choiceSummary :: ClassifierAnswer -> Maybe (Text, Double)
choiceSummary = \case
  ChoiceAnswer choice _ confidence -> Just (choice, confidence)
  _ -> Nothing

-- 选择答案的各选项概率。
choiceProbabilitiesOf :: ClassifierAnswer -> Maybe [(Text, Double)]
choiceProbabilitiesOf = \case
  ChoiceAnswer _ probabilities _ -> Just probabilities
  _ -> Nothing

answerOf :: Text -> ClassifierResult -> Maybe ClassifierAnswer
answerOf questionId result = sortedAnswer <$> lookup questionId (crAnswers result)

tests :: TestTree
tests =
  testGroup
    "图像生成与分类 API"
    [ openRouterImagesTests
    , openRouterChatImagesTests
    , piImageTests
    , piDecisionTests
    , typesafeTests
    , cloudflareTests
    , openAIDecisionsTests
    , llamaCppTests
    , classifierModelsTests
    ]

-- openrouter-images

fluxModel :: ImageModel
fluxModel =
  imageModelOf OpenrouterImages "openrouter" "black-forest-labs/flux-3-image" "https://openrouter.ai/api/v1" [ImageModality] zeroCost {mcImageOutput = Just 9.82}

promptOnly :: Text -> ImagesContext
promptOnly text = ImagesContext [UText (TextContent text Nothing)]

openRouterImagesTests :: TestTree
openRouterImagesTests =
  testGroup
    "openrouter-images"
    [ testCase "把提示、选项与 input_references 发到 POST /api/v1/images，并解析内联图片与用量" do
        (fetch, calls) <-
          constantFetch . jsonReply $
            j "{\"created\":1790885807,\"data\":[{\"b64_json\":\"ZmFrZS1wbmc=\",\"media_type\":\"image/png\"}],\"usage\":{\"prompt_tokens\":12,\"completion_tokens\":4175,\"total_tokens\":4187,\"cost\":0.041}}"
        let context = ImagesContext [UText (TextContent "Generate a dog" Nothing), UImage (ImageContent "/9j/4AAQ" "image/jpeg")]
            addProvider payload _ = pure $ case payload of
              A.Object object -> Just (A.Object (KeyMap.insert "provider" (j "{\"data_collection\":\"deny\"}") object))
              _ -> Nothing
            options = (imagesWith (requestWith fetch) {prOnPayload = Just addProvider}) {imagesAspectRatio = Just "16:9", imagesSize = Just "2K"}
        output <- generateImagesWith openRouterImagesApi fluxModel context options
        aiStopReason output @?= ResultStop
        aiOutput output @?= [UImage (ImageContent "ZmFrZS1wbmc=" "image/png")]
        case aiUsage output of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageTotalTokens usage) @?= (12, 4175, 4187)
            costTotal (usageCost usage) @?= 0.041
            costTotalFromProvider (usageCost usage) @?= Just True
            usageImageOutput usage @?= Nothing
          Nothing -> assertFailure "没有用量"
        call <- singleCall calls
        callUrl call @?= "https://openrouter.ai/api/v1/images"
        callBody call
          @?= j
            "{\"model\":\"black-forest-labs/flux-3-image\",\"prompt\":\"Generate a dog\",\"response_format\":\"b64_json\",\"aspect_ratio\":\"16:9\",\"resolution\":\"2K\",\"input_references\":[{\"type\":\"image_url\",\"image_url\":{\"url\":\"data:image/jpeg;base64,/9j/4AAQ\"}}],\"provider\":{\"data_collection\":\"deny\"}}"
    , testCase "取消信号原样交给传输，结果为 aborted" do
        signal <- abortedSignal
        (fetch, calls) <- throwingFetch
        output <- generateImagesWith openRouterImagesApi fluxModel (promptOnly "Generate a dog") (imagesWith (requestWith fetch) {prSignal = Just signal})
        aiStopReason output @?= ResultAborted
        aiErrorMessage output @?= Just "Request aborted"
        call <- singleCall calls
        (callSignal call == signal) @? "传输收到的不是调用方的信号"
    , testCase "HTTP 失败默认不重试；data 为空与缺少 media_type 都是错误" do
        (failing, failingCalls) <- constantFetch (jsonReplyWith 500 (j "{\"error\":{\"message\":\"Resolution not supported\"}}"))
        httpFail <- generateImagesWith openRouterImagesApi fluxModel (promptOnly "A compass") (imagesWith (requestWith failing))
        aiStopReason httpFail @?= ResultError
        assertContains (aiErrorMessage httpFail) "500"
        assertContains (aiErrorMessage httpFail) "Resolution not supported"
        readCalls failingCalls >>= (@?= 1) . length
        (emptyFetch, _) <- constantFetch (jsonReply (j "{\"data\":[]}"))
        emptyData <- generateImagesWith openRouterImagesApi fluxModel (promptOnly "A compass") (imagesWith (requestWith emptyFetch))
        aiStopReason emptyData @?= ResultError
        aiErrorMessage emptyData @?= Just "Provider returned no images"
        (missingFetch, _) <-
          constantFetch . jsonReply $
            j "{\"created\":1,\"data\":[{\"b64_json\":\"ZmFrZS1wbmc=\",\"media_type\":\"image/png\"},{\"b64_json\":\"ZmFrZS1wbmc=\"}]}"
        missing <- generateImagesWith openRouterImagesApi fluxModel (promptOnly "A compass") (imagesWith (requestWith missingFetch))
        aiStopReason missing @?= ResultError
        aiOutput missing @?= []
        aiErrorMessage missing @?= Just "Provider returned an image without a media type"
    ]

-- openrouter-chat-images

chatImagesReply :: A.Value
chatImagesReply =
  j "{\"id\":\"img-1\",\"usage\":{\"prompt_tokens\":12,\"completion_tokens\":34,\"prompt_tokens_details\":{\"cached_tokens\":0}},\"choices\":[{\"finish_reason\":\"stop\",\"message\":{\"content\":\"Here is your image.\",\"images\":[{\"image_url\":\"data:image/png;base64,ZmFrZS1wbmc=\"}]}}]}"

-- 取消信号已触发时失败，否则回答给定的响应体。
chatImagesFetch :: A.Value -> IO (Fetch, IORef [Call])
chatImagesFetch payload = recordingFetch $ \call -> do
  aborted <- isAborted (callSignal call)
  if aborted then throwIO (userError "Request aborted") else jsonReply payload

chatImageModel :: Text -> [Modality] -> ModelCost -> ImageModel
chatImageModel modelId = imageModelOf OpenrouterChatImages "openrouter" modelId "https://openrouter.ai/api/v1"

openRouterChatImagesTests :: TestTree
openRouterChatImagesTests =
  testGroup
    "openrouter-chat-images"
    [ testCase "最终输出含文字与图片" do
        (fetch, calls) <- chatImagesFetch chatImagesReply
        let model = (chatImageModel "google/gemini-3.1-flash-image-preview" [TextModality, ImageModality] (costOf 0.015 0.03 0 0)) {imgHeaders = [("HTTP-Referer", "https://example.com")]}
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "Generate a dog") (imagesWith (requestWith fetch))
        aiStopReason output @?= ResultStop
        aiResponseId output @?= Just "img-1"
        aiOutput output @?= [UText (TextContent "Here is your image." Nothing), UImage (ImageContent "ZmFrZS1wbmc=" "image/png")]
        call <- singleCall calls
        callUrl call @?= "https://openrouter.ai/api/v1/chat/completions"
        headerOf "HTTP-Referer" call @?= Just "https://example.com"
        at ["stream"] (callBody call) @?= Just (A.Bool False)
        at ["modalities"] (callBody call) @?= Just (j "[\"image\",\"text\"]")
        at ["messages"] (callBody call) @?= Just (j "[{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"Generate a dog\"}]}]")
    , testCase "取消信号原样交给传输，结果为 aborted" do
        signal <- abortedSignal
        (fetch, calls) <- chatImagesFetch chatImagesReply
        let model = chatImageModel "google/gemini-3.1-flash-image-preview" [ImageModality, TextModality] (costOf 0.015 0.03 0 0)
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "Generate a dog") (imagesWith (requestWith fetch) {prSignal = Just signal})
        aiStopReason output @?= ResultAborted
        aiErrorMessage output @?= Just "Request aborted"
        call <- singleCall calls
        (callSignal call == signal) @? "传输收到的不是调用方的信号"
    , testCase "只出图的模型只请求 image 模态，没有选项时不发 image_config" do
        (fetch, calls) <- chatImagesFetch chatImagesReply
        let model = chatImageModel "black-forest-labs/flux.2-pro" [ImageModality] (costOf 0.015 0.03 0 0)
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "Generate a dog") (imagesWith (requestWith fetch))
        any (\case UImage _ -> True; _ -> False) (aiOutput output) @? "输出里没有图片"
        call <- singleCall calls
        at ["modalities"] (callBody call) @?= Just (j "[\"image\"]")
        hasKey "image_config" (callBody call) @?= False
    , testCase "aspectRatio 与 size 映射到 image_config" do
        (fetch, calls) <- chatImagesFetch chatImagesReply
        let model = chatImageModel "google/gemini-2.5-flash-image" [ImageModality, TextModality] (costOf 0.3 2.5 0.03 0.083333)
            options = (imagesWith (requestWith fetch)) {imagesAspectRatio = Just "16:9", imagesSize = Just "2K"}
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "A landscape") options
        aiStopReason output @?= ResultStop
        call <- singleCall calls
        at ["image_config"] (callBody call) @?= Just (j "{\"aspect_ratio\":\"16:9\",\"image_size\":\"2K\"}")
    , testCase "finish_reason 为 error 时结果出错，并保留报告的零成本" do
        (fetch, _) <-
          chatImagesFetch $
            j "{\"id\":\"gen-err-1\",\"usage\":{\"prompt_tokens\":12,\"completion_tokens\":556,\"cost\":0,\"is_byok\":false,\"cost_details\":{\"upstream_inference_cost\":0.00568,\"upstream_inference_prompt_cost\":0.00012,\"upstream_inference_completions_cost\":0.00556}},\"choices\":[{\"finish_reason\":\"error\",\"native_finish_reason\":null,\"message\":{\"role\":\"assistant\",\"content\":null}}]}"
        let model = chatImageModel "openai/gpt-5-image" [ImageModality, TextModality] (costOf 10 10 1.25 0)
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "A compass rose") (imagesWith (requestWith fetch))
        aiStopReason output @?= ResultError
        aiErrorMessage output @?= Just "Provider finish_reason: error"
        aiOutput output @?= []
        aiResponseId output @?= Just "gen-err-1"
        (costTotal . usageCost <$> aiUsage output) @?= Just 0
        (costTotalFromProvider . usageCost =<< aiUsage output) @?= Just True
    , testCase "没有选项或选项出错时结果出错" do
        let model = chatImageModel "openai/gpt-5-image" [ImageModality, TextModality] (costOf 10 10 1.25 0)
            run payload = do
              (fetch, _) <- chatImagesFetch payload
              generateImagesWith openRouterChatImagesApi model (promptOnly "A compass rose") (imagesWith (requestWith fetch))
        empty <- run (j "{\"id\":\"gen-empty\",\"error\":{\"message\":null,\"code\":null},\"choices\":[]}")
        aiStopReason empty @?= ResultError
        aiErrorMessage empty @?= Just "Provider returned no choices"
        fallback <-
          run (j "{\"id\":\"gen-choice-err\",\"error\":{\"code\":503,\"message\":\"Top-level error\"},\"choices\":[{\"finish_reason\":\"error\",\"error\":{\"message\":\"   \",\"code\":\"\"},\"message\":{\"role\":\"assistant\",\"content\":null}}]}")
        aiStopReason fallback @?= ResultError
        aiErrorMessage fallback @?= Just "Top-level error"
        native <-
          run (j "{\"id\":\"gen-native-reason\",\"choices\":[{\"finish_reason\":\"error\",\"native_finish_reason\":\"IMAGE_SAFETY\",\"message\":{\"role\":\"assistant\",\"content\":null}}]}")
        aiStopReason native @?= ResultError
        aiErrorMessage native @?= Just "Provider finish_reason: error (native_finish_reason: IMAGE_SAFETY)"
    , testCase "成功时采信 OpenRouter 报告的 usage.cost" do
        (fetch, _) <-
          chatImagesFetch $
            j "{\"id\":\"gen-ok-1\",\"usage\":{\"prompt_tokens\":15,\"completion_tokens\":1290,\"cost\":0.042,\"is_byok\":false,\"cost_details\":null},\"choices\":[{\"finish_reason\":\"stop\",\"message\":{\"content\":null,\"images\":[{\"image_url\":\"data:image/png;base64,ZmFrZS1wbmc=\"}]}}]}"
        let model = chatImageModel "google/gemini-2.5-flash-image" [ImageModality, TextModality] (costOf 0.3 2.5 0.03 0.083333)
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "A compass rose") (imagesWith (requestWith fetch))
        aiStopReason output @?= ResultStop
        (costTotal . usageCost <$> aiUsage output) @?= Just 0.042
        (costTotalFromProvider . usageCost =<< aiUsage output) @?= Just True
        (usageReasoning =<< aiUsage output) @?= Just 0
        (usageImageOutput =<< aiUsage output) @?= Nothing
    , testCase "推理词元与图像词元都是输出词元的子集" do
        (fetch, _) <-
          chatImagesFetch $
            j "{\"id\":\"gen-reasoning-1\",\"usage\":{\"prompt_tokens\":15,\"completion_tokens\":2290,\"completion_tokens_details\":{\"reasoning_tokens\":1000,\"image_tokens\":1120}},\"choices\":[{\"finish_reason\":\"stop\",\"message\":{\"content\":null,\"images\":[{\"image_url\":\"data:image/png;base64,ZmFrZS1wbmc=\"}]}}]}"
        let model = chatImageModel "google/gemini-3-pro-image" [ImageModality, TextModality] (costOf 2 12 0.2 0.375) {mcImageOutput = Just 120}
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "A compass rose") (imagesWith (requestWith fetch))
        case aiUsage output of
          Just usage -> do
            usageOutput usage @?= 2290
            usageReasoning usage @?= Just 1000
            usageImageOutput usage @?= Just 1120
            -- 没有报告成本时，1120 个图像词元按每百万 120 美元，其余 1170 个输出词元按 12 美元。
            closeTo 9 ((1120 * 120 + 1170 * 12) / 1_000_000) (costOutput (usageCost usage))
            costTotalFromProvider (usageCost usage) @?= Just False
          Nothing -> assertFailure "没有用量"
    , testCase "省略 maxRetries 时失败的请求不重试" do
        (fetch, calls) <- constantFetch (jsonReplyWith 500 (j "{\"error\":{\"message\":\"Upstream error\"}}"))
        let model = chatImageModel "google/gemini-2.5-flash-image" [ImageModality, TextModality] (costOf 0.3 2.5 0.03 0.083333)
        output <- generateImagesWith openRouterChatImagesApi model (promptOnly "A compass rose") (imagesWith (requestWith fetch))
        aiStopReason output @?= ResultError
        readCalls calls >>= (@?= 1) . length
    ]

-- pi-image

piImageModel :: ImageModel
piImageModel = imageModelOf PiImage "radius" "nano-banana" "https://radius.example/v1" [ImageModality, TextModality] (costOf 0.3 2.5 0.03 0.083333)

piImageTests :: TestTree
piImageTests =
  testGroup
    "pi-image"
    [ testCase "把规范的上下文与选项发到 /image，返回输出块与权威成本" do
        (fetch, calls) <-
          constantFetch . jsonReply $
            j "{\"output\":[{\"type\":\"text\",\"text\":\"Here is your fox.\"},{\"type\":\"image\",\"data\":\"iVBORw0KGgo=\",\"mimeType\":\"image/png\"}],\"usage\":{\"input\":15,\"output\":1290,\"cacheRead\":0,\"cacheWrite\":0,\"reasoning\":200,\"imageOutput\":1000,\"totalTokens\":1305,\"cost\":{\"input\":0.0000045,\"output\":0.003225,\"cacheRead\":0,\"cacheWrite\":0,\"total\":0.0032295,\"totalFromProvider\":true}},\"responseId\":\"gen-img-1\"}"
        let options =
              (imagesWith (requestWith fetch) {prApiKey = Just "radius-key"})
                { imagesAspectRatio = Just "16:9"
                , imagesSize = Just "2K"
                , imagesSessionId = Just "sess-1"
                , imagesMetadata = Just (obj "{\"tag\":\"demo\"}")
                }
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") options
        call <- singleCall calls
        callUrl call @?= "https://radius.example/v1/image"
        callBody call
          @?= j "{\"model\":\"nano-banana\",\"context\":{\"input\":[{\"type\":\"text\",\"text\":\"A red fox in the snow\"}]},\"options\":{\"aspectRatio\":\"16:9\",\"size\":\"2K\",\"sessionId\":\"sess-1\",\"metadata\":{\"tag\":\"demo\"}}}"
        (aiApi result, aiProvider result, aiModel result, aiStopReason result) @?= (PiImage, "radius", "nano-banana", ResultStop)
        aiOutput result @?= [UText (TextContent "Here is your fox." Nothing), UImage (ImageContent "iVBORw0KGgo=" "image/png")]
        aiResponseId result @?= Just "gen-img-1"
        case aiUsage result of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageReasoning usage, usageImageOutput usage, usageTotalTokens usage) @?= (15, 1290, Just 200, Just 1000, 1305)
            costTotal (usageCost usage) @?= 0.0032295
            costTotalFromProvider (usageCost usage) @?= Just True
          Nothing -> assertFailure "没有用量"
    , testCase "用量没有成本时按模型价格计算" do
        (fetch, _) <-
          constantFetch . jsonReply $
            j "{\"output\":[{\"type\":\"image\",\"data\":\"AAAA\",\"mimeType\":\"image/png\"}],\"usage\":{\"input\":1000,\"output\":2000,\"cacheRead\":0,\"cacheWrite\":0,\"totalTokens\":3000}}"
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch))
        aiStopReason result @?= ResultStop
        case aiUsage result of
          Just usage -> do
            closeTo 2 0.0003 (costInput (usageCost usage))
            closeTo 2 0.005 (costOutput (usageCost usage))
            closeTo 2 0.0053 (costTotal (usageCost usage))
            usageReasoning usage @?= Nothing
            usageImageOutput usage @?= Nothing
          Nothing -> assertFailure "没有用量"
    , testCase "接受没有词元数的报告成本" do
        (fetch, _) <-
          constantFetch . jsonReply $
            j "{\"output\":[{\"type\":\"image\",\"data\":\"AAAA\",\"mimeType\":\"image/png\"}],\"usage\":{\"cost\":{\"input\":0,\"output\":0.04,\"cacheRead\":0,\"cacheWrite\":0,\"total\":0.04,\"totalFromProvider\":true}}}"
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch))
        aiStopReason result @?= ResultStop
        (costTotal . usageCost <$> aiUsage result) @?= Just 0.04
        (costTotalFromProvider . usageCost =<< aiUsage result) @?= Just True
    , testCase "后端以错误信封回答时结果出错" do
        (fetch, _) <- constantFetch (jsonReplyWith 402 (j "{\"error\":{\"message\":\"Insufficient credits\",\"code\":\"insufficient_credits\"}}"))
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch) {prMaxRetries = Just 0})
        aiStopReason result @?= ResultError
        aiOutput result @?= []
        assertContains (aiErrorMessage result) "Insufficient credits"
    , testCase "响应体读取失败时错误响应仍报告给 onResponse" do
        (fetch, _) <- constantFetch (failingBodyReply 503 [("retry-after", "7")])
        seen <- newIORef []
        let onResponse response _ = modifyIORef' seen (++ [response])
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch) {prMaxRetries = Just 0, prOnResponse = Just onResponse})
        aiStopReason result @?= ResultError
        readIORef seen >>= \case
          [response] -> do
            responseStatus response @?= 503
            lookup "retry-after" (responseHeaders response) @?= Just "7"
          other -> assertFailure ("onResponse 调用了 " <> show (length other) <> " 次")
    , testCase "拒绝畸形的输出块" do
        (fetch, _) <- constantFetch (jsonReply (j "{\"output\":[{\"type\":\"image\",\"data\":\"\",\"mimeType\":\"image/png\"}]}"))
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch))
        aiStopReason result @?= ResultError
        aiOutput result @?= []
        assertContains (aiErrorMessage result) "invalid image block"
    , testCase "支持时转发输入图片，纯文字模型在发送之前拒绝" do
        (fetch, calls) <- constantFetch (jsonReply (j "{\"output\":[{\"type\":\"image\",\"data\":\"BBBB\",\"mimeType\":\"image/png\"}]}"))
        let withImage = ImagesContext [UImage (ImageContent "AAAA" "image/png"), UText (TextContent "Make it blue" Nothing)]
        ok <- generateImagesWith piImageApi piImageModel withImage (imagesWith (requestWith fetch))
        aiStopReason ok @?= ResultStop
        readCalls calls >>= (@?= 1) . length
        rejected <- generateImagesWith piImageApi piImageModel {imgInput = [TextModality]} withImage (imagesWith (requestWith fetch))
        aiStopReason rejected @?= ResultError
        assertContains (aiErrorMessage rejected) "does not support image input"
        readCalls calls >>= (@?= 1) . length
    , testCase "信号已触发时报告 aborted" do
        signal <- abortedSignal
        (fetch, _) <- throwingFetch
        result <- generateImagesWith piImageApi piImageModel (promptOnly "A red fox in the snow") (imagesWith (requestWith fetch) {prSignal = Just signal})
        aiStopReason result @?= ResultAborted
        aiOutput result @?= []
    ]

-- pi-decision

piDecisionModel :: ClassifierModel
piDecisionModel = (classifierModelOf PiDecision "radius" "jev-latest" "https://radius.example/v1" [TextModality] (costOf 0.5 1.5 0 0)) {clfContextWindow = 262144}

piDecisionContext :: ClassifierContext
piDecisionContext =
  ClassifierContext
    { ccState = obj "{\"message\":\"Looks good, ship it.\"}"
    , ccImages = []
    , ccQuestions =
        [ ("approved", BoolQuestion "Does the user approve?" ("Approved", "Not approved"))
        , ("sentiment", ChoiceQuestion "What is the sentiment?" [("positive", "Positive"), ("negative", "Negative")])
        , ("urgency", ScoreQuestion "How urgent?" ["low", "medium", "high"])
        ]
    }

piDecisionQuestionsJson :: A.Value
piDecisionQuestionsJson =
  j "{\"approved\":{\"type\":\"bool\",\"instructions\":\"Does the user approve?\",\"criteria\":{\"true\":\"Approved\",\"false\":\"Not approved\"}},\"sentiment\":{\"type\":\"choice\",\"instructions\":\"What is the sentiment?\",\"criteria\":{\"positive\":\"Positive\",\"negative\":\"Negative\"}},\"urgency\":{\"type\":\"score\",\"instructions\":\"How urgent?\",\"criteria\":[\"low\",\"medium\",\"high\"]}}"

-- 三个问题的答案；情感的选择与是非概率可以替换。
piDecisionAnswers :: BL.ByteString -> BL.ByteString -> BL.ByteString -> A.Value
piDecisionAnswers approved choice probabilitiesJson =
  j ("{\"answers\":{\"approved\":{\"type\":\"bool\",\"probability\":" <> approved <> "},\"sentiment\":{\"type\":\"choice\",\"choice\":\"" <> choice <> "\",\"probabilities\":" <> probabilitiesJson <> ",\"confidence\":0.8},\"urgency\":{\"type\":\"score\",\"score\":1,\"confidence\":0.5}}}")

piDecisionTests :: TestTree
piDecisionTests =
  testGroup
    "pi-decision"
    [ testCase "把规范的上下文与选项发到 /decision，返回类型化的答案与权威成本" do
        (fetch, calls) <-
          constantFetch . jsonReply $
            j "{\"answers\":{\"approved\":{\"type\":\"bool\",\"probability\":0.96},\"sentiment\":{\"type\":\"choice\",\"choice\":\"positive\",\"probabilities\":{\"positive\":0.95,\"negative\":0.05},\"confidence\":0.9},\"urgency\":{\"type\":\"score\",\"score\":0.4,\"confidence\":0.8}},\"usage\":{\"input\":120,\"output\":3,\"cacheRead\":0,\"cacheWrite\":0,\"totalTokens\":123,\"cost\":{\"input\":0.0001,\"output\":0.00001,\"cacheRead\":0,\"cacheWrite\":0,\"total\":0.00011}},\"responseId\":\"gen-dec-1\"}"
        let options = (classifierWith (requestWith fetch) {prApiKey = Just "radius-key"}) {classifierSessionId = Just "sess-1"}
        result <- classifyWith piDecisionApi piDecisionModel piDecisionContext options
        call <- singleCall calls
        callUrl call @?= "https://radius.example/v1/decision"
        callBody call
          @?= A.object
            [ ("model", "jev-latest")
            , ("context", A.object [("state", j "{\"message\":\"Looks good, ship it.\"}"), ("questions", piDecisionQuestionsJson)])
            , ("options", A.object [("sessionId", "sess-1")])
            ]
        (crApi result, crProvider result, crModel result, crStopReason result) @?= (PiDecision, "radius", "jev-latest", ResultStop)
        answerOf "approved" result @?= Just (BoolAnswer 0.96)
        answerOf "sentiment" result @?= Just (ChoiceAnswer "positive" [("negative", 0.05), ("positive", 0.95)] 0.9)
        answerOf "urgency" result @?= Just (ScoreAnswer 0.4 0.8)
        crResponseId result @?= Just "gen-dec-1"
        case crUsage result of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageTotalTokens usage) @?= (120, 3, 123)
            costTotal (usageCost usage) @?= 0.00011
          Nothing -> assertFailure "没有用量"
    , testCase "后端以错误信封回答时结果出错" do
        (fetch, _) <- constantFetch (jsonReplyWith 402 (j "{\"error\":{\"message\":\"Insufficient credits\",\"code\":\"insufficient_credits\"}}"))
        result <- classifyWith piDecisionApi piDecisionModel piDecisionContext (classifierWith (requestWith fetch) {prMaxRetries = Just 0})
        crStopReason result @?= ResultError
        crAnswers result @?= []
        assertContains (crErrorMessage result) "Insufficient credits"
    , testCase "响应体读取失败时错误响应仍报告给 onResponse" do
        (fetch, _) <- constantFetch (failingBodyReply 503 [("retry-after", "7")])
        seen <- newIORef []
        let onResponse response _ = modifyIORef' seen (++ [response])
        result <- classifyWith piDecisionApi piDecisionModel piDecisionContext (classifierWith (requestWith fetch) {prMaxRetries = Just 0, prOnResponse = Just onResponse})
        crStopReason result @?= ResultError
        readIORef seen >>= \case
          [response] -> do
            responseStatus response @?= 503
            lookup "retry-after" (responseHeaders response) @?= Just "7"
          other -> assertFailure ("onResponse 调用了 " <> show (length other) <> " 次")
    , testCase "拒绝越界的概率与未知的选项" do
        let run payload = do
              (fetch, _) <- constantFetch (jsonReply payload)
              classifyWith piDecisionApi piDecisionModel piDecisionContext (classifierWith (requestWith fetch))
        badChoice <- run (piDecisionAnswers "0.9" "invented" "{\"positive\":0.9,\"negative\":0.1}")
        crStopReason badChoice @?= ResultError
        assertContains (crErrorMessage badChoice) "unknown choice \"invented\""
        badProbability <- run (piDecisionAnswers "1.5" "positive" "{\"positive\":0.9,\"negative\":0.1}")
        crStopReason badProbability @?= ResultError
        assertContains (crErrorMessage badProbability) "out-of-range probability"
        protoChoice <- run (piDecisionAnswers "0.9" "toString" "{\"positive\":0.9,\"negative\":0.1}")
        crStopReason protoChoice @?= ResultError
        assertContains (crErrorMessage protoChoice) "unknown choice \"toString\""
        unknownKey <- run (piDecisionAnswers "0.9" "positive" "{\"positive\":0.9,\"bogus\":0.1}")
        crStopReason unknownKey @?= ResultError
        assertContains (crErrorMessage unknownKey) "unknown choice \"bogus\""
    , testCase "模型支持图片时转发图片，纯文字模型在发送之前拒绝" do
        (fetch, calls) <- constantFetch (jsonReply (piDecisionAnswers "0.9" "positive" "{\"positive\":0.9,\"negative\":0.1}"))
        let images = [ImageContent "AAAA" "image/png"]
            withImages = piDecisionContext {ccImages = images}
        ok <- classifyWith piDecisionApi piDecisionModel {clfInput = [TextModality, ImageModality]} withImages (classifierWith (requestWith fetch))
        crStopReason ok @?= ResultStop
        call <- singleCall calls
        callBody call
          @?= A.object
            [ ("model", "jev-latest")
            , ("context", A.object [("state", j "{\"message\":\"Looks good, ship it.\"}"), ("images", j "[{\"type\":\"image\",\"data\":\"AAAA\",\"mimeType\":\"image/png\"}]"), ("questions", piDecisionQuestionsJson)])
            ]
        rejected <- classifyWith piDecisionApi piDecisionModel withImages (classifierWith (requestWith fetch))
        crStopReason rejected @?= ResultError
        assertContains (crErrorMessage rejected) "does not support image input"
        readCalls calls >>= (@?= 1) . length
    ]

-- typesafe-system-one

jevModel :: ClassifierModel
jevModel = (classifierModelOf TypesafeSystemOne "typesafe" "jev-latest" "https://api.typesafe.ai/v1/" [TextModality] zeroCost) {clfContextWindow = 64000}

-- OpenRouter 上的 Jev。
openRouterJev :: ClassifierModel
openRouterJev = jevModel {clfId = "typesafe/jev-1.13", clfProvider = "openrouter", clfBaseUrl = "https://openrouter.ai/api/v1", clfCost = zeroCost {mcInput = 0.042}}

typesafeContext :: ClassifierContext
typesafeContext =
  ClassifierContext
    { ccState = obj "{\"text\":\"The deployment succeeded, thank you.\"}"
    , ccImages = []
    , ccQuestions =
        [ ("category", ChoiceQuestion "Classify the message" [("success", "Successful"), ("failure", "Failed")])
        , ("satisfaction", ScoreQuestion "Score satisfaction" ["low", "neutral", "high"])
        , ("approved", BoolQuestion "Does the user approve?" ("Approval", "No approval"))
        ]
    }

typesafeState :: A.Value
typesafeState = A.Object (ccState typesafeContext)

wireAnswersJson :: BL.ByteString
wireAnswersJson =
  "{\"category\":{\"type\":\"choice\",\"choice\":\"success\",\"probabilities\":{\"success\":0.9,\"failure\":0.1},\"confidence\":0.8},\"satisfaction\":{\"type\":\"score\",\"score\":2,\"confidence\":0.7},\"approved\":{\"type\":\"noul\",\"noul\":0.95}}"

-- { answers } 加上可选的其余字段（JSON 对象成员的文本，以逗号开头）。
answersReply :: BL.ByteString -> IO HttpResponse
answersReply extra = jsonReply (j ("{\"answers\":" <> wireAnswersJson <> extra <> "}"))

pngImage :: ImageContent
pngImage = ImageContent "cG5n" "image/png"

typesafeTests :: TestTree
typesafeTests =
  testGroup
    "typesafe-system-one"
    [ testCase "公开的 bool 问题与答案映射到 TypeSafe 的 noul" do
        (fetch, calls) <- constantFetch (answersReply "")
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith fetch) {prApiKey = Just "secret"}) {classifierTemperature = Just 1.5}
        (pricedFetch, _) <- constantFetch (answersReply ",\"usage\":{\"input_tokens\":308,\"output_tokens\":23}")
        priced <- classifyWith typesafeSystemOneApi jevModel {clfCost = zeroCost {mcInput = 0.042}} typesafeContext (classifierWith (requestWith pricedFetch))
        call <- singleCall calls
        callUrl call @?= "https://api.typesafe.ai/v1/systemone"
        at ["model"] (callBody call) @?= Just "jev-latest"
        at ["questions", "category", "type"] (callBody call) @?= Just "choice"
        at ["questions", "satisfaction", "type"] (callBody call) @?= Just "score"
        at ["questions", "approved", "type"] (callBody call) @?= Just "noul"
        -- System One 没有温度字段，这个选项被忽略。
        hasKey "temperature" (callBody call) @?= False
        headerOf "authorization" call @?= Just "Bearer secret"
        crStopReason result @?= ResultStop
        answerOf "approved" result @?= Just (BoolAnswer 0.95)
        (fst <$> (choiceSummary =<< answerOf "category" result)) @?= Just "success"
        answerOf "satisfaction" result @?= Just (ScoreAnswer 2 0.7)
        isNothing (crUsage result) @? "不该有用量"
        case crUsage priced of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageTotalTokens usage) @?= (308, 23, 331)
            closeTo 12 0.000012936 (costTotal (usageCost usage))
          Nothing -> assertFailure "没有用量"
    , testCase "OpenRouter 的 System One 请求发到它的 TypeSafe 兼容端点" do
        (fetch, calls) <-
          constantFetch . jsonReply . j $
            "{\"model\":\"typesafe/jev-1.14-20261014\",\"answers\":"
              <> wireAnswersJson
              <> ",\"usage\":{\"input_tokens\":304,\"output_tokens\":20,\"cost\":0.000012768,\"is_byok\":false,\"cost_details\":{\"upstream_inference_cost\":0.000012768,\"upstream_inference_prompt_cost\":0.000012768,\"upstream_inference_completions_cost\":0}},\"id\":\"gen-dec-1795523851-QIfD0w71U1hnQQndirYC\",\"provider\":\"TypeSafe\"}"
        result <- classifyWith typesafeSystemOneApi openRouterJev typesafeContext (classifierWith (requestWith fetch))
        call <- singleCall calls
        callUrl call @?= "https://openrouter.ai/api/v1/systemone"
        at ["model"] (callBody call) @?= Just "typesafe/jev-1.13"
        at ["state"] (callBody call) @?= Just typesafeState
        crStopReason result @?= ResultStop
        answerOf "approved" result @?= Just (BoolAnswer 0.95)
        crResponseId result @?= Just "gen-dec-1795523851-QIfD0w71U1hnQQndirYC"
        case crUsage result of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageTotalTokens usage) @?= (304, 20, 324)
            costTotal (usageCost usage) @?= 0.000012768
            costTotalFromProvider (usageCost usage) @?= Just True
          Nothing -> assertFailure "没有用量"
    , testCase "只在带 BYOK 计费信息时采信 OpenRouter 的成本，与聊天用量相同" do
        let respond usage = constantFetch (answersReply (",\"id\":\"gen-dec-2\",\"provider\":\"TypeSafe\",\"usage\":" <> usage))
            run model usage = do
              (fetch, _) <- respond usage
              classifyWith typesafeSystemOneApi model typesafeContext (classifierWith (requestWith fetch))
        billed <- run openRouterJev "{\"input_tokens\":308,\"output_tokens\":23,\"cost\":0.00002,\"is_byok\":false}"
        -- 没有 is_byok 时，cost 可能只是 OpenRouter 的手续费。
        bareCost <- run openRouterJev "{\"input_tokens\":308,\"output_tokens\":23,\"cost\":0.00002}"
        byok <- run openRouterJev "{\"input_tokens\":308,\"output_tokens\":23,\"cost\":0.000001,\"is_byok\":true,\"cost_details\":{\"upstream_inference_cost\":0.00002,\"upstream_inference_prompt_cost\":0.00002,\"upstream_inference_completions_cost\":0}}"
        native <- run jevModel "{\"input_tokens\":308,\"output_tokens\":23,\"cost\":0.00002,\"is_byok\":false}"
        let costOfResult result = maybe zeroCostValue usageCost (crUsage result)
        costTotal (costOfResult billed) @?= 0.00002
        costTotalFromProvider (costOfResult billed) @?= Just True
        closeTo 12 0.000012936 (costInput (costOfResult billed))
        closeTo 12 0.000012936 (costTotal (costOfResult bareCost))
        costTotalFromProvider (costOfResult bareCost) @?= Just False
        closeTo 12 0.000021 (costTotal (costOfResult byok))
        costTotalFromProvider (costOfResult byok) @?= Just True
        -- 只有 OpenRouter 的计费字段被当作账单。
        costTotalFromProvider (costOfResult native) @?= Just False
        crResponseId native @?= Just "gen-dec-2"
    , testCase "拒绝其他分类 API 的模型" do
        (fetch, calls) <- constantFetch (answersReply "")
        result <- classifyWith typesafeSystemOneApi jevModel {clfApi = CloudflareWorkersAISystemOne} typesafeContext (classifierWith (requestWith fetch))
        readCalls calls >>= (@?= 0) . length
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "Unsupported classifier API: cloudflare-workers-ai-system-one"
    , testCase "纯文字模型在发送之前拒绝图片输入" do
        (fetch, calls) <- constantFetch (answersReply "")
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext {ccImages = [ImageContent "aW1hZ2U=" "image/png"]} (classifierWith (requestWith fetch))
        readCalls calls >>= (@?= 0) . length
        crStopReason result @?= ResultError
        crErrorMessage result @?= Just "System One API does not support image input for jev-latest"
    , testCase "图片以 assets 发给 TypeSafe，并带开启头" do
        (fetch, calls) <- constantFetch (answersReply "")
        let imageModel = jevModel {clfInput = [TextModality, ImageModality]}
        result <- classifyWith typesafeSystemOneApi imageModel typesafeContext {ccImages = [pngImage, ImageContent "anBlZw==" "image/jpeg"]} (classifierWith (requestWith fetch))
        withoutImages <- classifyWith typesafeSystemOneApi imageModel typesafeContext (classifierWith (requestWith fetch))
        crStopReason result @?= ResultStop
        first <- nthCall 0 calls
        at ["state"] (callBody first) @?= Just (A.toJSON [A.String "<image-1>", A.String "<image-2>", typesafeState])
        at ["assets"] (callBody first)
          @?= Just (j "{\"<image-1>\":{\"type\":\"image\",\"format\":\"png\",\"data_base64\":\"cG5n\"},\"<image-2>\":{\"type\":\"image\",\"format\":\"jpeg\",\"data_base64\":\"anBlZw==\"}}")
        headerOf "typesafe-danger-zone-images" first @?= Just "true"
        -- 没有图片的请求保持原状态，也不发开启头。
        crStopReason withoutImages @?= ResultStop
        second <- nthCall 1 calls
        at ["state"] (callBody second) @?= Just typesafeState
        hasKey "assets" (callBody second) @?= False
        headerOf "typesafe-danger-zone-images" second @?= Nothing
    , testCase "在发送之前拒绝 TypeSafe 不接受的图片格式" do
        (fetch, calls) <- constantFetch (answersReply "")
        result <- classifyWith typesafeSystemOneApi jevModel {clfInput = [TextModality, ImageModality]} typesafeContext {ccImages = [ImageContent "d2VicA==" "image/webp"]} (classifierWith (requestWith fetch))
        readCalls calls >>= (@?= 0) . length
        crStopReason result @?= ResultError
        crErrorMessage result @?= Just "System One API accepts PNG and JPEG images for jev-latest, got image/webp"
    , testCase "图片以状态里的 image_url 部件发给 OpenRouter" do
        (fetch, calls) <- constantFetch (answersReply "")
        let model = jevModel {clfId = "typesafe/jev-1.14", clfProvider = "openrouter", clfBaseUrl = "https://openrouter.ai/api/v1", clfInput = [TextModality, ImageModality]}
        result <- classifyWith typesafeSystemOneApi model typesafeContext {ccImages = [pngImage]} (classifierWith (requestWith fetch))
        crStopReason result @?= ResultStop
        call <- singleCall calls
        -- OpenRouter 对 assets 回答 200 却丢弃它们，并拒绝顶层的 images 列表。
        case callBody call of
          A.Object body -> map Key.toText (KeyMap.keys body) @?= ["model", "questions", "state"]
          _ -> assertFailure "请求体不是对象"
        at ["model"] (callBody call) @?= Just "typesafe/jev-1.14"
        at ["state"] (callBody call) @?= Just (A.toJSON [j "{\"type\":\"image_url\",\"image_url\":{\"url\":\"data:image/png;base64,cG5n\"}}", typesafeState])
        headerOf "typesafe-danger-zone-images" call @?= Nothing
    , testGroup
        "以 OpenRouter 的图片形式发给"
        [ testCase name do
            (fetch, calls) <- constantFetch (answersReply "")
            let model = override jevModel {clfId = "typesafe/jev-1.14", clfInput = [TextModality, ImageModality]}
            result <- classifyWith typesafeSystemOneApi model typesafeContext {ccImages = [pngImage]} (classifierWith (requestWith fetch))
            crStopReason result @?= ResultStop
            call <- singleCall calls
            at ["state"] (callBody call) @?= Just (A.toJSON [j "{\"type\":\"image_url\",\"image_url\":{\"url\":\"data:image/png;base64,cG5n\"}}", typesafeState])
            hasKey "assets" (callBody call) @?= False
            headerOf "typesafe-danger-zone-images" call @?= Nothing
        | (name, override) <-
            [ ("代理后面的 OpenRouter", \m -> m {clfProvider = "openrouter", clfBaseUrl = "https://proxy.example.com/v1"})
            , ("区域性的 OpenRouter 端点", \m -> m {clfProvider = "custom", clfBaseUrl = "https://us.openrouter.ai/api/v1"})
            , ("经 compat 声明的代理", \m -> m {clfProvider = "custom", clfBaseUrl = "https://proxy.example.com/v1", clfCompat = Just (SystemOneCompat (Just ImageInputStateImageUrls) (Just False))})
            ]
        ]
    , testCase "compat 逐字段覆盖检测到的图片设置" do
        (fetch, calls) <- constantFetch (answersReply "")
        -- 只覆盖开启头；检测到的 assets 形式保留。
        _ <-
          classifyWith
            typesafeSystemOneApi
            jevModel {clfInput = [TextModality, ImageModality], clfCompat = Just (SystemOneCompat Nothing (Just False))}
            typesafeContext {ccImages = [pngImage]}
            (classifierWith (requestWith fetch))
        call <- singleCall calls
        hasKey "assets" (callBody call) @?= True
        headerOf "typesafe-danger-zone-images" call @?= Nothing
    , testCase "请求头按名字不区分大小写合并，null 抑制同名项" do
        (fetch, calls) <- constantFetch (answersReply "")
        let model = jevModel {clfHeaders = [("authorization", "Bearer model"), ("X-Source", "model")]}
            base = requestWith fetch
        _ <- classifyWith typesafeSystemOneApi model typesafeContext (classifierWith base {prApiKey = Just "secret", prHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer request"), ("x-source", Just "request")])})
        _ <- classifyWith typesafeSystemOneApi model typesafeContext (classifierWith base {prApiKey = Just "secret", prHeaders = Just (ProviderHeaders [("Authorization", Nothing)])})
        first <- nthCall 0 calls
        headerOf "authorization" first @?= Just "Bearer request"
        headerOf "x-source" first @?= Just "request"
        length [() | (name, _) <- callHeaders first, T.toLower name == "authorization"] @?= 1
        second <- nthCall 1 calls
        headerOf "authorization" second @?= Nothing
    , testCase "对原型敏感的问题 id 原样保留在答案里" do
        (fetch, _) <- constantFetch (jsonReply (j "{\"answers\":{\"__proto__\":{\"type\":\"noul\",\"noul\":0.75}}}"))
        let context = ClassifierContext {ccState = KeyMap.empty, ccImages = [], ccQuestions = [("__proto__", BoolQuestion "Is this true?" ("Yes", "No"))]}
        result <- classifyWith typesafeSystemOneApi jevModel context (classifierWith (requestWith fetch))
        crStopReason result @?= ResultStop
        crAnswers result @?= [("__proto__", BoolAnswer 0.75)]
    , testCase "单次请求超时与调用方取消分开报告" do
        (fetch, _) <- recordingFetch (\call -> waitAborted (callSignal call) >> reply 200 [] "")
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith fetch) {prTimeoutMs = Just 5, prMaxRetries = Just 0})
        crStopReason result @?= ResultError
        crErrorMessage result @?= Just "Request timed out after 5ms"
    , testCase "每次重试都有新的超时" do
        attempts <- newIORef (0 :: Int)
        (fetch, calls) <- recordingFetch $ \_ -> do
          attempt <- atomicModifyIORef' attempts (\n -> (n + 1, n + 1))
          if attempt == 1 then reply 500 [("retry-after-ms", "0")] "retry" else answersReply ""
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith fetch) {prTimeoutMs = Just 1000, prMaxRetries = Just 1})
        crStopReason result @?= ResultStop
        readCalls calls >>= \case
          [first, second] -> (callSignal first /= callSignal second) @? "两次尝试用了同一个信号"
          other -> assertFailure ("期望两次尝试，实际 " <> show (length other))
    , testCase "畸形的响应变成分类错误，并保留已计费的用量" do
        (fetch, _) <- constantFetch (jsonReply (j "{\"answers\":{},\"usage\":{\"input_tokens\":10,\"output_tokens\":2}}"))
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith fetch))
        crStopReason result @?= ResultError
        crAnswers result @?= []
        assertContains (crErrorMessage result) "did not return an answer for category"
        ((\u -> (usageInput u, usageOutput u)) <$> crUsage result) @?= Just (10, 2)
    , testCase "忽略畸形的用量" do
        (fetch, _) <- constantFetch (answersReply ",\"usage\":{\"input_tokens\":\"many\",\"output_tokens\":3}")
        result <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith fetch))
        (withoutFetch, _) <- constantFetch (answersReply ",\"usage\":{\"cost\":0.1}")
        withoutTokens <- classifyWith typesafeSystemOneApi jevModel typesafeContext (classifierWith (requestWith withoutFetch))
        crStopReason result @?= ResultStop
        ((\u -> (usageInput u, usageOutput u, usageTotalTokens u)) <$> crUsage result) @?= Just (0, 3, 3)
        crStopReason withoutTokens @?= ResultStop
        isNothing (crUsage withoutTokens) @? "不该有用量"
    ]

-- cloudflare-workers-ai-system-one

cloudflareBaseUrl :: Text
cloudflareBaseUrl = "https://api.cloudflare.com/client/v4/accounts/account-id/ai"

-- 目录里 Cloudflare 的分类模型，账户 id 已代入 baseUrl。
cloudflareModel :: Text -> Double -> ImageInputMode -> ClassifierModel
cloudflareModel modelId price mode =
  (classifierModelOf CloudflareWorkersAISystemOne "cloudflare-workers-ai" modelId cloudflareBaseUrl [TextModality, ImageModality] zeroCost {mcInput = price})
    { clfCompat = Just (SystemOneCompat (Just mode) Nothing)
    }

cloudflareJev :: ClassifierModel
cloudflareJev = cloudflareModel "typesafe/jev" 0.042 ImageInputAssets

cloudflareContext :: ClassifierContext
cloudflareContext =
  ClassifierContext
    { ccState = obj "{\"message\":\"Help! My payouts have been failing for 3 days.\"}"
    , ccImages = []
    , ccQuestions =
        [ ("is_urgent", BoolQuestion "Does this convey urgency?" ("Explicitly time-sensitive", "No urgency expressed"))
        , ("department", ChoiceQuestion "Which team should handle this?" [("billing", "Payments"), ("technical", "Bugs")])
        ]
    }

-- https://developers.cloudflare.com/ai/models/typesafe/jev/ 的模型输出。
jevOutput :: BL.ByteString
jevOutput =
  "{\"model\":\"jev-1.13.0\",\"answers\":{\"is_urgent\":{\"type\":\"noul\",\"noul\":0.95},\"department\":{\"type\":\"choice\",\"choice\":\"billing\",\"confidence\":0.8,\"probabilities\":{\"billing\":0.87,\"technical\":0.13}}},\"usage\":{\"input_tokens\":426,\"output_tokens\":73}}"

-- 线上观察到的 /ai/run 的 REST 信封。
restResponse :: BL.ByteString -> BL.ByteString -> IO HttpResponse
restResponse state result =
  jsonReply (j ("{\"result\":{\"state\":\"" <> state <> "\",\"result\":" <> result <> ",\"gatewayMetadata\":{\"keySource\":\"Unified\"}},\"success\":true,\"errors\":[],\"messages\":[]}"))

-- Cloudflare 托管的模型直接返回输出，没有运行记录。
clefResponse :: IO HttpResponse
clefResponse =
  jsonReply . j $
    "{\"result\":{\"model\":\"clef\",\"answers\":{\"is_urgent\":{\"type\":\"noul\",\"noul\":0.9912},\"department\":{\"type\":\"choice\",\"choice\":\"technical\",\"probabilities\":{\"billing\":0.1632,\"technical\":0.8368},\"confidence\":0.4538}},\"usage\":{\"input_tokens\":222,\"output_tokens\":0}},\"success\":true,\"errors\":[],\"messages\":[]}"

cloudflareOptions :: Fetch -> ClassifierOptions
cloudflareOptions fetch = classifierWith (requestWith fetch) {prApiKey = Just "cf-key"}

cloudflareTests :: TestTree
cloudflareTests =
  testGroup
    "cloudflare-workers-ai-system-one"
    [ testCase "经账户作用域的 /ai/run 端点运行 Jev" do
        (fetch, calls) <- constantFetch (restResponse "Completed" jevOutput)
        result <- classifyWith cloudflareWorkersAISystemOneApi cloudflareJev cloudflareContext (cloudflareOptions fetch)
        call <- singleCall calls
        callUrl call @?= "https://api.cloudflare.com/client/v4/accounts/account-id/ai/run"
        at ["model"] (callBody call) @?= Just "typesafe/jev"
        at ["input", "state"] (callBody call) @?= Just (A.Object (ccState cloudflareContext))
        at ["input", "questions", "is_urgent", "type"] (callBody call) @?= Just "noul"
        at ["input", "questions", "department", "type"] (callBody call) @?= Just "choice"
        headerOf "authorization" call @?= Just "Bearer cf-key"
        crStopReason result @?= ResultStop
        answerOf "is_urgent" result @?= Just (BoolAnswer 0.95)
        (choiceSummary =<< answerOf "department" result) @?= Just ("billing", 0.8)
        ((\u -> (usageInput u, usageOutput u, usageTotalTokens u)) <$> crUsage result) @?= Just (426, 73, 499)
    , testGroup
        "经 /ai/run 运行 Clef 并解析直接输出"
        [ testCase (T.unpack modelId) do
            (fetch, calls) <- constantFetch clefResponse
            result <- classifyWith cloudflareWorkersAISystemOneApi (cloudflareModel modelId price ImageInputImages) cloudflareContext (cloudflareOptions fetch)
            call <- singleCall calls
            callUrl call @?= "https://api.cloudflare.com/client/v4/accounts/account-id/ai/run"
            at ["model"] (callBody call) @?= Just (A.String modelId)
            at ["input", "questions", "is_urgent", "type"] (callBody call) @?= Just "noul"
            crStopReason result @?= ResultStop
            answerOf "is_urgent" result @?= Just (BoolAnswer 0.9912)
            (choiceSummary =<< answerOf "department" result) @?= Just ("technical", 0.4538)
            case crUsage result of
              Just usage -> do
                (usageInput usage, usageOutput usage, usageTotalTokens usage) @?= (222, 0, 222)
                closeTo 2 (222 * price / 1_000_000) (costInput (usageCost usage))
              Nothing -> assertFailure "没有用量"
        | (modelId, price) <- [("@cf/cloudflare/clef", 0.24), ("@cf/cloudflare/clef-flash", 0.038), ("@cf/cloudflare/clef-omni", 0.15)]
        ]
    , testCase "图片以 data 网址发给 Clef" do
        (fetch, calls) <- constantFetch clefResponse
        result <- classifyWith cloudflareWorkersAISystemOneApi (cloudflareModel "@cf/cloudflare/clef" 0.24 ImageInputImages) cloudflareContext {ccImages = [pngImage, ImageContent "d2VicA==" "image/webp"]} (cloudflareOptions fetch)
        crStopReason result @?= ResultStop
        call <- singleCall calls
        -- Clef 以 422 拒绝 assets，所以状态保持原样。
        at ["input", "state"] (callBody call) @?= Just (A.Object (ccState cloudflareContext))
        at ["input", "images"] (callBody call) @?= Just (j "[\"data:image/png;base64,cG5n\",\"data:image/webp;base64,d2VicA==\"]")
        hasKey "assets" (maybe A.Null id (at ["input"] (callBody call))) @?= False
        headerOf "typesafe-danger-zone-images" call @?= Nothing
    , testCase "图片形式先看 compat，再看模型 id" do
        (fetch, calls) <- constantFetch clefResponse
        -- 一个前缀判断认不出的 Clef 部署。
        _ <- classifyWith cloudflareWorkersAISystemOneApi cloudflareJev {clfId = "@cf/acme/clef-finetune", clfCompat = Just (SystemOneCompat (Just ImageInputImages) Nothing)} cloudflareContext {ccImages = [pngImage]} (cloudflareOptions fetch)
        call <- singleCall calls
        at ["input", "images"] (callBody call) @?= Just (j "[\"data:image/png;base64,cG5n\"]")
        hasKey "assets" (maybe A.Null id (at ["input"] (callBody call))) @?= False
    , testCase "没有 compat 时按模型 id 判断图片形式" do
        (fetch, calls) <- constantFetch clefResponse
        _ <- classifyWith cloudflareWorkersAISystemOneApi (cloudflareModel "@cf/cloudflare/clef" 0.24 ImageInputImages) {clfCompat = Nothing} cloudflareContext {ccImages = [pngImage]} (cloudflareOptions fetch)
        _ <- classifyWith cloudflareWorkersAISystemOneApi cloudflareJev {clfCompat = Nothing} cloudflareContext {ccImages = [pngImage]} (cloudflareOptions fetch)
        first <- nthCall 0 calls
        at ["input", "images"] (callBody first) @?= Just (j "[\"data:image/png;base64,cG5n\"]")
        second <- nthCall 1 calls
        hasKey "assets" (maybe A.Null id (at ["input"] (callBody second))) @?= True
    , testCase "在发送之前拒绝给 Clef 的四张以上图片" do
        (fetch, calls) <- constantFetch clefResponse
        result <- classifyWith cloudflareWorkersAISystemOneApi (cloudflareModel "@cf/cloudflare/clef-flash" 0.038 ImageInputImages) cloudflareContext {ccImages = replicate 5 pngImage} (cloudflareOptions fetch)
        readCalls calls >>= (@?= 0) . length
        crStopReason result @?= ResultError
        crErrorMessage result @?= Just "Cloudflare Workers AI accepts at most 4 images for @cf/cloudflare/clef-flash, got 5"
    , testGroup
        "图片以 System One 的 assets 发给"
        [ testCase (T.unpack modelId) do
            (fetch, calls) <- constantFetch (restResponse "Completed" jevOutput)
            result <- classifyWith cloudflareWorkersAISystemOneApi (cloudflareModel modelId 0.042 ImageInputAssets) cloudflareContext {ccImages = [pngImage]} (cloudflareOptions fetch)
            crStopReason result @?= ResultStop
            call <- singleCall calls
            at ["model"] (callBody call) @?= Just (A.String modelId)
            at ["input", "state"] (callBody call) @?= Just (A.toJSON [A.String "<image-1>", A.Object (ccState cloudflareContext)])
            at ["input", "assets"] (callBody call) @?= Just (j "{\"<image-1>\":{\"type\":\"image\",\"format\":\"png\",\"data_base64\":\"cG5n\"}}")
            -- Workers AI 不需要 TypeSafe 的开启头。
            headerOf "typesafe-danger-zone-images" call @?= Nothing
        | modelId <- ["typesafe/jev", "typesafe/jev-1.14.0"]
        ]
    , testCase "报告没有完成的运行" do
        (fetch, _) <- constantFetch (restResponse "Queued" "null")
        result <- classifyWith cloudflareWorkersAISystemOneApi cloudflareJev cloudflareContext (cloudflareOptions fetch)
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "run did not complete (state: Queued)"
    , testCase "报告 Cloudflare 信封里的错误" do
        (fetch, _) <- constantFetch (jsonReply (j "{\"success\":false,\"errors\":[{\"code\":5007,\"message\":\"No such model\"}],\"result\":null}"))
        result <- classifyWith cloudflareWorkersAISystemOneApi cloudflareJev cloudflareContext (cloudflareOptions fetch)
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "Cloudflare Workers AI error: No such model"
    ]

-- openai-decisions

lunaModel :: ClassifierModel
lunaModel =
  (classifierModelOf OpenAIDecisions "openai" "gpt-6-luna" "https://api.openai.com/v1" [TextModality, ImageModality] (costOf 0.1 0 0 0) {mcTiers = Just [ModelCostTier 272000 (costOf 0.2 0 0 0)]})
    { clfContextWindow = 922000
    }

decisionsContext :: ClassifierContext
decisionsContext =
  typesafeContext {ccQuestions = [("category", ChoiceQuestion "Classify the message" [("success", "Successful"), ("failure", "")])] ++ drop 1 (ccQuestions typesafeContext)}

-- API 参考与线上 gpt-6-luna 请求的响应形状。
decisionAnswers :: [A.Value]
decisionAnswers =
  [ j "{\"type\":\"choice\",\"name\":\"category\",\"choice\":\"success\",\"probabilities\":[{\"value\":\"success\",\"probability\":0.9},{\"value\":\"failure\",\"probability\":0.1}],\"confidence\":0.8}"
  , j "{\"type\":\"score\",\"name\":\"satisfaction\",\"score\":1.8,\"probabilities\":[{\"value\":0,\"label\":\"low\",\"probability\":0.05},{\"value\":1,\"label\":\"neutral\",\"probability\":0.1},{\"value\":2,\"label\":\"high\",\"probability\":0.85}],\"confidence\":0.7}"
  , j "{\"type\":\"predicate\",\"name\":\"approved\",\"probability\":0.95}"
  ]

decisionUsage :: A.Value
decisionUsage = j "{\"input_tokens\":164,\"input_tokens_details\":{\"cached_tokens\":0,\"cache_write_tokens\":0},\"output_tokens\":0,\"output_tokens_details\":{\"reasoning_tokens\":0},\"total_tokens\":164}"

decisionsReply :: [A.Value] -> [(A.Key, A.Value)] -> IO HttpResponse
decisionsReply answers extra = jsonReply (A.object (("answers", A.toJSON answers) : extra))

decisionImage :: ImageContent
decisionImage = ImageContent "aW1hZ2U=" "image/png"

openAIDecisionsTests :: TestTree
openAIDecisionsTests =
  testGroup
    "openai-decisions"
    [ testCase "问题映射到 Decisions 的类型，答案按名字对应" do
        -- 答案不按问题顺序：按名字对应。
        (fetch, calls) <- constantFetch (decisionsReply (reverse decisionAnswers) [("model", "gpt-6-luna"), ("usage", decisionUsage)])
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch) {prApiKey = Just "secret"}) {classifierTemperature = Just 1.5}
        call <- singleCall calls
        callUrl call @?= "https://api.openai.com/v1/decisions"
        headerOf "authorization" call @?= Just "Bearer secret"
        callBody call
          @?= A.object
            [ ("model", "gpt-6-luna")
            , ("input", A.String "{\"text\":\"The deployment succeeded, thank you.\"}")
            , ( "questions"
              , j
                  "[{\"type\":\"choice\",\"name\":\"category\",\"instructions\":\"Classify the message\",\"choices\":[{\"value\":\"success\",\"description\":\"Successful\"},{\"value\":\"failure\"}]},{\"type\":\"score\",\"name\":\"satisfaction\",\"instructions\":\"Score satisfaction\",\"levels\":[{\"label\":\"low\"},{\"label\":\"neutral\"},{\"label\":\"high\"}]},{\"type\":\"predicate\",\"name\":\"approved\",\"instructions\":\"Does the user approve?\\n\\nTrue means: Approval\\nFalse means: No approval\"}]"
              )
            ]
        crStopReason result @?= ResultStop
        crAnswers result
          @?= [ ("category", ChoiceAnswer "success" [("success", 0.9), ("failure", 0.1)] 0.8)
              , ("satisfaction", ScoreAnswer 1.8 0.7)
              , ("approved", BoolAnswer 0.95)
              ]
        case crUsage result of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageCacheRead usage, usageTotalTokens usage) @?= (164, 0, 0, 164)
            closeTo 12 0.0000164 (costTotal (usageCost usage))
          Nothing -> assertFailure "没有用量"
    , testCase "长上下文请求按长上下文的输入价格计价" do
        (fetch, _) <- constantFetch (decisionsReply decisionAnswers [("usage", j "{\"input_tokens\":300000,\"output_tokens\":0}")])
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch))
        maybe (assertFailure "没有用量") (closeTo 12 0.06 . costTotal . usageCost) (crUsage result)
    , testCase "缓存读与缓存写的输入词元单独报告并按目录价格计价" do
        (fetch, _) <- constantFetch (decisionsReply decisionAnswers [("usage", j "{\"input_tokens\":2000,\"input_tokens_details\":{\"cached_tokens\":1600,\"cache_write_tokens\":100},\"output_tokens\":0,\"total_tokens\":2000}")])
        -- 目录里的 gpt-6-luna：缓存读写与输入同价。
        let luna = lunaModel {clfCost = (costOf 0.1 0 0.1 0.1) {mcTiers = Just [ModelCostTier 272000 (costOf 0.2 0 0.2 0.2)]}}
        result <- classifyWith openAIDecisionsApi luna decisionsContext (classifierWith (requestWith fetch))
        case crUsage result of
          Just usage -> do
            (usageInput usage, usageOutput usage, usageCacheRead usage, usageCacheWrite usage, usageTotalTokens usage) @?= (300, 0, 1600, 100, 2000)
            closeTo 12 0.0002 (costTotal (usageCost usage))
          Nothing -> assertFailure "没有用量"
    , testCase "图片放在状态之后，同在一条用户消息里" do
        (fetch, calls) <- constantFetch (decisionsReply decisionAnswers [])
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext {ccImages = [decisionImage, decisionImage {icMimeType = "image/jpeg"}]} (classifierWith (requestWith fetch))
        crStopReason result @?= ResultStop
        call <- singleCall calls
        at ["input"] (callBody call)
          @?= Just
            ( A.toJSON
                [ A.object
                    [ ("role", "user")
                    , ( "content"
                      , A.toJSON
                          [ A.object [("type", "input_text"), ("text", A.String "{\"text\":\"The deployment succeeded, thank you.\"}")]
                          , j "{\"type\":\"input_image\",\"image_url\":\"data:image/png;base64,aW1hZ2U=\"}"
                          , j "{\"type\":\"input_image\",\"image_url\":\"data:image/jpeg;base64,aW1hZ2U=\"}"
                          ]
                      )
                    ]
                ]
            )
    , testCase "在发送之前拒绝 128 张以上的图片" do
        (fetch, calls) <- constantFetch (decisionsReply decisionAnswers [])
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext {ccImages = replicate 129 decisionImage} (classifierWith (requestWith fetch))
        readCalls calls >>= (@?= 0) . length
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "at most 128 images, got 129"
    , testCase "问题被拒绝回答时结果失败，并保留已计费的用量" do
        (fetch, _) <- constantFetch (decisionsReply (take 2 decisionAnswers ++ [j "{\"type\":\"refusal\",\"name\":\"approved\"}"]) [("usage", decisionUsage)])
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch))
        crStopReason result @?= ResultError
        crAnswers result @?= []
        crErrorMessage result @?= Just "OpenAI Decisions refused to answer approved"
        (usageInput <$> crUsage result) @?= Just 164
    , testCase "缺少或类型不符的答案变成分类错误" do
        (missingFetch, _) <- constantFetch (decisionsReply (take 2 decisionAnswers) [])
        missing <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith missingFetch))
        (mistypedFetch, _) <- constantFetch (decisionsReply (take 2 decisionAnswers ++ [j "{\"type\":\"score\",\"name\":\"approved\"}"]) [])
        mistyped <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith mistypedFetch))
        crStopReason missing @?= ResultError
        assertContains (crErrorMessage missing) "did not return an answer for approved"
        crStopReason mistyped @?= ResultError
        assertContains (crErrorMessage mistyped) "did not return a predicate answer for approved"
    , testCase "对原型敏感的问题 id 原样保留在答案里" do
        (fetch, _) <- constantFetch (decisionsReply [j "{\"type\":\"predicate\",\"name\":\"__proto__\",\"probability\":0.75}"] [])
        let context = ClassifierContext {ccState = KeyMap.empty, ccImages = [], ccQuestions = [("__proto__", BoolQuestion "Is this true?" ("Yes", "No"))]}
        result <- classifyWith openAIDecisionsApi lunaModel context (classifierWith (requestWith fetch))
        crStopReason result @?= ResultStop
        crAnswers result @?= [("__proto__", BoolAnswer 0.75)]
    , testCase "网关超时不重试，给出说明而不是 HTML 页面" do
        (fetch, calls) <- constantFetch (reply 504 [("retry-after-ms", "0")] "<!DOCTYPE html><html>Gateway time-out</html>")
        -- 默认重试：同样的输入还会超时。
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch))
        readCalls calls >>= (@?= 1) . length
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "OpenAI Decisions error (504): the request timed out at the gateway"
        (not (maybe False ("<html>" `T.isInfixOf`) (crErrorMessage result))) @? "消息里不该有 HTML"
    , testCase "其他服务器错误照常重试" do
        attempts <- newIORef (0 :: Int)
        (fetch, _) <- recordingFetch $ \_ -> do
          attempt <- atomicModifyIORef' attempts (\n -> (n + 1, n + 1))
          if attempt == 1 then reply 503 [("retry-after-ms", "0")] "busy" else decisionsReply decisionAnswers []
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch))
        readIORef attempts >>= (@?= 2)
        crStopReason result @?= ResultStop
    , testCase "其他 HTTP 失败带上 API 的错误体" do
        (fetch, _) <- constantFetch (jsonReplyWith 400 (j "{\"error\":{\"message\":\"Decision input exceeds the token limit.\",\"type\":\"invalid_request_error\"}}"))
        result <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch) {prMaxRetries = Just 0})
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "OpenAI Decisions error (400)"
        assertContains (crErrorMessage result) "Decision input exceeds the token limit."
    , testCase "拒绝其他分类 API 的模型与缺少的 API 密钥" do
        (fetch, calls) <- constantFetch (decisionsReply decisionAnswers [])
        otherApi <- classifyWith openAIDecisionsApi lunaModel {clfApi = TypesafeSystemOne} decisionsContext (classifierWith (requestWith fetch))
        noKey <- classifyWith openAIDecisionsApi lunaModel decisionsContext (classifierWith (requestWith fetch) {prApiKey = Nothing})
        readCalls calls >>= (@?= 0) . length
        assertContains (crErrorMessage otherApi) "Unsupported classifier API: typesafe-system-one"
        assertContains (crErrorMessage noKey) "No API key for provider: openai"
    ]

-- llama-cpp-classify

-- 每个测试一个新的服务器网址：标签词元按服务器与模型缓存。
llamaModel :: Text -> ClassifierModel
llamaModel host = (classifierModelOf LlamaCppClassify "llama.cpp" "qwen" ("http://" <> host <> ".test:9931/v1") [TextModality] zeroCost) {clfContextWindow = 32768}

-- 假的 llama-server。
data FakeServer = FakeServer
  { serverNext :: Text -> Int -> [(Text, Double)]
  -- ^ 按提示与读数深度给出下一个词元的对数概率（按词元文字，按名次排列）。
  , serverTemplate :: Maybe ([(Text, Text)] -> Text)
  , serverTokenize :: Text -> [Int]
  }

-- 词元 id：每个字符一个，就是字符的码位。
charTokens :: Text -> [Int]
charTokens = map ord . T.unpack

defaultServer :: FakeServer
defaultServer = FakeServer {serverNext = \_ _ -> [("A", -0.1), ("B", -2.5)], serverTemplate = Nothing, serverTokenize = charTokens}

serverFetch :: FakeServer -> IO (Fetch, IORef [Call])
serverFetch server = recordingFetch $ \call -> do
  let url = callUrl call
      text field = case at [field] (callBody call) of
        Just (A.String value) -> value
        _ -> ""
  if
    | "/tokenize" `T.isSuffixOf` url -> jsonReply (A.object [("tokens", A.toJSON (serverTokenize server (text "content")))])
    | "/apply-template" `T.isSuffixOf` url -> do
        let messages = case at ["messages"] (callBody call) of
              Just (A.Array items) ->
                [ (role, content)
                | item <- foldr (:) [] items
                , Just (A.String role) <- [at ["role"] item]
                , Just (A.String content) <- [at ["content"] item]
                ]
              _ -> []
            prompt = case serverTemplate server of
              Just template -> template messages
              Nothing -> T.concat ["<|" <> role <> "|>\n" <> content <> "\n" | (role, content) <- messages] <> "<|assistant|>\n"
        jsonReply (A.object [("prompt", A.String prompt)])
    | "/completion" `T.isSuffixOf` url -> do
        let depth = case at ["n_probs"] (callBody call) of
              Just (A.Number n) -> round n
              _ -> 0
            top =
              [ A.object [("id", A.toJSON (maybe 0 (ord . fst) (T.uncons token))), ("token", A.String token), ("bytes", A.toJSON ([] :: [Int])), ("logprob", A.toJSON logprob)]
              | (token, logprob) <- serverNext server (text "prompt") depth
              ]
        jsonReply (A.object [("content", "A"), ("completion_probabilities", A.toJSON [A.object [("id", A.Number 65), ("token", "A"), ("top_logprobs", A.toJSON top)]])])
    | otherwise -> reply 404 [] "not found"

-- 是非题（Yes/No）与字母标签的对数概率；假分词器把标签映射到它的第一个字符。
answerByPrompt :: Text -> Int -> [(Text, Double)]
answerByPrompt prompt _
  | "Answer Yes or No." `T.isInfixOf` prompt = [("Y", -0.05), ("N", -3)]
  | "Answer with one level number." `T.isInfixOf` prompt = [("2", -0.2), ("1", -1.8), ("0", -4)]
  | otherwise = [("B", -0.3), ("A", -1.5), ("C", -3)]

-- 把多字符的标签映射成单个词元，就像真实的词表。
wordTokens :: Text -> [Int]
wordTokens content =
  concat
    [ case part of
        "Yes" -> [89]
        "No" -> [78]
        _ -> charTokens part
    | part <- splitKeepingNewlines content
    , not (T.null part)
    ]
  where
    splitKeepingNewlines = foldr (\piece acc -> if null acc then [piece] else piece : "\n" : acc) [] . T.splitOn "\n"

llamaContext :: ClassifierContext
llamaContext =
  ClassifierContext
    { ccState = obj "{\"message\":\"Help! My payouts have been failing for 3 days.\"}"
    , ccImages = []
    , ccQuestions =
        [ ("team", ChoiceQuestion "Which team should handle this?" [("billing", "Payments and refunds"), ("technical", "Bugs and outages"), ("sales", "")])
        , ("urgent", BoolQuestion "Does this convey urgency?" ("The user needs help soon", "No time pressure"))
        , ("severity", ScoreQuestion "How severe is this?" ["low", "medium", "high"])
        ]
    }

-- 只有一个两选项选择题的上下文。
pickContext :: ClassifierContext
pickContext = ClassifierContext {ccState = KeyMap.empty, ccImages = [], ccQuestions = [("pick", ChoiceQuestion "Pick one" [("a", ""), ("b", "")])]}

llamaOptions :: Fetch -> ClassifierOptions
llamaOptions fetch = classifierWith defaultRequestOptions {prFetch = Just fetch}

completionDepths :: [Call] -> [A.Value]
completionDepths calls = [depth | call <- calls, "/completion" `T.isSuffixOf` callUrl call, Just depth <- [at ["n_probs"] (callBody call)]]

-- 按位置取三个概率。
threeOf :: [Double] -> IO (Double, Double, Double)
threeOf = \case
  [a, b, c] -> pure (a, b, c)
  other -> assertFailure ("期望三个概率，实际 " <> show other)

llamaCppTests :: TestTree
llamaCppTests =
  testGroup
    "llama-cpp-classify"
    [ testCase "从标签的对数概率回答选择题、是非题与评分题" do
        (fetch, calls) <- serverFetch defaultServer {serverNext = answerByPrompt, serverTokenize = wordTokens}
        let model = llamaModel "llama-1"
        result <- classifyWith llamaCppClassifyApi model llamaContext (llamaOptions fetch) {classifierBase = (classifierBase (llamaOptions fetch)) {prApiKey = Just "local"}}
        crErrorMessage result @?= Nothing
        crStopReason result @?= ResultStop
        let choice = labelProbabilities [-1.5, -0.3, -3] 1
        (c0, c1, c2) <- threeOf choice
        lookup "team" (crAnswers result) @?= Just (ChoiceAnswer "technical" [("billing", c0), ("technical", c1), ("sales", c2)] (peakConfidence choice))
        lookup "urgent" (crAnswers result) @?= Just (BoolAnswer (sum (take 1 (labelProbabilities [-0.05, -3] 1))))
        let levels = labelProbabilities [-4, -1.8, -0.2] 1
        (_, l1, l2) <- threeOf levels
        lookup "severity" (crAnswers result) @?= Just (ScoreAnswer (l1 + 2 * l2) (peakConfidence levels))
        requests <- readCalls calls
        forM_ requests $ \call -> do
          ("http://llama-1.test:9931/" `T.isPrefixOf` callUrl call) @? ("网址不在服务器根下：" <> T.unpack (callUrl call))
          at ["model"] (callBody call) @?= Just "qwen"
          headerOf "authorization" call @?= Just "Bearer local"
        case [call | call <- requests, "/completion" `T.isSuffixOf` callUrl call] of
          completion : _ -> do
            at ["n_predict"] (callBody completion) @?= Just (A.Number 1)
            at ["n_probs"] (callBody completion) @?= Just (A.Number 256)
            at ["post_sampling_probs"] (callBody completion) @?= Just (A.Bool False)
            at ["cache_prompt"] (callBody completion) @?= Just (A.Bool True)
          [] -> assertFailure "没有 /completion 请求"
        case [call | call <- requests, "/apply-template" `T.isSuffixOf` callUrl call] of
          template : _ -> at ["chat_template_kwargs"] (callBody template) @?= Just (j "{\"enable_thinking\":false}")
          [] -> assertFailure "没有 /apply-template 请求"
    , testCase "状态在全部问题前后各出现一次，最后是这个问题的标签" do
        let state = "State:\n{\n \"message\": \"Help! My payouts have been failing for 3 days.\"\n}"
        case renderQuestion llamaContext "team" of
          Left message -> assertFailure (T.unpack message)
          Right rendered -> do
            lqLabels rendered @?= ["A", "B", "C"]
            lqKeys rendered @?= ["billing", "technical", "sales"]
            lqContent rendered
              @?= T.intercalate
                "\n"
                [ state
                , ""
                , "Task: answer each of the following questions about the state."
                , ""
                , "Question: Which team should handle this?"
                , ""
                , "Options:"
                , "- billing: Payments and refunds"
                , "- technical: Bugs and outages"
                , "- sales"
                , ""
                , "Question: Does this convey urgency?"
                , ""
                , "Yes means: The user needs help soon"
                , "No means: No time pressure"
                , ""
                , "Question: How severe is this?"
                , ""
                , "Levels:"
                , "0. low"
                , "1. medium"
                , "2. high"
                , ""
                , state
                , ""
                , "Question: Which team should handle this?"
                , ""
                , "Options:"
                , "A. billing: Payments and refunds"
                , "B. technical: Bugs and outages"
                , "C. sales"
                , ""
                , "Answer with one letter."
                ]
    , testCase "一个请求的各问题共享最后一个问题之前的全部内容" do
        let content questionId = either (const "") lqContent (renderQuestion llamaContext questionId)
            prefix questionId = fst (T.breakOnEnd "Question:" (content questionId))
        prefix "urgent" @?= prefix "team"
        prefix "severity" @?= prefix "team"
        ("No means: No time pressure\n\nAnswer Yes or No." `T.isSuffixOf` content "urgent") @? "是非题的结尾不对"
        ("2. high\n\nAnswer with one level number." `T.isSuffixOf` content "severity") @? "评分题的结尾不对"
    , testCase "标签对数概率除以温度" do
        (fetch, _) <- serverFetch defaultServer {serverNext = \_ _ -> [("A", -0.1), ("B", -2.5)]}
        result <- classifyWith llamaCppClassifyApi (llamaModel "llama-2") pickContext (llamaOptions fetch) {classifierTemperature = Just 2}
        let expected = labelProbabilities [-0.1 / 2, -2.5 / 2] 1
        (choiceProbabilitiesOf =<< lookup "pick" (crAnswers result)) @?= Just (zip ["a", "b"] expected)
        labelProbabilities [-0.1, -2.5] 2 @?= expected
    , testCase "在发送请求之前拒绝非正的温度" do
        (fetch, calls) <- serverFetch defaultServer
        result <- classifyWith llamaCppClassifyApi (llamaModel "llama-3") llamaContext (llamaOptions fetch) {classifierTemperature = Just 0}
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "Temperature must be a positive number, got 0"
        readCalls calls >>= (@?= 0) . length
    , testCase "标签缺席时用更深的读数重试，仍然没有时报错而不编造零" do
        (deep, deepCalls) <- serverFetch defaultServer {serverNext = \_ depth -> if depth < 4096 then [("A", -0.1)] else [("A", -0.1), ("B", -9)]}
        recovered <- classifyWith llamaCppClassifyApi (llamaModel "llama-4") pickContext (llamaOptions deep)
        crStopReason recovered @?= ResultStop
        completionDepths <$> readCalls deepCalls >>= (@?= [A.Number 256, A.Number 4096])
        (never, neverCalls) <- serverFetch defaultServer {serverNext = \_ _ -> [("A", -0.1)]}
        failed <- classifyWith llamaCppClassifyApi (llamaModel "llama-5") pickContext (llamaOptions never)
        crStopReason failed @?= ResultError
        crAnswers failed @?= []
        assertContains (crErrorMessage failed) "did not rank labels B for pick within the top 32768 tokens"
        completionDepths <$> readCalls neverCalls >>= (@?= [A.Number 256, A.Number 4096, A.Number 32768])
    , testCase "关上模板留着的推理块" do
        (fetch, calls) <- serverFetch defaultServer {serverTemplate = Just (const "<|assistant|>\n<think>")}
        _ <- classifyWith llamaCppClassifyApi (llamaModel "llama-6") pickContext (llamaOptions fetch)
        requests <- readCalls calls
        case [call | call <- requests, "/completion" `T.isSuffixOf` callUrl call] of
          completion : _ -> at ["prompt"] (callBody completion) @?= Just "<|assistant|>\n<think></think>"
          [] -> assertFailure "没有 /completion 请求"
    , testCase "在回复位置读标签，拒绝不是单个词元的标签" do
        -- 把换行与后面的字母合并的分词器退回到单独切分标签。
        (merging, _) <- serverFetch defaultServer {serverTokenize = \content -> if "\n" `T.isPrefixOf` content && T.length content > 1 then [1000] else charTokens content}
        merged <- classifyWith llamaCppClassifyApi (llamaModel "llama-7") pickContext (llamaOptions merging)
        crStopReason merged @?= ResultStop
        -- 默认的假分词器把 "Yes" 拆成三个词元。
        (split, _) <- serverFetch defaultServer
        result <- classifyWith llamaCppClassifyApi (llamaModel "llama-8") pickContext {ccQuestions = [("ok", BoolQuestion "OK?" ("", ""))]} (llamaOptions split)
        crStopReason result @?= ResultError
        assertContains (crErrorMessage result) "Label \"Yes\" is not a single token for qwen"
    , testCase "标签词元按服务器与模型缓存" do
        (fetch, calls) <- serverFetch defaultServer
        let model = llamaModel "llama-9"
            tokenizations = length . filter (("/tokenize" `T.isSuffixOf`) . callUrl)
        _ <- classifyWith llamaCppClassifyApi model pickContext (llamaOptions fetch)
        first <- tokenizations <$> readCalls calls
        _ <- classifyWith llamaCppClassifyApi model pickContext (llamaOptions fetch)
        (first > 0) @? "第一次分类没有切分标签"
        (tokenizations <$> readCalls calls) >>= (@?= first)
    , testCase "在发送请求之前校验选项数" do
        (fetch, calls) <- serverFetch defaultServer
        tooMany <- classifyWith llamaCppClassifyApi (llamaModel "llama-10") pickContext {ccQuestions = [("pick", ChoiceQuestion "Pick" [("option" <> T.pack (show index), "") | index <- [0 :: Int .. 62]])]} (llamaOptions fetch)
        tooFew <- classifyWith llamaCppClassifyApi (llamaModel "llama-11") pickContext {ccQuestions = [("rate", ScoreQuestion "Rate" ["only"])]} (llamaOptions fetch)
        assertContains (crErrorMessage tooMany) "A choice question needs 2 to 62 options, got 63"
        assertContains (crErrorMessage tooFew) "A score question needs 2 to 10 levels, got 1"
        readCalls calls >>= (@?= 0) . length
    , testCase "补全请求的请求体与响应经过请求钩子" do
        (fetch, calls) <- serverFetch defaultServer
        payloads <- newIORef []
        statuses <- newIORef []
        let onPayload payload _ = do
              modifyIORef' payloads (++ [payload])
              pure $ case payload of
                A.Object object -> Just (A.Object (KeyMap.insert "id_slot" (A.Number 1) object))
                _ -> Nothing
            onResponse response _ = modifyIORef' statuses (++ [responseStatus response])
            options = classifierWith defaultRequestOptions {prFetch = Just fetch, prOnPayload = Just onPayload, prOnResponse = Just onResponse}
        _ <- classifyWith llamaCppClassifyApi (llamaModel "llama-12") pickContext options
        readIORef payloads >>= \case
          [payload] -> at ["n_predict"] payload @?= Just (A.Number 1)
          other -> assertFailure ("onPayload 调用了 " <> show (length other) <> " 次")
        readIORef statuses >>= (@?= [200])
        requests <- readCalls calls
        [at ["id_slot"] (callBody call) | call <- requests, "/completion" `T.isSuffixOf` callUrl call] @?= [Just (A.Number 1)]
    , testCase "每次失败的补全尝试都报告给 onResponse" do
        (server, _) <- serverFetch defaultServer
        statuses <- newIORef []
        (fetch, _) <- recordingFetch $ \call ->
          if "/completion" `T.isSuffixOf` callUrl call
            then reply 503 [("retry-after-ms", "0")] "busy"
            else
              runFetch
                server
                HttpRequest {requestMethod = "POST", requestUrl = callUrl call, requestHeaders = callHeaders call, requestBody = BL.toStrict (A.encode (callBody call)), requestSignal = callSignal call}
        let options = classifierWith defaultRequestOptions {prFetch = Just fetch, prMaxRetries = Just 1, prOnResponse = Just (\response _ -> modifyIORef' statuses (++ [responseStatus response]))}
        result <- classifyWith llamaCppClassifyApi (llamaModel "llama-13") llamaContext options
        crStopReason result @?= ResultError
        -- 分词与模板请求不被观察，与它们的请求体相同。
        readIORef statuses >>= (@?= [503, 503])
    , testCase "报告服务器错误与取消" do
        (failingFetch, _) <- constantFetch (reply 400 [] "{\"error\":{\"message\":\"context overflow\"}}")
        failing <- classifyWith llamaCppClassifyApi (llamaModel "llama-14") llamaContext (llamaOptions failingFetch) {classifierBase = defaultRequestOptions {prFetch = Just failingFetch, prMaxRetries = Just 0}}
        crStopReason failing @?= ResultError
        assertContains (crErrorMessage failing) "llama.cpp error (400)"
        assertContains (crErrorMessage failing) "context overflow"
        signal <- abortedSignal
        (abortingFetch, _) <- recordingFetch (\call -> throwIfAborted (callSignal call) >> jsonReply (A.object []))
        aborted <- classifyWith llamaCppClassifyApi (llamaModel "llama-15") llamaContext (classifierWith defaultRequestOptions {prFetch = Just abortingFetch, prSignal = Just signal})
        crStopReason aborted @?= ResultAborted
    , testCase "拒绝其他分类 API 的模型" do
        (fetch, calls) <- serverFetch defaultServer
        result <- classifyWith llamaCppClassifyApi (llamaModel "llama-16") {clfApi = TypesafeSystemOne} llamaContext (llamaOptions fetch)
        assertContains (crErrorMessage result) "Unsupported classifier API: typesafe-system-one"
        readCalls calls >>= (@?= 0) . length
    , testCase "从 OpenAI 兼容的 baseUrl 推出服务器根" do
        llamaServerRoot "http://127.0.0.1:9931/v1/" @?= "http://127.0.0.1:9931"
        llamaServerRoot "https://example.com/prefix/v1" @?= "https://example.com/prefix"
        llamaServerRoot "http://127.0.0.1:9931" @?= "http://127.0.0.1:9931"
    , testCase "计算 TypeSafe 的置信度与期望分数" do
        closeTo 2 0.835 (peakConfidence [0.89, 0.06, 0.05])
        peakConfidence [0.5, 0.5] @?= 0
        peakConfidence [1, 0, 0] @?= 1
        answerFromProbabilities (ScoreQuestion "" ["a", "b", "c"]) ["0", "1", "2"] [0.2, 0.3, 0.5] @?= ScoreAnswer 1.3 (peakConfidence [0.2, 0.3, 0.5])
    ]

-- classifier-models

classifierContext :: ClassifierContext
classifierContext =
  ClassifierContext
    { ccState = obj "{\"text\":\"yes\"}"
    , ccImages = []
    , ccQuestions = [("approved", BoolQuestion "Does this express approval?" ("Approval", "No approval"))]
    }

testClassifier :: Text -> ClassifierModel
testClassifier modelId = (classifierModelOf (CustomClassifierApi "test-classifier") "test" modelId "https://example.test/v1" [TextModality] zeroCost) {clfContextWindow = 1000}

-- 一个总是回答 0.9 的分类实现，并数调用次数。
countingClassifier :: IO (ClassifierApi', IORef Int)
countingClassifier = do
  count <- newIORef 0
  let implementation = ClassifierApi' $ \model _ _ -> do
        modifyIORef' count (+ 1)
        pure
          ClassifierResult
            { crApi = clfApi model
            , crProvider = clfProvider model
            , crModel = clfId model
            , crAnswers = [("approved", BoolAnswer 0.9)]
            , crUsage = Nothing
            , crResponseId = Nothing
            , crStopReason = ResultStop
            , crErrorMessage = Nothing
            , crTimestamp = 0
            }
  pure (implementation, count)

-- 一个不会被调用的聊天实现。
idleChat :: ChatApi 'CustomApi
idleChat =
  ChatApi
    { chatStream = \model _ _ -> streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> pure ())
    , chatStreamSimple = \model _ _ -> streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) (\_ -> pure ())
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }

testAuth :: ProviderAuth
testAuth = ApiKeyOnly (envApiKeyAuth "Test" ["BAIZE_TEST_UNSET_KEY"])

-- 带显式密钥的请求。
keyedRequest :: ModelsRequest ClassifierOptions
keyedRequest = plainRequest (classifierWith defaultRequestOptions {prApiKey = Just "k"})

classifierModelsTests :: TestTree
classifierModelsTests =
  testGroup
    "classifier-models"
    [ testCase "同一提供商、同一 id 的聊天模型与分类模型各自独立" do
        (implementation, _) <- countingClassifier
        let chat = CustomModel "test-chat" (testFields "test" "shared")
            classifier = testClassifier "shared"
        provider <-
          createProvider
            (createProviderOptions "test" testAuth (ChatByApi [] (Map.singleton "test-chat" idleChat)))
              { cpModels = [AnyChat (SomeModel chat), AnyClassifier classifier]
              , cpClassifiers = Map.singleton "test-classifier" implementation
              }
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        listed <- getModel models "test" "shared"
        (modelInfoApi <$> listed) @?= Just "test-chat"
        found <- getModelOfType ClassifierKind models "test" "shared"
        found @?= Just classifier
        getModelsOfType ClassifierKind models Nothing >>= (@?= [classifier])
        getAllModels models Nothing >>= (@?= 2) . length
        result <- classify models classifier classifierContext keyedRequest
        lookup "approved" (crAnswers result) @?= Just (BoolAnswer 0.9)
    , testCase "不接受图片的分类模型在调用提供商之前拒绝图片" do
        (implementation, count) <- countingClassifier
        let classifier = testClassifier "text-only"
        provider <-
          createProvider
            (createProviderOptions "test" testAuth NoChat)
              { cpModels = [AnyClassifier classifier]
              , cpClassifiers = Map.singleton "test-classifier" implementation
              }
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        result <- classify models classifier classifierContext {ccImages = [ImageContent "aW1hZ2U=" "image/png"]} keyedRequest
        withoutImages <- classify models classifier classifierContext keyedRequest
        crStopReason result @?= ResultError
        crErrorMessage result @?= Just "Model test/text-only does not accept image input"
        crStopReason withoutImages @?= ResultStop
        readIORef count >>= (@?= 1)
    ]
