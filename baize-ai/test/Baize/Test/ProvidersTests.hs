{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-- 内置提供商与模型目录的测试，对应上游 test/providers、env-api-keys、models-runtime、model-types、
-- model-catalog-types、images-models、classifier-models、各 *-models 测试、radius-provider、
-- opencode-provider-headers 与 cache-retention 中与目录和工厂相关的用例。
--
-- 目录的字段经编解码器编成上游的 JSON 形状再比较，所以期望值与上游测试逐字对应。
module Baize.Test.ProvidersTests (tests) where

import Baize.AI
import Baize.Providers.AmazonBedrock (amazonBedrockProvider, bedrockAuth)
import Baize.Providers.Anthropic (anthropicProvider)
import Baize.Providers.Azure (azureStreams, normalizeAzureBaseUrl, parseDeploymentNameMap, resolveDeploymentName)
import Baize.Providers.CloudflareAIGateway (cloudflareAIGatewayProvider)
import Baize.Providers.CloudflareStream (cloudflareClassifier, cloudflareStreams, resolveCloudflareBaseUrl)
import Baize.Providers.CloudflareWorkersAI (cloudflareWorkersAIProvider)
import Baize.Providers.GithubCopilot (copilotV1)
import Baize.Providers.GoogleVertex (googleVertexProvider, vertexAuth)
import Baize.Providers.OpenCodeHeaders (withOpenCodeSessionHeader)
import Baize.Providers.OpenRouter (personalizeOpenRouterCatalog)
import Baize.Providers.OpenRouterApi (OpenRouterPricing (..), OpenRouterPricingOverride (..), openRouterCost, openRouterImageCost)
import Baize.Providers.QwenTokenPlan (qwenTokenPlanProvider)
import Baize.Providers.QwenTokenPlanCn (qwenTokenPlanCnProvider)
import Baize.Providers.QwenTokenPlanIndividual (qwenTokenPlanIndividualProvider)
import Baize.Providers.QwenTokenPlanIndividualCn (qwenTokenPlanIndividualCnProvider)
import Baize.Providers.RadiusConfig (getRadiusAllModelsFromConfig, getRadiusModelsFromConfig, normalizeRadiusGatewayUrl, sanitizeRadiusGatewayConfig)
import Baize.Test.Support (RecordedRequest (..), fakeFetch)
import Control.Exception (try)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.IORef
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "内置提供商与模型目录"
    [ catalogTests
    , catalogDataTests
    , envApiKeysTests
    , builtinProviderTests
    , providerAuthTests
    , availabilityTests
    , wrapperTests
    , radiusTests
    , openRouterTests
    , collectionTests
    , cacheWarmingTests
    ]

-- 辅助

-- JSON 字面量；写错时得到 Null，比较会失败。
json :: BL.ByteString -> A.Value
json = fromMaybe A.Null . A.decode

-- 上游 toMatchObject 的语义：期望的对象是实际对象的子集，数组逐项比较且长度相等。
matchesJson :: A.Value -> A.Value -> Bool
matchesJson (A.Object expected) (A.Object actual) =
  all (\(key, value) -> maybe False (matchesJson value) (KeyMap.lookup key actual)) (KeyMap.toList expected)
matchesJson (A.Array expected) (A.Array actual) =
  length expected == length actual && and (zipWith matchesJson (toList expected) (toList actual))
matchesJson expected actual = expected == actual

assertMatches :: String -> A.Value -> A.Value -> Assertion
assertMatches label expected actual =
  unless (matchesJson expected actual) $
    assertFailure (label <> "\n期望包含：" <> show (A.encode expected) <> "\n实际：" <> show (A.encode actual))

-- 按路径取 JSON 字段。
jsonPath :: [Text] -> A.Value -> Maybe A.Value
jsonPath [] value = Just value
jsonPath (key : rest) (A.Object object) = KeyMap.lookup (Key.fromText key) object >>= jsonPath rest
jsonPath _ _ = Nothing

-- 一个内置聊天模型；没有时测试失败。
builtinChat :: Text -> Text -> IO SomeModel
builtinChat provider modelId =
  maybe (assertFailure ("目录里没有 " <> T.unpack provider <> "/" <> T.unpack modelId)) pure (getBuiltinModel provider modelId)

-- 一个内置聊天模型的 JSON 形状。
chatJson :: Text -> Text -> IO A.Value
chatJson provider modelId = A.toJSON . AnyChat <$> builtinChat provider modelId

supportedLevels :: SomeModel -> [Text]
supportedLevels (SomeModel model) =
  map modelThinkingLevelText (getSupportedThinkingLevels (mfReasoning (modelFields model)) (mfThinkingLevelMap (modelFields model)))

modelIds :: IsModel m => [m] -> [Text]
modelIds = map modelInfoId

-- 认证环境：给定的环境变量与存在的文件。
fakeAuthContext :: [(Text, Text)] -> [FilePath] -> AuthContext
fakeAuthContext env files =
  AuthContext
    { ctxEnv = \name -> pure (lookup name env)
    , ctxFileExists = \path -> pure (path `elem` files)
    }

-- 只登记了给定提供商的集合。
modelsWith :: AuthContext -> [IO Provider] -> IO Models
modelsWith context providers = do
  models <- createModels defaultCreateModelsOptions {cmAuthContext = Just context}
  mapM_ (\make -> make >>= setProvider models) providers
  pure models

-- 存好凭据的内存凭据存储。
storeWith :: [(Text, Credential)] -> IO CredentialStore
storeWith entries = do
  store <- newInMemoryCredentialStore
  forM_ entries $ \(providerId', credential) -> csModify store providerId' (\_ -> pure (Just credential)) neverAborts
  pure store

oauthCredential :: [(Text, A.Value)] -> Credential
oauthCredential extra =
  OAuthCredentialOf
    OAuthCredential
      { oaRefresh = "refresh"
      , oaAccess = "access"
      , oaExpires = 9_999_999_999_999
      , oaExtra = KeyMap.fromList [(Key.fromText key, value) | (key, value) <- extra]
      }

apiKeyCredential :: Text -> Credential
apiKeyCredential key = ApiKeyCredentialOf (ApiKeyCredential (Just key) Nothing)

authInput :: AuthContext -> Maybe ApiKeyCredential -> AuthInput
authInput context credential = AuthInput context credential neverAborts

-- 按顺序回答提示、记下通知的登录交互。
scriptedInteraction :: [Text] -> IO (ProviderAuthInteraction, IORef [AuthPrompt], IORef [AuthEvent])
scriptedInteraction answers = do
  remaining <- newIORef answers
  prompts <- newIORef []
  events <- newIORef []
  let prompt request = do
        modifyIORef' prompts (++ [request])
        atomicModifyIORef' remaining $ \case
          (answer : rest) -> (rest, answer)
          [] -> ([], "")
  pure (ProviderAuthInteraction neverAborts prompt (\event -> modifyIORef' events (++ [event])), prompts, events)

-- 一个立即以 stop 结束的流。
completedStream :: Model api -> IO (EventStream 'Pending)
completedStream model =
  streamWith (modelApiText model) (modelProviderOf model) (modelIdOf model) $ \sink -> do
    open <- emitStart sink
    emitDone open DoneStop

-- 一次被记录的聊天请求。
data RecordedChat = RecordedChat
  { chatModelBaseUrl :: Text
  , chatHeaders :: Maybe ProviderHeaders
  , chatEnv :: Maybe ProviderEnv
  , chatApiKey :: Maybe Text
  , chatOnPayload :: Maybe (JsonValue -> AnyModel -> IO (Maybe JsonValue))
  }

-- 记录模型与公共选项、立即结束的聊天实现。
recordingChat :: Text -> IORef [(Text, RecordedChat)] -> ChatApi api
recordingChat label calls =
  ChatApi
    { chatStream = \model _ options -> record model (streamBase options) >> completedStream model
    , chatStreamSimple = \model _ options -> record model (streamBase options) >> completedStream model
    , chatFetchDeferred = Nothing
    , chatCancelDeferred = Nothing
    }
  where
    record model base =
      modifyIORef'
        calls
        (++ [(label <> ":" <> modelIdOf model, RecordedChat (modelBaseUrlOf model) (prHeaders base) (prEnv base) (prApiKey base) (prOnPayload base))])

-- 什么都不记录、立即结束的聊天实现。
idleChat :: ChatApi api
idleChat = ChatApi (\model _ _ -> completedStream model) (\model _ _ -> completedStream model) Nothing Nothing

-- 测试用的聊天模型字段。
fieldsOf :: Text -> Text -> ModelFields
fieldsOf provider modelId =
  ModelFields
    { mfId = modelId
    , mfName = modelId
    , mfProvider = provider
    , mfBaseUrl = "https://example.test/v1"
    , mfInput = [TextModality]
    , mfInputLimits = Nothing
    , mfCost = zeroCost
    , mfHeaders = []
    , mfRank = Nothing
    , mfLabel = Nothing
    , mfReasoning = False
    , mfThinkingLevelMap = Nothing
    , mfPromptCache = Nothing
    , mfContextWindow = 1000
    , mfMaxTokens = 100
    , mfSamplingParams = Nothing
    , mfSamplingParamsByThinkingLevel = Nothing
    }

customModel :: Text -> Text -> Text -> Model 'CustomApi
customModel api provider modelId = CustomModel api (fieldsOf provider modelId)

completionsModel :: Text -> Text -> Model 'OpenAICompletions
completionsModel provider modelId = KnownModel WOpenAICompletions Nothing (fieldsOf provider modelId)

imageModel :: Text -> Text -> ImageModel
imageModel provider modelId =
  ImageModel
    { imgId = modelId
    , imgName = modelId
    , imgApi = CustomImageApi "test-images"
    , imgProvider = provider
    , imgBaseUrl = "https://example.test/v1"
    , imgInput = [TextModality]
    , imgInputLimits = Nothing
    , imgCost = zeroCost
    , imgHeaders = []
    , imgRank = Nothing
    , imgLabel = Nothing
    , imgOutput = [ImageModality]
    }

classifierModel :: Text -> Text -> ClassifierModel
classifierModel provider modelId =
  ClassifierModel
    { clfId = modelId
    , clfName = modelId
    , clfApi = CustomClassifierApi "test-classifier"
    , clfProvider = provider
    , clfBaseUrl = "https://example.test/v1"
    , clfInput = [TextModality]
    , clfInputLimits = Nothing
    , clfCost = zeroCost
    , clfHeaders = []
    , clfRank = Nothing
    , clfLabel = Nothing
    , clfContextWindow = 1000
    , clfCompat = Nothing
    }

-- 总是已配置、不带认证的 API 密钥认证。
noAuth :: ProviderAuth
noAuth = ApiKeyOnly (ApiKeyAuth "Test" Nothing Nothing (\_ -> pure (Just (AuthResult emptyModelAuth Nothing Nothing))))

userContext :: Context
userContext = Context Nothing [MUser (UserMessage (UserText "hi") 0)] []

simpleRequest :: ModelsRequest SimpleStreamOptions
simpleRequest = plainRequest simpleStreamOptions

classifierOptions :: ClassifierOptions
classifierOptions = ClassifierOptions defaultRequestOptions Nothing Nothing

classifierContext :: ClassifierContext
classifierContext = ClassifierContext (KeyMap.fromList [("text", A.String "yes")]) [] [("approved", BoolQuestion "Does this express approval?" ("Approval", "No approval"))]

-- 目录

catalogTests :: TestTree
catalogTests =
  testGroup
    "目录"
    [ testCase "嵌入的目录完整解码：44 个提供商、1893 个模型" do
        case decodeBuiltinCatalog of
          Left err -> assertFailure ("目录解码失败：" <> err)
          Right catalog -> do
            length catalog @?= 44
            sum (map (length . snd) catalog) @?= 1893
        length getBuiltinProviders @?= 44
    , testCase "每个条目都属于它所在的提供商" do
        forM_ builtinCatalog $ \(provider, entries) ->
          forM_ entries $ \model -> modelInfoProvider model @?= provider
    , testCase "未知的提供商与模型得到空结果" do
        assertBool "聊天" (isNothing (getBuiltinModel "not-a-provider" "x"))
        assertBool "图像" (isNothing (getBuiltinImageModel "not-a-provider" "x"))
        assertBool "分类" (isNothing (getBuiltinClassifierModel "not-a-provider" "x"))
        modelIds (getBuiltinModels "not-a-provider") @?= []
        modelIds (getBuiltinImageModels "not-a-provider") @?= []
        modelIds (getBuiltinClassifierModels "not-a-provider") @?= []
        modelIds (getAllBuiltinModels "not-a-provider") @?= []
    , testCase "按 API 收窄的读取：API 相符时给出模型，不符时为 Nothing" do
        fmap modelIdOf (getBuiltinModelOf @'PiMessages "radius" "balanced") @?= Just "balanced"
        assertBool "API 不符" (isNothing (getBuiltinModelOf @'OpenAIResponses "radius" "balanced"))
        fmap modelIdOf (getBuiltinModelOf @'OpenAIResponses "openai" "gpt-4o") @?= Just "gpt-4o"
    , testCase "按类型展开：同 id 的后一个条目替换前一个，位置不变" do
        let first = AnyChat (SomeModel (customModel "a" "p" "x"))
            image = AnyImage (imageModel "p" "x")
            second = AnyChat (SomeModel (customModel "b" "p" "y"))
            replacement = AnyChat (SomeModel (customModel "c" "p" "x"))
        map modelInfoApi (flattenModelCatalog ChatKind [first, image, second, replacement]) @?= ["c", "b"]
        modelIds (flattenModelCatalog ImageKind [first, image, second]) @?= ["x"]
    , testCase "全部内置模型依次是聊天、图像、分类" do
        let all' = getAllBuiltinModels "openrouter"
            chats = getBuiltinModels "openrouter"
            images = getBuiltinImageModels "openrouter"
            classifiers = getBuiltinClassifierModels "openrouter"
        length all' @?= length chats + length images + length classifiers
        map modelInfoType all' @?= replicate (length chats) Chat ++ replicate (length images) Image ++ replicate (length classifiers) Classifier
        assertBool "聊天模型的上下文窗口为正" (all (\(SomeModel m) -> mfContextWindow (modelFields m) > 0) chats)
        fmap modelInfoType (getBuiltinImageModel "openrouter" "black-forest-labs/flux.2-pro") @?= Just Image
    , testCase "图像模型的兼容读取" do
        assertBool "openrouter 有图像模型" ("openrouter" `elem` getImageProviders)
        assertBool "radius 有图像模型" ("radius" `elem` getImageProviders)
        assertBool "anthropic 没有图像模型" ("anthropic" `notElem` getImageProviders)
        modelIds (getImageModels "openrouter") @?= modelIds (getBuiltinImageModels "openrouter")
        fmap imgId (getImageModel "openrouter" "black-forest-labs/flux.2-pro") @?= Just "black-forest-labs/flux.2-pro"
    , testCase "TypeSafe 的 Jev 只经分类读取给出" do
        jev <- maybe (assertFailure "没有 jev-latest") pure (getBuiltinClassifierModel "typesafe" "jev-latest")
        assertMatches "jev" (json "{\"type\":\"classifier\",\"api\":\"typesafe-system-one\",\"provider\":\"typesafe\",\"contextWindow\":64000}") (A.toJSON (AnyClassifier jev))
        getBuiltinClassifierModels "typesafe" @?= [jev]
        modelIds (getAllBuiltinModels "typesafe") @?= ["jev-latest"]
        assertBool "不是聊天模型" (isNothing (getBuiltinModel "typesafe" "jev-latest"))
    , testCase "OpenRouter 的分类模型走 System One，并显式给出图片形式" do
        let classifiers = getBuiltinClassifierModels "openrouter"
        assertBool "有分类模型" (not (null classifiers))
        forM_ classifiers $ \model -> do
          assertMatches
            (T.unpack (clfId model))
            (json "{\"api\":\"typesafe-system-one\",\"baseUrl\":\"https://openrouter.ai/api/v1\",\"compat\":{\"imageInput\":\"state-image-urls\",\"sendImageOptInHeader\":false}}")
            (A.toJSON (AnyClassifier model))
          assertBool "没有同 id 的聊天模型" (isNothing (getBuiltinModel "openrouter" (clfId model)))
    ]

-- 目录数据

catalogDataTests :: TestTree
catalogDataTests =
  testGroup
    "目录数据"
    [ testCase "在模型元数据里记录原生的约束采样能力" do
        gpt4o <- chatJson "openai" "gpt-4o"
        jsonPath ["compat", "supportsStrictMode"] gpt4o @?= Just (A.Bool True)
        jsonPath ["compat", "supportsOpenAIGrammarTools"] gpt4o @?= Nothing
        chatJson "openai" "gpt-5.4" >>= assertMatches "gpt-5.4" (json "{\"compat\":{\"supportsStrictMode\":true,\"supportsOpenAIGrammarTools\":true}}")
        chatJson "anthropic" "claude-haiku-4-5" >>= assertMatches "haiku" (json "{\"compat\":{\"supportsStrictTools\":true}}")
        let copilotClaude = [model | model <- getBuiltinModels "github-copilot", modelInfoApi model == "anthropic-messages"]
        assertBool "Copilot 有 Claude 模型" (not (null copilotClaude))
        forM_ copilotClaude $ \model -> assertMatches (T.unpack (modelInfoId model)) (json "{\"compat\":{\"supportsStrictTools\":true}}") (A.toJSON (AnyChat model))
    , testCase "GitHub Copilot 在会话中途发送努力等级变化并预热缓存（#12316）" do
        opus <- chatJson "github-copilot" "claude-opus-5.5"
        jsonPath ["compat", "supportsMidConvoEffort"] opus @?= Just (A.Bool True)
        jsonPath ["promptCache"] opus @?= Just (json "{\"short\":300,\"long\":3600}")
        sol <- chatJson "github-copilot" "gpt-6-sol"
        jsonPath ["compat", "supportsMidConvoEffort"] sol @?= Just (A.Bool True)
        oldSol <- chatJson "github-copilot" "gpt-5.6-sol"
        jsonPath ["compat", "supportsMidConvoEffort"] oldSol @?= Nothing
    , testCase "每个视觉模型都保留保守的缩放配置" do
        let vision = [model | provider <- getBuiltinProviders, model <- getBuiltinModels provider, ImageModality `elem` modelInfoInput model]
        assertBool "有视觉模型" (not (null vision))
        forM_ vision $ \model ->
          assertEqual
            (T.unpack (modelInfoProvider model <> "/" <> modelInfoId model))
            (Just (json "{\"maxWidth\":2000,\"maxHeight\":2000,\"maxBytes\":4718592,\"jpegQuality\":80}"))
            (jsonPath ["inputLimits", "images", "resize"] (A.toJSON (AnyChat model)))
    , testCase "记录已知的直连提供商图片请求限制" do
        chatJson "anthropic" "claude-haiku-4-5" >>= assertMatches "haiku" (json "{\"inputLimits\":{\"maxRequestBytes\":33554432,\"images\":{\"maxPerRequest\":100}}}")
        opus <- chatJson "anthropic" "claude-opus-5"
        jsonPath ["inputLimits", "images", "maxPerRequest"] opus @?= Just (A.Number 600)
        chatJson "amazon-bedrock" "anthropic.claude-haiku-4-5-20251001-v1:0" >>= assertMatches "bedrock" (json "{\"inputLimits\":{\"images\":{\"maxPerMessage\":20}}}")
        chatJson "openai" "gpt-4o" >>= assertMatches "gpt-4o" (json "{\"inputLimits\":{\"maxRequestBytes\":536870912,\"images\":{\"maxPerRequest\":1500}}}")
        chatJson "google" "gemini-2.5-flash" >>= assertMatches "gemini" (json "{\"inputLimits\":{\"maxRequestBytes\":20971520,\"images\":{\"maxPerRequest\":3600}}}")
    , testCase "不从网关的 API 兼容性推断图片限制" do
        case [model | model <- getBuiltinModels "openrouter", ImageModality `elem` modelInfoInput model] of
          (model : _) ->
            jsonPath ["inputLimits"] (A.toJSON (AnyChat model))
              @?= Just (json "{\"images\":{\"resize\":{\"maxWidth\":2000,\"maxHeight\":2000,\"maxBytes\":4718592,\"jpegQuality\":80}}}")
          [] -> assertFailure "OpenRouter 没有视觉模型"
    , testCase "Google 的思考模型用 models.dev 的努力等级（#9455）" do
        forM_ ["google", "google-vertex"] $ \provider -> do
          flash36 <- builtinChat provider "gemini-3.6-flash"
          assertBool "含 minimal" ("minimal" `elem` supportedLevels flash36)
          flash38 <- builtinChat provider "gemini-3.8-flash"
          supportedLevels flash38 @?= ["low", "medium", "high"]
          pro <- builtinChat provider "gemini-3.1-pro-preview"
          supportedLevels pro @?= ["low", "medium", "high"]
        opencodeFlash <- builtinChat "opencode" "gemini-3.8-flash"
        supportedLevels opencodeFlash @?= ["low", "medium", "high"]
        gemma <- builtinChat "google" "gemma-4-31b-it"
        supportedLevels gemma @?= ["minimal", "high"]
    , testCase "只对验证过的模型启用会话中途的系统消息" do
        let supported =
              [ ("moonshotai", "kimi-k2.6"), ("moonshotai", "kimi-k2.7-code"), ("moonshotai", "kimi-k2.7-code-highspeed"), ("moonshotai", "kimi-k3")
              , ("moonshotai-cn", "kimi-k2.6"), ("moonshotai-cn", "kimi-k2.7-code"), ("moonshotai-cn", "kimi-k2.7-code-highspeed"), ("moonshotai-cn", "kimi-k3")
              , ("fireworks", "accounts/fireworks/models/kimi-k3"), ("fireworks", "accounts/fireworks/routers/kimi-k3-fast")
              , ("openai", "gpt-5.4"), ("openai", "gpt-5.5"), ("openai", "gpt-6-astra"), ("openai-codex", "gpt-5.6-sol"), ("anthropic", "claude-opus-5")
              , ("opencode", "gpt-5.4"), ("opencode", "gpt-5.6-terra"), ("opencode-go", "gpt-5.6-luna"), ("opencode", "claude-opus-4-8")
              , ("opencode", "claude-opus-5"), ("opencode", "kimi-k3"), ("opencode-go", "kimi-k3")
              , ("github-copilot", "gpt-6.1-terra"), ("github-copilot", "claude-opus-5.5"), ("github-copilot", "claude-opus-4.8"), ("github-copilot", "kimi-k3")
              , ("github-copilot", "gpt-5.3-codex"), ("github-copilot", "mai-code-2-flash"), ("deepseek", "deepseek-flash"), ("openrouter", "openai/gpt-5.6-terra")
              ]
            unsupported =
              [ ("fireworks", "accounts/fireworks/models/deepseek-v4p1-flash"), ("openai", "gpt-4.1"), ("openai", "gpt-5.2"), ("anthropic", "claude-sonnet-4-6")
              , ("google", "gemini-2.5-pro"), ("opencode", "gpt-5.2"), ("opencode", "claude-sonnet-4-6"), ("github-copilot", "claude-sonnet-4.6")
              , ("github-copilot", "grok-4.7"), ("deepseek", "deepseek-v4-pro"), ("openrouter", "anthropic/claude-opus-5"), ("openrouter", "moonshotai/kimi-k3")
              , ("openrouter", "openai/gpt-5.6-terra:batch")
              ]
        forM_ supported $ \(provider, modelId) -> do
          value <- chatJson provider modelId
          assertEqual (T.unpack (provider <> "/" <> modelId)) (Just (A.Bool True)) (jsonPath ["compat", "supportsMidConvoSystemMessages"] value)
        forM_ unsupported $ \(provider, modelId) -> do
          value <- chatJson provider modelId
          assertEqual (T.unpack (provider <> "/" <> modelId)) Nothing (jsonPath ["compat", "supportsMidConvoSystemMessages"] value)
    , testCase "代理的工具变化只经过验证过的传输" do
        forM_ [("opencode", "gpt-5.6-terra"), ("github-copilot", "gpt-6.1-terra")] $ \(provider, modelId) -> do
          value <- chatJson provider modelId
          assertMatches (T.unpack modelId) (json "{\"compat\":{\"supportsAdditionalTools\":true}}") value
          jsonPath ["compat", "supportsToolSearch"] value @?= Nothing
        opencodeOpus <- chatJson "opencode" "claude-opus-5"
        jsonPath ["compat", "supportsMidConvoToolChanges"] opencodeOpus @?= Nothing
        forM_ [("anthropic", "claude-opus-5"), ("github-copilot", "claude-opus-5.5")] $ \(provider, modelId) ->
          chatJson provider modelId >>= assertMatches (T.unpack modelId) (json "{\"compat\":{\"supportsMidConvoToolChanges\":true}}")
        forM_ ["moonshotai", "moonshotai-cn", "opencode", "opencode-go"] $ \provider ->
          chatJson provider "kimi-k3" >>= assertMatches (T.unpack provider) (json "{\"compat\":{\"supportsMidConvoToolAdditions\":true}}")
        forM_ ["moonshotai", "moonshotai-cn"] $ \provider ->
          forM_ ["kimi-k2.6", "kimi-k2.7-code", "kimi-k2.7-code-highspeed"] $ \modelId -> do
            value <- chatJson provider modelId
            jsonPath ["compat", "supportsMidConvoToolAdditions"] value @?= Nothing
        copilotKimi <- chatJson "github-copilot" "kimi-k3"
        jsonPath ["compat", "supportsMidConvoToolAdditions"] copilotKimi @?= Nothing
        openrouterTerra <- chatJson "openrouter" "openai/gpt-5.6-terra"
        jsonPath ["compat", "supportsMidConvoToolAdditions"] openrouterTerra @?= Nothing
    , testCase "Moonshot 与 Kimi Coding 用官方或等价的价格" do
        forM_ ["moonshotai", "moonshotai-cn"] $ \provider -> do
          value <- chatJson provider "kimi-k3"
          jsonPath ["cost"] value @?= Just (json "{\"input\":3,\"output\":15,\"cacheRead\":0.3,\"cacheWrite\":0}")
        k3 <- chatJson "kimi-coding" "k3"
        jsonPath ["cost"] k3 @?= Just (json "{\"input\":3,\"output\":15,\"cacheRead\":0.3,\"cacheWrite\":0}")
        highspeed <- chatJson "kimi-coding" "kimi-for-coding-highspeed"
        jsonPath ["cost"] highspeed @?= Just (json "{\"input\":1.9,\"output\":8,\"cacheRead\":0.38,\"cacheWrite\":0}")
    , testCase "xAI 与 GitHub Copilot 的 GPT、Grok 模型走 Responses API（#9209）" do
        forM_ ["grok-4.5", "grok-4.6", "grok-4.7", "grok-4.3"] $ \modelId -> do
          model <- builtinChat "xai" modelId
          modelInfoApi model @?= "openai-responses"
        copilotGrok <- builtinChat "github-copilot" "grok-4.5"
        modelInfoApi copilotGrok @?= "openai-responses"
        let gpt = [model | model <- getBuiltinModels "github-copilot", "gpt-" `T.isPrefixOf` modelInfoId model]
        assertBool "有 GPT 模型" (not (null gpt))
        assertBool "全部走 Responses" (all ((== "openai-responses") . modelInfoApi) gpt)
        forM_ ["gpt-6-sol", "gpt-6-luna"] $ \modelId ->
          chatJson "github-copilot" modelId
            >>= assertMatches (T.unpack modelId) (json "{\"api\":\"openai-responses\",\"contextWindow\":1000000,\"maxTokens\":128000,\"thinkingLevelMap\":{\"off\":\"none\",\"max\":\"max\"}}")
    , testCase "Bedrock 的 Claude Opus 5 只经推理配置文件提供" do
        let ids = modelIds (getBuiltinModels "amazon-bedrock")
        assertBool "有推理配置文件" ("global.anthropic.claude-opus-5" `elem` ids)
        assertBool "没有直连 id" ("anthropic.claude-opus-5" `notElem` ids)
    , testCase "Together 的 Kimi K3 经 OpenAI 兼容的 Chat Completions" do
        chatJson "together" "moonshotai/Kimi-K3"
          >>= assertMatches
            "kimi"
            ( json
                "{\"api\":\"openai-completions\",\"provider\":\"together\",\"baseUrl\":\"https://api.together.ai/v1\",\"reasoning\":true,\"thinkingLevelMap\":{\"minimal\":null,\"low\":null,\"medium\":null},\"input\":[\"text\",\"image\"],\"contextWindow\":1048576,\"maxTokens\":1048576,\"cost\":{\"input\":3,\"output\":15,\"cacheRead\":0.3,\"cacheWrite\":0}}"
            )
        kimi <- chatJson "together" "moonshotai/Kimi-K3"
        jsonPath ["compat"] kimi
          @?= Just (json "{\"supportsStore\":false,\"supportsReasoningEffort\":false,\"maxTokensField\":\"max_tokens\",\"thinkingFormat\":\"together\",\"supportsStrictMode\":false,\"supportsLongCacheRetention\":false}")
        forM_ ["deepseek-ai/DeepSeek-V4.1-Flash", "zai-org/GLM-5.3"] $ \modelId ->
          chatJson "together" modelId
            >>= assertMatches (T.unpack modelId) (json "{\"reasoning\":true,\"thinkingLevelMap\":{\"minimal\":null,\"low\":null,\"medium\":null},\"compat\":{\"supportsReasoningEffort\":false,\"thinkingFormat\":\"together\"}}")
    , testCase "Xiaomi MiMo：去掉弃用模型，推理只有开与关（#10818）" do
        forM_ ["xiaomi", "xiaomi-token-plan-cn", "xiaomi-token-plan-ams", "xiaomi-token-plan-sgp"] $ \provider -> do
          let models = getBuiltinModels provider
              ids = modelIds models
          forM_ ["mimo-v2-flash", "mimo-v2-omni", "mimo-v2-pro"] $ \modelId -> assertBool (T.unpack modelId) (modelId `notElem` ids)
          forM_ ["mimo-v2.6-flash", "mimo-v2.6-pro"] $ \modelId -> assertBool (T.unpack modelId) (modelId `elem` ids)
          let reasoning = [model | model@(SomeModel m) <- models, mfReasoning (modelFields m)]
          assertBool "有推理模型" (not (null reasoning))
          forM_ reasoning $ \model -> supportedLevels model @?= ["off", "high"]
    , testCase "Z.AI 的编程套餐目录与参考价格" do
        chatJson "zai-coding-cn" "glm-5.3-flash"
          >>= assertMatches
            "glm-5.3-flash"
            ( json
                "{\"id\":\"glm-5.3-flash\",\"provider\":\"zai-coding-cn\",\"api\":\"openai-completions\",\"baseUrl\":\"https://open.bigmodel.cn/api/coding/paas/v4\",\"reasoning\":true,\"input\":[\"text\",\"image\"],\"cost\":{\"input\":0.15,\"output\":0.5,\"cacheRead\":0.03,\"cacheWrite\":0},\"contextWindow\":1000000,\"maxTokens\":131072,\"compat\":{\"maxTokensField\":\"max_tokens\",\"thinkingFormat\":\"zai\",\"zaiToolStream\":true}}"
            )
        let reference = Just (json "{\"input\":1.4,\"output\":4.4,\"cacheRead\":0.26,\"cacheWrite\":0}")
        glm52 <- chatJson "zai" "glm-5.2"
        jsonPath ["cost"] glm52 @?= reference
        forM_ ["zai", "zai-coding-cn"] $ \provider -> forM_ ["glm-5.3", "glm-5.4"] $ \modelId -> do
          value <- chatJson provider modelId
          jsonPath ["cost"] value @?= reference
        highspeed <- chatJson "zai" "glm-5.2-highspeed"
        jsonPath ["cost"] highspeed @?= Just (json "{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0}")
    , testCase "Fireworks 的模型与兼容性设置" do
        chatJson "fireworks" "accounts/fireworks/models/deepseek-v4p1-flash"
          >>= assertMatches
            "deepseek"
            ( json
                "{\"api\":\"anthropic-messages\",\"provider\":\"fireworks\",\"baseUrl\":\"https://api.fireworks.ai/inference\",\"reasoning\":true,\"input\":[\"text\",\"image\"],\"compat\":{\"sendSessionAffinityHeaders\":true,\"supportsEagerToolInputStreaming\":false,\"supportsCacheControlOnTools\":false,\"supportsLongCacheRetention\":false,\"allowEmptySignature\":true}}"
            )
        base <- chatJson "fireworks" "accounts/fireworks/models/glm-5p3"
        fast <- chatJson "fireworks" "accounts/fireworks/routers/glm-5p3-fast"
        forM_ [["api"], ["baseUrl"], ["compat"], ["thinkingLevelMap"]] $ \path -> jsonPath path fast @?= jsonPath path base
        let kimiCompat = json "{\"supportsStore\":false,\"supportsStrictMode\":true,\"requiresReasoningContentOnAssistantMessages\":true,\"thinkingFormat\":\"openai\",\"supportsMidConvoSystemMessages\":true,\"supportsMidConvoToolAdditions\":true,\"sendSessionAffinityHeaders\":true,\"supportsLongCacheRetention\":false}"
            kimiLevels = json "{\"off\":null,\"minimal\":null,\"low\":\"low\",\"medium\":null,\"high\":\"high\",\"xhigh\":null,\"max\":\"max\"}"
        forM_ ["accounts/fireworks/models/kimi-k3", "accounts/fireworks/routers/kimi-k3-fast"] $ \modelId -> do
          value <- chatJson "fireworks" modelId
          jsonPath ["api"] value @?= Just (A.String "openai-completions")
          jsonPath ["baseUrl"] value @?= Just (A.String "https://api.fireworks.ai/inference/v1")
          jsonPath ["compat"] value @?= Just kimiCompat
          jsonPath ["thinkingLevelMap"] value @?= Just kimiLevels
    , testCase "Fireworks 的原生努力等级（#9323）" do
        forM_
          [ ("accounts/fireworks/models/deepseek-v4p1-flash", ["off", "low", "high", "max"])
          , ("accounts/fireworks/models/qwen3p8-max", ["off", "low", "medium", "xhigh"])
          , ("accounts/fireworks/models/qwen3p8-2p4t-a95b", ["off", "low", "medium", "xhigh"])
          ]
          $ \(modelId, levels) -> do
            model <- builtinChat "fireworks" modelId
            modelInfoApi model @?= "anthropic-messages"
            jsonPath ["compat", "forceAdaptiveThinking"] (A.toJSON (AnyChat model)) @?= Just (A.Bool True)
            supportedLevels model @?= levels
        forM_ ["accounts/fireworks/models/glm-5p3", "accounts/fireworks/routers/glm-5p3-fast", "accounts/fireworks/models/kimi-k3", "accounts/fireworks/routers/kimi-k3-fast"] $ \modelId -> do
          model <- builtinChat "fireworks" modelId
          supportedLevels model @?= ["low", "high", "max"]
    , testCase "Qwen Token Plan 的模型列表（#9021、#11773）" do
        let individual = ["deepseek-v4-flash-0731", "deepseek-v4-pro", "deepseek-v4-pro-0813", "deepseek-v4.1-flash", "deepseek-v4.1-flash-1017", "glm-5.2", "glm-5.3", "qwen3.6-flash", "qwen3.7-max", "qwen3.7-plus", "qwen3.8-flash", "qwen3.8-max", "qwen4-max"]
            team = ["deepseek-v4-pro", "glm-5.1", "glm-5.2", "kimi-k2.6", "kimi-k2.7-code", "qwen3.6-flash", "qwen3.6-plus", "qwen3.7-max", "qwen3.7-plus", "qwen3.8-flash", "qwen3.8-max"]
            images = ["qwen-image-2.0", "qwen-image-2.0-pro", "wan2.7-image", "wan2.7-image-pro"]
        forM_ ["qwen-token-plan-individual", "qwen-token-plan-individual-cn"] $ \provider ->
          sort (modelIds (getBuiltinModels provider)) @?= sort individual
        forM_ ["qwen-token-plan", "qwen-token-plan-cn"] $ \provider -> do
          let ids = modelIds (getBuiltinModels provider)
          forM_ team $ \modelId -> assertBool (T.unpack (provider <> " 应含 " <> modelId)) (modelId `elem` ids)
          forM_ images $ \modelId -> assertBool (T.unpack (provider <> " 不应含 " <> modelId)) (modelId `notElem` ids)
        forM_ ["qwen-token-plan", "qwen-token-plan-cn", "qwen-token-plan-individual", "qwen-token-plan-individual-cn"] $ \provider -> do
          let ids = modelIds (getBuiltinModels provider)
          forM_ ["qwen3.8-max-preview", "deepseek-v3.2", "deepseek-v4-flash"] $ \retired -> assertBool (T.unpack retired) (retired `notElem` ids)
    , testCase "Qwen Token Plan 的 reasoning_effort 等级" do
        let lowEffort = ["deepseek-v4-flash-0731", "deepseek-v4-pro-0813", "glm-5.3"]
            effortCases =
              [(provider, modelId) | provider <- ["qwen-token-plan", "qwen-token-plan-cn"], modelId <- ["deepseek-v4-pro", "glm-5.1", "glm-5.2"]]
                ++ [(provider, modelId) | provider <- ["qwen-token-plan-individual", "qwen-token-plan-individual-cn"], modelId <- ["deepseek-v4-flash-0731", "deepseek-v4-pro", "deepseek-v4-pro-0813", "glm-5.2", "glm-5.3"]]
        forM_ effortCases $ \(provider, modelId) -> do
          value <- chatJson provider modelId
          let low = if modelId `elem` lowEffort then "\"low\"" else "null"
          assertMatches (T.unpack (provider <> "/" <> modelId)) (json ("{\"thinkingLevelMap\":{\"minimal\":null,\"low\":" <> low <> ",\"medium\":null,\"high\":\"high\",\"xhigh\":null,\"max\":\"max\"}}")) value
        forM_ ["qwen-token-plan", "qwen-token-plan-cn", "qwen-token-plan-individual", "qwen-token-plan-individual-cn"] $ \provider ->
          forM_ ["qwen3.8-flash", "qwen3.8-max"] $ \modelId ->
            chatJson provider modelId
              >>= assertMatches (T.unpack (provider <> "/" <> modelId)) (json "{\"thinkingLevelMap\":{\"minimal\":null,\"low\":\"low\",\"medium\":\"medium\",\"high\":null,\"xhigh\":\"xhigh\",\"max\":null}}")
    , testCase "缓存保留：OpenCode 的部分模型不支持长保留，Cerebras 不声明严格模式" do
        forM_ ["deepseek-v4.1-flash", "deepseek-v4-pro", "minimax-m2.7"] $ \modelId -> do
          value <- chatJson "opencode" modelId
          jsonPath ["compat", "supportsLongCacheRetention"] value @?= Just (A.Bool False)
        forM_ ["gpt-oss-120b", "qwen-3.8-27b"] $ \modelId -> do
          value <- chatJson "cerebras" modelId
          jsonPath ["compat", "supportsStrictMode"] value @?= Nothing
    , testCase "Baseten 的 GLM 5.2 只接受文本" do
        model <- builtinChat "baseten" "zai-org/GLM-5.2"
        modelInfoInput model @?= [TextModality]
    , testCase "OpenAI 的 GPT-6 Luna：Decisions 分类模型与同 id 的聊天模型分开" do
        luna <- maybe (assertFailure "没有 OpenAI 的决策模型") pure (getBuiltinClassifierModel "openai" "gpt-6-luna")
        assertMatches "luna" (json "{\"api\":\"openai-decisions\",\"input\":[\"text\",\"image\"],\"contextWindow\":922000}") (A.toJSON (AnyClassifier luna))
        chat <- builtinChat "openai" "gpt-6-luna"
        modelInfoApi chat @?= "openai-responses"
    , testCase "GitHub Copilot 的决策模型" do
        decision <- maybe (assertFailure "没有 microsoft-decision-1") pure (getBuiltinClassifierModel "github-copilot" "microsoft-decision-1")
        assertMatches "decision" (json "{\"api\":\"typesafe-system-one\",\"baseUrl\":\"https://api.individual.githubcopilot.com\",\"input\":[\"text\"],\"contextWindow\":32768}") (A.toJSON (AnyClassifier decision))
        luna <- maybe (assertFailure "没有 gpt-6-luna-decisions") pure (getBuiltinClassifierModel "github-copilot" "gpt-6-luna-decisions")
        assertMatches "luna" (json "{\"api\":\"openai-decisions\",\"input\":[\"text\",\"image\"],\"contextWindow\":872000}") (A.toJSON (AnyClassifier luna))
    ]

-- 环境变量密钥

envApiKeysTests :: TestTree
envApiKeysTests =
  testGroup
    "环境变量密钥"
    [ testCase "通用的 GitHub 令牌不算 GitHub Copilot 凭据" do
        let context = fakeAuthContext [("GH_TOKEN", "gh-token"), ("GITHUB_TOKEN", "github-token")] []
        findEnvKeysIn context "github-copilot" >>= (@?= Nothing)
        getEnvApiKeyIn context "github-copilot" >>= (@?= Nothing)
    , testCase "GitHub Copilot 的凭据取自 COPILOT_GITHUB_TOKEN" do
        let context = fakeAuthContext [("COPILOT_GITHUB_TOKEN", "copilot-token"), ("GH_TOKEN", "gh-token")] []
        findEnvKeysIn context "github-copilot" >>= (@?= Just ["COPILOT_GITHUB_TOKEN"])
        getEnvApiKeyIn context "github-copilot" >>= (@?= Just "copilot-token")
    , testCase "Z.AI 中国编程套餐取 ZAI_CODING_CN_API_KEY" do
        let context = fakeAuthContext [("ZAI_CODING_CN_API_KEY", "zai-coding-cn-token")] []
        findEnvKeysIn context "zai-coding-cn" >>= (@?= Just ["ZAI_CODING_CN_API_KEY"])
        getEnvApiKeyIn context "zai-coding-cn" >>= (@?= Just "zai-coding-cn-token")
    , testCase "报告 ANTHROPIC_AUTH_TOKEN，但 API 密钥取 OAuth 令牌" do
        let context = fakeAuthContext [("ANTHROPIC_AUTH_TOKEN", "auth-token"), ("ANTHROPIC_OAUTH_TOKEN", "oauth-token"), ("ANTHROPIC_API_KEY", "api-key")] []
        findEnvKeysIn context "anthropic" >>= (@?= Just ["ANTHROPIC_AUTH_TOKEN", "ANTHROPIC_OAUTH_TOKEN", "ANTHROPIC_API_KEY"])
        getEnvApiKeyIn context "anthropic" >>= (@?= Just "oauth-token")
    , testCase "ANTHROPIC_AUTH_TOKEN 不作为 API 密钥返回" do
        let context = fakeAuthContext [("ANTHROPIC_AUTH_TOKEN", "auth-token")] []
        findEnvKeysIn context "anthropic" >>= (@?= Just ["ANTHROPIC_AUTH_TOKEN"])
        getEnvApiKeyIn context "anthropic" >>= (@?= Nothing)
    , testCase "ANTHROPIC_OAUTH_TOKEN 作为 API 密钥，否则退回 ANTHROPIC_API_KEY" do
        let oauthOnly = fakeAuthContext [("ANTHROPIC_OAUTH_TOKEN", "oauth-token")] []
        findEnvKeysIn oauthOnly "anthropic" >>= (@?= Just ["ANTHROPIC_OAUTH_TOKEN"])
        getEnvApiKeyIn oauthOnly "anthropic" >>= (@?= Just "oauth-token")
        getEnvApiKeyIn (fakeAuthContext [("ANTHROPIC_API_KEY", "api-key")] []) "anthropic" >>= (@?= Just "api-key")
    , testCase "Baseten、Together、Fireworks 的密钥取自各自的环境变量" do
        forM_ [("baseten", "BASETEN_API_KEY"), ("together", "TOGETHER_API_KEY"), ("fireworks", "FIREWORKS_API_KEY")] $ \(provider, var) -> do
          let context = fakeAuthContext [(var, "test-key")] []
          findEnvKeysIn context provider >>= (@?= Just [var])
          getEnvApiKeyIn context provider >>= (@?= Just "test-key")
    , testCase "请求的 env 覆盖优先：Qwen 先取套餐自己的变量，再取共用变量（#11773）" do
        forM_
          [ ("qwen-token-plan", "QWEN_TOKEN_PLAN_TEAM_API_KEY", "QWEN_TOKEN_PLAN_API_KEY")
          , ("qwen-token-plan-cn", "QWEN_TOKEN_PLAN_TEAM_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY")
          , ("qwen-token-plan-individual", "QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY", "QWEN_TOKEN_PLAN_API_KEY")
          , ("qwen-token-plan-individual-cn", "QWEN_TOKEN_PLAN_INDIVIDUAL_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY")
          ]
          $ \(provider, planVar, sharedVar) -> do
            getEnvApiKey provider (Just (Map.fromList [(planVar, "plan"), (sharedVar, "shared")])) >>= (@?= Just "plan")
            getEnvApiKey provider (Just (Map.fromList [(sharedVar, "shared")])) >>= (@?= Just "shared")
    , testCase "一个套餐的专用变量不给另一个套餐用" do
        findEnvKeysIn (fakeAuthContext [("QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY", "test")] []) "qwen-token-plan" >>= (@?= Nothing)
        findEnvKeysIn (fakeAuthContext [("QWEN_TOKEN_PLAN_TEAM_CN_API_KEY", "test")] []) "qwen-token-plan-individual-cn" >>= (@?= Nothing)
    , testCase "Vertex 的 ADC 文件、项目与位置齐全时返回占位值" do
        let adc = "~/.config/gcloud/application_default_credentials.json"
        getEnvApiKeyIn (fakeAuthContext [("GOOGLE_CLOUD_PROJECT", "p"), ("GOOGLE_CLOUD_LOCATION", "l")] [adc]) "google-vertex" >>= (@?= Just ambientCredentialsMarker)
        getEnvApiKeyIn (fakeAuthContext [("GCLOUD_PROJECT", "p"), ("GOOGLE_CLOUD_LOCATION", "l"), ("GOOGLE_APPLICATION_CREDENTIALS", "/sa.json")] ["/sa.json"]) "google-vertex" >>= (@?= Just ambientCredentialsMarker)
        getEnvApiKeyIn (fakeAuthContext [("GOOGLE_CLOUD_PROJECT", "p")] [adc]) "google-vertex" >>= (@?= Nothing)
        getEnvApiKeyIn (fakeAuthContext [("GOOGLE_CLOUD_API_KEY", "key")] []) "google-vertex" >>= (@?= Just "key")
    , testCase "Bedrock 在任一 AWS 凭据来源存在时返回占位值" do
        forM_ [[("AWS_PROFILE", "dev")], [("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "s")], [("AWS_BEARER_TOKEN_BEDROCK", "t")], [("AWS_WEB_IDENTITY_TOKEN_FILE", "/f")]] $ \env ->
          getEnvApiKeyIn (fakeAuthContext env []) "amazon-bedrock" >>= (@?= Just ambientCredentialsMarker)
        getEnvApiKeyIn (fakeAuthContext [("AWS_ACCESS_KEY_ID", "a")] []) "amazon-bedrock" >>= (@?= Nothing)
    , testCase "未知的提供商没有环境变量" do
        apiKeyEnvVars "not-a-provider" @?= Nothing
        findEnvKeysIn (fakeAuthContext [] []) "not-a-provider" >>= (@?= Nothing)
    ]

-- 内置提供商

builtinProviderTests :: TestTree
builtinProviderTests =
  testGroup
    "内置提供商"
    [ testCase "builtinModels 登记全部内置提供商，每个都有自己的模型" do
        providers <- builtinProviders
        length providers @?= 43
        models <- builtinModels defaultCreateModelsOptions
        registered <- getProviders models
        map providerId registered @?= map providerId providers
        assertBool "不含 google-ai-ultra" ("google-ai-ultra" `notElem` map providerId registered)
        haiku <- getModel models "anthropic" "claude-haiku-4-5"
        fmap modelInfoApi haiku @?= Just "anthropic-messages"
        chats <- getModels models Nothing
        assertBool "超过 500 个聊天模型" (length chats > 500)
        forM_ registered $ \provider -> do
          list <- getAllModels models (Just (providerId provider))
          assertBool (T.unpack (providerId provider) <> " 有模型") (not (null list))
          assertBool (T.unpack (providerId provider) <> " 的模型属于它") (all ((== providerId provider) . modelInfoProvider) list)
    , testCase "内置提供商的模型就是目录里的全部条目" do
        models <- builtinModels defaultCreateModelsOptions
        forM_ ["openai", "openrouter", "typesafe", "github-copilot"] $ \provider -> do
          listed <- getAllModels models (Just provider)
          map modelTypeKey listed @?= map modelTypeKey (getAllBuiltinModels provider)
        -- Radius 的基线与上游一样按聊天、分类、图像排列。
        radius <- getAllModels models (Just "radius")
        map modelTypeKey radius
          @?= map modelTypeKey
            ( map AnyChat (getBuiltinModels "radius")
                ++ map AnyClassifier (getBuiltinClassifierModels "radius")
                ++ map AnyImage (getBuiltinImageModels "radius")
            )
    , testCase "分类模型不在聊天读取里，并路由到 TypeSafe 兼容的实现" do
        models <- builtinModels defaultCreateModelsOptions
        forM_ [("vercel-ai-gateway", "typesafe-ai/jev"), ("opencode", "jev-1.13"), ("opencode-go", "jev-1.14"), ("baseten", "decision-models/baseten-elephant-9b-latest")] $ \(provider, modelId) -> do
          jev <- getModelOfType ClassifierKind models provider modelId
          fmap modelInfoApi jev @?= Just "typesafe-system-one"
          chat <- getModel models provider modelId
          assertBool "不是聊天模型" (isNothing chat)
          found <- getProvider models provider
          assertBool "提供商有分类实现" (maybe False (isJust . providerClassify) found)
    , testCase "OpenRouter 的图像模型登记在 openrouter 提供商下" do
        models <- builtinModels defaultCreateModelsOptions {cmAuthContext = Just (fakeAuthContext [("OPENROUTER_API_KEY", "or-key")] [])}
        images <- getModelsOfType ImageKind models (Just "openrouter")
        assertBool "有图像模型" (not (null images))
        assertBool "图像 API" (all ((`elem` ["openrouter-chat-images", "openrouter-images"]) . modelInfoApi) images)
        allImages <- getModelsOfType ImageKind models Nothing
        assertBool "OpenRouter 的图像 API 只属于 openrouter" (all ((== "openrouter") . modelInfoProvider) [m | m <- allImages, modelInfoApi m `elem` ["openrouter-chat-images", "openrouter-images"]])
        chat <- getModel models "openrouter" "google/gemini-3-pro-image"
        image <- getModelOfType ImageKind models "openrouter" "google/gemini-3-pro-image"
        fmap modelInfoApi chat @?= Just "openai-completions"
        fmap modelInfoApi image @?= Just "openrouter-chat-images"
        imageAuth <- case images of
          (first : _) -> getAuthForModel models first noOverrides
          [] -> pure Nothing
        fmap (authApiKey . resultAuth) imageAuth @?= Just (Just "or-key")
        provider <- getProvider models "openrouter"
        assertBool "有图像实现" (maybe False (isJust . providerGenerateImages) provider)
    , testCase "提供商的显示名、baseUrl 与认证方式与上游一致" do
        providers <- builtinProviders
        let find' pid = [p | p <- providers, providerId p == pid]
        forM_
          [ ("anthropic", "Anthropic", Just "https://api.anthropic.com", True, True)
          , ("openai", "OpenAI", Just "https://api.openai.com/v1", True, True)
          , ("openai-codex", "OpenAI Codex", Just "https://chatgpt.com/backend-api", False, True)
          , ("amazon-bedrock", "Amazon Bedrock", Nothing, True, False)
          , ("deepseek", "DeepSeek", Just "https://api.deepseek.com", True, False)
          , ("radius", "Radius", Nothing, True, True)
          , ("typesafe", "TypeSafe", Nothing, True, False)
          ]
          $ \(pid, name, baseUrl, hasKey, hasOAuth) -> case find' pid of
            [provider] -> do
              providerName provider @?= name
              providerBaseUrl provider @?= baseUrl
              isJust (providerApiKeyAuth (providerAuth provider)) @?= hasKey
              isJust (providerOAuth (providerAuth provider)) @?= hasOAuth
            _ -> assertFailure ("缺少提供商 " <> T.unpack pid)
        case find' "anthropic" >>= toList . providerOAuth . providerAuth of
          [oauth] -> (oauthName oauth, oauthIsSubscription oauth) @?= ("Anthropic (Claude Pro/Max)", True)
          _ -> assertFailure "anthropic 没有 OAuth"
    , testCase "单一 API 的提供商只分派自己的 API，其他 API 的模型得到流错误" do
        provider <- head' =<< (filter ((== "deepseek") . providerId) <$> builtinProviders)
        assertBool "有 OpenAI Completions" (isJust (lookupChatApi (providerChat provider) (completionsModel "deepseek" "x")))
        assertBool "没有 Anthropic" (isNothing (lookupChatApi (providerChat provider) (KnownModel WAnthropicMessages Nothing (fieldsOf "deepseek" "x"))))
    ]
  where
    head' (x : _) = pure x
    head' [] = assertFailure "缺少提供商"

-- 提供商的认证

providerAuthTests :: TestTree
providerAuthTests =
  testGroup
    "提供商的认证"
    [ testCase "Anthropic：ANTHROPIC_AUTH_TOKEN 优先，作为 Bearer 头" do
        models <- modelsWith (fakeAuthContext [("ANTHROPIC_AUTH_TOKEN", "auth-token"), ("ANTHROPIC_OAUTH_TOKEN", "oauth-token"), ("ANTHROPIC_API_KEY", "api-key")] []) [anthropicProvider]
        getAuth models "anthropic" noOverrides
          >>= (@?= Just (AuthResult emptyModelAuth {authHeaders = Just (ProviderHeaders [("Authorization", Just "Bearer auth-token")])} Nothing (Just "ANTHROPIC_AUTH_TOKEN")))
    , testCase "Anthropic：OAuth 令牌优先于 API 密钥" do
        models <- modelsWith (fakeAuthContext [("ANTHROPIC_API_KEY", "key"), ("ANTHROPIC_OAUTH_TOKEN", "oauth-token")] []) [anthropicProvider]
        result <- getAuth models "anthropic" noOverrides
        fmap (authApiKey . resultAuth) result @?= Just (Just "oauth-token")
        (result >>= resultSource) @?= Just "ANTHROPIC_OAUTH_TOKEN"
    , testCase "Anthropic：工作负载身份联合需要三个 id，可选的两个一并放进 env" do
        let federation =
              [ ("ANTHROPIC_FEDERATION_RULE_ID", "rule")
              , ("ANTHROPIC_ORGANIZATION_ID", "org")
              , ("ANTHROPIC_IDENTITY_TOKEN_FILE", "/token")
              , ("ANTHROPIC_WORKSPACE_ID", "ws")
              ]
        models <- modelsWith (fakeAuthContext federation []) [anthropicProvider]
        getAuth models "anthropic" noOverrides >>= (@?= Just (AuthResult emptyModelAuth (Just (Map.fromList federation)) (Just "workload identity federation")))
        partial <- modelsWith (fakeAuthContext (take 2 federation) []) [anthropicProvider]
        getAuth partial "anthropic" noOverrides >>= (@?= Nothing)
    , testCase "Bedrock：Bearer 令牌与 AWS 配置档的登录" do
        loginBedrock <- maybe (assertFailure "没有登录") pure (apiKeyLogin bedrockAuth)
        (bearerInteraction, _, _) <- scriptedInteraction ["bearer-token", "bedrock-token"]
        loginBedrock bearerInteraction >>= (@?= ApiKeyCredential (Just "bedrock-token") Nothing)
        (profileInteraction, _, events) <- scriptedInteraction ["aws-profile", "work"]
        loginBedrock profileInteraction >>= (@?= ApiKeyCredential Nothing (Just (Map.singleton "AWS_PROFILE" "work")))
        readIORef events >>= \case
          [AuthInfo _ [AuthInfoLink _ (Just "AWS credential provider chain")]] -> pure ()
          other -> assertFailure ("通知不对：" <> show other)
        resolved <- apiKeyResolve bedrockAuth (authInput (fakeAuthContext [] []) (Just (ApiKeyCredential Nothing (Just (Map.singleton "AWS_PROFILE" "work")))))
        resolved @?= Just (AuthResult emptyModelAuth (Just (Map.singleton "AWS_PROFILE" "work")) (Just "stored credential"))
    , testCase "Bedrock：环境中的 AWS 凭据算已配置，不需要 API 密钥" do
        models <- modelsWith (fakeAuthContext [("AWS_PROFILE", "dev")] []) [amazonBedrockProvider]
        result <- getAuth models "amazon-bedrock" noOverrides
        fmap resultAuth result @?= Just emptyModelAuth
        (result >>= resultSource) @?= Just "AWS_PROFILE"
        unconfigured <- modelsWith (fakeAuthContext [] []) [amazonBedrockProvider]
        getAuth unconfigured "amazon-bedrock" noOverrides >>= (@?= Nothing)
        forM_ [([("AWS_ACCESS_KEY_ID", "a"), ("AWS_SECRET_ACCESS_KEY", "s")], "AWS access keys"), ([("AWS_CONTAINER_CREDENTIALS_FULL_URI", "u")], "ECS task role"), ([("AWS_WEB_IDENTITY_TOKEN_FILE", "/f")], "web identity token"), ([("AWS_BEARER_TOKEN_BEDROCK", "t")], "AWS_BEARER_TOKEN_BEDROCK")] $ \(env, source) -> do
          resolved <- apiKeyResolve bedrockAuth (authInput (fakeAuthContext env []) Nothing)
          (resolved >>= resultSource) @?= Just source
    , testCase "Cloudflare Workers AI 需要账户 id，并返回提供商作用域的 env" do
        missing <- modelsWith (fakeAuthContext [("CLOUDFLARE_API_KEY", "cf-key")] []) [cloudflareWorkersAIProvider]
        getAuth missing "cloudflare-workers-ai" noOverrides >>= (@?= Nothing)
        configured <- modelsWith (fakeAuthContext [("CLOUDFLARE_API_KEY", "cf-key"), ("CLOUDFLARE_ACCOUNT_ID", "account-id")] []) [cloudflareWorkersAIProvider]
        result <- getAuth configured "cloudflare-workers-ai" noOverrides
        fmap resultAuth result @?= Just emptyModelAuth {authApiKey = Just "cf-key"}
        (result >>= resultEnv) @?= Just (Map.singleton "CLOUDFLARE_ACCOUNT_ID" "account-id")
    , testCase "Cloudflare AI Gateway 需要账户与网关 id，密钥放在 cf-aig-authorization 头里" do
        missing <- modelsWith (fakeAuthContext [("CLOUDFLARE_API_KEY", "cf-key"), ("CLOUDFLARE_ACCOUNT_ID", "account-id")] []) [cloudflareAIGatewayProvider]
        getAuth missing "cloudflare-ai-gateway" noOverrides >>= (@?= Nothing)
        configured <- modelsWith (fakeAuthContext [("CLOUDFLARE_API_KEY", "cf-key"), ("CLOUDFLARE_ACCOUNT_ID", "account-id"), ("CLOUDFLARE_GATEWAY_ID", "gateway-id")] []) [cloudflareAIGatewayProvider]
        result <- getAuth configured "cloudflare-ai-gateway" noOverrides
        fmap resultAuth result
          @?= Just emptyModelAuth {authHeaders = Just (ProviderHeaders [("cf-aig-authorization", Just "Bearer cf-key"), ("Authorization", Nothing), ("x-api-key", Nothing)])}
        (result >>= resultEnv) @?= Just (Map.fromList [("CLOUDFLARE_ACCOUNT_ID", "account-id"), ("CLOUDFLARE_GATEWAY_ID", "gateway-id")])
    , testCase "Cloudflare：只带密钥的凭据仍从环境取账户 id" do
        models <- modelsWith (fakeAuthContext [("CLOUDFLARE_ACCOUNT_ID", "env-account")] []) [cloudflareWorkersAIProvider]
        result <- getAuth models "cloudflare-workers-ai" noOverrides {overrideApiKey = Just "stored-key"}
        (result >>= resultEnv) @?= Just (Map.singleton "CLOUDFLARE_ACCOUNT_ID" "env-account")
        (result >>= resultSource) @?= Just "stored credential"
    , testCase "Vertex：API 密钥与 ADC 的登录" do
        loginVertex <- maybe (assertFailure "没有登录") pure (apiKeyLogin vertexAuth)
        (keyInteraction, _, _) <- scriptedInteraction ["api-key", "vertex-key"]
        loginVertex keyInteraction >>= (@?= ApiKeyCredential (Just "vertex-key") Nothing)
        (adcInteraction, _, events) <- scriptedInteraction ["adc", "project-id", "us-central1"]
        loginVertex adcInteraction
          >>= (@?= ApiKeyCredential Nothing (Just (Map.fromList [("GOOGLE_CLOUD_PROJECT", "project-id"), ("GOOGLE_CLOUD_LOCATION", "us-central1")])))
        readIORef events >>= \case
          [AuthInfo _ [AuthInfoLink _ (Just "Application Default Credentials")]] -> pure ()
          other -> assertFailure ("通知不对：" <> show other)
        let stored = Map.fromList [("GOOGLE_CLOUD_PROJECT", "project-id"), ("GOOGLE_CLOUD_LOCATION", "us-central1")]
        resolved <- apiKeyResolve vertexAuth (authInput (fakeAuthContext [] ["~/.config/gcloud/application_default_credentials.json"]) (Just (ApiKeyCredential Nothing (Just stored))))
        resolved @?= Just (AuthResult emptyModelAuth (Just stored) (Just "stored credential"))
    , testCase "Vertex：ADC 文件加项目与位置算已配置，显式密钥优先" do
        let adc = "~/.config/gcloud/application_default_credentials.json"
        configured <- modelsWith (fakeAuthContext [("GOOGLE_CLOUD_PROJECT", "proj"), ("GOOGLE_CLOUD_LOCATION", "us-central1")] [adc]) [googleVertexProvider]
        result <- getAuth configured "google-vertex" noOverrides
        fmap resultAuth result @?= Just emptyModelAuth
        assertBool "来源提到 application default" (maybe False ("application default" `T.isInfixOf`) (result >>= resultSource))
        partial <- modelsWith (fakeAuthContext [("GOOGLE_CLOUD_PROJECT", "proj")] [adc]) [googleVertexProvider]
        getAuth partial "google-vertex" noOverrides >>= (@?= Nothing)
        keyed <- modelsWith (fakeAuthContext [("GOOGLE_CLOUD_API_KEY", "vertex-key")] []) [googleVertexProvider]
        keyedResult <- getAuth keyed "google-vertex" noOverrides
        fmap (authApiKey . resultAuth) keyedResult @?= Just (Just "vertex-key")
    , testCase "Qwen Token Plan：提供商先取套餐自己的变量，再取共用变量（#11773）" do
        forM_
          [ ("qwen-token-plan", qwenTokenPlanProvider, "QWEN_TOKEN_PLAN_TEAM_API_KEY", "QWEN_TOKEN_PLAN_API_KEY")
          , ("qwen-token-plan-cn", qwenTokenPlanCnProvider, "QWEN_TOKEN_PLAN_TEAM_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY")
          , ("qwen-token-plan-individual", qwenTokenPlanIndividualProvider, "QWEN_TOKEN_PLAN_INDIVIDUAL_API_KEY", "QWEN_TOKEN_PLAN_API_KEY")
          , ("qwen-token-plan-individual-cn", qwenTokenPlanIndividualCnProvider, "QWEN_TOKEN_PLAN_INDIVIDUAL_CN_API_KEY", "QWEN_TOKEN_PLAN_CN_API_KEY")
          ]
          $ \(provider, make, planVar, sharedVar) -> do
            let resolve env = do
                  models <- modelsWith (fakeAuthContext env []) [make]
                  fmap (authApiKey . resultAuth) <$> getAuth models provider noOverrides
            resolve [(planVar, "plan"), (sharedVar, "shared")] >>= (@?= Just (Just "plan"))
            resolve [(sharedVar, "shared")] >>= (@?= Just (Just "shared"))
    , testCase "标准密钥认证：存储的密钥优先，否则按顺序查环境变量" do
        let auth = envApiKeyAuth "Test key" ["FIRST_KEY", "SECOND_KEY"]
        stored <- apiKeyResolve auth (authInput (fakeAuthContext [("FIRST_KEY", "env")] []) (Just (ApiKeyCredential (Just "stored") Nothing)))
        (stored >>= authApiKey . resultAuth, stored >>= resultSource) @?= (Just "stored", Just "stored credential")
        second <- apiKeyResolve auth (authInput (fakeAuthContext [("SECOND_KEY", "second")] []) Nothing)
        (second >>= authApiKey . resultAuth, second >>= resultSource) @?= (Just "second", Just "SECOND_KEY")
        apiKeyResolve auth (authInput (fakeAuthContext [] []) Nothing) >>= (@?= Nothing)
    , testCase "标准密钥认证的登录提示输入机密" do
        loginTest <- maybe (assertFailure "没有登录") pure (apiKeyLogin (envApiKeyAuth "Test key" ["TEST_KEY"]))
        (interaction, prompts, _) <- scriptedInteraction ["entered-key"]
        loginTest interaction >>= (@?= ApiKeyCredential (Just "entered-key") Nothing)
        readIORef prompts >>= \case
          [AuthPrompt (PromptSecret _ _) _] -> pure ()
          _ -> assertFailure "应当提示输入机密"
    ]

-- 按凭据可用的模型

availabilityTests :: TestTree
availabilityTests =
  testGroup
    "按凭据可用的模型"
    [ testCase "OpenAI 的 Decisions 模型只对 API 密钥凭据可用" do
        apiKeyStore <- storeWith [("openai", apiKeyCredential "secret")]
        oauthStore <- storeWith [("openai", oauthCredential [])]
        withApiKey <- builtinModels defaultCreateModelsOptions {cmCredentials = Just apiKeyStore}
        withOAuth <- builtinModels defaultCreateModelsOptions {cmCredentials = Just oauthStore}
        getAvailableOfType ClassifierKind withApiKey (Just "openai") Nothing >>= (@?= ["gpt-6-luna"]) . modelIds
        getAvailableOfType ClassifierKind withOAuth (Just "openai") Nothing >>= (@?= []) . modelIds
        chats <- getAvailable withOAuth (Just "openai") Nothing
        assertBool "聊天模型在 ChatGPT 登录下仍可用" ("gpt-6-luna" `elem` modelIds chats)
    , testCase "GitHub Copilot 按账户记录的模型 id 过滤聊天与分类模型（#12395）" do
        store <- storeWith [("github-copilot", oauthCredential [("availableModelIds", A.toJSON ["gpt-6-luna" :: Text]), ("availableClassifierModelIds", A.toJSON ["gpt-6-luna-decisions" :: Text])])]
        models <- builtinModels defaultCreateModelsOptions {cmCredentials = Just store}
        getAvailableOfType ClassifierKind models (Just "github-copilot") Nothing >>= (@?= ["gpt-6-luna-decisions"]) . modelIds
        getAvailable models (Just "github-copilot") Nothing >>= (@?= ["gpt-6-luna"]) . modelIds
        decision <- getModelOfType ClassifierKind models "github-copilot" "microsoft-decision-1"
        assertBool "目录里仍有决策模型" (isJust decision)
        getModel models "github-copilot" "microsoft-decision-1" >>= assertBool "不是聊天模型" . isNothing
    , testCase "GitHub Copilot：没有分类目录记录时列出全部分类模型" do
        store <- storeWith [("github-copilot", oauthCredential [("availableModelIds", A.toJSON ["gpt-6-luna" :: Text])])]
        models <- builtinModels defaultCreateModelsOptions {cmCredentials = Just store}
        getAvailableOfType ClassifierKind models (Just "github-copilot") Nothing >>= (@?= ["gpt-6-luna-decisions", "microsoft-decision-1"]) . sort . modelIds
        getAvailable models (Just "github-copilot") Nothing >>= (@?= ["gpt-6-luna"]) . modelIds
    , testCase "GitHub Copilot：形状不对的记录被忽略，API 密钥凭据不过滤" do
        malformed <- storeWith [("github-copilot", oauthCredential [("availableModelIds", A.toJSON [A.Number 1])])]
        models <- builtinModels defaultCreateModelsOptions {cmCredentials = Just malformed}
        available <- getAvailable models (Just "github-copilot") Nothing
        length available @?= length (getBuiltinModels "github-copilot")
        keyed <- storeWith [("github-copilot", apiKeyCredential "token")]
        keyedModels <- builtinModels defaultCreateModelsOptions {cmCredentials = Just keyed}
        keyedAvailable <- getAllAvailable keyedModels (Just "github-copilot") Nothing
        length keyedAvailable @?= length (getAllBuiltinModels "github-copilot")
    ]

-- 分派之前的包装

wrapperTests :: TestTree
wrapperTests =
  testGroup
    "分派之前的包装"
    [ testCase "OpenCode：两种入口都把会话 id 映射成路由头，即使不用缓存（#9326）" do
        calls <- newIORef []
        let api = withOpenCodeSessionHeader (recordingChat "a" calls)
            model = completionsModel "opencode" "test-model"
            options = simpleStreamOptions {streamSessionId = Just "conversation-1", streamCacheRetention = Just CacheNone}
        _ <- chatStreamSimple api model (normalizeContext userContext) options >>= streamResult
        _ <- chatStream api model (normalizeContext userContext) (streamOptions (emptyApiExtra WOpenAICompletions)) {streamSessionId = Just "conversation-1"} >>= streamResult
        map (chatHeaders . snd) <$> readIORef calls >>= (@?= replicate 2 (Just (ProviderHeaders [("x-opencode-session", Just "conversation-1")])))
    , testCase "OpenCode：调用方的同名头（不区分大小写，包括 null）原样保留" do
        forM_ [Just "caller-value", Nothing] $ \value -> do
          calls <- newIORef []
          let headers = Just (ProviderHeaders [("X-OpenCode-Session", value)])
              options = simpleStreamOptions {streamSessionId = Just "generated-value", streamBase = defaultRequestOptions {prHeaders = headers}}
          _ <- chatStreamSimple (withOpenCodeSessionHeader (recordingChat "a" calls)) (completionsModel "opencode" "m") (normalizeContext userContext) options >>= streamResult
          map (chatHeaders . snd) <$> readIORef calls >>= (@?= [headers])
    , testCase "OpenCode：没有会话 id 时不加头" do
        calls <- newIORef []
        let headers = Just (ProviderHeaders [("x-custom", Just "value")])
        _ <- chatStreamSimple (withOpenCodeSessionHeader (recordingChat "a" calls)) (completionsModel "opencode" "m") (normalizeContext userContext) simpleStreamOptions {streamBase = defaultRequestOptions {prHeaders = headers}} >>= streamResult
        map (chatHeaders . snd) <$> readIORef calls >>= (@?= [headers])
    , testCase "Cloudflare：端点占位符由解析出的 env 展开，缺少的保留" do
        let url = "https://gateway.ai.cloudflare.com/v1/{CLOUDFLARE_ACCOUNT_ID}/{CLOUDFLARE_GATEWAY_ID}/compat"
        resolveCloudflareBaseUrl Nothing url @?= url
        resolveCloudflareBaseUrl (Just (Map.singleton "CLOUDFLARE_ACCOUNT_ID" "acct")) url @?= "https://gateway.ai.cloudflare.com/v1/acct/{CLOUDFLARE_GATEWAY_ID}/compat"
        calls <- newIORef []
        let model = KnownModel WOpenAICompletions Nothing (fieldsOf "cloudflare-ai-gateway" "m") {mfBaseUrl = url}
            env = Map.fromList [("CLOUDFLARE_ACCOUNT_ID", "acct"), ("CLOUDFLARE_GATEWAY_ID", "gw")]
        _ <- chatStreamSimple (cloudflareStreams (recordingChat "a" calls)) model (normalizeContext userContext) simpleStreamOptions {streamBase = defaultRequestOptions {prEnv = Just env}} >>= streamResult
        map (chatModelBaseUrl . snd) <$> readIORef calls >>= (@?= ["https://gateway.ai.cloudflare.com/v1/acct/gw/compat"])
    , testCase "Cloudflare：分类实现同样展开占位符" do
        seen <- newIORef []
        let classifier = cloudflareClassifier (ClassifierApi' (\m _ _ -> modifyIORef' seen (++ [clfBaseUrl m]) >> classifierErrorResultFor m))
            model = (classifierModel "cloudflare-workers-ai" "m") {clfBaseUrl = "https://api.cloudflare.com/client/v4/accounts/{CLOUDFLARE_ACCOUNT_ID}/ai/v1"}
        _ <- classifyWith classifier model classifierContext classifierOptions {classifierBase = defaultRequestOptions {prEnv = Just (Map.singleton "CLOUDFLARE_ACCOUNT_ID" "acct")}}
        readIORef seen >>= (@?= ["https://api.cloudflare.com/client/v4/accounts/acct/ai/v1"])
    , testCase "GitHub Copilot 的分类实现在 baseUrl 后加 /v1" do
        seen <- newIORef []
        let classifier = copilotV1 (ClassifierApi' (\model _ _ -> modifyIORef' seen (++ [clfBaseUrl model]) >> classifierErrorResultFor model))
        forM_ ["https://api.individual.githubcopilot.com", "https://api.enterprise.githubcopilot.com//"] $ \baseUrl ->
          classifyWith classifier (classifierModel "github-copilot" "m") {clfBaseUrl = baseUrl} classifierContext classifierOptions
        readIORef seen >>= (@?= ["https://api.individual.githubcopilot.com/v1", "https://api.enterprise.githubcopilot.com/v1"])
    , testCase "Azure：规范化 Azure 主机的基础路径" do
        normalizeAzureBaseUrl "https://res.openai.azure.com" @?= Right "https://res.openai.azure.com/openai/v1"
        normalizeAzureBaseUrl "https://res.cognitiveservices.azure.com/openai/" @?= Right "https://res.cognitiveservices.azure.com/openai/v1"
        normalizeAzureBaseUrl "https://res.openai.azure.com/openai/v1/responses?api-version=x" @?= Right "https://res.openai.azure.com/openai/v1"
        normalizeAzureBaseUrl "https://proxy.example.com/custom/" @?= Right "https://proxy.example.com/custom"
        normalizeAzureBaseUrl "not a url" @?= Left "Invalid Azure OpenAI base URL: not a url"
    , testCase "Azure：部署名映射，空项与不完整的项被跳过" do
        parseDeploymentNameMap " gpt-4o = prod-4o ,, bad, =x, gpt-5=d5=extra" @?= [("gpt-4o", "prod-4o"), ("gpt-5", "d5")]
        resolveDeploymentName "gpt-4o" (Just (Map.singleton "AZURE_OPENAI_DEPLOYMENT_NAME_MAP" "gpt-4o=prod-4o")) >>= (@?= "prod-4o")
        resolveDeploymentName "other" (Just (Map.singleton "AZURE_OPENAI_DEPLOYMENT_NAME_MAP" "gpt-4o=prod-4o")) >>= (@?= "other")
    , testCase "Azure：Chat Completions 在分派之前解析端点，并把部署名写进请求体" do
        calls <- newIORef []
        let env = Map.fromList [("AZURE_OPENAI_RESOURCE_NAME", "res"), ("AZURE_OPENAI_DEPLOYMENT_NAME_MAP", "m=deploy-m")]
            model = (completionsModel "azure" "m") `withBaseUrl` ""
        _ <- chatStreamSimple (azureStreams (recordingChat "a" calls)) model (normalizeContext userContext) simpleStreamOptions {streamBase = defaultRequestOptions {prEnv = Just env}} >>= streamResult
        recorded <- readIORef calls
        case recorded of
          [(_, call)] -> do
            chatModelBaseUrl call @?= "https://res.openai.azure.com/openai/v1"
            hook <- maybe (assertFailure "没有请求体钩子") pure (chatOnPayload call)
            hook (json "{\"model\":\"m\",\"x\":1}") (AnyChat (SomeModel model)) >>= (@?= Just (json "{\"model\":\"deploy-m\",\"x\":1}"))
          _ -> assertFailure "应当恰好分派一次"
    , testCase "Azure：没有端点时流以 error 结束，而不是抛出" do
        calls <- newIORef []
        let model = (completionsModel "azure" "m") `withBaseUrl` ""
        result <- chatStreamSimple (azureStreams (recordingChat "a" calls)) model (normalizeContext userContext) simpleStreamOptions >>= streamResult
        amStopReason result @?= StopError
        assertBool "错误消息" (maybe False ("Azure OpenAI base URL is required" `T.isPrefixOf`) (amErrorMessage result))
        readIORef calls >>= (@?= 0) . length
    ]
  where
    withBaseUrl model url = mapModelFields (\fields -> fields {mfBaseUrl = url}) model
    classifierErrorResultFor model = pure (ClassifierResult (clfApi model) (clfProvider model) (clfId model) [] Nothing Nothing ResultStop Nothing 0)

-- Radius

radiusConfigBody :: A.Value
radiusConfigBody =
  json
    "{\"baseUrl\":\"https://radius.example/v1\",\"models\":[{\"id\":\"balanced\",\"name\":\"Fresh Balanced\",\"reasoning\":true,\"input\":[\"text\"],\"cost\":{\"input\":1,\"output\":2,\"cacheRead\":0.1,\"cacheWrite\":0},\"contextWindow\":424242,\"maxTokens\":32000},{\"id\":\"organization-only\",\"name\":\"Organization Only\",\"reasoning\":false,\"input\":[\"text\"],\"cost\":{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0},\"contextWindow\":128000,\"maxTokens\":16000}]}"

-- 在 Radius 配置上加一个字段。
withConfigField :: A.Key -> A.Value -> A.Value -> A.Value
withConfigField key value (A.Object object) = A.Object (KeyMap.insert key value object)
withConfigField _ _ other = other

-- 用假传输回放网关配置、存好 API 密钥的集合。
radiusModels :: A.Value -> Maybe ModelsStore -> IO (Models, IORef [RecordedRequest])
radiusModels config store = do
  (fetch, recorded) <- fakeFetch 200 [("content-type", "application/json")] [BL.toStrict (A.encode config)]
  credentials <- storeWith [("radius", apiKeyCredential "radius-key")]
  models <- createModels defaultCreateModelsOptions {cmCredentials = Just credentials, cmModelsStore = store}
  radiusProvider defaultRadiusProviderOptions {rpoFetch = Just fetch} >>= setProvider models
  pure (models, recorded)

radiusTests :: TestTree
radiusTests =
  testGroup
    "Radius"
    [ testCase "默认网关带着静态的公开目录" do
        provider <- radiusProvider defaultRadiusProviderOptions
        chats <- providerChatModels provider
        assertBool "有模型" (not (null chats))
        assertBool "含 balanced" (any (\m -> modelInfoId m == "balanced" && modelInfoProvider m == "radius" && modelInfoApi m == "pi-messages") chats)
    , testCase "自定义网关不用公开目录；自定义 id 换掉模型的提供商" do
        custom <- radiusProvider defaultRadiusProviderOptions {rpoId = Just "radius-dev", rpoGateway = Just "http://localhost:8788"}
        providerChatModels custom >>= (@?= []) . modelIds
        renamed <- radiusProvider defaultRadiusProviderOptions {rpoId = Just "radius-2"}
        all' <- providerAllModels renamed
        assertBool "模型属于新 id" (not (null all') && all ((== "radius-2") . modelInfoProvider) all')
    , testCase "刷新得到的目录替换静态目录，组织停用的模型不再出现" do
        (models, recorded) <- radiusModels radiusConfigBody Nothing
        result <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        Map.keys (refreshErrors result) @?= []
        balanced <- getModel models "radius" "balanced"
        assertMatches "balanced" (json "{\"name\":\"Fresh Balanced\",\"baseUrl\":\"https://radius.example/v1\",\"contextWindow\":424242}") (maybe A.Null (A.toJSON . AnyChat) balanced)
        getModels models (Just "radius") >>= (@?= ["balanced", "organization-only"]) . modelIds
        requests <- readIORef recorded
        map recordedUrl requests @?= ["https://radius.pi.dev/v1/config"]
        map (lookup "authorization" . recordedHeaders) requests @?= [Just "Bearer radius-key"]
    , testCase "不访问网络时用缓存的目录替换静态目录" do
        store <- newInMemoryModelsStore
        let cached = maybe [] (map (AnyChat . SomeModel) . getRadiusModelsFromConfig "radius") (sanitizeRadiusGatewayConfig radiusConfigBody)
        modelsStoreWrite store "radius" (ModelsStoreEntry cached Nothing (Just 0) Nothing) neverAborts
        (models, recorded) <- radiusModels radiusConfigBody (Just store)
        _ <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"], refreshAllowNetworkOption = False}
        fmap modelInfoName <$> getModel models "radius" "balanced" >>= (@?= Just "Fresh Balanced")
        getModels models (Just "radius") >>= (@?= ["balanced", "organization-only"]) . modelIds
        readIORef recorded >>= (@?= 0) . length
    , testCase "组织停用了全部模型时没有模型" do
        (models, _) <- radiusModels (json "{\"baseUrl\":\"https://radius.example/v1\",\"models\":[]}") Nothing
        result <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        Map.keys (refreshErrors result) @?= []
        getModels models (Just "radius") >>= (@?= []) . modelIds
        getAllModels models (Just "radius") >>= (@?= []) . modelIds
    , testCase "/v1/config 的决策模型作为分类模型给出，并能从缓存恢复" do
        let config = withConfigField "decision" (json "[{\"id\":\"jev-latest\",\"name\":\"TypeSafe: Jev Latest\",\"input\":[\"text\"],\"cost\":{\"input\":0.1,\"output\":0.2,\"cacheRead\":0,\"cacheWrite\":0},\"contextWindow\":262144}]") radiusConfigBody
        store <- newInMemoryModelsStore
        (models, _) <- radiusModels config (Just store)
        _ <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        getModels models (Just "radius") >>= (@?= ["balanced", "organization-only"]) . modelIds
        classifier <- getModelOfType ClassifierKind models "radius" "jev-latest"
        assertMatches "jev" (json "{\"type\":\"classifier\",\"api\":\"pi-decision\",\"provider\":\"radius\",\"baseUrl\":\"https://radius.example/v1\",\"contextWindow\":262144}") (maybe A.Null (A.toJSON . AnyClassifier) classifier)
        (cachedModels, recorded) <- radiusModels config (Just store)
        _ <- refresh cachedModels defaultRefreshOptions {refreshProviders = Just ["radius"], refreshAllowNetworkOption = False}
        restored <- getModelOfType ClassifierKind cachedModels "radius" "jev-latest"
        restored @?= classifier
        readIORef recorded >>= (@?= 0) . length
    , testCase "/v1/config 的图像模型作为图像模型给出，不在聊天读取里" do
        let config = withConfigField "images" (json "[{\"id\":\"nano-banana\",\"name\":\"Nano Banana\",\"input\":[\"text\",\"image\"],\"output\":[\"image\",\"text\"],\"cost\":{\"input\":0.3,\"output\":2.5,\"cacheRead\":0.03,\"cacheWrite\":0.083333}}]") radiusConfigBody
        (models, _) <- radiusModels config Nothing
        _ <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        getModels models (Just "radius") >>= (@?= ["balanced", "organization-only"]) . modelIds
        image <- getModelOfType ImageKind models "radius" "nano-banana"
        assertMatches
          "nano-banana"
          (json "{\"type\":\"image\",\"api\":\"pi-image\",\"provider\":\"radius\",\"baseUrl\":\"https://radius.example/v1\",\"input\":[\"text\",\"image\"],\"output\":[\"image\",\"text\"]}")
          (maybe A.Null (A.toJSON . AnyImage) image)
    , testCase "跳过输出不含图像的图像模型，并过滤不认识的模态" do
        let config =
              withConfigField
                "images"
                ( json
                    "[{\"id\":\"text-only-bad\",\"name\":\"Not An Image Model\",\"input\":[\"text\"],\"output\":[\"text\"],\"cost\":{\"input\":0,\"output\":0,\"cacheRead\":0,\"cacheWrite\":0}},{\"id\":\"valid-with-extra\",\"name\":\"Valid Image Model\",\"input\":[\"text\",\"audio\",\"image\"],\"output\":[\"image\",\"video\",\"text\"],\"cost\":{\"input\":0.3,\"output\":2.5,\"cacheRead\":0,\"cacheWrite\":0}}]"
                )
                radiusConfigBody
        (models, _) <- radiusModels config Nothing
        _ <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        getModelOfType ImageKind models "radius" "text-only-bad" >>= assertBool "被跳过" . isNothing
        valid <- getModelOfType ImageKind models "radius" "valid-with-extra"
        fmap (\m -> (imgInput m, imgOutput m)) valid @?= Just ([TextModality, ImageModality], [ImageModality, TextModality])
    , testCase "网关返回错误状态时刷新报告错误" do
        (fetch, _) <- fakeFetch 503 [] ["upstream down"]
        credentials <- storeWith [("radius", apiKeyCredential "radius-key")]
        models <- createModels defaultCreateModelsOptions {cmCredentials = Just credentials}
        radiusProvider defaultRadiusProviderOptions {rpoFetch = Just fetch} >>= setProvider models
        result <- refresh models defaultRefreshOptions {refreshProviders = Just ["radius"]}
        case Map.lookup "radius" (refreshErrors result) of
          Just err -> assertBool (show err) ("Could not load Radius config from https://radius.pi.dev: 503: upstream down" `isInfixOf` show err)
          Nothing -> assertFailure "应当报告错误"
    , testCase "配置的形状检查与网关地址规范化" do
        assertBool "缺 baseUrl" (isNothing (sanitizeRadiusGatewayConfig (json "{\"models\":[]}")))
        assertBool "models 不是数组" (isNothing (sanitizeRadiusGatewayConfig (json "{\"baseUrl\":\"x\",\"models\":{}}")))
        let partial = json "{\"baseUrl\":\"https://r/v1\",\"models\":[{\"id\":\"no-max\",\"name\":\"n\",\"reasoning\":true,\"input\":[\"text\"],\"cost\":{},\"contextWindow\":1}]}"
        fmap (modelIds . getRadiusAllModelsFromConfig "radius") (sanitizeRadiusGatewayConfig partial) @?= Just []
        normalizeRadiusGatewayUrl "radius.example.com/" @?= "https://radius.example.com"
        normalizeRadiusGatewayUrl "HTTP://localhost:8788" @?= "HTTP://localhost:8788"
    ]

-- OpenRouter

openRouterTests :: TestTree
openRouterTests =
  testGroup
    "OpenRouter"
    [ testCase "每词元价格换成每百万词元价格；无效与负数用备用值" do
        let pricing = OpenRouterPricing (Just "0.000003") (Just "0.000015") (Just "-1") (Just "abc") Nothing []
        openRouterCost (Just pricing) @?= ModelCost 3 15 0 0 Nothing Nothing
        openRouterCost Nothing @?= zeroCost
    , testCase "按提示长度的覆盖变成分档，按时段的覆盖被跳过" do
        let overrides =
              [ OpenRouterPricingOverride (Just 200000) False (Just "0.000006") Nothing Nothing Nothing
              , OpenRouterPricingOverride (Just 100000) True (Just "0.000009") Nothing Nothing Nothing
              ]
            cost = openRouterCost (Just (OpenRouterPricing (Just "0.000003") (Just "0.000015") Nothing Nothing Nothing overrides))
        mcTiers cost @?= Just [ModelCostTier 200000 (ModelCost 6 15 0 0 Nothing Nothing)]
    , testCase "图像模型的图像输出价与文本输出价分开" do
        let cost = openRouterImageCost (Just (OpenRouterPricing (Just "0.0000005") (Just "0.000003") Nothing Nothing (Just "0.00006") []))
        (mcInput cost, mcOutput cost, mcImageOutput cost) @?= (0.5, 3, Just 60)
    , testCase "按 /models/user 把目录限制为密钥可用的聊天模型，并换上它的限制与价格" do
        let catalog = getAllBuiltinModels "openrouter"
        target <- case getBuiltinModels "openrouter" of
          (first : _) -> pure first
          [] -> assertFailure "OpenRouter 没有聊天模型"
        let body = A.object ["data" A..= [A.object ["id" A..= modelInfoId target, "context_length" A..= (0 :: Int), "top_provider" A..= A.object ["context_length" A..= (5000 :: Int), "max_completion_tokens" A..= A.Null], "pricing" A..= A.object ["prompt" A..= ("0.000001" :: Text)]], A.object ["no-id" A..= True]]]
        (fetch, recorded) <- fakeFetch 200 [] [BL.toStrict (A.encode body)]
        personalized <- personalizeOpenRouterCatalog fetch catalog (refreshContextWith (Just (apiKeyCredential "or-key")) (Just "https://us.openrouter.ai/api/v1/"))
        let chats = [m | AnyChat m <- personalized]
        modelIds chats @?= [modelInfoId target]
        case chats of
          [SomeModel m] -> do
            mfContextWindow (modelFields m) @?= 5000
            mfMaxTokens (modelFields m) @?= (\(SomeModel t) -> mfMaxTokens (modelFields t)) target
            mcInput (mfCost (modelFields m)) @?= 1
          _ -> assertFailure "应当只剩一个聊天模型"
        length [() | AnyImage _ <- personalized] @?= length (getBuiltinImageModels "openrouter")
        requests <- readIORef recorded
        map recordedUrl requests @?= ["https://us.openrouter.ai/api/v1/models/user"]
        map (lookup "authorization" . recordedHeaders) requests @?= [Just "Bearer or-key"]
    , testCase "端点拒绝密钥或不存在时目录原样返回；没有凭据时不发请求" do
        let catalog = getAllBuiltinModels "openrouter"
        forM_ [401, 403, 404] $ \status -> do
          (fetch, _) <- fakeFetch status [] [""]
          personalized <- personalizeOpenRouterCatalog fetch catalog (refreshContextWith (Just (apiKeyCredential "k")) Nothing)
          map modelTypeKey personalized @?= map modelTypeKey catalog
        (fetch, recorded) <- fakeFetch 200 [] ["{}"]
        _ <- personalizeOpenRouterCatalog fetch catalog (refreshContextWith Nothing Nothing)
        readIORef recorded >>= (@?= 0) . length
    ]
  where
    refreshContextWith credential baseUrl =
      RefreshModelsContext
        { refreshCredential = credential
        , refreshStored = Nothing
        , refreshPublish = \_ -> pure True
        , refreshAllowNetwork = True
        , refreshForce = False
        , refreshSignal = neverAborts
        , refreshBaseUrl = baseUrl
        }

-- 集合与提供商

collectionTests :: TestTree
collectionTests =
  testGroup
    "集合与提供商"
    [ testCase "混合 API 的提供商按模型的 API 分派" do
        calls <- newIORef []
        provider <-
          createProvider
            (createProviderOptions "mixed" noAuth (ChatByApi [someChatApi @'OpenAICompletions (recordingChat "completions" calls)] (Map.fromList [("api-b", recordingChat "b" calls)])))
              { cpModels = [AnyChat (SomeModel (completionsModel "mixed" "model-a")), AnyChat (SomeModel (customModel "api-b" "mixed" "model-b"))]
              }
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        _ <- completeSimple models (completionsModel "mixed" "model-a") userContext simpleRequest
        _ <- completeSimple models (customModel "api-b" "mixed" "model-b") userContext simpleRequest
        map fst <$> readIORef calls >>= (@?= ["completions:model-a", "b:model-b"])
    , testCase "没有实现的 API 的模型得到流错误" do
        calls <- newIORef []
        provider <- createProvider (createProviderOptions "mixed" noAuth (chatTable [someChatApi @'OpenAICompletions (recordingChat "a" calls)]))
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        result <- completeSimple models (customModel "api-ghost" "mixed" "model-x") userContext simpleRequest
        amStopReason result @?= StopError
        assertBool "错误消息" (maybe False ("no API implementation" `T.isInfixOf`) (amErrorMessage result))
    , testCase "提供商解析出的 env 并入流选项，显式的选项逐项优先" do
        calls <- newIORef []
        let auth = ApiKeyOnly (ApiKeyAuth "Test" Nothing Nothing (\_ -> pure (Just (AuthResult emptyModelAuth {authApiKey = Just "provider-key"} (Just (Map.fromList [("PROVIDER_ONLY", "provider"), ("SHARED", "provider")])) Nothing))))
        provider <- createProvider (createProviderOptions "env-provider" auth (chatTable [someChatApi @'OpenAICompletions (recordingChat "a" calls)]))
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        let request = simpleStreamOptions {streamBase = defaultRequestOptions {prApiKey = Just "request-key", prEnv = Just (Map.fromList [("REQUEST_ONLY", "request"), ("SHARED", "request")])}}
        _ <- completeSimple models (completionsModel "env-provider" "m") userContext (plainRequest request)
        recorded <- map snd <$> readIORef calls
        map chatApiKey recorded @?= [Just "request-key"]
        map chatEnv recorded @?= [Just (Map.fromList [("PROVIDER_ONLY", "provider"), ("REQUEST_ONLY", "request"), ("SHARED", "request")])]
    , testCase "至少要有一种操作的实现" do
        forM_ [NoChat, ChatByApi [] Map.empty] $ \chat -> do
          result <- tryModelsError (createProvider (createProviderOptions "empty" noAuth chat))
          assertBool "应当拒绝" (maybe False ("at least one of \"api\", \"images\", or \"classifiers\"" `T.isInfixOf`) result)
    , testCase "登记、替换与删除提供商" do
        models <- createModels defaultCreateModelsOptions
        first <- createProvider (createProviderOptions "p" noAuth (chatTable [someChatApi @'OpenAICompletions idleChat])) {cpName = Just "First"}
        second <- createProvider (createProviderOptions "p" noAuth (chatTable [someChatApi @'OpenAICompletions idleChat])) {cpName = Just "Second"}
        setProvider models first
        setProvider models second
        map providerName <$> getProviders models >>= (@?= ["Second"])
        deleteProvider models "p"
        getProviders models >>= (@?= 0) . length
    , testCase "动态提供商：抓到的模型按（类型，id）覆盖基线并持久化，之后不访问网络也能恢复" do
        fetches <- newIORef (0 :: Int)
        store <- newInMemoryModelsStore
        let chat modelId = AnyChat (SomeModel (completionsModel "dyn" modelId))
            baseline = [chat "static", AnyImage (imageModel "dyn" "static")]
            fetched =
              [ chat "static" `withName` "Old static"
              , chat "dynamic" `withName` "Old dynamic"
              , chat "another"
              , chat "dynamic" `withName` "New dynamic"
              , chat "static" `withName` "New static"
              ]
            options =
              (createProviderOptions "dyn" noAuth (chatTable [someChatApi @'OpenAICompletions idleChat]))
                { cpModels = baseline
                , cpFetchModels = Just (\_ -> modifyIORef' fetches (+ 1) >> pure fetched)
                }
            checkCatalog collection = do
              entries <- getAllModels collection (Just "dyn")
              map modelTypeKey entries @?= [(Chat, "static"), (Image, "static"), (Chat, "dynamic"), (Chat, "another")]
              fmap modelInfoName <$> getModel collection "dyn" "static" >>= (@?= Just "New static")
              fmap modelInfoName <$> getModel collection "dyn" "dynamic" >>= (@?= Just "New dynamic")
        models <- createModels defaultCreateModelsOptions {cmModelsStore = Just store}
        createProvider options >>= setProvider models
        _ <- refresh models defaultRefreshOptions {refreshProviders = Just ["dyn"]}
        checkCatalog models
        restored <- createModels defaultCreateModelsOptions {cmModelsStore = Just store}
        createProvider options >>= setProvider restored
        _ <- refresh restored defaultRefreshOptions {refreshProviders = Just ["dyn"], refreshAllowNetworkOption = False}
        checkCatalog restored
        readIORef fetches >>= (@?= 1)
    , testCase "同一提供商里同 id 的聊天与分类模型分开存放" do
        provider <-
          createProvider
            (createProviderOptions "test" noAuth (chatTable [someChatApi @'OpenAICompletions idleChat]))
              { cpModels = [AnyChat (SomeModel (completionsModel "test" "shared")), AnyClassifier (classifierModel "test" "shared")]
              , cpClassifiers = Map.fromList [("test-classifier", ClassifierApi' (\model _ _ -> pure (ClassifierResult (clfApi model) (clfProvider model) (clfId model) [("approved", BoolAnswer 0.9)] Nothing Nothing ResultStop Nothing 0)))]
              }
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        getModel models "test" "shared" >>= assertBool "聊天模型" . isJust
        getModelsOfType ClassifierKind models Nothing >>= (@?= [classifierModel "test" "shared"])
        getAllModels models Nothing >>= (@?= 2) . length
        result <- classify models (classifierModel "test" "shared") classifierContext (plainRequest classifierOptions)
        crAnswers result @?= [("approved", BoolAnswer 0.9)]
    , testCase "没有图像输入的分类模型在调用提供商之前拒绝图片" do
        called <- newIORef (0 :: Int)
        provider <-
          createProvider
            (createProviderOptions "test" noAuth NoChat)
              { cpModels = [AnyClassifier (classifierModel "test" "text-only")]
              , cpClassifiers = Map.fromList [("test-classifier", ClassifierApi' (\model _ _ -> modifyIORef' called (+ 1) >> pure (ClassifierResult (clfApi model) (clfProvider model) (clfId model) [] Nothing Nothing ResultStop Nothing 0)))]
              }
        models <- createModels defaultCreateModelsOptions
        setProvider models provider
        rejected <- classify models (classifierModel "test" "text-only") classifierContext {ccImages = [ImageContent "aW1hZ2U=" "image/png"]} (plainRequest classifierOptions)
        crErrorMessage rejected @?= Just "Model test/text-only does not accept image input"
        accepted <- classify models (classifierModel "test" "text-only") classifierContext (plainRequest classifierOptions)
        crStopReason accepted @?= ResultStop
        readIORef called >>= (@?= 1)
    , testCase "未知提供商与缺少实现的图像请求返回出错的结果" do
        models <- createModels defaultCreateModelsOptions
        ghost <- generateImages models (imageModel "ghost" "m") (ImagesContext []) (plainRequest imagesOptions)
        aiStopReason ghost @?= ResultError
        assertBool "未知提供商" (maybe False ("Unknown provider: ghost" `T.isInfixOf`) (aiErrorMessage ghost))
        createProvider (createProviderOptions "chat-only" noAuth (chatTable [someChatApi @'OpenAICompletions idleChat])) {cpModels = [AnyImage (imageModel "chat-only" "i")]} >>= setProvider models
        unsupported <- generateImages models (imageModel "chat-only" "i") (ImagesContext []) (plainRequest imagesOptions)
        assertBool "不支持图像" (maybe False ("does not support image generation" `T.isInfixOf`) (aiErrorMessage unsupported))
    ]
  where
    chatTable table = ChatByApi table Map.empty
    imagesOptions = ImagesOptions defaultRequestOptions Nothing Nothing Nothing Nothing
    withName (AnyChat (SomeModel m)) name = AnyChat (SomeModel (mapModelFields (\fields -> fields {mfName = name}) m))
    withName other _ = other
    tryModelsError action = do
      outcome <- try action
      pure (either (Just . modelsErrorMessage) (const Nothing) (outcome :: Either ModelsError Provider))

-- 缓存预热

cacheWarmingTests :: TestTree
cacheWarmingTests =
  testGroup
    "缓存预热"
    [ testCase "在寿命的 90% 处刷新，至少留出十秒" do
        getCacheWarmingDelayMs 10_000 @?= Nothing
        getCacheWarmingDelayMs 300_000 @?= Just 270_000
        getCacheWarmingDelayMs 20_000 @?= Just 10_000
    , testCase "缓存寿命取自模型的 promptCache 与保留档" do
        opus <- maybe (assertFailure "没有模型") pure (getBuiltinModelOf @'AnthropicMessages "github-copilot" "claude-opus-5.5")
        getPromptCacheTtlMs opus (Just simpleStreamOptions {streamCacheRetention = Just CacheShort}) >>= (@?= Just 300_000)
        getPromptCacheTtlMs opus (Just simpleStreamOptions {streamCacheRetention = Just CacheLong}) >>= (@?= Just 3_600_000)
        getPromptCacheTtlMs opus (Just simpleStreamOptions {streamCacheRetention = Just CacheNone}) >>= (@?= Nothing)
        getPromptCacheTtlMs opus (Just simpleStreamOptions {streamBase = defaultRequestOptions {prEnv = Just (Map.singleton "PI_CACHE_RETENTION" "long")}}) >>= (@?= Just 3_600_000)
    , testCase "基于预算思考的 Anthropic 请求不能重放" do
        let anthropic compat = KnownModel WAnthropicMessages compat (fieldsOf "anthropic" "claude")
            reasoning = Just simpleStreamOptions {streamExtra = (streamExtra simpleStreamOptions) {seReasoning = Just TLHigh}}
        isCacheWarmingReplayable (anthropic Nothing) Nothing @?= True
        isCacheWarmingReplayable (anthropic Nothing) reasoning @?= False
        isCacheWarmingReplayable (completionsModel "p" "m") reasoning @?= True
        adaptive <- maybe (assertFailure "没有自适应思考的模型") pure (getBuiltinModelOf @'AnthropicMessages "fireworks" "accounts/fireworks/models/deepseek-v4p1-flash")
        isCacheWarmingReplayable adaptive reasoning @?= True
    , testCase "刷新是否划算" do
        let priced = mapModelFields (\fields -> fields {mfCost = ModelCost 3 15 0.3 3.75 Nothing Nothing}) (completionsModel "p" "m")
            streaming = evaluateCacheWarming priced 100_000 Streaming
            idle = evaluateCacheWarming priced 100_000 Idle
        decisionAction streaming @?= Warm
        decisionEconomicsAvailable streaming @?= True
        abs (decisionMissCost streaming - 0.345) < 1e-9 @? "missCost"
        decisionAction idle @?= Stop
        decisionEconomicsAvailable (evaluateCacheWarming (completionsModel "p" "m") 100_000 Idle) @?= False
    , testCase "刷新的选项：一个词元、不重试、不续接" do
        let options = getCacheWarmingRequestOptions simpleStreamOptions neverAborts
        streamMaxTokens options @?= Just 1
        streamDisableContinuation options @?= Just True
        prMaxRetries (streamBase options) @?= Just 0
    ]
