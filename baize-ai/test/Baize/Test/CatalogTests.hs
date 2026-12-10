-- 内置目录的嵌入与解码，以及整份目录的不变量。
module Baize.Test.CatalogTests (tests) where

import Baize.Api (ApiKind (..))
import Baize.Catalog
import Baize.Codec (decodeModelCatalog, encodeModelCatalog)
import Baize.Compat
import Baize.ModelSchema
import Baize.Provider (Provider (..))
import Baize.Providers.All (builtinProviders)
import Baize.Types
import Control.Monad (forM_)
import Data.Aeson (Value (..), toJSON)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.List (find, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "内置目录"
    [ testCase "嵌入的目录能解码，提供商与模型数量与发布的目录一致" do
        either assertFailure (const (pure ())) decodeBuiltinCatalog
        length builtinCatalogProviders @?= 44
        length allEntries @?= 1893
        let count kind = length (filter ((== kind) . modelInfoType) allEntries)
        (count Chat, count Image, count Classifier) @?= (1703, 86, 104)
    , testCase "按提供商取聊天模型" do
        let ids = map modelInfoId (builtinChatModelsOf "anthropic")
        assertBool "anthropic 有 claude-sonnet-4-6" ("claude-sonnet-4-6" `elem` ids)
        null (builtinModelsOf "no-such-provider") @?= True
    , testCase "每个条目的 provider 与所在分组一致" do
        forM_ builtinCatalog \(provider, entries) ->
          forM_ entries \entry -> assertEqual (entryLabel entry) provider (modelInfoProvider entry)
    , testCase "同一提供商里类型与 id 都相同的条目不重复，按类型展开不丢条目" do
        forM_ builtinCatalog \(provider, entries) -> do
          let keys = [(modelInfoType entry, modelInfoId entry) | entry <- entries]
          assertEqual (T.unpack provider) (length keys) (Set.size (Set.fromList keys))
          assertEqual (T.unpack provider) (length entries) (length (getAllBuiltinModels provider))
    , testCase "聊天模型的上下文窗口与输出上限为正，分类模型的上下文窗口为正，图像模型输出图像" do
        forM_ allEntries \entry -> case entry of
          AnyChat (SomeModel model) -> do
            let fields = modelFields model
            assertBool (entryLabel entry) (mfContextWindow fields > 0 && mfMaxTokens fields > 0)
          AnyClassifier model -> assertBool (entryLabel entry) (clfContextWindow model > 0)
          AnyImage model -> assertBool (entryLabel entry) (ImageModality `elem` imgOutput model)
    , testCase "只有 Azure 的条目可以没有 baseUrl" do
        let missing = Set.fromList [modelInfoProvider entry | entry <- allEntries, T.null (modelInfoBaseUrl entry)]
        assertBool (show missing) (missing `Set.isSubsetOf` Set.fromList ["azure"])
    , testCase "除需要应用自带客户端的 google-ai-ultra 外，每个目录提供商都有内置提供商" do
        providers <- builtinProviders
        sort (map providerId providers) @?= sort (filter (/= "google-ai-ultra") builtinCatalogProviders)
    , catalogCodecTests
    ]
  where
    allEntries = concatMap snd builtinCatalog
    entryLabel entry = T.unpack (modelInfoProvider entry <> "/" <> modelInfoId entry)

findModel :: Text -> Text -> [(Text, [AnyModel])] -> IO AnyModel
findModel provider mid catalog =
  case lookup provider catalog >>= find ((== mid) . modelInfoId) of
    Just model -> pure model
    Nothing -> assertFailure ("目录里没有 " <> T.unpack provider <> "/" <> T.unpack mid)

chatOf :: AnyModel -> IO SomeModel
chatOf (AnyChat model) = pure model
chatOf other = assertFailure ("不是聊天模型：" <> show other)

-- | 去掉目录里 Haskell 模型没有的字段，得到编码结果应当等于的值。
stripIgnored :: Value -> Value
stripIgnored (Object o) =
  Object
    . adjustKey dropPerImage "cost"
    . adjustKey dropForeignCompat "compat"
    . foldr (KeyMap.delete . Key.fromText) o
    $ ["enabled", "free", "lab", "providers"]
  where
    dropPerImage (Object cost) = Object (KeyMap.delete "perImage" cost)
    dropPerImage other = other
    -- openai-responses 的目录条目偶有 supportsReasoningEffort，它只属于 Chat Completions 的兼容性。
    dropForeignCompat (Object compat)
      | KeyMap.lookup "api" o /= Just (String "openai-completions") = Object (KeyMap.delete "supportsReasoningEffort" compat)
    dropForeignCompat other = other
stripIgnored other = other

adjustKey :: (Value -> Value) -> A.Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustKey f name o = maybe o (\value -> KeyMap.insert name (f value) o) (KeyMap.lookup name o)

catalogCodecTests :: TestTree
catalogCodecTests =
  testGroup
    "目录的编解码"
    [ testCase "提供商保持文件顺序" do
        take 1 builtinCatalogProviders @?= ["amazon-bedrock"]
        take 1 (reverse builtinCatalogProviders) @?= ["zai-coding-cn"]
    , testCase "每个条目编码后等于原文去掉忽略的字段" do
        raw <- B.readFile "data/models.json" >>= either (assertFailure . ("目录不是合法的 JSON：" <>)) pure . A.eitherDecodeStrict
        let entries provider = case KeyMap.lookup (Key.fromText provider) raw of
              Just (Array items) -> toList items
              _ -> []
            mismatches =
              [ (provider, modelInfoId model, toJSON model, stripIgnored original)
              | (provider, models) <- builtinCatalog
              , (model, original) <- zip models (entries provider)
              , toJSON model /= stripIgnored original
              ]
        assertBool ("不一致的条目：" <> show (take 3 mismatches)) (null mismatches)
        assertBool "toEncoding 与 toJSON 一致" (all (\model -> A.decode (A.encode model) == Just (toJSON model)) (concatMap snd builtinCatalog))
    , testCase "整份目录编码再解码不变" do
        let encoded = encodeModelCatalog builtinCatalog
        reread <- either (assertFailure . ("再次解码失败：" <>)) pure (decodeModelCatalog (BL.toStrict encoded))
        map fst reread @?= builtinCatalogProviders
        encodeModelCatalog reread @?= encoded
    , testCase "anthropic/claude-sonnet-4-6 的关键字段" do
        some <- findModel "anthropic" "claude-sonnet-4-6" builtinCatalog >>= chatOf
        model <- maybe (assertFailure "应为 anthropic-messages 模型") pure (narrowApi @'AnthropicMessages some)
        let fields = modelFields model
        mfContextWindow fields @?= 1_000_000
        mfMaxTokens fields @?= 128_000
        mfReasoning fields @?= True
        mfInput fields @?= [TextModality, ImageModality]
        (anForceAdaptiveThinking =<< modelCompat model) @?= Just True
        (anSupportsStrictTools =<< modelCompat model) @?= Just True
        mfThinkingLevelMap fields @?= Just (M.fromList [(MTLLevel TLMax, Just "max")])
        mfPromptCache fields @?= Just (ModelPromptCache (Just 300) (Just 3600))
        (maxRequestBytes =<< mfInputLimits fields) @?= Just 33_554_432
        mfCost fields @?= ModelCost 3 15 0.3 3.75 Nothing Nothing
    , testCase "价格档" do
        model <- findModel "anthropic" "claude-haiku-5-5" builtinCatalog
        mcTiers (modelInfoCost model) @?= Just [ModelCostTier 100_000 (ModelCost 0.5 2.5 0.05 0.625 Nothing Nothing)]
    , testCase "Chat Completions 的兼容性与聊天模板变量" do
        some <- findModel "baseten" "zai-org/GLM-5.2" builtinCatalog >>= chatOf
        compat <- maybe (assertFailure "应有 compat") pure (narrowApi @'OpenAICompletions some >>= modelCompat)
        ocThinkingFormat compat @?= Just FormatBaseten
        ocMaxTokensField compat @?= Just MaxTokens
        ocSupportsStore compat @?= Just False
        ocChatTemplateArgs compat @?= Just (M.fromList [("enable_thinking", KwargVar VarThinkingEnabled Nothing)])
    , testCase "Anthropic 的回退模型" do
        some <- findModel "anthropic" "claude-fable-5" builtinCatalog >>= chatOf
        fallbacks <- maybe (assertFailure "应有回退模型") pure (narrowApi @'AnthropicMessages some >>= modelCompat >>= anAllowedFallbackModels)
        map afmModel fallbacks @?= ["claude-opus-4-8", "claude-opus-5"]
        map afmCost (take 1 fallbacks) @?= [ModelCost 5 25 0.5 6.25 Nothing Nothing]
    , testCase "思考等级映射里的 null 表示不支持" do
        some <- findModel "radius" "balanced" builtinCatalog >>= chatOf
        withSomeModel some modelApiText @?= "pi-messages"
        let levels = withSomeModel some (mfThinkingLevelMap . modelFields)
        (M.lookup MTLOff =<< levels) @?= Just Nothing
        (M.lookup (MTLLevel TLLow) =<< levels) @?= Just (Just "low")
        (M.lookup (MTLLevel TLMax) =<< levels) @?= Just Nothing
    , testCase "图像模型与分类器模型" do
        image <- findModel "radius" "flux-3-1-image" builtinCatalog
        case image of
          AnyImage m -> do
            imgApi m @?= PiImage
            imgOutput m @?= [ImageModality]
            mcImageOutput (imgCost m) @?= Just 1.8
          other -> assertFailure ("应为图像模型：" <> show other)
        classifier <- findModel "baseten" "decision-models/baseten-bison-latest" builtinCatalog
        case classifier of
          AnyClassifier m -> do
            clfApi m @?= TypesafeSystemOne
            clfContextWindow m @?= 135_168
            clfCompat m @?= Just (SystemOneCompat (Just ImageInputStateImageUrls) (Just False))
          other -> assertFailure ("应为分类器模型：" <> show other)
    , testCase "请求头" do
        let withHeaders = filter (not . null . modelInfoHeaders) (concatMap snd builtinCatalog)
        length withHeaders @?= 47
        assertBool "github-copilot 的模型带 User-Agent" $
          any (\m -> modelInfoProvider m == "github-copilot" && any ((== "User-Agent") . fst) (modelInfoHeaders m)) withHeaders
    ]
