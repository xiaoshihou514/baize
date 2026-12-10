-- 内置目录的嵌入与解码，以及整份目录的不变量。
module Baize.Test.CatalogTests (tests) where

import Baize.Catalog
import Baize.ModelSchema (Modality (..))
import Baize.Provider (Provider (..))
import Baize.Providers.All (builtinProviders)
import Baize.Types
import Control.Monad (forM_)
import Data.List (sort)
import qualified Data.Set as Set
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
    ]
  where
    allEntries = concatMap snd builtinCatalog
    entryLabel entry = T.unpack (modelInfoProvider entry <> "/" <> modelInfoId entry)
