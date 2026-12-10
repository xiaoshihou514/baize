-- 内置目录的嵌入与解码。
module Baize.Test.CatalogTests (tests) where

import Baize.Catalog
import Baize.Types
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "内置目录"
    [ testCase "嵌入的目录能解码，提供商与模型数量与发布的目录一致" do
        length builtinCatalogProviders @?= 44
        length (concatMap snd builtinCatalog) @?= 1893
    , testCase "按提供商取聊天模型" do
        let ids = map modelInfoId (builtinChatModelsOf "anthropic")
        assertBool "anthropic 有 claude-sonnet-4-6" ("claude-sonnet-4-6" `elem` ids)
        null (builtinModelsOf "no-such-provider") @?= True
    ]
