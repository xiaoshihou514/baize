{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskell #-}

-- 内置模型目录：编译时嵌入的 pi.dev 目录 data/models.json，对应上游 models.generated.ts、
-- providers/all.ts 的静态读取函数、model-catalog.ts 的按类型展开与 image-models.ts 的兼容读取。
--
-- 目录在第一次使用时解码一次。解码失败是构建产物的问题，不是运行时的条件：『decodeBuiltinCatalog』
-- 给出错误，测试检查它；运行时读取目录遇到它就以 ModelsError model_source 失败，而不是悄悄给出空目录。
--
-- 与上游的差异：上游的读取函数按提供商与模型 id 的字面量类型给出具体的 API 类型；这里用
-- 『getBuiltinModelOf』在运行时收窄到调用方指定的 API，对不上时返回 Nothing。
module Baize.Catalog
  ( -- * 整份目录
    decodeBuiltinCatalog
  , builtinCatalog
  , builtinCatalogProviders
  , builtinModelsOf
  , builtinChatModelsOf
  , getBuiltinProviders
    -- * 按提供商读取
  , getAllBuiltinModels
  , getBuiltinModelsOfType
  , getBuiltinModels
  , getBuiltinImageModels
  , getBuiltinClassifierModels
    -- * 按提供商与 id 读取
  , getBuiltinModel
  , getBuiltinModelOf
  , getBuiltinImageModel
  , getBuiltinClassifierModel
    -- * 按类型展开
  , flattenModelCatalog
    -- * 图像模型的兼容读取（image-models.ts）
  , getImageProviders
  , getImageModels
  , getImageModel
  ) where

import Baize.Api (KnownApi)
import Baize.Codec (decodeModelCatalog)
import Baize.Errors (ModelsErrorCode (..), modelsError)
import Baize.Models (ModelKind (..))
import Baize.Types
import Control.Exception (throw)
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- 嵌入的目录字节。
catalogBytes :: ByteString
catalogBytes = $(makeRelativeToProject "data/models.json" >>= embedFile)

-- | 解码嵌入的目录：提供商按文件顺序，每个提供商的模型按数组顺序。失败时给出出错的位置。
decodeBuiltinCatalog :: Either String [(Text, [AnyModel])]
decodeBuiltinCatalog = decodeModelCatalog catalogBytes
{-# NOINLINE decodeBuiltinCatalog #-}

-- | 整份内置目录：按文件里的顺序给出提供商与它的各类型模型。解码失败时求值抛出 ModelsError model_source。
builtinCatalog :: [(Text, [AnyModel])]
builtinCatalog = case decodeBuiltinCatalog of
  Right catalog -> catalog
  Left err -> throw (modelsError ErrModelSource ("Built-in model catalog is invalid: " <> T.pack err))
{-# NOINLINE builtinCatalog #-}

-- | 目录里的提供商 id，按文件顺序。
builtinCatalogProviders :: [Text]
builtinCatalogProviders = map fst builtinCatalog

-- | 一个提供商的全部内置条目，按文件顺序；没有这个提供商时为空。
builtinModelsOf :: Text -> [AnyModel]
builtinModelsOf providerId = maybe [] id (lookup providerId builtinCatalog)

-- | 一个提供商的内置聊天模型，按文件顺序。
builtinChatModelsOf :: Text -> [SomeModel]
builtinChatModelsOf providerId = [model | AnyChat model <- builtinModelsOf providerId]

-- 一个提供商展开后的三种模型。
data ProviderCatalog = ProviderCatalog [SomeModel] [ImageModel] [ClassifierModel]

-- 按提供商 id 索引、已经按类型展开的目录。读取在热路径上，所以只展开一次。
catalogIndex :: Map.Map Text ProviderCatalog
catalogIndex =
  Map.fromList
    [ (provider, ProviderCatalog (flattenModelCatalog ChatKind entries) (flattenModelCatalog ImageKind entries) (flattenModelCatalog ClassifierKind entries))
    | (provider, entries) <- builtinCatalog
    ]
{-# NOINLINE catalogIndex #-}

-- | 目录里的提供商 id，按目录顺序。只有动态目录的提供商（例如自定义的 Radius 网关）不在其中。
getBuiltinProviders :: [Text]
getBuiltinProviders = builtinCatalogProviders

-- 取出某一种模型。
ofKind :: ModelKind m -> AnyModel -> Maybe m
ofKind ChatKind (AnyChat model) = Just model
ofKind ImageKind (AnyImage model) = Just model
ofKind ClassifierKind (AnyClassifier model) = Just model
ofKind _ _ = Nothing

-- | 把一组条目展开成某一类型的模型，按 id 去重：同 id 的后一个条目替换前一个，位置不变。
-- 对应上游 model-catalog.ts 的 flattenModelCatalog（Object.fromEntries 的语义）。
flattenModelCatalog :: IsModel m => ModelKind m -> [AnyModel] -> [m]
flattenModelCatalog kind entries =
  let typed = mapMaybe (ofKind kind) entries
      lastById = Map.fromList [(modelInfoId model, model) | model <- typed]
      firstOccurrences = go Map.empty typed
      go _ [] = []
      go seen (model : rest)
        | Map.member (modelInfoId model) seen = go seen rest
        | otherwise = modelInfoId model : go (Map.insert (modelInfoId model) () seen) rest
   in mapMaybe (`Map.lookup` lastById) firstOccurrences

-- | 一个提供商的某一类型的内置模型。未知的提供商返回空列表。
getBuiltinModelsOfType :: ModelKind m -> Text -> [m]
getBuiltinModelsOfType kind provider = case Map.lookup provider catalogIndex of
  Nothing -> []
  Just (ProviderCatalog chats images classifiers) -> case kind of
    ChatKind -> chats
    ImageKind -> images
    ClassifierKind -> classifiers

-- | 一个提供商的内置聊天模型。
getBuiltinModels :: Text -> [SomeModel]
getBuiltinModels = getBuiltinModelsOfType ChatKind

-- | 一个提供商的内置图像模型。
getBuiltinImageModels :: Text -> [ImageModel]
getBuiltinImageModels = getBuiltinModelsOfType ImageKind

-- | 一个提供商的内置分类模型。
getBuiltinClassifierModels :: Text -> [ClassifierModel]
getBuiltinClassifierModels = getBuiltinModelsOfType ClassifierKind

-- | 一个提供商的全部内置模型：先聊天，再图像，最后分类。
getAllBuiltinModels :: Text -> [AnyModel]
getAllBuiltinModels provider =
  map AnyChat (getBuiltinModels provider)
    ++ map AnyImage (getBuiltinImageModels provider)
    ++ map AnyClassifier (getBuiltinClassifierModels provider)

-- 按 id 找一个某类型的模型。
findOfType :: IsModel m => ModelKind m -> Text -> Text -> Maybe m
findOfType kind provider modelId = find ((== modelId) . modelInfoId) (getBuiltinModelsOfType kind provider)

-- | 按提供商与 id 读一个内置聊天模型。
getBuiltinModel :: Text -> Text -> Maybe SomeModel
getBuiltinModel = findOfType ChatKind

-- | 按提供商与 id 读一个内置聊天模型，并收窄到指定的 API；API 不符时为 Nothing。
getBuiltinModelOf :: KnownApi api => Text -> Text -> Maybe (Model api)
getBuiltinModelOf provider modelId = getBuiltinModel provider modelId >>= narrowApi

-- | 按提供商与 id 读一个内置图像模型。
getBuiltinImageModel :: Text -> Text -> Maybe ImageModel
getBuiltinImageModel = findOfType ImageKind

-- | 按提供商与 id 读一个内置分类模型。
getBuiltinClassifierModel :: Text -> Text -> Maybe ClassifierModel
getBuiltinClassifierModel = findOfType ClassifierKind

-- | 至少有一个内置图像模型的提供商（已弃用的静态读取，新代码用集合的按类型读取）。
getImageProviders :: [Text]
getImageProviders = filter (not . null . getBuiltinImageModels) getBuiltinProviders

-- | 一个提供商的内置图像模型（已弃用的静态读取）。
getImageModels :: Text -> [ImageModel]
getImageModels = getBuiltinImageModels

-- | 按提供商与 id 读一个内置图像模型（已弃用的静态读取）。
getImageModel :: Text -> Text -> Maybe ImageModel
getImageModel = getBuiltinImageModel
