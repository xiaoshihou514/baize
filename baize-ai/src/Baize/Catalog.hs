{-# LANGUAGE TemplateHaskell #-}

-- 内置模型目录：编译时嵌入 data/models.json（pi.dev 发布的目录），对应上游 models.generated.ts
-- 与 providers/*.models.ts 的静态数据。
--
-- 目录在第一次使用时解码一次。解码失败是构建产物的问题，不是运行时的条件：测试会覆盖它，
-- 运行时遇到就以 ModelsError model_source 失败，而不是悄悄给出空目录。
module Baize.Catalog
  ( builtinCatalog
  , builtinCatalogProviders
  , builtinModelsOf
  , builtinChatModelsOf
  ) where

import Baize.Codec (decodeModelCatalog)
import Baize.Errors (ModelsErrorCode (..), modelsError)
import Baize.Types
import Control.Exception (throw)
import qualified Data.ByteString as B
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import qualified Data.Text as T

-- 嵌入的目录字节。
catalogBytes :: B.ByteString
catalogBytes = $(makeRelativeToProject "data/models.json" >>= embedFile)

-- | 整份内置目录：按文件里的顺序给出提供商与它的各类型模型。
builtinCatalog :: [(Text, [AnyModel])]
builtinCatalog = case decodeModelCatalog catalogBytes of
  Right catalog -> catalog
  Left err -> throw (modelsError ErrModelSource ("Built-in model catalog is invalid: " <> T.pack err))
{-# NOINLINE builtinCatalog #-}

-- | 目录里的提供商 id，按文件顺序。
builtinCatalogProviders :: [Text]
builtinCatalogProviders = map fst builtinCatalog

-- | 一个提供商的全部内置模型；没有这个提供商时为空。
builtinModelsOf :: Text -> [AnyModel]
builtinModelsOf providerId = maybe [] id (lookup providerId builtinCatalog)

-- | 一个提供商的内置聊天模型。
builtinChatModelsOf :: Text -> [SomeModel]
builtinChatModelsOf providerId = [model | AnyChat model <- builtinModelsOf providerId]
