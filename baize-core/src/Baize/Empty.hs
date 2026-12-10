{-# LANGUAGE UndecidableInstances #-}
-- 字段全部是 Maybe 的记录的默认值：每个字段都是 Nothing。
--
-- 兼容性设置与各 API 的专属选项都是这种形状，所以它们的"全默认值"由泛型表示
-- 自动给出，新增字段时不需要记得去改默认值。
module Baize.Empty (Empty (..)) where

import GHC.Generics

-- | 有一个"什么也没设置"的值的类型。
class Empty a where
  emptyValue :: a

instance (Generic a, GEmpty (Rep a)) => Empty a where
  emptyValue = to gEmpty

class GEmpty f where
  gEmpty :: f x

instance GEmpty U1 where
  gEmpty = U1

instance GEmpty f => GEmpty (M1 i c f) where
  gEmpty = M1 gEmpty

instance (GEmpty a, GEmpty b) => GEmpty (a :*: b) where
  gEmpty = gEmpty :*: gEmpty

instance GEmpty (K1 i (Maybe a)) where
  gEmpty = K1 Nothing

-- 字段本身是一个有默认值的记录（例如 Azure 的选项里嵌着 Responses 的选项）。
instance {-# OVERLAPPABLE #-} Empty a => GEmpty (K1 i a) where
  gEmpty = K1 emptyValue
