-- 分类 API，对应上游 api/typesafe-system-one.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.TypesafeSystemOne (typesafeSystemOneApi) where

import Baize.Provider (ClassifierApi' (..))
import Baize.Results (classifierErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 分类的实现。
typesafeSystemOneApi :: ClassifierApi'
typesafeSystemOneApi = ClassifierApi' (\model _ _ -> classifierErrorResult model ResultError "The typesafe-system-one.ts classifier API is not migrated yet")
