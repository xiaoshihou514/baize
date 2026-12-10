-- 分类 API，对应上游 api/pi-decision.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.PiDecision (piDecisionApi) where

import Baize.Provider (ClassifierApi' (..))
import Baize.Results (classifierErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 分类的实现。
piDecisionApi :: ClassifierApi'
piDecisionApi = ClassifierApi' (\model _ _ -> classifierErrorResult model ResultError "The pi-decision.ts classifier API is not migrated yet")
