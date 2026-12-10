-- 分类 API，对应上游 api/openai-decisions.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenAIDecisions (openAIDecisionsApi) where

import Baize.Provider (ClassifierApi' (..))
import Baize.Results (classifierErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 分类的实现。
openAIDecisionsApi :: ClassifierApi'
openAIDecisionsApi = ClassifierApi' (\model _ _ -> classifierErrorResult model ResultError "The openai-decisions.ts classifier API is not migrated yet")
