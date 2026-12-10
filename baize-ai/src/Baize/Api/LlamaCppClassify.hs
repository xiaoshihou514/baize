-- 分类 API，对应上游 api/llama-cpp-classify.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.LlamaCppClassify (llamaCppClassifyApi) where

import Baize.Provider (ClassifierApi' (..))
import Baize.Results (classifierErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 分类的实现。
llamaCppClassifyApi :: ClassifierApi'
llamaCppClassifyApi = ClassifierApi' (\model _ _ -> classifierErrorResult model ResultError "The llama-cpp-classify.ts classifier API is not migrated yet")
