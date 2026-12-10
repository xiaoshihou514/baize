-- 分类 API，对应上游 api/cloudflare-workers-ai-system-one.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.CloudflareWorkersAISystemOne (cloudflareWorkersAISystemOneApi) where

import Baize.Provider (ClassifierApi' (..))
import Baize.Results (classifierErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 分类的实现。
cloudflareWorkersAISystemOneApi :: ClassifierApi'
cloudflareWorkersAISystemOneApi = ClassifierApi' (\model _ _ -> classifierErrorResult model ResultError "The cloudflare-workers-ai-system-one.ts classifier API is not migrated yet")
