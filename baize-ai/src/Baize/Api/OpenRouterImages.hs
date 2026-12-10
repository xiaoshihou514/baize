-- 图像生成 API，对应上游 api/openrouter-images.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenRouterImages (openRouterImagesApi) where

import Baize.Provider (ImagesApi (..))
import Baize.Results (imageErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 图像生成的实现。
openRouterImagesApi :: ImagesApi
openRouterImagesApi = ImagesApi (\model _ _ -> imageErrorResult model ResultError "The openrouter-images.ts image API is not migrated yet")
