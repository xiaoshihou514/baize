-- 图像生成 API，对应上游 api/pi-image.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.PiImage (piImageApi) where

import Baize.Provider (ImagesApi (..))
import Baize.Results (imageErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 图像生成的实现。
piImageApi :: ImagesApi
piImageApi = ImagesApi (\model _ _ -> imageErrorResult model ResultError "The pi-image.ts image API is not migrated yet")
