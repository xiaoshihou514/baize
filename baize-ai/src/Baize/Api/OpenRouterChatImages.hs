-- 图像生成 API，对应上游 api/openrouter-chat-images.ts。尚未迁移：这是约定好名字与类型的桩。
module Baize.Api.OpenRouterChatImages (openRouterChatImagesApi) where

import Baize.Provider (ImagesApi (..))
import Baize.Results (imageErrorResult)
import Baize.Types (ResultStopReason (..))

-- | 图像生成的实现。
openRouterChatImagesApi :: ImagesApi
openRouterChatImagesApi = ImagesApi (\model _ _ -> imageErrorResult model ResultError "The openrouter-chat-images.ts image API is not migrated yet")
