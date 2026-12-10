-- OpenAI 的 prompt_cache_key 长度上限，对应上游 api/openai-prompt-cache.ts。
module Baize.Api.Shared.OpenAIPromptCache
  ( openAIPromptCacheKeyMaxLength
  , clampOpenAIPromptCacheKey
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | prompt_cache_key 的最大长度（码点数）。
openAIPromptCacheKeyMaxLength :: Int
openAIPromptCacheKeyMaxLength = 64

-- | 截断到上限。按码点计数，与上游的 Array.from 一致。
clampOpenAIPromptCacheKey :: Maybe Text -> Maybe Text
clampOpenAIPromptCacheKey = fmap (T.take openAIPromptCacheKeyMaxLength)
