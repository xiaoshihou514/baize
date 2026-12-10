-- Responses 系列（OpenAI、Azure、Codex）共用的部分，对应上游 api/openai-responses-shared.ts。
-- 输入与工具的转换在 "Baize.Api.OpenAIResponses.Convert"，流事件处理在
-- "Baize.Api.OpenAIResponses.Stream"；这里把两者一起导出。
module Baize.Api.OpenAIResponses.Shared
  ( module Baize.Api.OpenAIResponses.Convert
  , module Baize.Api.OpenAIResponses.Stream
  ) where

import Baize.Api.OpenAIResponses.Convert
import Baize.Api.OpenAIResponses.Stream
