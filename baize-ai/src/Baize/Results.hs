-- 图像生成与分类的失败结果，对应上游 utils/model-operations.ts 的 imageErrorResult 与 classifierErrorResult。
--
-- 这两个操作从不抛异常：未知的提供商、未配置的认证、缺少实现与请求失败都变成停止原因为
-- error 或 aborted 的结果。
module Baize.Results
  ( imageErrorResult
  , classifierErrorResult
  ) where

import Baize.Time (nowMillis)
import Baize.Types
import Data.Text (Text)

-- | 图像生成失败的结果。
imageErrorResult :: ImageModel -> ResultStopReason -> Text -> IO AssistantImages
imageErrorResult model reason message = do
  now <- nowMillis
  pure
    AssistantImages
      { aiApi = imgApi model
      , aiProvider = imgProvider model
      , aiModel = imgId model
      , aiOutput = []
      , aiResponseId = Nothing
      , aiUsage = Nothing
      , aiStopReason = reason
      , aiErrorMessage = Just message
      , aiTimestamp = now
      }

-- | 分类失败的结果。
classifierErrorResult :: ClassifierModel -> ResultStopReason -> Text -> IO ClassifierResult
classifierErrorResult model reason message = do
  now <- nowMillis
  pure
    ClassifierResult
      { crApi = clfApi model
      , crProvider = clfProvider model
      , crModel = clfId model
      , crAnswers = []
      , crUsage = Nothing
      , crResponseId = Nothing
      , crStopReason = reason
      , crErrorMessage = Just message
      , crTimestamp = now
      }
