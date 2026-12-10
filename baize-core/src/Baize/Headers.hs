-- 请求头的合并，对应上游 models.ts 的 mergeHeaders 与 utils/headers.ts。
--
-- 请求头的名字不区分大小写；值为 Nothing 表示抑制下层的同名默认请求头。
module Baize.Headers
  ( mergeHeaders
  , providerHeadersToRecord
  , hasHeader
  ) where

import Baize.Options (ProviderHeaders (..))

import Data.Text (Text)
import qualified Data.Text as T

lower :: Text -> Text
lower = T.toLower

entries :: Maybe ProviderHeaders -> [(Text, Maybe Text)]
entries = maybe [] providerHeaderEntries

-- | 合并两组请求头：第二组按不区分大小写的名字替换第一组里的同名项，其余保留。
-- 返回的头按名字小写后唯一，顺序是先第一组、后第二组。两组都没有时为 Nothing。
mergeHeaders :: Maybe ProviderHeaders -> Maybe ProviderHeaders -> Maybe ProviderHeaders
mergeHeaders base override
  | null baseEntries, null overrideEntries = Nothing
  | otherwise = Just (ProviderHeaders (foldl apply baseEntries overrideEntries))
  where
    baseEntries = entries base
    overrideEntries = entries override
    apply merged (name, value) = filter ((/= lower name) . lower . fst) merged ++ [(name, value)]

-- | 把几组请求头合成最终发往线上的请求头：后面的来源优先，值为 Nothing 的项删除同名项。
-- 结果按小写名字唯一，每项保留胜出条目原来的名字写法。结果为空时为 Nothing。
providerHeadersToRecord :: [Maybe ProviderHeaders] -> Maybe [(Text, Text)]
providerHeadersToRecord sources
  | null merged = Nothing
  | otherwise = Just (map snd merged)
  where
    merged = foldl step [] (concatMap entries sources)
    step acc (name, value) = case value of
      Nothing -> filter ((/= lower name) . fst) acc
      Just kept -> filter ((/= lower name) . fst) acc ++ [(lower name, (name, kept))]

-- | 几组请求头里是否有某个名字（不区分大小写）的非空、未被抑制的项。
hasHeader :: [Maybe ProviderHeaders] -> Text -> Bool
hasHeader sources name =
  any
    (\(headerName, value) -> lower headerName == lower name && maybe False (not . T.null . T.strip) value)
    (concatMap entries sources)

