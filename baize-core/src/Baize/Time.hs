-- 时钟：上游到处用 Date.now()（墙钟毫秒）与 performance.now()（单调时钟）。
module Baize.Time
  ( nowMillis
  , monotonicNanos
  , nanosToMillis
  ) where

import Data.Int (Int64)
import System.Clock (Clock (Monotonic, Realtime), getTime, toNanoSecs)

-- | 自 Unix 纪元起的墙钟毫秒，向下取整，对应 Date.now()。
nowMillis :: IO Int
nowMillis = do
  nanos <- toNanoSecs <$> getTime Realtime
  pure (fromInteger (nanos `div` 1000000))

-- | 单调时钟的纳秒数，对应 performance.now() 的来源。只用于计算时间差。
monotonicNanos :: IO Int64
monotonicNanos = fromInteger . toNanoSecs <$> getTime Monotonic

-- | 纳秒差换算成四舍五入的毫秒。
nanosToMillis :: Int64 -> Int
nanosToMillis nanos = fromInteger (round (fromIntegral nanos / 1000000 :: Double))
