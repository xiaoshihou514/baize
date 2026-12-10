-- 时钟：上游到处用 Date.now()（墙钟毫秒）与 performance.now()（单调时钟）。
module Baize.Time
  ( nowMillis
  , monotonicNanos
  , nanosToMillis
  ) where

import Data.Int (Int64)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTimeNSec)

-- | 自 Unix 纪元起的墙钟毫秒，向下取整，对应 Date.now()。
nowMillis :: IO Int
nowMillis = floor . (* 1000) <$> getPOSIXTime

-- | 单调时钟的纳秒数，对应 performance.now() 的来源。只用于计算时间差。
monotonicNanos :: IO Int64
monotonicNanos = fromIntegral <$> getMonotonicTimeNSec

-- | 纳秒差换算成四舍五入的毫秒。
nanosToMillis :: Int64 -> Int
nanosToMillis nanos = fromInteger (round (fromIntegral nanos / 1000000 :: Double))
