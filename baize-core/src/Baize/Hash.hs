-- 把长字符串缩短的快速确定性散列，对应上游 utils/hash.ts 的 shortHash。
--
-- 多个适配器用它把过长的工具调用 id 缩成提供商接受的长度，结果必须与上游逐位相同：
-- 按 UTF-16 码元迭代，乘法取低 32 位（Math.imul），最后以 36 进制输出两个无符号 32 位数。
module Baize.Hash (shortHash) where

import Data.Bits (shiftR, xor)
import Data.Char (intToDigit, ord)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)

-- | 与上游 shortHash 相同的散列。
shortHash :: Text -> Text
shortHash input = T.pack (base36 h2' ++ base36 h1')
  where
    (h1, h2) = foldl' step (0xdeadbeef, 0x41c6ce57) (concatMap utf16Units (T.unpack input))
    step (a, b) unit = ((a `xor` unit) * 2654435761, (b `xor` unit) * 1597334677)
    h1' = ((h1 `xor` (h1 `shiftR` 16)) * 2246822507) `xor` ((h2 `xor` (h2 `shiftR` 13)) * 3266489909)
    h2' = ((h2 `xor` (h2 `shiftR` 16)) * 2246822507) `xor` ((h1' `xor` (h1' `shiftR` 13)) * 3266489909)

-- 字符的 UTF-16 码元，即 JavaScript 的 charCodeAt 逐个给出的值。
utf16Units :: Char -> [Word32]
utf16Units c
  | code < 0x10000 = [fromIntegral code]
  | otherwise =
      let offset = code - 0x10000
       in [fromIntegral (0xD800 + offset `div` 0x400), fromIntegral (0xDC00 + offset `mod` 0x400)]
  where
    code = ord c

-- 无符号数的 36 进制表示，同 Number.prototype.toString(36)。
base36 :: Word32 -> String
base36 0 = "0"
base36 n = go n ""
  where
    go 0 acc = acc
    go m acc = go (m `div` 36) (digit (fromIntegral (m `mod` 36)) : acc)
    digit d
      | d < 10 = intToDigit d
      | otherwise = toEnum (fromEnum 'a' + d - 10)
