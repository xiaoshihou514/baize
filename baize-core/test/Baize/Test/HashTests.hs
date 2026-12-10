-- shortHash 的测试：向量由上游实现在 Node 上算出。
module Baize.Test.HashTests (tests) where

import Baize.Hash (shortHash)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Hash"
    [ testCase "与上游 shortHash 逐位相同" do
        shortHash "" @?= "k4n83c7h0j2b"
        shortHash "hello" @?= "1h6qa0qrowduu"
        shortHash "call_abc|fc_123" @?= "jp01dsxufnom"
    , testCase "按 UTF-16 码元迭代，代理项对算两个码元" do
        shortHash "日本語😀" @?= "j5f0d74qq0jl"
    ]
