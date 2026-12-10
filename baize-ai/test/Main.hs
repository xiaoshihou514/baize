-- baize-ai 的测试入口。测试不访问网络：HTTP 由注入的假传输回放。
module Main (main) where

import qualified Baize.Test.AuthTests
import qualified Baize.Test.FauxTests
import qualified Baize.Test.PiMessagesTests
import Test.Tasty

main :: IO ()
main =
  defaultMain . localOption (mkTimeout 20_000_000) $
    testGroup
      "baize-ai"
      [ Baize.Test.AuthTests.tests
      , Baize.Test.FauxTests.tests
      , Baize.Test.PiMessagesTests.tests
      ]
