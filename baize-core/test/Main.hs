-- baize-core 的测试入口。各模块的测试在 Baize.Test.* 下，每个模块导出一个『tests』。
module Main (main) where

import qualified Baize.Test.AbortTests
import qualified Baize.Test.CodecTests
import qualified Baize.Test.ConstrainedSamplingTests
import qualified Baize.Test.CostTests
import qualified Baize.Test.EstimateTests
import qualified Baize.Test.EventStreamTests
import qualified Baize.Test.HashTests
import qualified Baize.Test.HeadersTests
import qualified Baize.Test.IdentityTests
import qualified Baize.Test.JsonParseTests
import qualified Baize.Test.OverflowTests
import qualified Baize.Test.RetryTests
import qualified Baize.Test.SimpleOptionsTests
import qualified Baize.Test.StreamingJsonTests
import qualified Baize.Test.ThinkingTests
import qualified Baize.Test.TranscriptTests
import qualified Baize.Test.TransformMessagesTests
import qualified Baize.Test.ValidationTests
import Test.Tasty

main :: IO ()
main =
  defaultMain . localOption (mkTimeout 20_000_000) $
    testGroup
      "baize-core"
      [ Baize.Test.AbortTests.tests
        , Baize.Test.CodecTests.tests
        , Baize.Test.ConstrainedSamplingTests.tests
        , Baize.Test.CostTests.tests
        , Baize.Test.EstimateTests.tests
        , Baize.Test.EventStreamTests.tests
        , Baize.Test.HashTests.tests
        , Baize.Test.HeadersTests.tests
        , Baize.Test.IdentityTests.tests
        , Baize.Test.JsonParseTests.tests
        , Baize.Test.OverflowTests.tests
        , Baize.Test.RetryTests.tests
        , Baize.Test.SimpleOptionsTests.tests
        , Baize.Test.StreamingJsonTests.tests
        , Baize.Test.ThinkingTests.tests
        , Baize.Test.TranscriptTests.tests
        , Baize.Test.TransformMessagesTests.tests
        , Baize.Test.ValidationTests.tests
      ]
