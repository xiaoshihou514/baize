-- baize-ai 的测试入口。测试不访问网络：HTTP 由注入的假传输回放。
module Main (main) where

import qualified Baize.Test.AnthropicTests
import qualified Baize.Test.AuthTests
import qualified Baize.Test.BedrockTests
import qualified Baize.Test.CatalogTests
import qualified Baize.Test.CliTests
import qualified Baize.Test.FauxTests
import qualified Baize.Test.GoogleTests
import qualified Baize.Test.ImagesClassifiersTests
import qualified Baize.Test.MistralTests
import qualified Baize.Test.OAuthTests
import qualified Baize.Test.OpenAICodexTests
import qualified Baize.Test.OpenAICompletionsTests
import qualified Baize.Test.OpenAICompatibleTests
import qualified Baize.Test.OpenAIResponsesTests
import qualified Baize.Test.PiMessagesTests
import qualified Baize.Test.ProvidersTests
import Test.Tasty

main :: IO ()
main =
  defaultMain . localOption (mkTimeout 20_000_000) $
    testGroup
      "baize-ai"
      [ Baize.Test.AnthropicTests.tests
      , Baize.Test.AuthTests.tests
      , Baize.Test.BedrockTests.tests
      , Baize.Test.CatalogTests.tests
      , Baize.Test.CliTests.tests
      , Baize.Test.FauxTests.tests
      , Baize.Test.GoogleTests.tests
      , Baize.Test.ImagesClassifiersTests.tests
      , Baize.Test.MistralTests.tests
      , Baize.Test.OAuthTests.tests
      , Baize.Test.OpenAICodexTests.tests
      , Baize.Test.OpenAICompletionsTests.tests
      , Baize.Test.OpenAICompatibleTests.tests
      , Baize.Test.OpenAIResponsesTests.tests
      , Baize.Test.PiMessagesTests.tests
      , Baize.Test.ProvidersTests.tests
      ]
