-- 命令行与 auth.json 凭据形状的测试。登录用假的 OAuth 流程，不访问网络。
module Baize.Test.CliTests (tests) where

import Baize.Auth.Codec
import Baize.Auth.Types
import Baize.Cli
import Baize.Json (objectFromList)
import Baize.OAuth.Pkce (randomUuid)
import Baize.Provider (Provider (..))
import Baize.Providers.All (builtinProviders)
import Control.Exception (bracket, throwIO, try)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Posix.Files (accessModes, fileMode, getFileStatus, groupReadMode, intersectFileModes, otherReadMode, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import Test.Tasty
import Test.Tasty.HUnit

-- 收集输出、按顺序给出回答的交互。
data FakeTerminal = FakeTerminal
  { ftIO :: CliIO
  , ftLines :: IORef [Text]
  , ftQuestions :: IORef [Text]
  }

fakeTerminal :: FilePath -> [Text] -> IO FakeTerminal
fakeTerminal authFile answers = do
  linesRef <- newIORef []
  questionsRef <- newIORef []
  answersRef <- newIORef answers
  let prompt question = do
        modifyIORef' questionsRef (++ [question])
        remaining <- readIORef answersRef
        case remaining of
          answer : rest -> answer <$ writeIORef answersRef rest
          [] -> assertFailure ("没有准备回答：" <> T.unpack question)
  pure
    FakeTerminal
      { ftIO = CliIO {cliPutLine = \line -> modifyIORef' linesRef (++ [line]), cliPrompt = prompt, cliAuthFile = authFile}
      , ftLines = linesRef
      , ftQuestions = questionsRef
      }

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  base <- getTemporaryDirectory
  name <- randomUuid
  let dir = base </> ("baize-cli-" <> T.unpack name)
  bracket (createDirectory dir >> pure dir) removeDirectoryRecursive action

-- 假的 OAuth 登录：发一个网址通知，问一道选择题和一个授权码，把回答记进凭据。
fakeOAuth :: OAuthAuth
fakeOAuth =
  OAuthAuth
    { oauthName = "Fake OAuth"
    , oauthIsSubscription = False
    , oauthLoginLabel = Nothing
    , oauthSignedInLabel = Nothing
    , oauthLogin = \interaction _ -> do
        providerNotify interaction (AuthUrl "https://login.example.test/authorize" (Just "Follow the steps."))
        choice <- providerPrompt interaction (AuthPrompt (PromptSelect "Pick a plan" [SelectOption "a" "Alpha" Nothing, SelectOption "b" "Beta" Nothing]) Nothing)
        code <- providerPrompt interaction (AuthPrompt (PromptText "Paste the code" (Just "abc")) Nothing)
        pure (OAuthCredential "refresh-1" "access-1" 1_700_000_000_000 (objectFromList [("plan", A.String choice), ("code", A.String code)]))
    , oauthRefresh = \credential _ -> pure credential
    , oauthToAuth = \_ -> pure emptyModelAuth
    }

fakeProvider :: IO Provider
fakeProvider = do
  providers <- builtinProviders
  case filter ((== "anthropic") . providerId) providers of
    provider : _ -> pure provider {providerId = "fake", providerName = "Fake Provider", providerAuth = OAuthOnly fakeOAuth}
    [] -> assertFailure "没有 anthropic 提供商"

expectCliError :: IO () -> IO Text
expectCliError action =
  try action >>= \case
    Left (CliError message) -> pure message
    Right () -> assertFailure "期望 CliError"

tests :: TestTree
tests = testGroup "命令行" [codecTests, commandTests, authFileTests, loginTests]

codecTests :: TestTree
codecTests =
  testGroup
    "auth.json 的凭据形状"
    [ testCase "OAuth 凭据：固定字段与提供商字段并列，往返不变" do
        let credential = OAuthCredentialOf (OAuthCredential "r" "a" 42 (objectFromList [("enterpriseUrl", "github.example.com")]))
            encoded = credentialToJson credential
        encoded
          @?= A.object [("type", "oauth"), ("refresh", "r"), ("access", "a"), ("expires", A.Number 42), ("enterpriseUrl", "github.example.com")]
        credentialFromJson encoded @?= Right credential
    , testCase "提供商字段与固定字段同名时固定字段优先" do
        let encoded = credentialToJson (OAuthCredentialOf (OAuthCredential "r" "a" 1 (objectFromList [("access", "stale"), ("type", "api_key")])))
        encoded @?= A.object [("type", "oauth"), ("refresh", "r"), ("access", "a"), ("expires", A.Number 1)]
    , testCase "API 密钥凭据：只写出有值的 key 与 env，往返不变" do
        let full = ApiKeyCredentialOf (ApiKeyCredential (Just "sk-1") (Just (Map.fromList [("CLOUDFLARE_ACCOUNT_ID", "acct")])))
            bare = ApiKeyCredentialOf (ApiKeyCredential Nothing Nothing)
        credentialToJson full @?= A.object [("type", "api_key"), ("key", "sk-1"), ("env", A.object [("CLOUDFLARE_ACCOUNT_ID", "acct")])]
        credentialToJson bare @?= A.object [("type", "api_key")]
        credentialFromJson (credentialToJson full) @?= Right full
        credentialFromJson (credentialToJson bare) @?= Right bare
    , testCase "带小数的 expires 截成整数" do
        let value = A.object [("type", "oauth"), ("refresh", "r"), ("access", "a"), ("expires", A.Number 1700000000000.7)]
        fmap credentialOauthExpires (credentialFromJson value) @?= Right (Just 1_700_000_000_000)
    , testCase "缺字段、未知类型与非对象都被拒绝" do
        assertLeft (credentialFromJson (A.object [("type", "oauth"), ("refresh", "r"), ("expires", A.Number 1)]))
        assertLeft (credentialFromJson (A.object [("type", "session")]))
        assertLeft (credentialFromJson (A.object [("key", "sk")]))
        assertLeft (credentialFromJson (A.String "sk"))
        assertLeft (credentialFromJson (A.object [("type", "api_key"), ("env", A.object [("A", A.Number 1)])]))
    ]
  where
    credentialOauthExpires = \case
      OAuthCredentialOf credential -> Just (oaExpires credential)
      ApiKeyCredentialOf _ -> Nothing
    assertLeft = \case
      Left _ -> pure ()
      Right credential -> assertFailure ("期望解码失败，实际 " <> show credential)

commandTests :: TestTree
commandTests =
  testGroup
    "命令"
    [ testCase "list 只列出支持 OAuth 的内置提供商，id 补到 20 列" do
        providers <- builtinProviders
        terminal <- fakeTerminal "unused.json" []
        runCli (ftIO terminal) providers ["list"]
        output <- readIORef (ftLines terminal)
        assertBool (show output) ("anthropic            Anthropic" `elem` output)
        assertBool "没有只支持 API 密钥的提供商" (not (any (T.isPrefixOf "deepseek ") output))
        length output @?= length (oauthProviders providers)
    , testCase "没有命令、help、--help 与 -h 都显示用法" do
        providers <- builtinProviders
        mapM_
          ( \args -> do
              terminal <- fakeTerminal "unused.json" []
              runCli (ftIO terminal) providers args
              output <- T.unlines <$> readIORef (ftLines terminal)
              assertBool (T.unpack output) ("Usage: baize-ai <command> [provider]" `T.isPrefixOf` output)
              assertBool (T.unpack output) ("  login [provider]  Login to an OAuth provider" `T.isInfixOf` output)
              assertBool (T.unpack output) ("\n  anthropic " `T.isInfixOf` output)
          )
          [[], ["help"], ["--help"], ["-h"]]
    , testCase "未知命令与未知提供商报错" do
        providers <- builtinProviders
        terminal <- fakeTerminal "unused.json" []
        expectCliError (runCli (ftIO terminal) providers ["frobnicate"]) >>= (@?= "Unknown command: frobnicate")
        expectCliError (runCli (ftIO terminal) providers ["login", "nope"]) >>= (@?= "Unknown provider: nope")
        -- 只支持 API 密钥的提供商不能登录。
        expectCliError (runCli (ftIO terminal) providers ["login", "deepseek"]) >>= (@?= "Unknown provider: deepseek")
    , testCase "交互选择提供商时，超出范围的编号报错" do
        provider <- fakeProvider
        terminal <- fakeTerminal "unused.json" ["3"]
        expectCliError (runCli (ftIO terminal) [provider] ["login"]) >>= (@?= "Unknown provider: ")
        readIORef (ftLines terminal) >>= (@?= ["  1. Fake Provider"])
        readIORef (ftQuestions terminal) >>= (@?= ["Enter number (1-1): "])
    ]

authFileTests :: TestTree
authFileTests =
  testGroup
    "auth.json"
    [ testCase "按 JSON.stringify 的两格缩进写出，只有所有者可读写" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
          saveAuthFile path (objectFromList [("a", A.object [("b", A.Number 1), ("c", A.toJSON ([] :: [Int]))]), ("d", A.object [])])
          B.readFile path >>= (@?= "{\n  \"a\": {\n    \"b\": 1,\n    \"c\": []\n  },\n  \"d\": {}\n}")
          mode <- fileModeOf path
          mode @?= ownerReadMode `unionFileModes` ownerWriteMode
    , testCase "旧版本建的、别人可读的文件被收紧" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
          B.writeFile path "{}"
          setFileMode path (foldr1 unionFileModes [ownerReadMode, ownerWriteMode, groupReadMode, otherReadMode])
          saveAuthFile path mempty
          mode <- fileModeOf path
          mode @?= ownerReadMode `unionFileModes` ownerWriteMode
    , testCase "文件不存在或内容不是 JSON 对象时读成空" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
          loadAuthFile path >>= (@?= mempty)
          B.writeFile path "not json"
          loadAuthFile path >>= (@?= mempty)
          B.writeFile path "[1, 2]"
          loadAuthFile path >>= (@?= mempty)
    ]
  where
    fileModeOf path = (`intersectFileModes` accessModes) . fileMode <$> getFileStatus path

loginTests :: TestTree
loginTests =
  testGroup
    "登录"
    [ testCase "登录回答提示、显示通知，并把凭据并入已有的 auth.json" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
              existing = A.object [("type", "api_key"), ("key", "sk-other")]
          B.writeFile path "{\"other\": {\"type\": \"api_key\", \"key\": \"sk-other\"}}"
          provider <- fakeProvider
          terminal <- fakeTerminal path ["2", "xyz"]
          runCli (ftIO terminal) [provider] ["login", "fake"]
          readIORef (ftQuestions terminal) >>= (@?= ["Enter number (1-2): ", "Paste the code (abc): "])
          readIORef (ftLines terminal)
            >>= ( @?=
                    [ "\nOpen this URL in your browser:\nhttps://login.example.test/authorize"
                    , "Follow the steps."
                    , "\nPick a plan"
                    , "  1. Alpha"
                    , "  2. Beta"
                    , "\nCredentials saved to " <> T.pack path
                    ]
                )
          auth <- loadAuthFile path
          KeyMap.lookup "other" auth @?= Just existing
          fmap credentialFromJson (KeyMap.lookup "fake" auth)
            @?= Just (Right (OAuthCredentialOf (OAuthCredential "refresh-1" "access-1" 1_700_000_000_000 (objectFromList [("plan", "b"), ("code", "xyz")]))))
    , testCase "不给提供商时按编号选择" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
          provider <- fakeProvider
          terminal <- fakeTerminal path ["1", "1", "code"]
          runCli (ftIO terminal) [provider] ["login"]
          auth <- loadAuthFile path
          KeyMap.keys auth @?= ["fake"]
    , testCase "选择题的回答无效时报 Invalid selection，不写文件" do
        withTempDir \dir -> do
          let path = dir </> "auth.json"
          provider <- fakeProvider
          terminal <- fakeTerminal path ["zero"]
          expectCliError (runCli (ftIO terminal) [provider] ["login", "fake"]) >>= (@?= "Invalid selection")
          loadAuthFile path >>= (@?= mempty)
    , testCase "登录流程的异常原样传出" do
        provider <- fakeProvider
        let failing = provider {providerAuth = OAuthOnly fakeOAuth {oauthLogin = \_ _ -> throwIO (userError "token exchange failed")}}
        terminal <- fakeTerminal "unused.json" []
        result <- try (runCli (ftIO terminal) [failing] ["login", "fake"])
        case result of
          Left (err :: IOError) -> assertBool (show err) ("token exchange failed" `T.isInfixOf` T.pack (show err))
          Right () -> assertFailure "期望登录失败"
    ]
