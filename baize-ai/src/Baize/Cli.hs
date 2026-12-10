-- 开发用的命令行，对应上游 cli.ts：列出支持 OAuth 的内置提供商，登录其中之一并把凭据存进 auth.json。
module Baize.Cli
  ( CliError (..)
  , CliIO (..)
  , terminalIO
  , cliMain
  , runCli
  , oauthProviders
  , loadAuthFile
  , saveAuthFile
  ) where

import Baize.Abort (neverAborts, raceAbort)
import Baize.Auth.Codec (credentialToJson)
import Baize.Auth.Types
import Baize.Json (JsonObject, JsonValue)
import Baize.OAuth.Pkce (randomUuid)
import Baize.Provider (Provider (..))
import Baize.Providers.All (builtinProviders)
import Control.Exception
import Control.Monad (forM_, unless)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Foldable (toList)
import Data.List (find, intersperse)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Read as TR
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, stderr, stdout)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)

-- | 命令行的失败。消息原样显示给用户。
newtype CliError = CliError Text
  deriving (Show)

instance Exception CliError where
  displayException (CliError message) = T.unpack message

-- | 命令行与外界的交互。测试替换它来给出输入、收集输出。
data CliIO = CliIO
  { cliPutLine :: Text -> IO ()
  , cliPrompt :: Text -> IO Text
  -- ^ 显示问题并读一行回答。
  , cliAuthFile :: FilePath
  }

-- | 标准输入输出与当前目录下的 auth.json。
terminalIO :: CliIO
terminalIO =
  CliIO
    { cliPutLine = TIO.putStrLn
    , cliPrompt = \question -> TIO.putStr question >> hFlush stdout >> TIO.getLine
    , cliAuthFile = "auth.json"
    }

-- | 可执行程序的入口：失败时把消息写到标准错误并以 1 退出。
cliMain :: IO ()
cliMain = do
  args <- getArgs
  result <- try (builtinProviders >>= \providers -> runCli terminalIO providers (map T.pack args))
  case result of
    Right () -> pure ()
    Left (err :: SomeException) -> do
      TIO.hPutStrLn stderr ("Error: " <> T.pack (maybe (displayException err) displayException (fromException @CliError err)))
      exitFailure

-- | 支持 OAuth 登录的提供商，保持给定的顺序。
oauthProviders :: [Provider] -> [(Provider, OAuthAuth)]
oauthProviders providers = [(provider, oauth) | provider <- providers, Just oauth <- [providerOAuth (providerAuth provider)]]

-- | 执行一个命令。失败时抛出『CliError』或登录流程自己的异常。
runCli :: CliIO -> [Provider] -> [Text] -> IO ()
runCli io providers = \case
  [] -> usage
  command : rest
    | command `elem` ["help", "--help", "-h"] -> usage
    | command == "list" -> mapM_ (cliPutLine io . providerLine) available
    | command == "login" -> do
        selectedId <- case rest of
          selected : _ | not (T.null selected) -> pure selected
          _ -> chooseProvider
        case find ((== selectedId) . providerId . fst) available of
          Just (provider, oauth) | not (T.null selectedId) -> login io provider oauth
          _ -> throwIO (CliError ("Unknown provider: " <> selectedId))
    | otherwise -> throwIO (CliError ("Unknown command: " <> command))
  where
    available = oauthProviders providers
    usage =
      cliPutLine io $
        "Usage: baize-ai <command> [provider]\n\nCommands:\n  login [provider]  Login to an OAuth provider\n  list              List available providers\n\nProviders:\n"
          <> T.intercalate "\n" ["  " <> providerLine entry | entry <- available]
    chooseProvider = do
      forM_ (zip [1 :: Int ..] available) $ \(index, (provider, _)) ->
        cliPutLine io ("  " <> showText index <> ". " <> providerName provider)
      answer <- cliPrompt io ("Enter number (1-" <> showText (length available) <> "): ")
      pure (maybe "" (providerId . fst) (pick answer available))

providerLine :: (Provider, OAuthAuth) -> Text
providerLine (provider, _) = T.justifyLeft 20 ' ' (providerId provider) <> " " <> providerName provider

-- 登录一个提供商，把凭据并入 auth.json 里已有的条目。
login :: CliIO -> Provider -> OAuthAuth -> IO ()
login io provider oauth = do
  let interaction =
        ProviderAuthInteraction
          { providerSignal = neverAborts
          , providerPrompt = answerPrompt io
          , providerNotify = notify io
          }
  -- 这个开发用的命令行不保存安装 id；应用应在多次登录之间复用同一个。
  credential <- oauthLogin oauth interaction defaultLoginOptions {loginDeviceId = Just randomUuid}
  let path = cliAuthFile io
  auth <- loadAuthFile path
  saveAuthFile path (KeyMap.insert (Key.fromText (providerId provider)) (credentialToJson (OAuthCredentialOf credential)) auth)
  cliPutLine io ("\nCredentials saved to " <> T.pack path)

-- 回答一个登录提示。提示被登录流程取消（例如本地回调先到）时放弃等待输入。
answerPrompt :: CliIO -> AuthPrompt -> IO Text
answerPrompt io authPrompt = maybe id raceAbort (promptSignal authPrompt) $ case promptKind authPrompt of
  PromptSelect message options -> do
    cliPutLine io ("\n" <> message)
    forM_ (zip [1 :: Int ..] options) $ \(index, option) ->
      cliPutLine io ("  " <> showText index <> ". " <> optionLabel option)
    answer <- cliPrompt io ("Enter number (1-" <> showText (length options) <> "): ")
    maybe (throwIO (CliError "Invalid selection")) (pure . optionId) (pick answer options)
  PromptText message placeholder -> ask message placeholder
  PromptSecret message placeholder -> ask message placeholder
  PromptManualCode message placeholder -> ask message placeholder
  where
    ask message placeholder =
      cliPrompt io (message <> mconcat [" (" <> shown <> ")" | Just shown <- [placeholder], not (T.null shown)] <> ": ")

notify :: CliIO -> AuthEvent -> IO ()
notify io = \case
  AuthUrl url instructions -> do
    cliPutLine io ("\nOpen this URL in your browser:\n" <> url)
    mapM_ (cliPutLine io) (filter (not . T.null) (toList instructions))
  AuthDeviceCode {deviceUserCode = code, deviceVerificationUri = uri} -> do
    cliPutLine io ("\nOpen this URL in your browser:\n" <> uri)
    cliPutLine io ("Enter code: " <> code)
  AuthInfo message _ -> cliPutLine io message
  AuthProgress message -> cliPutLine io message

-- 上游 Number.parseInt 之后减一：按从 1 开始的编号选一项。
pick :: Text -> [a] -> Maybe a
pick answer items = case TR.signed TR.decimal (T.stripStart answer) of
  Right (number, _) | number >= 1 -> case drop (number - 1) items of
    item : _ -> Just item
    [] -> Nothing
  _ -> Nothing

showText :: Int -> Text
showText = T.pack . show

-- | 读 auth.json。文件不存在或内容不是 JSON 对象时为空。
loadAuthFile :: FilePath -> IO JsonObject
loadAuthFile path = do
  exists <- doesFileExist path
  if not exists
    then pure mempty
    else do
      bytes <- B.readFile path
      pure $ case A.decodeStrict bytes of
        Just (A.Object auth) -> auth
        _ -> mempty

-- | 写 auth.json，只有所有者可读写。权限在令牌写入之前设好：新文件先建成空的，旧版本建的文件先收紧。
saveAuthFile :: FilePath -> JsonObject -> IO ()
saveAuthFile path auth = do
  exists <- doesFileExist path
  unless exists (B.writeFile path B.empty)
  setFileMode path (ownerReadMode `unionFileModes` ownerWriteMode)
  BB.writeFile path (renderJson 0 (A.Object auth))

-- JSON.stringify(value, null, 2) 的排版：两格缩进，空对象与空数组写成 {} 与 []。
renderJson :: Int -> JsonValue -> BB.Builder
renderJson indent = \case
  A.Object object
    | not (KeyMap.null object) ->
        nested "{" "}" [BB.lazyByteString (A.encode (Key.toText key)) <> ": " <> renderJson inner value | (key, value) <- KeyMap.toList object]
  A.Array values
    | not (null values) -> nested "[" "]" (map (renderJson inner) (toList values))
  other -> BB.lazyByteString (A.encode other)
  where
    inner = indent + 2
    newline depth = BB.char7 '\n' <> BB.string7 (replicate depth ' ')
    nested open close items = open <> mconcat (intersperse "," [newline inner <> item | item <- items]) <> newline indent <> close
