-- 用平台的默认程序打开登录网址，对应上游 coding-agent 的 utils/open-browser.ts。
--
-- 登录流程本身只通过 AuthUrl/AuthDeviceCode 事件把网址交给界面；界面可以用这里的辅助打开浏览器。
-- 打开浏览器是尽力而为：调用方总会把网址展示给用户，所以启动失败（例如没有 xdg-open）不报错。
module Baize.OAuth.Browser
  ( openBrowser
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import System.Info (os)
import System.Process

-- | 打开网址或文件。从不经过外壳：Windows 上不用 `cmd /c start`，因为 cmd.exe 会重新解析
-- &、|、^ 等元字符，让攻击者控制的网址可以注入命令。
openBrowser :: Text -> IO ()
openBrowser target = do
  let (command, arguments) = case os of
        "darwin" -> ("open", [T.unpack target])
        "mingw32" -> ("rundll32", ["url.dll,FileProtocolHandler", T.unpack target])
        _ -> ("xdg-open", [T.unpack target])
      -- 在 WSL 上 xdg-open 会启动 explorer.exe，而当前目录的 \\wsl.localhost\... 路径过长时它会失败
      -- （上游 #11592）。目标是网址，用不到当前目录。
      process =
        (proc command arguments)
          { std_in = NoStream
          , std_out = NoStream
          , std_err = NoStream
          , cwd = Just "/"
          , new_session = True
          }
  try @SomeException (createProcess process) >>= \case
    Left _ -> pure ()
    -- 在后台回收子进程，免得留下僵尸进程。
    Right (_, _, _, handle) -> void (forkIO (void (try @SomeException (waitForProcess handle))))
