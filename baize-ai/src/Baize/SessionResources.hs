-- 按会话保存的资源的清理，对应上游 session-resources.ts。
--
-- 有些适配器按会话保存状态（例如 Codex 的 WebSocket 连接、超出严格工具上限的会话）。
-- 它们在模块初始化时登记一个清理函数；应用在会话结束时调用『cleanupSessionResources』。
module Baize.SessionResources
  ( SessionResourceCleanup
  , registerSessionResourceCleanup
  , cleanupSessionResources
  , SessionCleanupFailed (..)
  ) where

import Control.Exception
import Control.Monad (unless)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import System.IO.Unsafe (unsafePerformIO)

-- | 清理函数。参数是结束的会话；Nothing 表示清理全部会话。
type SessionResourceCleanup = Maybe Text -> IO ()

-- 进程共用的清理函数表，键是登记的序号。
registry :: IORef (Int, Map.Map Int SessionResourceCleanup)
registry = unsafePerformIO (newIORef (0, Map.empty))
{-# NOINLINE registry #-}

-- | 登记一个清理函数，返回注销动作。
registerSessionResourceCleanup :: SessionResourceCleanup -> IO (IO ())
registerSessionResourceCleanup cleanup = do
  key <- atomicModifyIORef' registry (\(next, table) -> ((next + 1, Map.insert next cleanup table), next))
  pure (atomicModifyIORef' registry (\(next, table) -> ((next, Map.delete key table), ())))

-- | 有清理函数失败了。其余的清理函数照常运行。
newtype SessionCleanupFailed = SessionCleanupFailed [SomeException]
  deriving (Show)

instance Exception SessionCleanupFailed where
  displayException _ = "Failed to cleanup session resources"

-- | 运行全部清理函数。有失败时在全部运行之后抛出『SessionCleanupFailed』。
cleanupSessionResources :: Maybe Text -> IO ()
cleanupSessionResources sessionId = do
  cleanups <- Map.elems . snd <$> readIORef registry
  failures <- concat <$> mapM (\cleanup -> either (\e -> [e]) (const []) <$> try (cleanup sessionId)) cleanups
  unless (null failures) (throwIO (SessionCleanupFailed failures))
