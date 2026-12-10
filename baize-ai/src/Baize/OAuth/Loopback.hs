-- 本机回环地址上的极简 HTTP 服务器，供浏览器登录的回调使用。对应上游里 node:http 的 createServer 用法。
--
-- 每个连接只处理一个请求：读到请求头结束，交给处理函数，处理函数用『respond』写回一个完整的页面，
-- 之后关闭写端。关闭服务器时同时断开所有连接，包括浏览器预连接后从未发出请求的空闲连接
-- （上游 #12724：这样的连接会让同一端口上后来的登录收不到自己的回调）。
module Baize.OAuth.Loopback
  ( LoopbackRequest (..)
  , LoopbackPage (..)
  , LoopbackServer (..)
  , listenLoopback
  ) where

import Baize.OAuth.Url (formDecode)
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, unless, void)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.Socket
import qualified Network.Socket.ByteString as NSB

-- | 一个请求：方法、路径与查询参数。
data LoopbackRequest = LoopbackRequest
  { loopbackMethod :: !Text
  , loopbackPath :: !Text
  , loopbackQuery :: ![(Text, Text)]
  }

-- | 一个响应页面。
data LoopbackPage = LoopbackPage
  { pageStatus :: !Int
  , pageHeaders :: ![(Text, Text)]
  , pageBody :: !Text
  }

-- | 正在监听的服务器。
data LoopbackServer = LoopbackServer
  { loopbackPort :: !Int
  -- ^ 实际监听的端口；请求端口 0 时由系统挑选。
  , loopbackClose :: IO ()
  -- ^ 停止监听并断开所有连接。可以重复调用。
  }

-- 请求头的上限；超过时放弃这个连接。
maxRequestHeadBytes :: Int
maxRequestHeadBytes = 64 * 1024

-- | 在给定的地址与端口上监听。端口被占用等绑定失败时抛出底层的 IOException。
listenLoopback :: Text -> Int -> (LoopbackRequest -> (LoopbackPage -> IO ()) -> IO ()) -> IO LoopbackServer
listenLoopback host port handler = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE, AI_NUMERICSERV], addrSocketType = Stream}
  addresses <- getAddrInfo (Just hints) (Just (T.unpack host)) (Just (show port))
  address <- case addresses of
    first : _ -> pure first
    [] -> throwIO (userError ("Cannot resolve " <> T.unpack host))
  listener <- bracketOnError (socket (addrFamily address) (addrSocketType address) (addrProtocol address)) close $ \sock -> do
    -- 与 Node 一样设置 SO_REUSEADDR：刚关闭的回调端口（TIME_WAIT）可以立刻再次登录使用；
    -- 仍在监听的端口照样绑定失败。
    setSocketOption sock ReuseAddr 1
    bind sock (addrAddress address)
    listen sock 128
    pure sock
  boundPort <- fromIntegral <$> socketPort listener
  connections <- newTVarIO (Map.empty :: Map.Map Int ThreadId)
  nextKey <- newIORef (0 :: Int)
  closed <- newTVarIO False
  acceptThread <- forkIOWithUnmask $ \unmask ->
    unmask . forever . mask_ $ do
      (connection, _) <- accept listener
      key <- atomicModifyIORef' nextKey (\k -> (k + 1, k))
      gate <- newEmptyMVar
      worker <- forkIOWithUnmask $ \unmaskWorker -> do
        takeMVar gate
        unmaskWorker (serveConnection connection handler)
          `catch` (\(_ :: SomeException) -> pure ())
          `finally` do
            close connection
            atomically (modifyTVar' connections (Map.delete key))
      atomically (modifyTVar' connections (Map.insert key worker))
      putMVar gate ()
  let closeServer = do
        already <- atomically (swapTVar closed True)
        unless already $ do
          killThread acceptThread
          close listener
          workers <- Map.elems <$> readTVarIO connections
          mapM_ killThread workers
  pure LoopbackServer {loopbackPort = boundPort, loopbackClose = closeServer}

serveConnection :: Socket -> (LoopbackRequest -> (LoopbackPage -> IO ()) -> IO ()) -> IO ()
serveConnection connection handler = do
  requestHead <- readRequestHead connection B.empty
  case requestHead >>= parseRequestLine of
    Nothing -> pure ()
    Just request -> do
      responded <- newIORef False
      let respond page = do
            first <- atomicModifyIORef' responded (True,)
            unless first $ do
              NSB.sendAll connection (renderResponse page)
              void (try (shutdown connection ShutdownSend) :: IO (Either SomeException ()))
      handler request respond

readRequestHead :: Socket -> B.ByteString -> IO (Maybe B.ByteString)
readRequestHead connection acc
  | not (B.null after) = pure (Just before)
  | B.length acc > maxRequestHeadBytes = pure Nothing
  | otherwise = do
      chunk <- NSB.recv connection 4096
      if B.null chunk then pure Nothing else readRequestHead connection (acc <> chunk)
  where
    (before, after) = B.breakSubstring "\r\n\r\n" acc

parseRequestLine :: B.ByteString -> Maybe LoopbackRequest
parseRequestLine requestHead =
  case BC.words (BC.takeWhile (/= '\r') requestHead) of
    [method, target, _version] ->
      let targetText = TE.decodeUtf8With lenientDecode target
          withoutFragment = T.takeWhile (/= '#') targetText
          (path, query) = T.break (== '?') withoutFragment
       in Just
            LoopbackRequest
              { loopbackMethod = TE.decodeUtf8With lenientDecode method
              , loopbackPath = if T.null path then "/" else path
              , loopbackQuery = formDecode (T.drop 1 query)
              }
    _ -> Nothing

renderResponse :: LoopbackPage -> B.ByteString
renderResponse page =
  B.concat
    [ "HTTP/1.1 "
    , BC.pack (show (pageStatus page))
    , " "
    , reasonPhrase (pageStatus page)
    , "\r\n"
    , B.concat [TE.encodeUtf8 name <> ": " <> TE.encodeUtf8 value <> "\r\n" | (name, value) <- pageHeaders page]
    , "content-length: "
    , BC.pack (show (B.length body))
    , "\r\nconnection: close\r\n\r\n"
    , body
    ]
  where
    body = TE.encodeUtf8 (pageBody page)

reasonPhrase :: Int -> B.ByteString
reasonPhrase = \case
  200 -> "OK"
  400 -> "Bad Request"
  404 -> "Not Found"
  409 -> "Conflict"
  500 -> "Internal Server Error"
  502 -> "Bad Gateway"
  _ -> "Unknown"
