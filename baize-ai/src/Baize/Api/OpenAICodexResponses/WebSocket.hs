-- Codex 的 WebSocket 传输：连接、按会话与账户缓存的连接、续接状态与调试统计，
-- 对应上游 api/openai-codex-responses.ts 的 WebSocket 部分。
--
-- 连接经由『WebSocketConnector』建立，默认用 websockets 与 wuss 库；测试可以换成假的连接。
-- 缓存与统计是进程共用的，与上游的模块级 Map 一样；会话结束时经由
-- "Baize.SessionResources" 清理。
module Baize.Api.OpenAICodexResponses.WebSocket
  ( -- * 连接
    CodexSocket (..)
  , SocketEvent (..)
  , WebSocketConnector
  , defaultWebSocketConnector
  , connectWebSocket
  , closeSocketSilently
  , WaitResult (..)
  , awaitSocketEvent
  , drainSocketEvents
  , closeEventMessage
    -- * 缓存
  , Continuation (..)
  , CachedConnection
  , connectionContinuation
  , AcquiredSocket (..)
  , acquireWebSocket
    -- * 调试统计
  , OpenAICodexWebSocketDebugStats (..)
  , getOpenAICodexWebSocketDebugStats
  , resetOpenAICodexWebSocketDebugStats
  , closeOpenAICodexWebSocketSessions
  , modifyDebugStats
  , isWebSocketSseFallbackActive
  , recordWebSocketSseFallback
  , recordWebSocketFailure
  ) where

import Baize.Abort
import Baize.Errors (failWith)
import Baize.Json (JsonValue)
import Baize.SessionResources (registerSessionResourceCleanup)
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.Async (waitCatchSTM, withAsync)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forM_, unless, void)
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Unique (Unique, newUnique)
import qualified Network.URI as URI
import qualified Network.WebSockets as WS
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import qualified Wuss

-- 连接

-- | 连接上到达的事件。
data SocketEvent
  = SocketMessage !Text
  -- ^ 一条文本或二进制消息，按 UTF-8 解码。
  | SocketError !Text
  -- ^ 连接出错，附说明。
  | SocketClosed (Maybe Int) (Maybe Text)
  -- ^ 连接关闭，附关闭码与原因。

-- | 一个已经打开的 WebSocket 连接。
data CodexSocket = CodexSocket
  { socketSend :: Text -> IO ()
  , socketNext :: STM SocketEvent
  -- ^ 下一个事件；没有时阻塞。
  , socketClose :: Int -> Text -> IO ()
  -- ^ 以关闭码与原因关闭连接。
  , socketIsOpen :: IO Bool
  }

-- | 打开一个连接：参数是网址与握手请求头。阻塞到连接打开；失败时抛出异常。
type WebSocketConnector = Text -> [(Text, Text)] -> IO CodexSocket

-- | 用 websockets（ws://）与 wuss（wss://）建立连接。接收在后台线程里进行。
defaultWebSocketConnector :: WebSocketConnector
defaultWebSocketConnector url headers = do
  (secure, host, port, path) <- maybe (failWith ("Invalid WebSocket URL: " <> url)) pure (parseWebSocketUrl url)
  events <- newTQueueIO
  open <- newTVarIO True
  opened <- newEmptyMVar
  let handshakeHeaders = [(CI.mk (TE.encodeUtf8 name), TE.encodeUtf8 value) | (name, value) <- headers]
      decode = TE.decodeUtf8With lenientDecode . BL.toStrict
      receiveLoop connection = do
        message <- WS.receiveDataMessage connection
        atomically . writeTQueue events . SocketMessage $ case message of
          WS.Text bytes _ -> decode bytes
          WS.Binary bytes -> decode bytes
        receiveLoop connection
      app connection = putMVar opened (Right connection) >> receiveLoop connection
      run
        | secure = Wuss.runSecureClientWith host (fromIntegral port) path WS.defaultConnectionOptions handshakeHeaders app
        | otherwise = WS.runClientWith host port path WS.defaultConnectionOptions handshakeHeaders app
  thread <- forkIO $
    run `catch` \(e :: SomeException) -> do
      atomically (writeTVar open False)
      beforeOpen <- tryPutMVar opened (Left e)
      unless beforeOpen . atomically . writeTQueue events $ case fromException e of
        Just (WS.CloseRequest code reason) -> SocketClosed (Just (fromIntegral code)) (nonEmpty (decode reason))
        Just WS.ConnectionClosed -> SocketClosed Nothing Nothing
        _ -> SocketError (T.strip (T.pack (displayException e)))
  result <- takeMVar opened `onException` killThread thread
  connection <- either throwIO pure result
  pure
    CodexSocket
      { socketSend = WS.sendTextData connection
      , socketNext = readTQueue events
      , socketClose = \code reason -> do
          atomically (writeTVar open False)
          void (try @SomeException (WS.sendCloseCode connection (fromIntegral code) reason))
          -- 等对方确认关闭的时间有限，之后结束接收线程。
          void . forkIO $ threadDelay 1_000_000 >> killThread thread
      , socketIsOpen = readTVarIO open
      }
  where
    nonEmpty text = if T.null text then Nothing else Just text

-- ws:// 或 wss:// 网址的主机、端口与带查询的路径。
parseWebSocketUrl :: Text -> Maybe (Bool, String, Int, String)
parseWebSocketUrl url = do
  uri <- URI.parseURI (T.unpack url)
  secure <- case URI.uriScheme uri of
    "wss:" -> Just True
    "ws:" -> Just False
    _ -> Nothing
  authority <- URI.uriAuthority uri
  port <- case URI.uriPort authority of
    "" -> Just (if secure then 443 else 80)
    ':' : digits -> readMaybe digits
    _ -> Nothing
  let path = case URI.uriPath uri of
        "" -> "/"
        value -> value
  pure (secure, URI.uriRegName authority, port, path <> URI.uriQuery uri)

-- 默认的连接超时。
defaultConnectTimeoutMs :: Int
defaultConnectTimeoutMs = 15_000

-- | 打开连接，带取消与连接超时（Nothing 用默认的 15 秒，非正数不设超时）。
connectWebSocket :: WebSocketConnector -> Text -> [(Text, Text)] -> AbortSignal -> Maybe Int -> IO CodexSocket
connectWebSocket connector url headers signal connectTimeoutMs = do
  throwIfAborted signal
  let timeoutMs = fromMaybe defaultConnectTimeoutMs connectTimeoutMs
  timer <- if timeoutMs > 0 then Just <$> registerDelay (timeoutMs * 1000) else pure Nothing
  outcome <- withAsync (connector url headers) $ \connecting ->
    atomically $
      (Right <$> waitCatchSTM connecting)
        `orElse` (abortedReasonSTM signal >>= maybe retry (pure . Left . Just))
        `orElse` (maybe retry (\delay -> readTVar delay >>= check >> pure (Left Nothing)) timer)
  case outcome of
    Right (Right socket) -> pure socket
    Right (Left err) -> throwIO err
    Left (Just reason) -> throwIO reason
    Left Nothing -> failWith ("WebSocket connect timeout after " <> T.pack (show timeoutMs) <> "ms")

-- | 关闭连接，忽略错误。
closeSocketSilently :: CodexSocket -> Int -> Text -> IO ()
closeSocketSilently socket code reason = void (try @SomeException (socketClose socket code reason))

-- | 等待下一个事件的结果。
data WaitResult
  = WaitEvent SocketEvent
  | WaitAborted SomeException
  -- ^ 取消信号触发，附原因。
  | WaitIdle
  -- ^ 空闲超时。

-- | 等下一个事件，至多等『idleTimeoutMs』毫秒（Nothing 或非正数时不限），取消信号触发时立刻返回。
awaitSocketEvent :: CodexSocket -> AbortSignal -> Maybe Int -> IO WaitResult
awaitSocketEvent socket signal idleTimeoutMs = do
  timer <- case idleTimeoutMs of
    Just milliseconds | milliseconds > 0 -> Just <$> registerDelay (milliseconds * 1000)
    _ -> pure Nothing
  atomically $
    (WaitAborted <$> (abortedReasonSTM signal >>= maybe retry pure))
      `orElse` (WaitEvent <$> socketNext socket)
      `orElse` (maybe retry (\delay -> readTVar delay >>= check >> pure WaitIdle) timer)

-- | 丢掉上一次请求结束之后到达的消息：上游在请求之间不监听连接，这些消息不会被看到。
drainSocketEvents :: CodexSocket -> IO ()
drainSocketEvents socket = do
  pending <- atomically ((Just <$> socketNext socket) `orElse` pure Nothing)
  case pending of
    Just (SocketMessage _) -> drainSocketEvents socket
    _ -> pure ()

-- | 关闭事件的说明，形如 "WebSocket closed 1006 reason"。
closeEventMessage :: Maybe Int -> Maybe Text -> Text
closeEventMessage code reason = T.strip ("WebSocket closed" <> codeText <> reasonText)
  where
    codeText = maybe "" (\value -> " " <> T.pack (show value)) code
    reasonText = case reason of
      Just value | not (T.null value) -> " " <> value
      _ | code == Just 1009 -> " message too big"
      _ -> ""

-- 缓存

-- 缓存的连接空闲多久后关闭。
sessionWebSocketCacheTtlMs :: Int
sessionWebSocketCacheTtlMs = 5 * 60 * 1000

-- 服务端在 60 分钟后关闭连接，进行中的回复也会丢失。新请求在 45 分钟后改开新连接，给长回复留出 15 分钟。
sessionWebSocketMaxAgeMs :: Int
sessionWebSocketMaxAgeMs = 45 * 60 * 1000

-- | 连接上一次请求的续接状态：下一次请求的 input 以它为前缀时只发增量。
data Continuation = Continuation
  { contLastRequestBody :: JsonValue
  , contLastResponseId :: !Text
  , contLastResponseItems :: [JsonValue]
  }

-- | 按会话与账户缓存的连接。
data CachedConnection = CachedConnection
  { ccKey :: Unique
  , ccSocket :: CodexSocket
  , ccCreatedAt :: !Int
  , ccBusy :: IORef Bool
  , ccIdleTimer :: IORef (Maybe ThreadId)
  , ccContinuation :: IORef (Maybe Continuation)
  }

-- | 连接的续接状态。
connectionContinuation :: CachedConnection -> IORef (Maybe Continuation)
connectionContinuation = ccContinuation

-- | 一次请求取得的连接。
data AcquiredSocket = AcquiredSocket
  { acquiredSocket :: CodexSocket
  , acquiredEntry :: Maybe CachedConnection
  -- ^ 缓存的连接；一次性连接没有。
  , acquiredReused :: !Bool
  , acquiredRelease :: Bool -> IO ()
  -- ^ 请求结束时调用。参数为 True 时尽量留在缓存里，否则关闭。
  }

-- 进程共用的状态。
data CodexState = CodexState
  { stSessions :: MVar (Map.Map Text (Map.Map Text CachedConnection))
  , stStats :: IORef (Map.Map Text OpenAICodexWebSocketDebugStats)
  , stFallback :: IORef (Set.Set Text)
  }

codexState :: CodexState
codexState = unsafePerformIO $ do
  state <- CodexState <$> newMVar Map.empty <*> newIORef Map.empty <*> newIORef Set.empty
  _ <- registerSessionResourceCleanup (closeSessionsIn state)
  pure state
{-# NOINLINE codexState #-}

cancelIdleTimer :: CachedConnection -> IO ()
cancelIdleTimer entry = do
  timer <- atomicModifyIORef' (ccIdleTimer entry) (Nothing,)
  forM_ timer killThread

-- 从缓存里删掉这个连接（如果它还在）。调用方持有锁。
removeEntry :: Text -> Text -> CachedConnection -> Map.Map Text (Map.Map Text CachedConnection) -> Map.Map Text (Map.Map Text CachedConnection)
removeEntry sessionId accountId entry table = case Map.lookup sessionId table of
  Just accounts
    | Just current <- Map.lookup accountId accounts
    , ccKey current == ccKey entry ->
        let remaining = Map.delete accountId accounts
         in if Map.null remaining then Map.delete sessionId table else Map.insert sessionId remaining table
  _ -> table

scheduleExpiry :: Text -> Text -> CachedConnection -> IO ()
scheduleExpiry sessionId accountId entry = do
  cancelIdleTimer entry
  timer <- forkIO $ do
    threadDelay (sessionWebSocketCacheTtlMs * 1000)
    modifyMVar_ (stSessions codexState) $ \table -> do
      busy <- readIORef (ccBusy entry)
      if busy
        then pure table
        else do
          closeSocketSilently (ccSocket entry) 1000 "idle_timeout"
          pure (removeEntry sessionId accountId entry table)
  writeIORef (ccIdleTimer entry) (Just timer)

-- 缓存里的连接怎么处理。
data Decision = Reuse CachedConnection | ConnectCached | ConnectOneShot

-- | 取得一个连接。没有会话时是用完即关的一次性连接；有会话时复用这个会话与账户空闲、未过期的
-- 缓存连接，缓存连接正忙时开一个一次性连接。参数里的时钟给出当前的毫秒时间。
acquireWebSocket ::
  WebSocketConnector ->
  IO Int ->
  Text ->
  [(Text, Text)] ->
  Maybe Text ->
  Text ->
  AbortSignal ->
  Maybe Int ->
  IO AcquiredSocket
acquireWebSocket connector clock url headers sessionId accountId signal connectTimeoutMs = case sessionId of
  Nothing -> oneShot
  Just session -> do
    now <- clock
    decision <- modifyMVar (stSessions codexState) $ \table ->
      case Map.lookup session table >>= Map.lookup accountId of
        Nothing -> pure (table, ConnectCached)
        Just cached -> do
          cancelIdleTimer cached
          busy <- readIORef (ccBusy cached)
          open <- socketIsOpen (ccSocket cached)
          if
            | not busy && now - ccCreatedAt cached >= sessionWebSocketMaxAgeMs -> do
                closeSocketSilently (ccSocket cached) 1000 "connection_age_limit"
                pure (removeEntry session accountId cached table, ConnectCached)
            | not busy && open -> do
                writeIORef (ccBusy cached) True
                pure (table, Reuse cached)
            | busy -> pure (table, ConnectOneShot)
            | otherwise -> do
                closeSocketSilently (ccSocket cached) 1000 "done"
                pure (removeEntry session accountId cached table, ConnectCached)
    case decision of
      Reuse entry -> pure (AcquiredSocket (ccSocket entry) (Just entry) True (releaseCached session entry))
      ConnectOneShot -> oneShot
      ConnectCached -> do
        socket <- connectWebSocket connector url headers signal connectTimeoutMs
        entry <-
          CachedConnection
            <$> newUnique
            <*> pure socket
            <*> pure now
            <*> newIORef True
            <*> newIORef Nothing
            <*> newIORef Nothing
        modifyMVar_ (stSessions codexState) (pure . Map.insertWith Map.union session (Map.singleton accountId entry))
        pure (AcquiredSocket socket (Just entry) False (releaseCached session entry))
  where
    oneShot = do
      socket <- connectWebSocket connector url headers signal connectTimeoutMs
      pure (AcquiredSocket socket Nothing False (\_ -> closeSocketSilently socket 1000 "done"))
    releaseCached session entry keep = do
      open <- socketIsOpen (ccSocket entry)
      if not keep || not open
        then do
          closeSocketSilently (ccSocket entry) 1000 "done"
          cancelIdleTimer entry
          modifyMVar_ (stSessions codexState) (pure . removeEntry session accountId entry)
        else do
          writeIORef (ccBusy entry) False
          scheduleExpiry session accountId entry

-- 调试统计

-- | 一个会话的 WebSocket 调试统计。
data OpenAICodexWebSocketDebugStats = OpenAICodexWebSocketDebugStats
  { statsRequests :: !Int
  , statsConnectionsCreated :: !Int
  , statsConnectionsReused :: !Int
  , statsCachedContextRequests :: !Int
  , statsStoreTrueRequests :: !Int
  , statsFullContextRequests :: !Int
  , statsDeltaRequests :: !Int
  , statsLastInputItems :: !Int
  , statsLastDeltaInputItems :: Maybe Int
  , statsLastPreviousResponseId :: Maybe Text
  , statsWebsocketFailures :: !Int
  , statsSseFallbacks :: !Int
  , statsWebsocketFallbackActive :: Maybe Bool
  , statsLastWebSocketError :: Maybe Text
  }
  deriving (Eq, Show)

emptyStats :: OpenAICodexWebSocketDebugStats
emptyStats = OpenAICodexWebSocketDebugStats 0 0 0 0 0 0 0 0 Nothing Nothing 0 0 Nothing Nothing

-- | 一个会话的统计；没有请求过时为 Nothing。
getOpenAICodexWebSocketDebugStats :: Text -> IO (Maybe OpenAICodexWebSocketDebugStats)
getOpenAICodexWebSocketDebugStats sessionId = Map.lookup sessionId <$> readIORef (stStats codexState)

-- | 清除一个会话（Nothing 时全部会话）的统计与 SSE 回退标记。
resetOpenAICodexWebSocketDebugStats :: Maybe Text -> IO ()
resetOpenAICodexWebSocketDebugStats = \case
  Just sessionId -> do
    atomicModifyIORef' (stStats codexState) (\table -> (Map.delete sessionId table, ()))
    atomicModifyIORef' (stFallback codexState) (\sessions -> (Set.delete sessionId sessions, ()))
  Nothing -> do
    atomicWriteIORef (stStats codexState) Map.empty
    atomicWriteIORef (stFallback codexState) Set.empty

-- | 关闭一个会话（Nothing 时全部会话）缓存的连接。会话结束时自动调用。
closeOpenAICodexWebSocketSessions :: Maybe Text -> IO ()
closeOpenAICodexWebSocketSessions = closeSessionsIn codexState

closeSessionsIn :: CodexState -> Maybe Text -> IO ()
closeSessionsIn state sessionId = modifyMVar_ (stSessions state) $ \table -> do
  let (closing, remaining) = case sessionId of
        Just session -> (maybe [] Map.elems (Map.lookup session table), Map.delete session table)
        Nothing -> (concatMap Map.elems (Map.elems table), Map.empty)
  forM_ closing $ \entry -> do
    cancelIdleTimer entry
    closeSocketSilently (ccSocket entry) 1000 "debug_close"
  pure remaining

-- | 修改一个会话的统计（没有时先建一个空的）。
modifyDebugStats :: Text -> (OpenAICodexWebSocketDebugStats -> OpenAICodexWebSocketDebugStats) -> IO ()
modifyDebugStats sessionId f =
  atomicModifyIORef' (stStats codexState) (\table -> (Map.alter (Just . f . fromMaybe emptyStats) sessionId table, ()))

-- | 这个会话的 WebSocket 是否失败过，此后改用 SSE。
isWebSocketSseFallbackActive :: Maybe Text -> IO Bool
isWebSocketSseFallbackActive = \case
  Nothing -> pure False
  Just sessionId -> Set.member sessionId <$> readIORef (stFallback codexState)

-- | 记一次回退到 SSE。
recordWebSocketSseFallback :: Maybe Text -> IO ()
recordWebSocketSseFallback = \case
  Nothing -> pure ()
  Just sessionId -> do
    active <- isWebSocketSseFallbackActive (Just sessionId)
    modifyDebugStats sessionId (\s -> s {statsSseFallbacks = statsSseFallbacks s + 1, statsWebsocketFallbackActive = Just active})

-- | 记一次 WebSocket 失败：此后这个会话改用 SSE。
recordWebSocketFailure :: Maybe Text -> Text -> IO ()
recordWebSocketFailure sessionId message = case sessionId of
  Nothing -> pure ()
  Just session -> do
    atomicModifyIORef' (stFallback codexState) (\sessions -> (Set.insert session sessions, ()))
    modifyDebugStats session $ \s ->
      s
        { statsWebsocketFailures = statsWebsocketFailures s + 1
        , statsLastWebSocketError = Just message
        , statsWebsocketFallbackActive = Just True
        }
