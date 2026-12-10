-- 取消信号的测试。上游的 abort.test.ts 全是联网的端到端测试，这里按 AbortSignal、
-- AbortSignal.any、AbortSignal.timeout、raceWithAbortSignal 与 sleep 的语义自行设计。
module Baize.Test.AbortTests (tests) where

import Baize.Abort
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (replicateM_)
import Data.IORef
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Abort" [signalTests, combinatorTests, operationTests]

-- 原因里的 ErrorCall 文本；原因是别的异常时为 Nothing。
errorText :: Maybe SomeException -> Maybe String
errorText reason = reason >>= fromException >>= \(ErrorCall message) -> Just message

-- 运行一个应当抛异常的动作，返回异常。
expectThrow :: IO a -> IO SomeException
expectThrow action =
  try action >>= \case
    Left e -> pure e
    Right _ -> assertFailure "期望抛出异常，实际正常返回"

-- 一个不会自己结束的等待。
forever' :: IO ()
forever' = threadDelay 60_000_000

signalTests :: TestTree
signalTests =
  testGroup
    "信号"
    [ testCase "新信号没有触发，触发后有原因" $ do
        controller <- newAbortController
        let signal = controllerSignal controller
        isAborted signal >>= (@?= False)
        abortedReason signal >>= assertBool "还没有原因" . isNothing
        abort signal
        isAborted signal >>= (@?= True)
        reason <- abortedReason signal
        assertBool "默认原因是 Aborted" (isJust (reason >>= fromException @Aborted))
    , testCase "只记住第一次触发的原因" $ do
        controller <- newAbortController
        let signal = controllerSignal controller
        controllerAbortWith controller (toException (ErrorCall "第一次"))
        controllerAbortWith controller (toException (ErrorCall "第二次"))
        abort signal
        errorText <$> abortedReason signal >>= (@?= Just "第一次")
    , testCase "处理器只在第一次触发时运行一次，拿到第一次的原因" $ do
        controller <- newAbortController
        calls <- newIORef []
        _ <- onAbort (controllerSignal controller) \reason -> modifyIORef calls (errorText (Just reason) :)
        controllerAbortWith controller (toException (ErrorCall "原因"))
        controllerAbortWith controller (toException (ErrorCall "又一次"))
        readIORef calls >>= (@?= [Just "原因"])
    , testCase "处理器按登记的顺序运行" $ do
        controller <- newAbortController
        order <- newIORef []
        mapM_ (\n -> onAbort (controllerSignal controller) (const (modifyIORef order (n :)))) [1 :: Int, 2, 3]
        abort (controllerSignal controller)
        reverse <$> readIORef order >>= (@?= [1, 2, 3])
    , testCase "注销的处理器不再运行，其他处理器照常运行" $ do
        controller <- newAbortController
        removed <- newIORef False
        kept <- newIORef False
        unregister <- onAbort (controllerSignal controller) (const (writeIORef removed True))
        _ <- onAbort (controllerSignal controller) (const (writeIORef kept True))
        unregister
        abort (controllerSignal controller)
        readIORef removed >>= (@?= False)
        readIORef kept >>= (@?= True)
    , testCase "在已触发的信号上登记的处理器立刻运行，注销动作什么也不做" $ do
        controller <- newAbortController
        controllerAbortWith controller (toException (ErrorCall "早就取消了"))
        seen <- newIORef Nothing
        unregister <- onAbort (controllerSignal controller) (writeIORef seen . errorText . Just)
        readIORef seen >>= (@?= Just "早就取消了")
        unregister
    , testCase "throwIfAborted 未触发时什么也不做，触发后抛出原因" $ do
        controller <- newAbortController
        throwIfAborted (controllerSignal controller)
        controllerAbortWith controller (toException (ErrorCall "停"))
        e <- expectThrow (throwIfAborted (controllerSignal controller))
        errorText (Just e) @?= Just "停"
    , testCase "waitAborted 阻塞到触发，然后抛出原因" $ do
        controller <- newAbortController
        result <- newEmptyMVar
        forkIO' (try (waitAborted (controllerSignal controller)) >>= putMVar result)
        threadDelay 20_000
        tryReadMVar result >>= assertBool "触发之前一直在等" . isNothing
        controllerAbortWith controller (toException (ErrorCall "醒来"))
        outcome <- takeMVar result
        either (errorText . Just) (const Nothing) (outcome :: Either SomeException ()) @?= Just "醒来"
    , testCase "neverAborts 永不触发" $ do
        isAborted neverAborts >>= (@?= False)
        throwIfAborted neverAborts
    , testCase "默认原因的说明与上游一致" $
        displayException (Aborted Nothing) @?= "The operation was aborted"
    ]

-- 在另一个线程里运行动作。
forkIO' :: IO () -> IO ()
forkIO' action = () <$ forkIO action

combinatorTests :: TestTree
combinatorTests =
  testGroup
    "组合"
    [ testCase "anyOfSignals 在任一输入触发时以它的原因触发" $ do
        first <- newAbortController
        second <- newAbortController
        combined <- anyOfSignals [controllerSignal first, controllerSignal second]
        isAborted combined >>= (@?= False)
        controllerAbortWith second (toException (ErrorCall "第二个"))
        errorText <$> abortedReason combined >>= (@?= Just "第二个")
        controllerAbortWith first (toException (ErrorCall "第一个"))
        errorText <$> abortedReason combined >>= (@?= Just "第二个")
    , testCase "anyOfSignals 的输入已触发时立刻触发" $ do
        done <- newAbortController
        controllerAbortWith done (toException (ErrorCall "已取消"))
        pending <- newAbortController
        combined <- anyOfSignals [controllerSignal pending, controllerSignal done]
        errorText <$> abortedReason combined >>= (@?= Just "已取消")
    , testCase "没有输入的 anyOfSignals 永不触发" $ do
        combined <- anyOfSignals []
        threadDelay 10_000
        isAborted combined >>= (@?= False)
    , testCase "触发组合信号不会触发输入" $ do
        source <- newAbortController
        combined <- anyOfSignals [controllerSignal source]
        abort combined
        isAborted (controllerSignal source) >>= (@?= False)
    , testCase "timeoutSignal 到时以 TimedOut 触发" $ do
        signal <- timeoutSignal 30
        isAborted signal >>= (@?= False)
        e <- expectThrow (waitAborted signal)
        case fromException e of
          Just (TimedOut milliseconds) -> milliseconds @?= 30
          Nothing -> assertFailure ("原因不是 TimedOut：" <> show e)
        displayException (TimedOut 30) @?= "Timed out after 30 ms"
    , testCase "负的超时立刻触发" $ do
        signal <- timeoutSignal (-5)
        e <- expectThrow (waitAborted signal)
        fmap (\(TimedOut ms) -> ms) (fromException e) @?= Just 0
    ]

operationTests :: TestTree
operationTests =
  testGroup
    "操作"
    [ testCase "raceAbort 在信号不触发时返回操作的结果" $
        raceAbort neverAborts (pure (42 :: Int)) >>= (@?= 42)
    , testCase "raceAbort 传出操作自己的异常" $ do
        e <- expectThrow (raceAbort neverAborts (throwIO (ErrorCall "操作失败") :: IO ()))
        errorText (Just e) @?= Just "操作失败"
    , testCase "raceAbort 在信号已触发时不启动操作" $ do
        controller <- newAbortController
        controllerAbortWith controller (toException (ErrorCall "先取消"))
        started <- newIORef False
        e <- expectThrow (raceAbort (controllerSignal controller) (writeIORef started True))
        errorText (Just e) @?= Just "先取消"
        readIORef started >>= (@?= False)
    , testCase "raceAbort 触发时取消正在运行的操作，并抛出信号的原因" $ do
        controller <- newAbortController
        started <- newEmptyMVar
        cleaned <- newEmptyMVar
        let operation = (putMVar started () >> forever') `onException` putMVar cleaned ()
        result <- newEmptyMVar
        forkIO' (try (raceAbort (controllerSignal controller) operation) >>= putMVar result)
        takeMVar started
        controllerAbortWith controller (toException (ErrorCall "取消操作"))
        outcome <- takeMVar result
        either (errorText . Just) (const Nothing) (outcome :: Either SomeException ()) @?= Just "取消操作"
        -- 返回之前操作已经被取消。
        tryReadMVar cleaned >>= (@?= Just ())
    , testCase "watchAbort 触发时立刻返回，但操作继续运行到结束" $ do
        controller <- newAbortController
        started <- newEmptyMVar
        release <- newEmptyMVar
        finished <- newEmptyMVar
        let operation = putMVar started () >> takeMVar release >> putMVar finished "完成"
        result <- newEmptyMVar
        forkIO' (try (watchAbort (controllerSignal controller) operation) >>= putMVar result)
        takeMVar started
        controllerAbortWith controller (toException (ErrorCall "不等了"))
        outcome <- takeMVar result
        either (errorText . Just) (const Nothing) (outcome :: Either SomeException ()) @?= Just "不等了"
        tryReadMVar finished >>= (@?= Nothing)
        putMVar release ()
        takeMVar finished >>= (@?= ("完成" :: String))
    , testCase "watchAbort 在信号不触发时返回结果并传出异常" $ do
        watchAbort neverAborts (pure 'x') >>= (@?= 'x')
        e <- expectThrow (watchAbort neverAborts (throwIO (ErrorCall "坏了") :: IO ()))
        errorText (Just e) @?= Just "坏了"
    , testCase "watchAbort 在信号已触发时不启动操作" $ do
        controller <- newAbortController
        abort (controllerSignal controller)
        started <- newIORef False
        e <- expectThrow (watchAbort (controllerSignal controller) (writeIORef started True))
        assertBool "原因是 Aborted" (isJust (fromException @Aborted e))
        readIORef started >>= (@?= False)
    , testCase "sleepAbort 睡满时间后正常返回" $ do
        front <- getCurrentTime
        sleepAbort neverAborts 30
        back <- getCurrentTime
        assertBool "至少睡了 30 毫秒" (diffUTCTime back front >= 0.029)
    , testCase "sleepAbort 在信号触发时提前结束并抛出原因" $ do
        controller <- newAbortController
        result <- newEmptyMVar
        front <- getCurrentTime
        forkIO' (try (sleepAbort (controllerSignal controller) 10_000) >>= putMVar result)
        threadDelay 20_000
        controllerAbortWith controller (toException (ErrorCall "醒醒"))
        outcome <- takeMVar result
        back <- getCurrentTime
        either (errorText . Just) (const Nothing) (outcome :: Either SomeException ()) @?= Just "醒醒"
        assertBool "远早于十秒" (diffUTCTime back front < 5)
    , testCase "sleepAbort 在信号已触发时立刻抛出" $ do
        controller <- newAbortController
        abort (controllerSignal controller)
        e <- expectThrow (sleepAbort (controllerSignal controller) 10_000)
        assertBool "原因是 Aborted" (isJust (fromException @Aborted e))
    , testCase "许多次 raceAbort 之后信号上不残留处理器" $ do
        -- 每次 raceAbort 只在运行期间等待信号；结束后触发信号不应再唤醒任何东西。
        controller <- newAbortController
        replicateM_ 1000 (raceAbort (controllerSignal controller) (pure ()))
        calls <- newIORef (0 :: Int)
        _ <- onAbort (controllerSignal controller) (const (modifyIORef calls (+ 1)))
        abort (controllerSignal controller)
        readIORef calls >>= (@?= 1)
    ]
