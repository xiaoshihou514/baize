-- Claude 的严格工具上限，对应上游 api/strict-tool-limits.ts。Anthropic 与 Bedrock 共用。
module Baize.Api.Shared.StrictToolLimits
  ( isStrictToolLimitErrorMessage
  , markStrictToolLimitsExceeded
  , hasExceededStrictToolLimits
  ) where

import Baize.SessionResources (registerSessionResourceCleanup)
import Data.IORef
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

-- | Claude（Anthropic API 与 Bedrock）拒绝严格工具超出上限的请求时的消息片段。
-- 观察到的上限：20 个严格工具，所有严格工具里合计 16 个可选或联合类型的参数。
strictToolLimitErrorMessages :: [Text]
strictToolLimitErrorMessages =
  [ "The compiled grammar is too large"
  , "Too many strict tools ("
  , "Schemas contains too many parameters with union types ("
  ]

-- | 提供商的错误消息是否说请求的严格工具超出了上限。
isStrictToolLimitErrorMessage :: Text -> Bool
isStrictToolLimitErrorMessage message = any (`T.isInfixOf` message) strictToolLimitErrorMessages

-- 严格工具被拒绝过的会话。之后的请求直接把 prefer 的工具按非严格发送：工具集在轮次之间很少变，
-- 再试严格只会重复被拒，以后再切回严格又会改写工具定义、错过提示缓存。最多记这么多个会话，
-- 超出时丢掉最早的；被丢掉的会话只是多被拒一次。
maxSessionsOverStrictToolLimits :: Int
maxSessionsOverStrictToolLimits = 10000

-- 会话集合与插入顺序。
sessionsOverLimits :: IORef (Set.Set Text, Seq.Seq Text)
sessionsOverLimits = unsafePerformIO $ do
  ref <- newIORef (Set.empty, Seq.empty)
  _ <- registerSessionResourceCleanup $ \case
    Just sessionId -> modifyIORef' ref (\(set, order) -> (Set.delete sessionId set, Seq.filter (/= sessionId) order))
    Nothing -> writeIORef ref (Set.empty, Seq.empty)
  pure ref
{-# NOINLINE sessionsOverLimits #-}

-- | 记下某个会话的严格工具超出了上限；没有会话时什么都不做。
markStrictToolLimitsExceeded :: Maybe Text -> IO ()
markStrictToolLimitsExceeded Nothing = pure ()
markStrictToolLimitsExceeded (Just sessionId) = atomicModifyIORef' sessionsOverLimits $ \(set, order) ->
  if Set.member sessionId set
    then ((set, order), ())
    else
      let set' = Set.insert sessionId set
          order' = order Seq.|> sessionId
       in if Set.size set' > maxSessionsOverStrictToolLimits
            then case Seq.viewl order' of
              oldest Seq.:< rest -> ((Set.delete oldest set', rest), ())
              Seq.EmptyL -> ((set', order'), ())
            else ((set', order'), ())

-- | 这个会话之前的请求是否因严格工具超限被拒绝过。
hasExceededStrictToolLimits :: Maybe Text -> IO Bool
hasExceededStrictToolLimits Nothing = pure False
hasExceededStrictToolLimits (Just sessionId) = Set.member sessionId . fst <$> readIORef sessionsOverLimits
