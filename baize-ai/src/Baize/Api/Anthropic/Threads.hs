-- Anthropic 的消息线程，对应上游 anthropic-messages.ts 里 threadState 一节。
--
-- 服务端保存一个线程的对话，所以请求可以从上一次回复续接，只发送新的消息。白泽仍然构造完整的
-- 请求；『prepareThreadRequest』把它与会话上一次的请求比较，先前的部分都没有变时只发送新的部分。
module Baize.Api.Anthropic.Threads
  ( ThreadEntry (..)
  , PreparedThread (..)
  , ThreadPrefixKey (..)
  , hashThreadPrefix
  , createThreadRequest
  , prepareThreadRequest
  , recordThreadEntry
  , disableThreads
  , ThreadRejection (..)
  , classifyThreadRejection
  , threadErrorCode
  ) where

import Baize.Http.Status (HttpStatusError (..))
import Baize.Json
import Baize.SessionResources (registerSessionResourceCleanup)
import Crypto.Hash (SHA256 (..), hashWith)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

-- | 会话下一次请求可以续接的位置。
data ThreadEntry = ThreadEntry
  { tePrefixCount :: !Int
  -- ^ 上一次完整请求（按发送的样子）加上转换后的回复的消息数。
  , tePrefixHash :: !Text
  -- ^ 『hashThreadPrefix』对这些消息与请求设置的结果。
  , teReplyId :: !Text
  -- ^ 要续接的回复的 id。
  }

-- 会话的线程状态：续接的位置，或端点拒绝线程之后的关闭。
data ThreadSlot = ThreadAt !ThreadEntry | ThreadsOff

-- 最多记这么多个会话。会话结束时状态由 cleanupSessionResources 释放；这个上限只为从不调用它的
-- 库用户约束内存。丢掉最久没有更新的会话代价很小：它的线程多半已在服务端过期，否则下次请求
-- 只是新开一个线程。
maxThreadStateEntries :: Int
maxThreadStateEntries = 10000

-- 会话到（更新序号，状态）的表，以及序号到会话的表，用来找出最久没有更新的会话。
data ThreadTable = ThreadTable
  { ttNext :: !Int
  , ttSlots :: !(Map.Map Text (Int, ThreadSlot))
  , ttOrder :: !(Map.Map Int Text)
  }

threadTable :: IORef ThreadTable
threadTable = unsafePerformIO $ do
  ref <- newIORef (ThreadTable 0 Map.empty Map.empty)
  _ <- registerSessionResourceCleanup $ \case
    Just sessionId -> atomicModifyIORef' ref (\table -> (deleteSession sessionId table, ()))
    Nothing -> atomicWriteIORef ref (ThreadTable 0 Map.empty Map.empty)
  pure ref
{-# NOINLINE threadTable #-}

deleteSession :: Text -> ThreadTable -> ThreadTable
deleteSession sessionId table = case Map.lookup sessionId (ttSlots table) of
  Nothing -> table
  Just (stamp, _) -> table {ttSlots = Map.delete sessionId (ttSlots table), ttOrder = Map.delete stamp (ttOrder table)}

-- 设置会话的状态，并把它移到最新；超出上限时丢掉最久没有更新的会话。
setThreadSlot :: Text -> ThreadSlot -> IO ()
setThreadSlot sessionId slot = atomicModifyIORef' threadTable $ \table0 ->
  let table = deleteSession sessionId table0
      stamp = ttNext table
      inserted =
        table
          { ttNext = stamp + 1
          , ttSlots = Map.insert sessionId (stamp, slot) (ttSlots table)
          , ttOrder = Map.insert stamp sessionId (ttOrder table)
          }
      capped = case Map.lookupMin (ttOrder inserted) of
        Just (_, oldest) | Map.size (ttSlots inserted) > maxThreadStateEntries -> deleteSession oldest inserted
        _ -> inserted
   in (capped, ())

-- | 端点不能使用线程：这个会话之后不再发送 thread 字段。
disableThreads :: Text -> IO ()
disableThreads sessionId = setThreadSlot sessionId ThreadsOff

-- | 记下会话下一次请求可以续接的位置。
recordThreadEntry :: Text -> ThreadEntry -> IO ()
recordThreadEntry sessionId entry = setThreadSlot sessionId (ThreadAt entry)

-- | 线程必须保持不变的、请求之外的设置：提供商与端点（线程只存在于一个端点上）。
data ThreadPrefixKey = ThreadPrefixKey
  { tpkProvider :: !Text
  , tpkBaseUrl :: !Text
  }

-- | 续接所依赖的一切的哈希：线程内必须不变的设置（按发送的样子），以及服务端已经保存的消息。
--
-- continue 不带 system 与 tools，服务端沿用线程自己的，所以只有这里能发现它们（包括缓存标记）
-- 的变化。其余固定字段的变化服务端以 thread_fingerprint_mismatch 拒绝；在这里检查省下那次被拒的请求。
-- 消息先归一化，对 API 意义相同的消息哈希相同。
hashThreadPrefix :: ThreadPrefixKey -> JsonObject -> [JsonValue] -> Text
hashThreadPrefix key params messages =
  T.pack (show (hashWith SHA256 (BL.toStrict (A.encode settings <> A.encode (map normalizeMessage messages)))))
  where
    field name = maybe A.Null id (jsonLookup name params)
    settings =
      A.toJSON
        [ A.String (tpkProvider key)
        , A.String (tpkBaseUrl key)
        , field "model"
        , field "system"
        , field "tools"
        , field "thinking"
        , field "output_config"
        , field "tool_choice"
        , field "betas"
        , field "fallbacks"
        ]

-- 缓存标记不改变消息的意义，但会移动：白泽把它放在最新的消息上，上一次请求里带着它的消息这次没有。
-- 为了挂上这个标记，最新的用户消息的字符串内容作为一个文本块发送；下一次请求又以字符串发送同一条消息。
normalizeMessage :: JsonValue -> JsonValue
normalizeMessage = \case
  A.Object object -> A.Object (KeyMap.mapMaybeWithKey normalizeMember object)
  A.Array values -> A.toJSON (map normalizeMessage (foldr (:) [] values))
  other -> other
  where
    normalizeMember key value
      | key == "cache_control" = Nothing
      | key == "content", A.String text <- value = Just (A.toJSON [A.object [("type", "text"), ("text", A.String text)]])
      | otherwise = Just (normalizeMessage value)

-- | 一个带 thread 字段的请求。
data PreparedThread = PreparedThread
  { ptSessionId :: !Text
  , ptBody :: !JsonObject
  }

-- | 新开一个线程的请求：完整的请求加上 thread: {type: "create"}。
createThreadRequest :: Text -> JsonObject -> PreparedThread
createThreadRequest sessionId params =
  PreparedThread sessionId (KeyMap.insert "thread" (A.object [("type", "create")]) params)

-- | 会话的线程请求。线程已关闭时为 Nothing；先前的部分没有变且有新消息时续接，否则新开线程。
prepareThreadRequest :: ThreadPrefixKey -> Text -> JsonObject -> IO (Maybe PreparedThread)
prepareThreadRequest key sessionId params = do
  table <- readIORef threadTable
  let messages = maybe [] id (jsonLookup "messages" params >>= jsonList)
  case snd <$> Map.lookup sessionId (ttSlots table) of
    Just ThreadsOff -> pure Nothing
    Just (ThreadAt entry)
      | length messages > tePrefixCount entry
      , hashThreadPrefix key params (take (tePrefixCount entry) messages) == tePrefixHash entry -> do
          -- 每个回复只能续接一次；删掉状态也让并发的请求不会去尝试。
          atomicModifyIORef' threadTable (\t -> (deleteSession sessionId t, ()))
          let rest = KeyMap.delete "system" (KeyMap.delete "tools" params)
          pure . Just . PreparedThread sessionId $
            KeyMap.insert "thread" (A.object [("type", "continue"), ("previous_message_id", A.String (teReplyId entry))]) $
              KeyMap.insert "messages" (A.toJSON (drop (tePrefixCount entry) messages)) rest
    _ -> pure (Just (createThreadRequest sessionId params))

-- | 线程请求被拒绝的原因。
data ThreadRejection
  = StartNewThread !Text
  -- ^ 旧线程不能续接（过期、竞争或固定设置变了），新开线程能解决。带着错误码。
  | ThreadsUnsupported !Text
  -- ^ 端点不能使用线程。带着写进诊断的原因：错误码或状态码。
  | NotAboutThread
  -- ^ 与线程无关的错误，重发只会再失败。

newThreadErrors :: [Text]
newThreadErrors = ["thread_not_found", "thread_already_continued", "thread_continue_in_flight", "thread_fingerprint_mismatch"]

-- | Anthropic 放在线程拒绝的 error.details 里的 error_code。
threadErrorCode :: HttpStatusError -> Maybe Text
threadErrorCode statusError = case parseJsonWithRepair (httpErrorBody statusError) of
  Right (A.Object body) -> do
    errorObject <- jsonLookup "error" body >>= jsonValueObject
    details <- jsonLookup "details" errorObject >>= jsonValueObject
    jsonLookup "error_code" details >>= jsonText
  _ -> Nothing

-- | 判断一次被拒绝的线程请求该怎么办。端点不认识 thread 字段时没有错误码，以 400 拒绝
-- （"thread: Extra inputs are not permitted"），例如 anthropic-beta 请求头里没有线程 beta 时。
classifyThreadRejection :: HttpStatusError -> Text -> ThreadRejection
classifyThreadRejection statusError message = case threadErrorCode statusError of
  Just code
    | code `elem` newThreadErrors -> StartNewThread code
    | code == "thread_unsupported_request" -> ThreadsUnsupported code
    | otherwise -> NotAboutThread
  Nothing
    | httpErrorStatus statusError == 400 && "thread" `T.isInfixOf` message -> ThreadsUnsupported (T.pack (show (httpErrorStatus statusError)))
    | otherwise -> NotAboutThread
