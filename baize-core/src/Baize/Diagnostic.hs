-- 助手消息上的诊断记录，对应上游 utils/diagnostics.ts。
module Baize.Diagnostic
  ( DiagnosticCode (..)
  , DiagnosticErrorInfo (..)
  , AssistantMessageDiagnostic (..)
  , exceptionName
  , errorInfoOf
  , mkDiagnostic
  , newDiagnostic
  , appendDiagnostic
  ) where

import Baize.Json (JsonObject)
import Baize.Time (nowMillis)
import Control.Exception (Exception (displayException), SomeException (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Typeable (typeOf)

-- | 错误码：字符串或数字。Haskell 的异常没有通用的 code 字段，只有具体的异常类型能给出。
data DiagnosticCode = CodeText !Text | CodeNumber !Double
  deriving (Eq, Ord, Show)

-- | 被记录的错误。
data DiagnosticErrorInfo = DiagnosticErrorInfo
  { deName :: Maybe Text
  -- ^ 异常类型的名称，例如 "ModelsError"。
  , deMessage :: !Text
  -- ^ 异常的说明。
  , deStack :: Maybe Text
  -- ^ Haskell 没有可移植的调用栈，总是 Nothing。
  , deCode :: Maybe DiagnosticCode
  }
  deriving (Eq, Show)

-- | 一条诊断：类型、时间、可选的错误与细节。
data AssistantMessageDiagnostic = AssistantMessageDiagnostic
  { diagType :: !Text
  , diagTimestamp :: !Int
  -- ^ Unix 时间戳，毫秒。
  , diagError :: Maybe DiagnosticErrorInfo
  , diagDetails :: Maybe JsonObject
  }
  deriving (Eq, Show)

-- | 异常类型的名称：类型名的最后一段，对应上游的 error.name。
exceptionName :: SomeException -> Text
exceptionName (SomeException (e :: exception)) =
  last (T.splitOn "." (T.pack (show (typeOf e))))

-- | 从异常提取名称与说明，对应上游 extractDiagnosticError。
errorInfoOf :: SomeException -> DiagnosticErrorInfo
errorInfoOf e =
  DiagnosticErrorInfo
    { deName = Just (exceptionName e)
    , deMessage = let message = T.strip (T.pack (displayException e)) in if T.null message then exceptionName e else message
    , deStack = Nothing
    , deCode = Nothing
    }

-- | 用给定的时间戳构造一条诊断。
mkDiagnostic :: Int -> Text -> Maybe DiagnosticErrorInfo -> Maybe JsonObject -> AssistantMessageDiagnostic
mkDiagnostic timestamp kind err details =
  AssistantMessageDiagnostic {diagType = kind, diagTimestamp = timestamp, diagError = err, diagDetails = details}

-- | 用当前时间构造一条关于异常的诊断。
newDiagnostic :: Text -> SomeException -> Maybe JsonObject -> IO AssistantMessageDiagnostic
newDiagnostic kind err details = do
  timestamp <- nowMillis
  pure (mkDiagnostic timestamp kind (Just (errorInfoOf err)) details)

-- | 把一条诊断追加到已有诊断之后。
appendDiagnostic :: AssistantMessageDiagnostic -> [AssistantMessageDiagnostic] -> [AssistantMessageDiagnostic]
appendDiagnostic diagnostic diagnostics = diagnostics ++ [diagnostic]
