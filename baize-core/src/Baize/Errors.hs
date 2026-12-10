-- ModelsError：Models 集合各操作抛出的带错误码的异常，对应上游 auth/resolve.ts 的 ModelsError。
module Baize.Errors
  ( ModelsErrorCode (..)
  , ModelsError (..)
  , modelsErrorCodeText
  , modelsError
  , modelsErrorWith
  , formatThrownValue
  , withCauseDetail
  , ProviderFailure (..)
  , failWith
  ) where

import Control.Exception (Exception (..), SomeException, throwIO)
import Data.Text (Text)
import qualified Data.Text as T

-- | 错误码，对应上游的字符串字面量联合。
data ModelsErrorCode
  = ErrModelSource
  -- ^ model_source：模型来源刷新失败。
  | ErrModelValidation
  -- ^ model_validation：模型定义未通过校验。
  | ErrProvider
  -- ^ provider：未知的提供商、模型或操作。
  | ErrStream
  -- ^ stream：流请求本身失败。
  | ErrAuth
  -- ^ auth：API 密钥解析或凭据存储失败。
  | ErrOAuth
  -- ^ oauth：OAuth 令牌刷新或登录失败。
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 错误码的线格式。
modelsErrorCodeText :: ModelsErrorCode -> Text
modelsErrorCodeText ErrModelSource = "model_source"
modelsErrorCodeText ErrModelValidation = "model_validation"
modelsErrorCodeText ErrProvider = "provider"
modelsErrorCodeText ErrStream = "stream"
modelsErrorCodeText ErrAuth = "auth"
modelsErrorCodeText ErrOAuth = "oauth"

-- | Models 集合抛出的错误。调用方通常只看『modelsErrorMessage』，所以原因的细节已经并入其中。
data ModelsError = ModelsError
  { modelsErrorCode :: !ModelsErrorCode
  , modelsErrorMessage :: !Text
  , modelsErrorCause :: Maybe SomeException
  -- ^ 底层原因。
  }

instance Show ModelsError where
  show e =
    "ModelsError "
      <> T.unpack (modelsErrorCodeText (modelsErrorCode e))
      <> ": "
      <> T.unpack (modelsErrorMessage e)

instance Exception ModelsError where
  displayException = T.unpack . modelsErrorMessage

-- | 不带原因的错误。
modelsError :: ModelsErrorCode -> Text -> ModelsError
modelsError code message = ModelsError {modelsErrorCode = code, modelsErrorMessage = message, modelsErrorCause = Nothing}

-- | 带原因的错误。原因的说明并入消息，消息里已经含有它时除外。
modelsErrorWith :: ModelsErrorCode -> Text -> SomeException -> ModelsError
modelsErrorWith code message cause =
  ModelsError
    { modelsErrorCode = code
    , modelsErrorMessage = withCauseDetail message cause
    , modelsErrorCause = Just cause
    }

-- | 把被抛出的值格式化成一行文本。
formatThrownValue :: SomeException -> Text
formatThrownValue = T.strip . T.pack . displayException

-- | 调用方只展示消息，所以把原因的说明留在消息里。
withCauseDetail :: Text -> SomeException -> Text
withCauseDetail message cause
  | T.null detail || T.isInfixOf detail message = message
  | otherwise = message <> ": " <> detail
  where
    detail = formatThrownValue cause

-- | 提供商或协议层的一般失败，展示文本就是它的消息本身。
-- 对应上游里 `throw new Error(message)` 的用法：消息会原样进入回复的 errorMessage，
-- 重试与溢出判定的正则依赖它的措辞，所以不能带任何前缀。
newtype ProviderFailure = ProviderFailure Text
  deriving (Show)

instance Exception ProviderFailure where
  displayException (ProviderFailure message) = T.unpack message

-- | 抛出一个『ProviderFailure』。
failWith :: Text -> IO a
failWith = throwIO . ProviderFailure
