-- ModelsError：Models 集合各操作抛出的带错误码的异常，对应上游 auth/resolve.ts 的 ModelsError。
module Baize.Errors
  ( ModelsErrorCode (..)
  , ModelsError (..)
  , modelsErrorCodeText
  , modelsError
  , modelsErrorWith
  , formatThrownValue
  , withCauseDetail
  ) where

import Control.Exception (Exception (..), SomeException)
import Data.Text (Text)
import qualified Data.Text as T

-- | 错误码，对应上游的字符串字面量联合。
data ModelsErrorCode
  = ModelSource
  -- ^ model_source：模型来源刷新失败。
  | ModelValidation
  -- ^ model_validation：模型定义未通过校验。
  | ProviderError
  -- ^ provider：未知的提供商、模型或操作。
  | StreamError
  -- ^ stream：流请求本身失败。
  | AuthError
  -- ^ auth：API 密钥解析或凭据存储失败。
  | OAuthError
  -- ^ oauth：OAuth 令牌刷新或登录失败。
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 错误码的线格式。
modelsErrorCodeText :: ModelsErrorCode -> Text
modelsErrorCodeText ModelSource = "model_source"
modelsErrorCodeText ModelValidation = "model_validation"
modelsErrorCodeText ProviderError = "provider"
modelsErrorCodeText StreamError = "stream"
modelsErrorCodeText AuthError = "auth"
modelsErrorCodeText OAuthError = "oauth"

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
