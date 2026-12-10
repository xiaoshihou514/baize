-- 用户手工粘贴的授权码或重定向 URL 的解析，对应上游 anthropic.ts 与 openai-codex.ts 里相同的 parseAuthorizationInput。
module Baize.OAuth.ManualInput
  ( AuthorizationInput (..)
  , parseAuthorizationInput
  ) where

import Baize.OAuth.Url (formDecode, parseUrl, urlQueryParam)
import Data.Text (Text)
import qualified Data.Text as T

-- | 解析出的授权码与 state。空串与缺失不同：上游用 `??` 区分二者，用真值判断合并二者。
data AuthorizationInput = AuthorizationInput
  { inputCode :: Maybe Text
  , inputState :: Maybe Text
  }
  deriving (Eq, Show)

-- | 依次尝试：完整的 URL、"code#state"、查询串、裸授权码。
parseAuthorizationInput :: Text -> AuthorizationInput
parseAuthorizationInput input
  | T.null value = AuthorizationInput Nothing Nothing
  | Just url <- parseUrl value = AuthorizationInput (urlQueryParam "code" url) (urlQueryParam "state" url)
  | T.isInfixOf "#" value =
      let (code, rest) = T.breakOn "#" value
          state = T.takeWhile (/= '#') (T.drop 1 rest)
       in AuthorizationInput (Just code) (Just state)
  | T.isInfixOf "code=" value =
      let params = formDecode value
       in AuthorizationInput (lookup "code" params) (lookup "state" params)
  | otherwise = AuthorizationInput (Just value) Nothing
  where
    value = T.strip input
