-- 提供商作用域的环境值，对应上游 utils/provider-env.ts：请求的 env 覆盖优先于进程环境。
module Baize.ProviderEnv
  ( getProviderEnvValue
  , lookupProcessEnv
  ) where

import Baize.Options (ProviderEnv)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import System.Environment (lookupEnv)

-- | 进程环境变量；空串视为未设置，与上游的 `|| undefined` 一致。
lookupProcessEnv :: Text -> IO (Maybe Text)
lookupProcessEnv name = do
  value <- lookupEnv (T.unpack name)
  pure $ case value of
    Just v | not (null v) -> Just (T.pack v)
    _ -> Nothing

-- | 先查请求的 env 覆盖，再查进程环境。空串视为未设置。
getProviderEnvValue :: Text -> Maybe ProviderEnv -> IO (Maybe Text)
getProviderEnvValue name env = case env >>= Map.lookup name of
  Just value | not (T.null value) -> pure (Just value)
  _ -> lookupProcessEnv name
