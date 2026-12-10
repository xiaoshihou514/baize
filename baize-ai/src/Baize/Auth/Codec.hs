-- 凭据的 JSON 形状，即上游 auth.json 里每个提供商的一条：带 type 标签的 api_key 或 oauth 凭据。
module Baize.Auth.Codec
  ( credentialToJson
  , credentialFromJson
  ) where

import Baize.Auth.Types
import Baize.Json
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Text (Text)

-- | 编码一条凭据。OAuth 凭据的提供商字段与固定字段并列展开；同名时固定字段优先。
credentialToJson :: Credential -> JsonValue
credentialToJson = \case
  ApiKeyCredentialOf credential ->
    A.Object . objectFromList $
      [("type", "api_key")]
        ++ [("key", A.String key) | Just key <- [akKey credential]]
        ++ [("env", A.toJSON env) | Just env <- [akEnv credential]]
  OAuthCredentialOf credential ->
    A.Object $
      objectFromList
        [ ("type", "oauth")
        , ("refresh", A.String (oaRefresh credential))
        , ("access", A.String (oaAccess credential))
        , ("expires", A.toJSON (oaExpires credential))
        ]
        `KeyMap.union` oaExtra credential

-- | 解码一条凭据。OAuth 凭据里固定字段以外的字段原样放进『oaExtra』。
credentialFromJson :: JsonValue -> Either Text Credential
credentialFromJson value = do
  object <- maybe (Left "credential is not a JSON object") Right (jsonValueObject value)
  case jsonLookup "type" object >>= jsonText of
    Just "api_key" -> do
      key <- optionalField object "key" jsonText
      env <- optionalField object "env" envValue
      Right (ApiKeyCredentialOf ApiKeyCredential {akKey = key, akEnv = env})
    Just "oauth" -> do
      refresh <- requiredField object "refresh" jsonText
      access <- requiredField object "access" jsonText
      expires <- requiredField object "expires" expiresValue
      Right
        ( OAuthCredentialOf
            OAuthCredential
              { oaRefresh = refresh
              , oaAccess = access
              , oaExpires = expires
              , oaExtra = foldr KeyMap.delete object (["type", "refresh", "access", "expires"] :: [A.Key])
              }
        )
    Just other -> Left ("unknown credential type: " <> other)
    Nothing -> Left "credential has no type"
  where
    requiredField object name parse =
      maybe (Left ("credential field " <> name <> " is missing or invalid")) Right (jsonLookup name object >>= parse)
    optionalField object name parse = case jsonLookup name object of
      Nothing -> Right Nothing
      Just A.Null -> Right Nothing
      Just field -> maybe (Left ("credential field " <> name <> " is invalid")) (Right . Just) (parse field)
    -- 上游的 number 可能带小数部分。
    expiresValue field = case jsonInt field of
      Just expires -> Just expires
      Nothing -> truncate <$> jsonDouble field
    envValue field = do
      entries <- jsonMembers <$> jsonValueObject field
      Map.fromList <$> traverse (\(name, entry) -> (name,) <$> jsonText entry) entries
