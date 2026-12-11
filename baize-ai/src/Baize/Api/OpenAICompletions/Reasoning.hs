-- openai-completions 的推理回放数据，对应上游 api/openai-completions-reasoning.ts：
-- 推理文本字段、OpenRouter 的 reasoning_details、GitHub Copilot 的 reasoning_opaque，
-- 以及它们如何存进思考块的 thinkingSignature。
module Baize.Api.OpenAICompletions.Reasoning
  ( -- * 推理文本字段
    ReasoningField (..)
  , reasoningFields
  , reasoningFieldName
  , reasoningFieldFromName
    -- * reasoning_details
  , ReasoningDetailType (..)
  , ReasoningDetail
  , reasoningDetailType
  , reasoningDetailValue
  , reasoningDetailMember
  , parseReasoningDetail
  , appendReasoningDetail
  , decodeLegacyToolCallReasoningDetail
    -- * Gemini 工具调用签名
  , captureGoogleToolSignature
  , replayGoogleToolSignature
    -- * 思考签名
  , CompletionsThinkingSignature (..)
  , decodeThinkingSignature
  , encodeThinkingSignature
  ) where

import Baize.Api.OpenAICompletions.OrderedJson
import Baize.Json (JsonObject, JsonValue, jsonLookup, jsonText, jsonValueObject)
import Crypto.Hash (SHA256 (..), hashWith)
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Control.Monad (guard)
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Baize.Validation.JsText (jsStringLiteral)

-- | 承载纯推理文本的助手消息字段，按流里的优先顺序排列。
data ReasoningField = FieldReasoningContent | FieldReasoning | FieldReasoningText
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 全部推理文本字段，按优先顺序。
reasoningFields :: [ReasoningField]
reasoningFields = [minBound .. maxBound]

-- | 字段的线格式名。
reasoningFieldName :: ReasoningField -> Text
reasoningFieldName = \case
  FieldReasoningContent -> "reasoning_content"
  FieldReasoning -> "reasoning"
  FieldReasoningText -> "reasoning_text"

-- | 由线格式名得到字段。
reasoningFieldFromName :: Text -> Maybe ReasoningField
reasoningFieldFromName name = find ((== name) . reasoningFieldName) reasoningFields

-- | reasoning_details 条目的类型。
data ReasoningDetailType = DetailSummary | DetailEncrypted | DetailText
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | OpenRouter 的一条 reasoning_details：校验过的类型与按顺序的成员。
-- 成员值为 Nothing 表示键已经存在而值是 undefined：JSON.stringify 省略它，但它占着键的位置，
-- 之后给它赋值不会改变它的位置。合并流式增量时上游的 `??=` 会造出这样的键。
data ReasoningDetail = ReasoningDetail
  { rdType :: !ReasoningDetailType
  , rdMembers :: [(Text, Maybe OrderedJson)]
  }
  deriving (Eq, Show)

-- | 条目的类型。
reasoningDetailType :: ReasoningDetail -> ReasoningDetailType
reasoningDetailType = rdType

-- | 条目的一个已定义的成员。
reasoningDetailMember :: Text -> ReasoningDetail -> Maybe OrderedJson
reasoningDetailMember name detail = lookup name (rdMembers detail) >>= id

-- | 条目作为请求体里的 JSON 值。
reasoningDetailValue :: ReasoningDetail -> JsonValue
reasoningDetailValue detail =
  A.Object (KeyMap.fromList [(Key.fromText k, orderedToValue v) | (k, Just v) <- rdMembers detail])

-- 条目的 JSON.stringify。
stringifyDetail :: ReasoningDetail -> Text
stringifyDetail detail =
  "{" <> T.intercalate "," [jsStringLiteral k <> ":" <> stringifyOrdered v | (k, Just v) <- rdMembers detail] <> "}"

-- 成员是否缺席或为 undefined。
isUndefined :: Text -> [(Text, Maybe OrderedJson)] -> Bool
isUndefined name members = case lookup name members of
  Nothing -> True
  Just Nothing -> True
  Just (Just _) -> False

-- 成员值。
memberOf :: Text -> [(Text, Maybe OrderedJson)] -> Maybe OrderedJson
memberOf name members = lookup name members >>= id

-- 给成员赋值：已有的键原位更新，新键加在末尾。
setMember :: Text -> Maybe OrderedJson -> [(Text, Maybe OrderedJson)] -> [(Text, Maybe OrderedJson)]
setMember name value members
  | any ((== name) . fst) members = [(k, if k == name then value else v) | (k, v) <- members]
  | otherwise = members ++ [(name, value)]

isStringValue :: Maybe OrderedJson -> Bool
isStringValue = isJust . (>>= orderedText)

isNullValue :: Maybe OrderedJson -> Bool
isNullValue = (== Just (OScalar A.Null))

isNumberValue :: Maybe OrderedJson -> Bool
isNumberValue = \case
  Just (OScalar (A.Number _)) -> True
  _ -> False

-- id、format 与 index 的类型是否合法。
hasValidCommonFields :: [(Text, Maybe OrderedJson)] -> Bool
hasValidCommonFields members =
  (isUndefined "id" members || isNullValue (memberOf "id" members) || isStringValue (memberOf "id" members))
    && (isUndefined "format" members || isStringValue (memberOf "format" members))
    && (isUndefined "index" members || isNumberValue (memberOf "index" members))

-- 存下的值是否是合法的 reasoning_details 条目。
validateDetail :: OrderedJson -> Maybe ReasoningDetail
validateDetail = \case
  OObject fields
    | hasValidCommonFields members -> case memberOf "type" members >>= orderedText of
        Just "reasoning.summary" | isStringValue (memberOf "summary" members) -> Just (ReasoningDetail DetailSummary members)
        Just "reasoning.encrypted" | isStringValue (memberOf "data" members) -> Just (ReasoningDetail DetailEncrypted members)
        Just "reasoning.text"
          | isStringValue (memberOf "text" members)
          , signatureOk ->
              Just (ReasoningDetail DetailText members)
        _ -> Nothing
    where
      members = [(k, Just v) | (k, v) <- fields]
      signature = memberOf "signature" members
      signatureOk = isUndefined "signature" members || isNullValue signature || isStringValue signature
  _ -> Nothing

-- | 校验流式收到的一条 reasoning_details，把只有签名的 reasoning.text 增量补成 text: ""。
parseReasoningDetail :: OrderedJson -> Maybe ReasoningDetail
parseReasoningDetail value = case validateDetail value of
  Just detail -> Just detail
  Nothing -> case value of
    OObject fields
      | hasValidCommonFields members
      , (memberOf "type" members >>= orderedText) == Just "reasoning.text"
      , isUndefined "text" members || isNullValue (memberOf "text" members)
      , Just signature <- memberOf "signature" members >>= orderedText
      , not (T.null signature) ->
          Just (ReasoningDetail DetailText (setMember "text" (Just (OScalar (A.String ""))) members))
      where
        members = [(k, Just v) | (k, v) <- fields]
    _ -> Nothing

-- | 追加一条流式的 reasoning_details 增量。列表是倒序的：头部是最后一条。
-- OpenRouter 以增量形式发送它们：同一条目的相邻文本与摘要增量合并成一条，『index』不同的条目
-- 与加密条目保持独立。
appendReasoningDetail :: ReasoningDetail -> [ReasoningDetail] -> [ReasoningDetail]
appendReasoningDetail detail = \case
  lastDetail : earlier
    | sameIndex lastDetail
    , DetailText <- rdType detail
    , DetailText <- rdType lastDetail ->
        let merged = concatMember "text" (rdMembers lastDetail)
            signature = memberOf "signature" (rdMembers detail)
            withSignature
              | maybe False isTruthy signature && not (maybe False isTruthy (memberOf "signature" merged)) =
                  setMember "signature" signature merged
              | otherwise = merged
         in lastDetail {rdMembers = fillCommon withSignature} : earlier
    | sameIndex lastDetail
    , DetailSummary <- rdType detail
    , DetailSummary <- rdType lastDetail ->
        lastDetail {rdMembers = fillCommon (concatMember "summary" (rdMembers lastDetail))} : earlier
  details -> detail : details
  where
    sameIndex lastDetail =
      isUndefined "index" (rdMembers detail)
        || isUndefined "index" (rdMembers lastDetail)
        || memberOf "index" (rdMembers detail) == memberOf "index" (rdMembers lastDetail)
    concatMember name members =
      let combined = maybe "" id (memberOf name members >>= orderedText) <> maybe "" id (memberOf name (rdMembers detail) >>= orderedText)
       in setMember name (Just (OScalar (A.String combined))) members
    source = rdMembers detail
    -- target.id ??= source.id；target.format ||= source.format；target.index ??= source.index。
    fillCommon members =
      let withId
            | isUndefined "id" members || isNullValue (memberOf "id" members) = setMember "id" (lookup "id" source >>= id) members
            | otherwise = members
          withFormat
            | maybe True (not . isTruthy) (memberOf "format" withId) = setMember "format" (lookup "format" source >>= id) withId
            | otherwise = withId
          withIndex
            | isUndefined "index" withFormat || isNullValue (memberOf "index" withFormat) = setMember "index" (lookup "index" source >>= id) withFormat
            | otherwise = withFormat
       in withIndex

-- | 旧会话在 reasoning_details 移到思考块之前存在工具调用 thoughtSignature 里的加密条目。
decodeLegacyToolCallReasoningDetail :: Maybe Text -> Maybe ReasoningDetail
decodeLegacyToolCallReasoningDetail thoughtSignature = do
  signature <- thoughtSignature
  guard ("{" `T.isPrefixOf` signature)
  detail <- parseOrderedJsonText signature >>= validateDetail
  case rdType detail of
    DetailEncrypted
      | Just detailId <- memberOf "id" (rdMembers detail) >>= orderedText
      , not (T.null detailId)
      , Just payload <- memberOf "data" (rdMembers detail) >>= orderedText
      , not (T.null payload) ->
          Just detail
    _ -> Nothing

-- | 把 Google 的工具调用签名存成带协议标记和端点指纹的 JSON 文本，区别于其他接口的签名。
captureGoogleToolSignature :: Text -> JsonObject -> Maybe Text
captureGoogleToolSignature baseUrl call = do
  extra <- jsonLookup "extra_content" call >>= jsonValueObject
  google <- jsonLookup "google" extra >>= jsonValueObject
  signature <- jsonLookup "thought_signature" google >>= jsonText
  guard (not (T.null signature))
  pure ("{\"google_thought_signature\":" <> jsStringLiteral signature <> ",\"endpoint\":" <> jsStringLiteral (endpointFingerprint baseUrl) <> "}")

-- | 同一兼容端点才回放；其他格式（包括旧的加密推理条目）不回放为 Google 签名。
replayGoogleToolSignature :: Text -> Text -> Maybe JsonValue
replayGoogleToolSignature baseUrl stored = do
  guard ("{" `T.isPrefixOf` stored)
  value <- parseOrderedJsonText stored
  endpoint <- orderedMember "endpoint" value >>= orderedText
  guard (endpoint == endpointFingerprint baseUrl)
  signature <- orderedMember "google_thought_signature" value >>= orderedText
  guard (not (T.null signature))
  pure (A.object [("google", A.object [("thought_signature", A.String signature)])])

-- 兼容端点基础网址可有可无末尾斜杠；不在转录里存可能含认证材料的网址原文。
endpointFingerprint :: Text -> Text
endpointFingerprint baseUrl = T.pack (show (hashWith SHA256 (TE.encodeUtf8 withSlash)))
  where
    withSlash = if "/" `T.isSuffixOf` baseUrl then baseUrl else baseUrl <> "/"

-- | 存进 thinkingSignature 的回放数据。会话会保存它们，所以每种写过的格式都必须一直能读：
--
--   * 字段：字段名本身，例如 reasoning_content；文本按这个字段回放；
--   * 细节：OpenRouter reasoning_details 的 JSON 数组，原样回放；
--   * 不透明：JSON 对象 { field?, reasoning_opaque }，GitHub Copilot 的不透明推理状态，与文本一起回放。
--     没有 field 表示不透明值到达时没有文本。
data CompletionsThinkingSignature
  = SignatureField ReasoningField
  | SignatureDetails [ReasoningDetail]
  | SignatureOpaque (Maybe ReasoningField) Text
  deriving (Eq, Show)

-- | 读取存下的 thinkingSignature；为空或不是已知格式时为 Nothing。
decodeThinkingSignature :: Maybe Text -> Maybe CompletionsThinkingSignature
decodeThinkingSignature signature = case signature of
  Nothing -> Nothing
  Just text
    | Just field <- reasoningFieldFromName text -> Just (SignatureField field)
    -- 每个请求的每个思考块都要走这里。只有 JSON 格式以这两个字符开头；解析别的文字注定失败，
    -- 先看前缀比解析便宜得多。
    | "[" `T.isPrefixOf` text -> decodeDetails text
    | "{" `T.isPrefixOf` text -> decodeOpaque text
    | otherwise -> Nothing
  where
    decodeDetails text = case parseOrderedJsonText text of
      Just (OArray elements@(_ : _)) -> SignatureDetails <$> mapM validateDetail elements
      _ -> Nothing
    decodeOpaque text = do
      parsed <- parseOrderedJsonText text
      fields <- case parsed of
        OObject fields -> Just fields
        _ -> Nothing
      opaque <- lookup "reasoning_opaque" fields >>= orderedText
      guard (not (T.null opaque))
      case lookup "field" fields of
        Nothing -> Just (SignatureOpaque Nothing opaque)
        Just value -> do
          field <- orderedText value >>= reasoningFieldFromName
          Just (SignatureOpaque (Just field) opaque)

-- | 把回放数据编码成『decodeThinkingSignature』读取的格式。
encodeThinkingSignature :: CompletionsThinkingSignature -> Text
encodeThinkingSignature = \case
  SignatureField field -> reasoningFieldName field
  SignatureDetails details -> "[" <> T.intercalate "," (map stringifyDetail details) <> "]"
  SignatureOpaque field opaque ->
    stringifyOrdered
      ( OObject
          ( [("field", OScalar (A.String (reasoningFieldName f))) | Just f <- [field]]
              ++ [("reasoning_opaque", OScalar (A.String opaque))]
          )
      )
