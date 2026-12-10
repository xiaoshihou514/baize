{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- 模型目录条目的 JSON 编解码：聊天、图像生成与分类器三种模型，以及整份目录。
-- 线格式即 pi.dev 发布的 models.json 与上游 types.ts 里的 Model、ImageModel、ClassifierModel。
--
-- 聊天模型按 api 字符串选出 API 的见证，再按这个 API 的兼容性类型解码 compat；
-- 不认识的 api 是自定义 API，造出『CustomModel』。目录里有、Haskell 模型没有的字段
-- （enabled、free、lab、providers、价格里的 perImage 等）解码时忽略。
--
-- 实例是孤儿实例：核心类型模块（"Baize.Types"）只描述数据，不依赖线格式，
-- 线格式集中放在 Baize.Codec.* 里。
module Baize.Codec.Model
  ( -- * 整份目录
    decodeModelCatalog
  , encodeModelCatalog
    -- * 按 API 的兼容性设置
  , parseCompatFor
  , compatForToJSON
  , WitnessedCompat (..)
  ) where

import Baize.Api
import Baize.Codec.Common
import Baize.Codec.Compat ()
import Baize.Codec.Schema ()
import Baize.Compat (CompatFor, absurd)
import Baize.ModelSchema (Modality, ModelCost, ModelInputLimits)
import Baize.Types
import Data.Aeson
import Data.Aeson.Decoding (toEitherValue)
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (TkRecord (..), Tokens (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (Key), Parser, parseEither)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Type.Equality ((:~:) (Refl))

-- API 标识

instance ToJSON ImageApi where
  toJSON = String . imageApiText
  toEncoding = toEncoding . imageApiText

instance FromJSON ImageApi where
  parseJSON = withText "图像 API" (pure . imageApiFromText)

instance ToJSON ClassifierApi where
  toJSON = String . classifierApiText
  toEncoding = toEncoding . classifierApiText

instance FromJSON ClassifierApi where
  parseJSON = withText "分类器 API" (pure . classifierApiFromText)

-- 按 API 的兼容性设置

-- | 带着 API 见证的兼容性设置：见证决定它的具体类型，从而决定怎样编码。
data WitnessedCompat where
  WitnessedCompat :: ApiWitness api -> CompatFor api -> WitnessedCompat

instance ToJSON WitnessedCompat where
  toJSON (WitnessedCompat witness compat) = compatForToJSON witness compat
  toEncoding (WitnessedCompat witness compat) = case witness of
    WOpenAICompletions -> toEncoding compat
    WMistralConversations -> toEncoding compat
    WOpenAIResponses -> toEncoding compat
    WAzureOpenAIResponses -> toEncoding compat
    WOpenAICodexResponses -> toEncoding compat
    WAnthropicMessages -> toEncoding compat
    WBedrockConverseStream -> toEncoding compat
    WGoogleGenerativeAI -> toEncoding compat
    WGoogleVertex -> toEncoding compat
    WGoogleInteractions -> absurd compat
    WPiMessages -> absurd compat
    WCustomApi -> absurd compat

-- | 按 API 编码兼容性设置。
compatForToJSON :: ApiWitness api -> CompatFor api -> Value
compatForToJSON witness compat = case witness of
  WOpenAICompletions -> toJSON compat
  WMistralConversations -> toJSON compat
  WOpenAIResponses -> toJSON compat
  WAzureOpenAIResponses -> toJSON compat
  WOpenAICodexResponses -> toJSON compat
  WAnthropicMessages -> toJSON compat
  WBedrockConverseStream -> toJSON compat
  WGoogleGenerativeAI -> toJSON compat
  WGoogleVertex -> toJSON compat
  WGoogleInteractions -> absurd compat
  WPiMessages -> absurd compat
  WCustomApi -> absurd compat

-- | 按 API 解码兼容性设置。没有兼容性类型的 API（上游类型里的 never）忽略这个字段，得到 Nothing。
parseCompatFor :: ApiWitness api -> Value -> Parser (Maybe (CompatFor api))
parseCompatFor witness value = case witness of
  WOpenAICompletions -> Just <$> parseJSON value
  WMistralConversations -> Just <$> parseJSON value
  WOpenAIResponses -> Just <$> parseJSON value
  WAzureOpenAIResponses -> Just <$> parseJSON value
  WOpenAICodexResponses -> Just <$> parseJSON value
  WAnthropicMessages -> Just <$> parseJSON value
  WBedrockConverseStream -> Just <$> parseJSON value
  WGoogleGenerativeAI -> Just <$> parseJSON value
  WGoogleVertex -> Just <$> parseJSON value
  WGoogleInteractions -> pure Nothing
  WPiMessages -> pure Nothing
  WCustomApi -> pure Nothing

-- 三种模型共有的字段

-- | 三种模型共有字段的编码。api 由调用者给出，因为三种模型的 API 类型不同。
baseFields
  :: KeyValue e kv
  => Text -> Text -> Text -> Text -> Text -> [Modality] -> Maybe ModelInputLimits -> ModelCost -> [(Text, Text)] -> Maybe Int -> Maybe Text
  -> ([kv], [kv])
baseFields mid name api provider baseUrl input inputLimits cost headers rank label =
  ( ["id" .= mid, "name" .= name, "api" .= api, "provider" .= provider, "baseUrl" .= baseUrl, "input" .= input]
  , ["cost" .= cost]
      <> optField "inputLimits" inputLimits
      <> (if null headers then [] else ["headers" .= OrderedObject headers])
      <> optField "rank" rank
      <> optField "label" label
  )

-- | 请求头对象的成员。缺席读作空列表。
parseHeaders :: Object -> Parser [(Text, Text)]
parseHeaders o = objectMembers parseJSON o "headers"

-- | type 字段：缺席视为 chat。
modelTypeOf :: Object -> Parser Text
modelTypeOf o = maybe "chat" id <$> o .:? "type"

-- 聊天模型

chatFields :: KeyValue e kv => Model api -> [kv]
chatFields model =
  front
    <> ["reasoning" .= mfReasoning f]
    <> back
    <> ["contextWindow" .= mfContextWindow f, "maxTokens" .= mfMaxTokens f]
    <> optField "thinkingLevelMap" (mfThinkingLevelMap f)
    <> compatField
    <> optField "promptCache" (mfPromptCache f)
    <> optField "samplingParams" (mfSamplingParams f)
    <> optField "samplingParamsByThinkingLevel" (mfSamplingParamsByThinkingLevel f)
    <> ["type" .= ("chat" :: Text)]
  where
    f = modelFields model
    (front, back) =
      baseFields (mfId f) (mfName f) (modelApiText model) (mfProvider f) (mfBaseUrl f) (mfInput f) (mfInputLimits f) (mfCost f) (mfHeaders f) (mfRank f) (mfLabel f)
    compatField = case model of
      KnownModel witness (Just compat) _ -> ["compat" .= WitnessedCompat witness compat]
      _ -> []

instance ToJSON (Model api) where
  toJSON model = objectOf (chatFields model)
  toEncoding model = encodingOf (chatFields model)

instance ToJSON SomeModel where
  toJSON (SomeModel model) = toJSON model
  toEncoding (SomeModel model) = toEncoding model

parseModelFields :: Object -> Parser ModelFields
parseModelFields o =
  ModelFields
    <$> o .: "id"
    <*> o .: "name"
    <*> o .: "provider"
    <*> o .: "baseUrl"
    <*> o .: "input"
    <*> o .:? "inputLimits"
    <*> o .: "cost"
    <*> parseHeaders o
    <*> optIntField o "rank"
    <*> o .:? "label"
    <*> o .: "reasoning"
    <*> o .:? "thinkingLevelMap"
    <*> o .:? "promptCache"
    <*> intField o "contextWindow"
    <*> intField o "maxTokens"
    <*> o .:? "samplingParams"
    <*> o .:? "samplingParamsByThinkingLevel"

-- | 自定义 API 的模型没有存放 compat 的位置，它的 compat 被丢弃。
parseChatModel :: Object -> Parser SomeModel
parseChatModel o = do
  api <- o .: "api"
  fields <- parseModelFields o
  case apiFromText api of
    Custom name -> pure (SomeModel (CustomModel name fields))
    Known (SomeApi witness) -> do
      compat <- case KeyMap.lookup "compat" o of
        Nothing -> pure Nothing
        Just Null -> pure Nothing
        Just value -> parseCompatFor witness value <?> Key "compat"
      pure (withWitness witness (SomeModel (KnownModel witness compat fields)))

instance FromJSON SomeModel where
  parseJSON = withObject "Model" \o ->
    modelTypeOf o >>= \case
      "chat" -> parseChatModel o
      other -> fail ("聊天模型的 type 应为 chat，实际是 " <> show other)

-- | 解码后收窄到给定的 API；api 字段对应别的 API 时失败。
instance KnownApi api => FromJSON (Model api) where
  parseJSON value =
    parseJSON value >>= \(SomeModel model) -> case castModel (apiWitness @api) model of
      Just narrowed -> pure narrowed
      Nothing ->
        fail ("模型的 api 是 " <> T.unpack (modelApiText model) <> "，不是 " <> T.unpack (witnessText (apiWitness @api)))

castModel :: ApiWitness api -> Model other -> Maybe (Model api)
castModel WCustomApi model@CustomModel {} = Just model
castModel witness model = case sameApi witness (modelApiTag model) of
  Just Refl -> Just model
  Nothing -> Nothing

-- 图像生成模型

imageFields :: KeyValue e kv => ImageModel -> [kv]
imageFields m =
  ["type" .= ("image" :: Text)] <> front <> ["output" .= imgOutput m] <> back
  where
    (front, back) =
      baseFields (imgId m) (imgName m) (imageApiText (imgApi m)) (imgProvider m) (imgBaseUrl m) (imgInput m) (imgInputLimits m) (imgCost m) (imgHeaders m) (imgRank m) (imgLabel m)

instance ToJSON ImageModel where
  toJSON m = objectOf (imageFields m)
  toEncoding m = encodingOf (imageFields m)

instance FromJSON ImageModel where
  parseJSON = withObject "ImageModel" \o -> do
    kind <- o .: "type"
    if kind /= ("image" :: Text) then fail ("图像模型的 type 应为 image，实际是 " <> show kind) else pure ()
    ImageModel
      <$> o .: "id"
      <*> o .: "name"
      <*> o .: "api"
      <*> o .: "provider"
      <*> o .: "baseUrl"
      <*> o .: "input"
      <*> o .:? "inputLimits"
      <*> o .: "cost"
      <*> parseHeaders o
      <*> optIntField o "rank"
      <*> o .:? "label"
      <*> o .: "output"

-- 分类器模型

classifierFields :: KeyValue e kv => ClassifierModel -> [kv]
classifierFields m =
  ["type" .= ("classifier" :: Text)]
    <> front
    <> ["contextWindow" .= clfContextWindow m]
    <> back
    <> optField "compat" (clfCompat m)
  where
    (front, back) =
      baseFields (clfId m) (clfName m) (classifierApiText (clfApi m)) (clfProvider m) (clfBaseUrl m) (clfInput m) (clfInputLimits m) (clfCost m) (clfHeaders m) (clfRank m) (clfLabel m)

instance ToJSON ClassifierModel where
  toJSON m = objectOf (classifierFields m)
  toEncoding m = encodingOf (classifierFields m)

instance FromJSON ClassifierModel where
  parseJSON = withObject "ClassifierModel" \o -> do
    kind <- o .: "type"
    if kind /= ("classifier" :: Text) then fail ("分类器模型的 type 应为 classifier，实际是 " <> show kind) else pure ()
    ClassifierModel
      <$> o .: "id"
      <*> o .: "name"
      <*> o .: "api"
      <*> o .: "provider"
      <*> o .: "baseUrl"
      <*> o .: "input"
      <*> o .:? "inputLimits"
      <*> o .: "cost"
      <*> parseHeaders o
      <*> optIntField o "rank"
      <*> o .:? "label"
      <*> intField o "contextWindow"
      <*> o .:? "compat"

-- 任意模型

instance ToJSON AnyModel where
  toJSON = \case
    AnyChat m -> toJSON m
    AnyImage m -> toJSON m
    AnyClassifier m -> toJSON m
  toEncoding = \case
    AnyChat m -> toEncoding m
    AnyImage m -> toEncoding m
    AnyClassifier m -> toEncoding m

-- | 按 type 分派；没有 type 的条目是聊天模型。
instance FromJSON AnyModel where
  parseJSON value = flip (withObject "AnyModel") value \o ->
    modelTypeOf o >>= \case
      "chat" -> AnyChat <$> parseChatModel o
      "image" -> AnyImage <$> parseJSON value
      "classifier" -> AnyClassifier <$> parseJSON value
      other -> fail ("模型的 type 不认识：" <> show other)

-- 整份目录

-- | 解码整份模型目录：键是提供商 id，值是该提供商的模型数组。
-- 提供商保持文件里的顺序（逐个读顶层对象的成员，而不是先建成按键排序的对象），模型保持数组顺序。
-- 任何一个条目解码失败，整份目录失败，错误信息带着条目的位置。
decodeModelCatalog :: B.ByteString -> Either String [(Text, [AnyModel])]
decodeModelCatalog bytes = case bsToTokens bytes of
  TkRecordOpen record -> providers record
  TkErr err -> Left err
  _ -> Left "模型目录应为 JSON 对象"
  where
    providers :: TkRecord B.ByteString String -> Either String [(Text, [AnyModel])]
    providers = \case
      TkPair key tokens -> do
        (value, rest) <- toEitherValue tokens
        models <- parseEither (\v -> parseJSON v <?> Key key) value
        ((Key.toText key, models) :) <$> providers rest
      TkRecordEnd trailing
        | BC.all (`elem` (" \t\r\n" :: String)) trailing -> Right []
        | otherwise -> Left "模型目录之后还有多余的内容"
      TkRecordErr err -> Left err

-- | 编码整份模型目录，提供商与模型都按给定的顺序输出。
encodeModelCatalog :: [(Text, [AnyModel])] -> BL.ByteString
encodeModelCatalog = encode . OrderedObject
