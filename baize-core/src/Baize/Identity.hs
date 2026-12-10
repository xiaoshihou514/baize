-- 客户端身份：请求如何向提供商表明调用方。对应上游 utils/identity.ts。
module Baize.Identity
  ( UserAgentMode (..)
  , ClientAttribution (..)
  , AttributionSetting (..)
  , ClientIdentity (..)
  , emptyClientIdentity
  , piAttribution
  , baizeVersion
  , mergeClientIdentity
  , getClientVersion
  , formatUserAgent
  , ClientIdentityTarget (..)
  , getAttributionHeaders
  , getOpenCodeSessionHeaders
  , getIdentityHeaders
  ) where

import Data.Char (toUpper)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Info (arch, compilerVersion, os)

-- | User-Agent 的形式。
data UserAgentMode = UADetailed | UAShort | UACustom Text
  deriving (Eq, Ord, Show)

-- | 请求归属于哪个应用。各提供商用它生成自己的归属请求头。
data ClientAttribution = ClientAttribution
  { attributionName :: !Text
  -- ^ 应用名：OpenRouter 的应用标题、NVIDIA 的调用来源、OpenCode 的客户端名。
  , attributionUrl :: !Text
  -- ^ 应用网址：OpenRouter 的 HTTP-Referer。
  , attributionCategories :: Maybe [Text]
  -- ^ 应用类别，例如 ["cli-agent"]：OpenRouter 的 X-OpenRouter-Categories。
  }
  deriving (Eq, Ord, Show)

-- | 归属设置的三种状态：未设置、显式关闭、指定归属。
data AttributionSetting = AttributionUnset | AttributionOff | AttributionOf ClientAttribution
  deriving (Eq, Ord, Show)

-- | 请求如何标识调用方。每个字段都可选，缺席的字段用默认值：详细的 User-Agent，不发归属请求头。
data ClientIdentity = ClientIdentity
  { identityUserAgent :: Maybe UserAgentMode
  , identityAttribution :: AttributionSetting
  , identityVersion :: Maybe Text
  -- ^ 详细 User-Agent 里的版本。默认是本库的版本。
  }
  deriving (Eq, Ord, Show)

-- | 每个字段都用默认值的身份。
emptyClientIdentity :: ClientIdentity
emptyClientIdentity = ClientIdentity Nothing AttributionUnset Nothing

-- | pi 的归属，供 pi-agent-core、pi-durable 与编码智能体使用。
piAttribution :: ClientAttribution
piAttribution = ClientAttribution {attributionName = "pi", attributionUrl = "https://pi.dev", attributionCategories = Just ["cli-agent"]}

-- | 本库的版本，即上游 @earendil-works/pi-ai 的版本。
baizeVersion :: Text
baizeVersion = "1.9.0"

-- | 逐字段合并身份：后面的来源优先，未设置的字段被跳过。
mergeClientIdentity :: [ClientIdentity] -> Maybe ClientIdentity
mergeClientIdentity sources = case foldl' merge emptyClientIdentity sources of
  merged | merged == emptyClientIdentity -> Nothing
  merged -> Just merged
  where
    merge acc source =
      ClientIdentity
        { identityUserAgent = override (identityUserAgent acc) (identityUserAgent source)
        , identityAttribution = case identityAttribution source of
            AttributionUnset -> identityAttribution acc
            setting -> setting
        , identityVersion = override (identityVersion acc) (identityVersion source)
        }
    override _ (Just value) = Just value
    override existing Nothing = existing

-- | 详细 User-Agent 里的版本。
getClientVersion :: Maybe ClientIdentity -> Text
getClientVersion identity = fromMaybe baizeVersion (identity >>= identityVersion)

-- | 身份的 User-Agent 值。
formatUserAgent :: Maybe ClientIdentity -> Text
formatUserAgent identity = case fromMaybe UADetailed (identity >>= identityUserAgent) of
  UACustom value -> value
  UAShort -> "pi"
  UADetailed -> "pi/" <> getClientVersion identity <> " (" <> T.pack os <> "; ghc/" <> T.pack (showVersion compilerVersion) <> "; " <> T.pack arch <> ")"
  where
    showVersion v =
      let full = show v
       in takeWhile (/= ' ') full

-- | 一个请求去的提供商与端点。
data ClientIdentityTarget = ClientIdentityTarget
  { targetProvider :: !Text
  , targetBaseUrl :: !Text
  }

nvidiaNimHost :: Text
nvidiaNimHost = "integrate.api.nvidia.com"

opencodeHost :: Text
opencodeHost = "opencode.ai"

isOpenRouter :: ClientIdentityTarget -> Bool
isOpenRouter target = targetProvider target == "openrouter" || T.isInfixOf "openrouter.ai" (targetBaseUrl target)

matchesHost :: Text -> Text -> Bool
matchesHost baseUrl expectedHost =
  let afterScheme = snd (T.breakOnEnd "://" baseUrl)
      host = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#' && c /= ':') afterScheme
   in host == expectedHost

isNvidiaNim :: ClientIdentityTarget -> Bool
isNvidiaNim target = targetProvider target == "nvidia" || matchesHost (targetBaseUrl target) nvidiaNimHost

isOpenCode :: ClientIdentityTarget -> Bool
isOpenCode target =
  targetProvider target `elem` ["opencode", "opencode-go"] || matchesHost (targetBaseUrl target) opencodeHost

-- | 身份针对一个请求目标的提供商归属请求头。归属关闭时为空。
getAttributionHeaders :: ClientIdentityTarget -> Maybe ClientIdentity -> [(Text, Text)]
getAttributionHeaders target identity = case identity >>= attributionOf of
  Nothing -> []
  Just attribution
    | isOpenRouter target -> openrouterHeaders attribution
    -- NVIDIA 要求来源首字母大写，例如 `Pi`。
    | isNvidiaNim target -> [("X-BILLING-INVOKE-ORIGIN", capitalize (attributionName attribution))]
    | isOpenCode target -> [("x-opencode-client", attributionName attribution)]
    | otherwise -> []

attributionOf :: ClientIdentity -> Maybe ClientAttribution
attributionOf client = case identityAttribution client of
  AttributionOf value -> Just value
  _ -> Nothing

openrouterHeaders :: ClientAttribution -> [(Text, Text)]
openrouterHeaders attribution =
  [("HTTP-Referer", attributionUrl attribution), ("X-OpenRouter-Title", attributionName attribution)]
    ++ case attributionCategories attribution of
      Just categories | not (null categories) -> [("X-OpenRouter-Categories", T.intercalate "," categories)]
      _ -> []

capitalize :: Text -> Text
capitalize name = case T.uncons name of
  Nothing -> ""
  Just (first, rest) -> T.singleton (toUpper first) <> rest

-- | OpenCode 按会话路由的请求头，发给 OpenCode（包括指向它的自定义提供商）。
-- 没有会话或目标不是 OpenCode 时为 Nothing。
getOpenCodeSessionHeaders :: ClientIdentityTarget -> Maybe Text -> Maybe [(Text, Text)]
getOpenCodeSessionHeaders target sessionId
  | Just sessionId' <- sessionId, isOpenCode target = Just [("x-opencode-session", sessionId')]
  | otherwise = Nothing

-- | 身份给请求加的默认请求头：User-Agent 与提供商归属。
getIdentityHeaders :: ClientIdentityTarget -> Maybe ClientIdentity -> [(Text, Text)]
getIdentityHeaders target identity =
  ("User-Agent", formatUserAgent identity) : getAttributionHeaders target identity

