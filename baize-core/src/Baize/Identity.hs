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
  , nodePlatform
  , nodeArch
  , ClientIdentityTarget (..)
  , getAttributionHeaders
  , getOpenCodeSessionHeaders
  , getIdentityHeaders
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import System.Info (arch, fullCompilerVersion, os)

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
  UADetailed -> "pi/" <> getClientVersion identity <> " (" <> nodePlatform <> "; ghc/" <> T.pack (showVersion fullCompilerVersion) <> "; " <> nodeArch <> ")"

-- | 操作系统名，按 Node 的 process.platform 拼写。提供商按这个统计客户端，所以与上游保持一致。
nodePlatform :: Text
nodePlatform = case os of
  "mingw32" -> "win32"
  "darwin" -> "darwin"
  "linux" -> "linux"
  "freebsd" -> "freebsd"
  "openbsd" -> "openbsd"
  other -> T.pack other

-- | 处理器架构名，按 Node 的 process.arch 拼写。
nodeArch :: Text
nodeArch = case arch of
  "x86_64" -> "x64"
  "aarch64" -> "arm64"
  "i386" -> "ia32"
  "arm" -> "arm"
  other -> T.pack other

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

-- 网址的主机名是否正是给定的主机，对应上游的 new URL(baseUrl).hostname === expectedHost。
-- 不是带协议的绝对网址时为 False（上游 new URL 抛错时同样返回 false）。
matchesHost :: Text -> Text -> Bool
matchesHost baseUrl expectedHost = urlHostname baseUrl == Just expectedHost

-- 绝对网址的主机名，按 WHATWG URL 的规则取：去掉用户信息与端口，转成小写。
-- 只覆盖判断主机所需的部分，不做百分号解码与国际化域名转换。
urlHostname :: Text -> Maybe Text
urlHostname raw = do
  let url = T.filter (`notElem` ['\t', '\n', '\r']) (T.dropAround (<= ' ') raw)
  (scheme, rest) <- splitScheme url
  let special = T.toLower scheme `elem` ["http", "https", "ws", "wss", "ftp", "file"]
  -- 特殊协议之后的斜杠（含反斜杠）个数不限；其余协议只有以 // 开头时才有主机。
  authorityAndPath <-
    if special then Just (T.dropWhile (`elem` ['/', '\\']) rest) else T.stripPrefix "//" rest
  let authority = T.takeWhile (\c -> c `notElem` ['/', '?', '#'] && not (special && c == '\\')) authorityAndPath
      hostAndPort = snd (T.breakOnEnd "@" authority)
      host
        | "[" `T.isPrefixOf` hostAndPort = T.takeWhile (/= ']') hostAndPort <> "]"
        | otherwise = T.takeWhile (/= ':') hostAndPort
  Just (T.toLower host)
  where
    splitScheme url = case T.uncons url of
      Just (first, _)
        | isAsciiLetter first ->
            let (scheme, rest) = T.span (\c -> isAsciiLetter c || isDigit c || c `elem` ['+', '-', '.']) url
             in (scheme,) <$> T.stripPrefix ":" rest
      _ -> Nothing
    isAsciiLetter c = isAsciiUpper c || isAsciiLower c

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

-- 首字母大写，对应 name.charAt(0).toUpperCase() + name.slice(1)：
-- 大写可能不止一个字符，例如 ß 变成 SS。
capitalize :: Text -> Text
capitalize name = T.toUpper (T.take 1 name) <> T.drop 1 name

-- | OpenCode 按会话路由的请求头，发给 OpenCode（包括指向它的自定义提供商）。
-- 没有会话（含空的会话 id）或目标不是 OpenCode 时为 Nothing。
getOpenCodeSessionHeaders :: ClientIdentityTarget -> Maybe Text -> Maybe [(Text, Text)]
getOpenCodeSessionHeaders target sessionId
  | Just sessionId' <- sessionId, not (T.null sessionId'), isOpenCode target = Just [("x-opencode-session", sessionId')]
  | otherwise = Nothing

-- | 身份给请求加的默认请求头：User-Agent 与提供商归属。
getIdentityHeaders :: ClientIdentityTarget -> Maybe ClientIdentity -> [(Text, Text)]
getIdentityHeaders target identity =
  ("User-Agent", formatUserAgent identity) : getAttributionHeaders target identity

