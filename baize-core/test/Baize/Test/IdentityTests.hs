-- Identity 的测试：客户端身份的合并、User-Agent、提供商归属请求头与 OpenCode 会话头
-- （上游 test/identity.test.ts 里不发请求的部分与 utils/identity.ts）。
module Baize.Test.IdentityTests (tests) where

import Baize.Identity
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import System.Info (fullCompilerVersion)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Identity"
    [ userAgentTests
    , mergeTests
    , attributionTests
    , hostTests
    , sessionHeaderTests
    ]

acme :: ClientAttribution
acme = ClientAttribution {attributionName = "acme", attributionUrl = "https://acme.example", attributionCategories = Nothing}

target :: Text -> Text -> ClientIdentityTarget
target provider baseUrl = ClientIdentityTarget {targetProvider = provider, targetBaseUrl = baseUrl}

-- 只设归属的身份。
attributed :: ClientAttribution -> Maybe ClientIdentity
attributed attribution = Just emptyClientIdentity {identityAttribution = AttributionOf attribution}

openRouter :: ClientIdentityTarget
openRouter = target "openrouter" "https://openrouter.ai/api/v1"

userAgentTests :: TestTree
userAgentTests =
  testGroup
    "formatUserAgent"
    [ testCase "版本与上游 pi-ai 的版本一致" do
        baizeVersion @?= "1.9.0"
        getClientVersion Nothing @?= baizeVersion
        getClientVersion (Just emptyClientIdentity {identityVersion = Just "2.0.0"}) @?= "2.0.0"
    , testCase "详细形式带版本、系统、运行时与架构" do
        let runtime = "ghc/" <> T.pack (showVersion fullCompilerVersion)
        formatUserAgent Nothing @?= "pi/" <> baizeVersion <> " (" <> nodePlatform <> "; " <> runtime <> "; " <> nodeArch <> ")"
        formatUserAgent (Just emptyClientIdentity {identityVersion = Just "9.9.9"})
          @?= "pi/9.9.9 (" <> nodePlatform <> "; " <> runtime <> "; " <> nodeArch <> ")"
    , testCase "平台与架构按 Node 的拼写" do
        assertBool "不出现 GHC 的拼写" (nodePlatform /= "mingw32" && nodeArch /= "x86_64" && nodeArch /= "aarch64")
    , testCase "详细形式里的运行时版本是点分的数字" do
        let detail = T.splitOn "; " (T.dropEnd 1 (T.drop 1 (T.dropWhile (/= '(') (formatUserAgent Nothing))))
        case detail of
          [_, runtime, _] -> case T.stripPrefix "ghc/" runtime of
            Just version ->
              assertBool ("运行时版本：" <> T.unpack version) (not (T.null version) && T.all (\c -> isDigit c || c == '.') version)
            Nothing -> assertFailure ("运行时不是 ghc：" <> T.unpack runtime)
          _ -> assertFailure ("详细部分的格式不对：" <> show detail)
    , testCase "简短形式与自定义形式" do
        formatUserAgent (Just emptyClientIdentity {identityUserAgent = Just UAShort, identityVersion = Just "9.9.9"}) @?= "pi"
        formatUserAgent (Just emptyClientIdentity {identityUserAgent = Just (UACustom "acme/1.0")}) @?= "acme/1.0"
    , testCase "显式的详细形式与默认相同" do
        formatUserAgent (Just emptyClientIdentity {identityUserAgent = Just UADetailed}) @?= formatUserAgent Nothing
    ]

mergeTests :: TestTree
mergeTests =
  testGroup
    "mergeClientIdentity"
    [ testCase "没有来源时没有身份" do
        mergeClientIdentity [] @?= Nothing
    , testCase "逐字段合并，未设置的字段被跳过" do
        let first = emptyClientIdentity {identityAttribution = AttributionOf piAttribution, identityUserAgent = Just UAShort}
            second = emptyClientIdentity {identityVersion = Just "1.0.0"}
        mergeClientIdentity [first, second]
          @?= Just ClientIdentity {identityAttribution = AttributionOf piAttribution, identityUserAgent = Just UAShort, identityVersion = Just "1.0.0"}
    , testCase "显式关闭的归属覆盖前面的归属" do
        let first = emptyClientIdentity {identityAttribution = AttributionOf piAttribution}
            second = emptyClientIdentity {identityAttribution = AttributionOff}
        mergeClientIdentity [first, second] @?= Just emptyClientIdentity {identityAttribution = AttributionOff}
    , testCase "后面的来源优先" do
        let first = emptyClientIdentity {identityUserAgent = Just UAShort, identityVersion = Just "1"}
            second = emptyClientIdentity {identityUserAgent = Just (UACustom "acme"), identityVersion = Just "2"}
        mergeClientIdentity [first, second] @?= Just second
    , testCase "pi 的归属" do
        piAttribution @?= ClientAttribution "pi" "https://pi.dev" (Just ["cli-agent"])
    ]

attributionTests :: TestTree
attributionTests =
  testGroup
    "归属请求头"
    [ testCase "没有启用时不发归属" do
        getAttributionHeaders openRouter Nothing @?= []
        getAttributionHeaders openRouter (Just emptyClientIdentity) @?= []
        getAttributionHeaders openRouter (Just emptyClientIdentity {identityAttribution = AttributionOff}) @?= []
        getIdentityHeaders openRouter Nothing @?= [("User-Agent", formatUserAgent Nothing)]
    , testCase "OpenRouter 请求带应用网址、标题与类别" do
        getAttributionHeaders openRouter (attributed piAttribution)
          @?= [("HTTP-Referer", "https://pi.dev"), ("X-OpenRouter-Title", "pi"), ("X-OpenRouter-Categories", "cli-agent")]
        getAttributionHeaders openRouter (attributed acme {attributionCategories = Just ["cli-agent", "cloud-agent"]})
          @?= [("HTTP-Referer", "https://acme.example"), ("X-OpenRouter-Title", "acme"), ("X-OpenRouter-Categories", "cli-agent,cloud-agent")]
        getAttributionHeaders openRouter (attributed acme {attributionCategories = Just []})
          @?= [("HTTP-Referer", "https://acme.example"), ("X-OpenRouter-Title", "acme")]
        getAttributionHeaders openRouter (attributed acme)
          @?= [("HTTP-Referer", "https://acme.example"), ("X-OpenRouter-Title", "acme")]
    , testCase "经 OpenRouter 路由的自定义提供商，包括不是合法网址的旧 baseUrl" do
        let headers = getAttributionHeaders (target "custom" "not-a-url-openrouter.ai") (attributed piAttribution)
        lookup "X-OpenRouter-Title" headers @?= Just "pi"
    , testCase "NVIDIA NIM 请求用首字母大写的名字，OpenCode 请求用名字" do
        getAttributionHeaders (target "nvidia" "https://example.test/v1") (attributed piAttribution)
          @?= [("X-BILLING-INVOKE-ORIGIN", "Pi")]
        getAttributionHeaders (target "custom-nim" "https://integrate.api.nvidia.com/v1") (attributed acme)
          @?= [("X-BILLING-INVOKE-ORIGIN", "Acme")]
        getAttributionHeaders (target "opencode" "https://opencode.ai/zen/v1") (attributed piAttribution)
          @?= [("x-opencode-client", "pi")]
        getAttributionHeaders (target "opencode-go" "https://example.test/v1") (attributed piAttribution)
          @?= [("x-opencode-client", "pi")]
        getAttributionHeaders (target "custom" "https://opencode.ai/zen/v1") (attributed acme)
          @?= [("x-opencode-client", "acme")]
    , testCase "首字母大写按 JavaScript 的 toUpperCase" do
        getAttributionHeaders (target "nvidia" "") (attributed acme {attributionName = "ßeta"})
          @?= [("X-BILLING-INVOKE-ORIGIN", "SSeta")]
        getAttributionHeaders (target "nvidia" "") (attributed acme {attributionName = ""})
          @?= [("X-BILLING-INVOKE-ORIGIN", "")]
    , testCase "经网关路由的 NVIDIA 模型不归属到 NVIDIA" do
        lookup "X-BILLING-INVOKE-ORIGIN" (getAttributionHeaders openRouter (attributed piAttribution)) @?= Nothing
        getAttributionHeaders (target "vercel-ai-gateway" "https://ai-gateway.vercel.sh/v1") (attributed piAttribution) @?= []
    , testCase "身份请求头先 User-Agent，后归属" do
        let identity = Just emptyClientIdentity {identityUserAgent = Just UAShort, identityAttribution = AttributionOf acme}
        getIdentityHeaders (target "opencode" "https://opencode.ai/zen/v1") identity
          @?= [("User-Agent", "pi"), ("x-opencode-client", "acme")]
    ]

-- 自定义提供商指向某个网址时，是否被认作 OpenCode。
isOpenCodeUrl :: Text -> Bool
isOpenCodeUrl baseUrl = getAttributionHeaders (target "custom" baseUrl) (attributed acme) == [("x-opencode-client", "acme")]

isNvidiaUrl :: Text -> Bool
isNvidiaUrl baseUrl = getAttributionHeaders (target "custom" baseUrl) (attributed acme) == [("X-BILLING-INVOKE-ORIGIN", "Acme")]

hostTests :: TestTree
hostTests =
  testGroup
    "按主机名认出提供商（与 new URL(baseUrl).hostname 一致）"
    [ testCase "主机名不区分大小写，可以带端口" do
        isOpenCodeUrl "https://OpenCode.AI/zen/v1" @?= True
        isOpenCodeUrl "https://opencode.ai:8443/zen/v1" @?= True
        isNvidiaUrl "https://integrate.api.nvidia.com" @?= True
    , testCase "跳过用户信息" do
        isOpenCodeUrl "https://user:secret@opencode.ai/zen/v1" @?= True
        isOpenCodeUrl "https://opencode.ai@example.com/v1" @?= False
    , testCase "查询串或路径里的网址不算主机" do
        isOpenCodeUrl "https://example.com/proxy?target=https://opencode.ai/zen" @?= False
        isOpenCodeUrl "https://example.com/https://opencode.ai/" @?= False
    , testCase "子域名与相似的主机不算" do
        isOpenCodeUrl "https://opencode.ai.example.com/v1" @?= False
        isOpenCodeUrl "https://api.opencode.ai/v1" @?= False
    , testCase "不是绝对网址时不认" do
        isOpenCodeUrl "opencode.ai/zen/v1" @?= False
        isOpenCodeUrl "//opencode.ai/zen/v1" @?= False
        isOpenCodeUrl "" @?= False
    , testCase "首尾空白被忽略，特殊协议的斜杠个数不限" do
        isOpenCodeUrl "  https://opencode.ai/zen  " @?= True
        isOpenCodeUrl "https:opencode.ai/zen" @?= True
        isOpenCodeUrl "https:\\\\opencode.ai\\zen" @?= True
    , testCase "非特殊协议要以 // 开头才有主机" do
        isOpenCodeUrl "custom://opencode.ai/zen" @?= True
        isOpenCodeUrl "custom:opencode.ai/zen" @?= False
    ]

sessionHeaderTests :: TestTree
sessionHeaderTests =
  testGroup
    "getOpenCodeSessionHeaders"
    [ testCase "发给指向 OpenCode 的提供商" do
        getOpenCodeSessionHeaders (target "custom-opencode" "https://opencode.ai/zen/v1") (Just "session-1")
          @?= Just [("x-opencode-session", "session-1")]
        getOpenCodeSessionHeaders (target "opencode" "https://example.test") (Just "session-1")
          @?= Just [("x-opencode-session", "session-1")]
    , testCase "没有会话或会话 id 为空时不发" do
        getOpenCodeSessionHeaders (target "opencode" "https://opencode.ai/zen/v1") Nothing @?= Nothing
        getOpenCodeSessionHeaders (target "opencode" "https://opencode.ai/zen/v1") (Just "") @?= Nothing
    , testCase "其他目标不发" do
        getOpenCodeSessionHeaders openRouter (Just "session-1") @?= Nothing
    ]
