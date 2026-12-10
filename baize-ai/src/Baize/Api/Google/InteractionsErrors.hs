-- Google AI Ultra 计划端点（:createPerUserQuota）的错误响应，转成给用户看的消息。
-- 对应上游 api/google-interactions-errors.ts。
--
-- 消息总是 Google 自己的文字，在它没说怎么办的地方加一句提示（重新登录、升级、换模型）。
-- 只有 429 需要重试决定：每分钟的限流照常重试，而月度额度（全部计划模型共用一个池）与计划不含的
-- 模型必须立即失败。其他状态本来就不会被共享的重试规则重试。
--
-- 响应体有三种形状：JSON 对象、google.rpc.Status 对象组成的 JSON 数组（401 与网关的 403），
-- 以及 SSE 的 event: error 帧（流式请求的一些错误）。
module Baize.Api.Google.InteractionsErrors
  ( GoogleInteractionsError (..)
  , classifyGoogleInteractionsError
  ) where

import Baize.Json
import Baize.Validation.Regex (JsRegex, jsRegex, jsRegexCaseless, regexTest)
import qualified Data.Aeson as A
import Data.List (find)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR

-- | 给用户看的消息，以及请求是否立即失败而不经过共享的重试规则。
data GoogleInteractionsError = GoogleInteractionsError
  { gieMessage :: !Text
  , gieFinal :: !Bool
  }
  deriving (Eq, Show)

-- 从响应体里读出的错误。
data ErrorBody = ErrorBody
  { ebMessage :: !Text
  , ebReason :: Maybe Text
  -- ^ ErrorInfo.reason，例如 ACCESS_TOKEN_SCOPE_INSUFFICIENT。
  , ebQuota :: Maybe QuotaViolation
  -- ^ QuotaFailure 的违例：有额度类的就取它，否则取第一个。
  }

data QuotaViolation = QuotaViolation {qvAllowance :: !Bool, qvLimit :: Maybe Double}

-- 一个 429 属于哪一类，按 Google 合作伙伴文档（errors-and-limits）的分类。
data RateLimit
  = PerMinute
  | NotOnPlan
  | Allowance
      { allowanceExplained :: !Bool
      -- ^ Google 自己的文字已经说明额度用完以及怎么办。
      , allowanceResetSeconds :: Maybe Double
      }

upgradeUrl :: Text
upgradeUrl = "https://ai.dev/ultra"

guideUrl :: Text
guideUrl = "https://ai.dev/connect"

signInAgain :: Text
signInAgain = "Run /login to sign in again."

-- Google 没有重置时刻时发一个短的默认 Retry-After（例如 30 秒）；只有更长的值才是重置时刻。
minResetSeconds :: Double
minResetSeconds = 300

-- | 分类一个非 2xx 响应：Google 的消息加一句提示，以及 429 是否不能重试。
-- 参数依次是状态码、响应头（名字小写）、响应体与模型 id。
classifyGoogleInteractionsError :: Int -> [(Text, Text)] -> Text -> Text -> GoogleInteractionsError
classifyGoogleInteractionsError status headers body modelId
  | status == 429 = case classifyRateLimit errorBody headers of
      PerMinute -> GoogleInteractionsError (message Nothing) False
      NotOnPlan -> GoogleInteractionsError (message (Just (notOnPlan modelId))) True
      Allowance explained resetSeconds ->
        let resetsIn = formatDuration <$> resetSeconds
            learnMore = "Learn more: " <> guideUrl
            -- Google 的文字留作说明，只补上它缺的重置时间与指南链接。不建议换模型或升级：
            -- 全部计划模型共用额度（Google 的品牌规则）。
            hint
              | explained = T.unwords (catMaybes [(\d -> "Resets in " <> d <> ".") <$> resetsIn, Just learnMore])
              | otherwise =
                  "Monthly Google AI Ultra allowance reached"
                    <> maybe "" (\d -> " (resets in " <> d <> ")") resetsIn
                    <> ". Use a Gemini API key until then. "
                    <> learnMore
         in GoogleInteractionsError (message (Just hint)) True
  | otherwise = GoogleInteractionsError (message (hintFor status errorBody modelId)) False
  where
    errorBody = parseErrorBody body
    message hint = T.unwords (filter (not . T.null) [T.pack (show status), ebMessage errorBody, fromMaybe "" hint])

-- Google 的额度文字，例如 "You've reached your monthly Google AI Ultra allowance in third-party apps. ..."。
allowanceMessagePattern :: JsRegex
allowanceMessagePattern = jsRegexCaseless "reached (?:your monthly|today's) .*?(?:allowance|limit)"
{-# NOINLINE allowanceMessagePattern #-}

-- 网关清洗过的限流文字，例如 "Rate limit exceeded (usage per month)"。
sanitizedLimitPattern :: JsRegex
sanitizedLimitPattern =
  jsRegexCaseless "rate limit exceeded(?: for model \\S+)? \\((?:limit: (\\d+) )?(?:tokens|requests|usage|allowance) per (?:month|day)\\)"
{-# NOINLINE sanitizedLimitPattern #-}

-- 同上，额度为 0：计划不含这个模型。
sanitizedZeroLimitPattern :: JsRegex
sanitizedZeroLimitPattern =
  jsRegexCaseless "rate limit exceeded(?: for model \\S+)? \\(limit: 0 (?:tokens|requests|usage|allowance) per (?:month|day)\\)"
{-# NOINLINE sanitizedZeroLimitPattern #-}

classifyRateLimit :: ErrorBody -> [(Text, Text)] -> RateLimit
classifyRateLimit errorBody headers
  | sanitizedZero || (not allowanceMessage && (quotaLimit == Just 0 || upgradeOnly)) = NotOnPlan
  | allowanceMessage || sanitized || maybe False qvAllowance (ebQuota errorBody) || isLongWait =
      Allowance {allowanceExplained = allowanceMessage, allowanceResetSeconds = if isLongWait then wait else Nothing}
  | otherwise = PerMinute
  where
    text = ebMessage errorBody
    wait = lookup "retry-after" headers >>= parseNonNegative
    isLongWait = maybe False (>= minResetSeconds) wait
    allowanceMessage = regexTest allowanceMessagePattern text
    sanitized = regexTest sanitizedLimitPattern text
    sanitizedZero = regexTest sanitizedZeroLimitPattern text
    quotaLimit = ebQuota errorBody >>= qvLimit
    -- 只有升级提示、没有重试时间：Google 对计划外的模型或功能给出的零额度回答。
    upgradeOnly =
      "Please upgrade your tier" `T.isInfixOf` text && not ("Please retry in" `T.isInfixOf` text) && not (isJust wait)

-- Retry-After 的秒数：有限的非负数。
parseNonNegative :: Text -> Maybe Double
parseNonNegative value = case TR.double (T.strip value) of
  Right (seconds, rest) | T.null rest, seconds >= 0 -> Just seconds
  _ -> Nothing

notSupportedPattern :: JsRegex
notSupportedPattern = jsRegexCaseless "not supported for per-user quota|(?:isn't|aren't) supported for this request"
{-# NOINLINE notSupportedPattern #-}

insufficientScopesPattern :: JsRegex
insufficientScopesPattern = jsRegexCaseless "insufficient authentication scopes"
{-# NOINLINE insufficientScopesPattern #-}

clientNotAuthorizedPattern :: JsRegex
clientNotAuthorizedPattern = jsRegexCaseless "oauth client is not authorized"
{-# NOINLINE clientNotAuthorizedPattern #-}

hintFor :: Int -> ErrorBody -> Text -> Maybe Text
hintFor status errorBody modelId
  | status == 400 && regexTest notSupportedPattern text = Just (notOnPlan modelId)
  | status == 401 = Just signInAgain
  -- 扁平的错误体没有 ErrorInfo，所以与 Google 的分类器一样也匹配消息。
  | status == 403 && (reason == Just "ACCESS_TOKEN_SCOPE_INSUFFICIENT" || regexTest insufficientScopesPattern text) = Just signInAgain
  -- 我们项目的 API 被停用或客户端被封禁（总开关）；用户无法自己解决。
  | status == 403 && (reason == Just "SERVICE_DISABLED" || regexTest clientNotAuthorizedPattern text) =
      Just "The Google AI Ultra plan is currently unavailable in Pi."
  | status == 402 || status == 403 =
      Just ("Your Google account does not have an eligible Google AI Ultra plan. Upgrade at " <> upgradeUrl <> ", or use a Gemini API key.")
  | otherwise = Nothing
  where
    text = ebMessage errorBody
    reason = ebReason errorBody

-- "is not available on the Google AI Ultra plan" 让智能体层面的重试认出它不可重试。
notOnPlan :: Text -> Text
notOnPlan modelId = modelId <> " is not available on the Google AI Ultra plan. Choose another model."

-- "12d 4h"、"5h 18m" 或 "7m"，秒数向上取整到分钟。
formatDuration :: Double -> Text
formatDuration seconds
  | days > 0 = T.pack (show days) <> "d " <> T.pack (show hours) <> "h"
  | hours > 0 = T.pack (show hours) <> "h " <> T.pack (show minutes) <> "m"
  | otherwise = T.pack (show minutes) <> "m"
  where
    totalMinutes = ceiling (seconds / 60) :: Int
    days = totalMinutes `div` 1440
    hours = (totalMinutes `mod` 1440) `div` 60
    minutes = totalMinutes `mod` 60

-- 额度类的配额 id。
allowanceQuotaPattern :: JsRegex
allowanceQuotaPattern = jsRegex "Month|Per30Days|Week|PerDay"
{-# NOINLINE allowanceQuotaPattern #-}

-- 从三种形状里读出消息、ErrorInfo.reason 与配额违例；读不出时退回原文。
parseErrorBody :: Text -> ErrorBody
parseErrorBody body = fromMaybe (ErrorBody trimmed Nothing Nothing) $ do
  json <-
    if "[" `T.isPrefixOf` trimmed || "{" `T.isPrefixOf` trimmed
      then Just trimmed
      else T.strip . T.drop 5 <$> find ("data:" `T.isPrefixOf`) (T.splitOn "\n" trimmed)
  parsed <- either (const Nothing) Just (A.eitherDecodeStrict (TE.encodeUtf8 json))
  first <- case parsed of
    A.Array items -> foldr (const . Just) Nothing items
    other -> Just other
  errorObject <- jsonValueObject first >>= jsonLookup "error" >>= jsonValueObject
  message <- jsonLookup "message" errorObject >>= jsonText
  let details = [detail | Just items <- [jsonLookup "details" errorObject >>= jsonList], A.Object detail <- items]
      typeEndsWith suffix detail = maybe False (suffix `T.isSuffixOf`) (jsonLookup "@type" detail >>= jsonText)
      reason = find (typeEndsWith "google.rpc.ErrorInfo") details >>= jsonLookup "reason" >>= jsonText
      violations =
        [ violation
        | Just failure <- [find (typeEndsWith "google.rpc.QuotaFailure") details]
        , Just items <- [jsonLookup "violations" failure >>= jsonList]
        , A.Object violation <- items
        ]
      isAllowance violation = maybe False (regexTest allowanceQuotaPattern) (jsonLookup "quotaId" violation >>= jsonText)
      chosen = case filter isAllowance violations of
        (violation : _) -> Just violation
        [] -> case violations of
          (violation : _) -> Just violation
          [] -> Nothing
      -- quotaValue 是 int64，JSON 里以字符串表示。
      limitOf violation = case jsonLookup "quotaValue" violation of
        Just (A.Number n) -> Just (realToFrac n)
        Just (A.String s) | not (T.null (T.strip s)) -> parseNumber (T.strip s)
        _ -> Nothing
  Just
    ErrorBody
      { ebMessage = message
      , ebReason = reason
      , ebQuota = (\violation -> QuotaViolation (isAllowance violation) (limitOf violation)) <$> chosen
      }
  where
    trimmed = T.strip body
    parseNumber text = case TR.signed TR.double text of
      Right (value, rest) | T.null rest -> Just value
      _ -> Nothing
