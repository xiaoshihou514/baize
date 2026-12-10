-- 工具参数的 JSON Schema 校验（带宽松的类型转换），对应上游 utils/validation.ts 与 pi-schema。
--
-- 校验器本身在 "Baize.Validation.Schema"（校验与错误说明）与 "Baize.Validation.Coerce"（类型转换）里，
-- 格式检查在 "Baize.Validation.Formats"。这里是面向工具调用的入口，与上游一样：
-- 方言是 draft 2020-12（即使 schema 声明了别的 $schema）、检查标准格式、先转换再校验、
-- 指向不存在之处的 $ref 只让那一处的值失败。
--
-- 上游按 schema 对象缓存编译好的校验器（WeakMap）。这里编译是纯函数：反复校验同一个工具时，
-- 先用『compileToolValidator』编译一次，再用『validateToolArgumentsWith』。
module Baize.Validation
  ( -- * 工具调用
    validateToolCall
  , validateToolArguments
  , compileToolValidator
  , validateToolArgumentsWith
  , toolCompileOptions
  , formatValidationPath
    -- * JSON Schema 校验器
  , Draft (..)
  , UnresolvedRefs (..)
  , CompileOptions (..)
  , defaultCompileOptions
  , ValidationError (..)
  , Validator
  , compileSchema
  , checkValue
  , validationErrors
  , validateValue
  , coerceValue
  , parseValue
  , standardFormats
    -- * JSON 文本
  , jsonStringify
  , jsonStringifyPretty
  ) where

import Baize.Json (JsonObject)
import Baize.Types (Tool (..), ToolCall (..))
import Baize.Validation.Coerce (coerceValue, parseValue)
import Baize.Validation.Formats (standardFormats)
import Baize.Validation.JsText (jsonStringify, jsonStringifyPretty)
import Baize.Validation.Schema
  ( CompileOptions (..)
  , Draft (..)
  , UnresolvedRefs (..)
  , ValidationError (..)
  , Validator
  , checkValue
  , compileSchema
  , defaultCompileOptions
  , validateValue
  , validationErrors
  )
import Data.Aeson (Value (..))
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T

-- | 工具参数校验用的编译选项：draft 2020-12、标准格式、未解析的引用只在原处失败。
toolCompileOptions :: CompileOptions
toolCompileOptions =
  defaultCompileOptions
    { optFormats = Just standardFormats
    , optUnresolvedRefs = RejectUnresolved
    }

-- | 编译一个工具的参数 schema。schema 畸形或正则写错时失败。
compileToolValidator :: Tool -> Either Text Validator
compileToolValidator tool = compileSchema toolCompileOptions (Object (toolParameters tool))

-- | 按名字找到工具，校验调用的参数。返回转换后的参数。
validateToolCall :: [Tool] -> ToolCall -> Either Text JsonObject
validateToolCall tools call = case find ((== tcName call) . toolName) tools of
  Nothing -> Left ("Tool \"" <> tcName call <> "\" not found")
  Just tool -> validateToolArguments tool call

-- | 按工具的 JSON Schema 校验调用的参数。参数先做类型转换：模型常把数写成 "42"、
-- 把数组写成单个值、把省略的可选属性写成 null。返回转换后的参数。
validateToolArguments :: Tool -> ToolCall -> Either Text JsonObject
validateToolArguments tool call = case tcArgumentsError call of
  Just problem -> Left (invalidArguments call problem)
  Nothing -> do
    validator <- compileToolValidator tool
    validateToolArgumentsWith validator call

-- | 用已经编译好的校验器校验参数。
validateToolArgumentsWith :: Validator -> ToolCall -> Either Text JsonObject
validateToolArgumentsWith validator call = case tcArgumentsError call of
  Just problem -> Left (invalidArguments call problem)
  Nothing -> case parseValue validator received of
    Right (Object coerced) -> Right coerced
    -- 只有根 schema 本身不是对象 schema 时，转换才会把参数对象变成别的值；上游原样返回它，
    -- 这里的返回类型是对象，所以按校验失败报告。
    Right other -> Left (failure [ValidationError "" "type" ("expected object, got " <> kindOf other)])
    Left errors -> Left (failure errors)
  where
    received = Object (tcArguments call)
    failure errors =
      "Validation failed for tool \""
        <> tcName call
        <> "\":\n"
        <> T.intercalate "\n" ["  - " <> formatValidationPath (errorPath e) <> ": " <> errorMessage e | e <- errors]
        <> "\n\nReceived arguments:\n"
        <> jsonStringifyPretty received
    kindOf value = case value of
      Array _ -> "array"
      String _ -> "string"
      Number _ -> "number"
      Bool _ -> "boolean"
      Null -> "null"
      Object _ -> "object"

invalidArguments :: ToolCall -> Text -> Text
invalidArguments call problem = "Invalid arguments for tool \"" <> tcName call <> "\": " <> problem

-- | 校验错误的路径（JSON Pointer）写成模型看到的点分路径：『/edits/0/oldText』写成『edits.0.oldText』，
-- 空路径写成『root』。
formatValidationPath :: Text -> Text
formatValidationPath pointer
  | T.null pointer = "root"
  | otherwise = T.intercalate "." (map unescape (T.splitOn "/" (T.drop 1 pointer)))
  where
    unescape = T.replace "~0" "~" . T.replace "~1" "/"
