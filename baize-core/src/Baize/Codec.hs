-- JSON 编解码：消息、上下文、模型目录条目与兼容性设置的线格式。
--
-- 线格式与上游 TypeScript 的 JSON 一致：字段名、判别字段（type、role）、字符串枚举的拼写都相同，
-- 可选字段缺席表示未设置，编码时省略而不是写 null。这样白泽能读写 pi 的会话文件与 pi.dev 的模型目录。
--
-- 『ToJSON』与『FromJSON』实例分散在 Baize.Codec.* 的子模块里，都是孤儿实例：
-- 核心类型模块只描述数据，不依赖线格式。导入本模块即得到全部实例。
--
-- 与上游的已知差别：
--   * 解码经过 aeson 的对象，对象成员按键排序：系统消息的 sections、模型的 headers
--     读出来是键的字典序，不是文件里的顺序。编码时按列表顺序输出。整份目录的提供商顺序
--     由『decodeModelCatalog』逐个读取，保持文件顺序；
--   * 工具的 constrainedSampling 为 false 与缺席都读作 Nothing，编码时省略；
--   * 思考块的 redacted 为 false 时省略；系统消息空的 sections、toolsAdded、toolsRemoved 省略；
--   * 自定义 API 的聊天模型没有存放 compat 的位置，解码时丢弃它的 compat。
module Baize.Codec
  ( -- * 整份模型目录
    decodeModelCatalog
  , encodeModelCatalog
    -- * 按 API 的兼容性设置
  , parseCompatFor
  , compatForToJSON
  , WitnessedCompat (..)
    -- * 字符串枚举的拼写
  , nestedCallStatusText
  , grammarFormatText
  , strictnessText
  , sessionAffinityFormatText
  , promptCacheKeyModeText
  , maxTokensFieldText
  , thinkingFormatText
  , thinkingTokenBudgetFieldText
  , cacheControlFormatText
  , chatTemplateKwargVarText
  , dataCollectionText
  , imageInputModeText
  ) where

import Baize.Codec.Compat
import Baize.Codec.Message
import Baize.Codec.Model
import Baize.Codec.Schema ()
