-- Headers 的测试：两组请求头的合并（上游 models.ts 的 mergeHeaders）、
-- 合成发往线上的请求头（上游 utils/headers.ts 的 providerHeadersToRecord），
-- 以及请求头是否给出（上游各 API 里的 hasHeader）。
module Baize.Test.HeadersTests (tests) where

import Baize.Headers
import Baize.Options (ProviderHeaders (..))
import Data.Text (Text)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Headers"
    [ mergeHeadersTests
    , providerHeadersToRecordTests
    , hasHeaderTests
    ]

headers :: [(Text, Maybe Text)] -> Maybe ProviderHeaders
headers = Just . ProviderHeaders

mergeHeadersTests :: TestTree
mergeHeadersTests =
  testGroup
    "mergeHeaders"
    [ testCase "两组都没有时没有请求头" do
        mergeHeaders Nothing Nothing @?= Nothing
    , testCase "只有一组时原样返回" do
        let base = headers [("X-A", Just "1"), ("X-B", Nothing)]
        mergeHeaders base Nothing @?= base
        mergeHeaders Nothing base @?= base
    , testCase "覆盖组按不区分大小写的名字替换同名项，并排到最后" do
        mergeHeaders (headers [("Authorization", Just "base"), ("X-Keep", Just "1")]) (headers [("authorization", Just "override")])
          @?= headers [("X-Keep", Just "1"), ("authorization", Just "override")]
    , testCase "基础组里大小写不同的同名项全部被替换" do
        mergeHeaders (headers [("X-A", Just "1"), ("x-a", Just "2"), ("X-B", Just "3")]) (headers [("X-a", Just "4")])
          @?= headers [("X-B", Just "3"), ("X-a", Just "4")]
    , testCase "名字完全相同的覆盖同样排到最后" do
        mergeHeaders (headers [("X-A", Just "1"), ("X-B", Just "2")]) (headers [("X-A", Just "3")])
          @?= headers [("X-B", Just "2"), ("X-A", Just "3")]
    , testCase "覆盖为 null 的项保留下来，用来抑制下层的默认请求头" do
        mergeHeaders (headers [("User-Agent", Just "pi")]) (headers [("user-agent", Nothing)])
          @?= headers [("user-agent", Nothing)]
    , testCase "覆盖组里大小写不同的同名项，后者胜出" do
        mergeHeaders Nothing (headers [("X-A", Just "1"), ("x-a", Just "2")]) @?= headers [("x-a", Just "2")]
    ]

providerHeadersToRecordTests :: TestTree
providerHeadersToRecordTests =
  testGroup
    "providerHeadersToRecord"
    [ testCase "没有来源或来源都为空时没有请求头" do
        providerHeadersToRecord [] @?= Nothing
        providerHeadersToRecord [Nothing, Nothing] @?= Nothing
        providerHeadersToRecord [headers []] @?= Nothing
    , testCase "后面的来源优先，保留胜出项的名字写法" do
        providerHeadersToRecord [headers [("User-Agent", Just "pi")], headers [("user-agent", Just "acme")]]
          @?= Just [("user-agent", "acme")]
    , testCase "null 删除前面来源里的同名项" do
        providerHeadersToRecord
          [headers [("HTTP-Referer", Just "https://pi.dev"), ("X-OpenRouter-Title", Just "pi")], headers [("http-referer", Nothing)]]
          @?= Just [("X-OpenRouter-Title", "pi")]
    , testCase "全部被删除时没有请求头" do
        providerHeadersToRecord [headers [("X-A", Just "1")], headers [("x-a", Nothing)]] @?= Nothing
    , testCase "被删除的项可以被更后面的来源重新设置" do
        providerHeadersToRecord [headers [("X-A", Just "1")], headers [("x-a", Nothing)], headers [("X-A", Just "3")]]
          @?= Just [("X-A", "3")]
    , testCase "重新设置的项排到最后，其余保持原来的顺序" do
        providerHeadersToRecord
          [headers [("A", Just "1"), ("B", Just "2"), ("C", Just "3")], Nothing, headers [("a", Just "4")]]
          @?= Just [("B", "2"), ("C", "3"), ("a", "4")]
    , testCase "空字符串是有效的值" do
        providerHeadersToRecord [headers [("X-Empty", Just "")]] @?= Just [("X-Empty", "")]
    , testCase "身份默认头在模型头与请求头之下（上游 identity.test.ts 的请求头次序）" do
        let identity = headers [("User-Agent", Just "pi"), ("HTTP-Referer", Just "https://pi.dev"), ("X-OpenRouter-Title", Just "pi")]
            model = headers [("X-OpenRouter-Title", Just "model-title")]
            request = headers [("HTTP-Referer", Nothing)]
        providerHeadersToRecord [identity, model, request]
          @?= Just [("User-Agent", "pi"), ("X-OpenRouter-Title", "model-title")]
    ]

hasHeaderTests :: TestTree
hasHeaderTests =
  testGroup
    "hasHeader"
    [ testCase "名字不区分大小写" do
        hasHeader [headers [("Authorization", Just "Bearer x")]] "authorization" @?= True
        hasHeader [headers [("authorization", Just "Bearer x")]] "Authorization" @?= True
    , testCase "空白值与 null 不算给出" do
        hasHeader [headers [("Authorization", Just "  ")]] "authorization" @?= False
        hasHeader [headers [("Authorization", Just "")]] "authorization" @?= False
        hasHeader [headers [("Authorization", Nothing)]] "authorization" @?= False
    , testCase "没有请求头时为假" do
        hasHeader [] "authorization" @?= False
        hasHeader [Nothing] "authorization" @?= False
        hasHeader [headers [("X-Api-Key", Just "k")]] "authorization" @?= False
    , testCase "任意一组给出即为真" do
        hasHeader [Nothing, headers [("x-api-key", Just "k")]] "X-API-Key" @?= True
    ]
