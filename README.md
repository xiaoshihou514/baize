# 白泽（baize）

白泽是 [pi-ai](https://github.com/earendil-works/pi/tree/main/packages/ai)（`@earendil-works/pi-ai`）的 Haskell 迁移：一个统一的大语言模型接口，提供模型目录、认证解析、流式事件、用量与成本统计，以及跨提供商的会话交接。

迁移进行中。

## 包

| 包 | 内容 |
| --- | --- |
| `baize-core` | 不依赖网络的类型与纯逻辑：按 API 做类型索引的模型、类型态事件流、取消信号、流式 JSON 解析、转录回放、消息变换、成本、估算、线格式编解码、JSON Schema 校验、约束采样、溢出与重试判定 |
| `baize-ai` | 网络层：HTTP 传输、SSE、认证解析与凭据存储、提供商与模型集合、faux 测试提供商、各 API 适配器 |

## 构建

需要 GHC 9.12 或 9.14 与 cabal 3.14。

```bash
cabal build all
cabal test all
```

## 许可证

MIT，与上游相同。
