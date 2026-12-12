# baize-ai 变更记录

## 未发布

- 白泽生成的模型目录、传输、提供方适配及认证错误使用中文；远端错误细节和协议字段保持原样。
- 新增 `openAICompatibleProviderOptions`，将自建服务的地址、模型和有密钥或无认证的适配器选择集中在同一处。
- Chat Completions 简化接口调整了模型不支持的思考等级时，在助手消息上记录 `thinking_level_adjusted`、请求值和实际值。

## 0.2.1

- 自建 OpenAI Chat Completions 服务可显式选择 `openAICompletionsKeylessApi`，无需伪造密钥。不改变默认适配器的认证要求，也不会因已有 Cloudflare 网关认证头而补造 Bearer 值。
- 保留 Gemini 兼容接口工具调用的思考签名，只向同一兼容端点的同一模型回传。原生 Google 接口不变。
- Google 原生 `generateContent` 遇到含 `RetryInfo` 的 HTTP 429 时，按服务端建议等待；超出重试等待上限则立即返回错误并注明原因。
- 提供 `fetchWithManager`，可为单个请求复用应用的 HTTP 连接管理器；白泽的默认 TLS 配置不变。

## 0.2.0

- 库、命令行程序和测试的默认语言改为 `GHC2024`，并同步依赖 `baize-core ^>=0.2.0`。

## 0.1.0

- 首次发布。提供统一的大语言模型接口、内置模型目录、聊天、图像和分类适配器，以及用于 OAuth 登录的 `baize-ai` 命令。
