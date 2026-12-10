# 白泽（baize）

白泽是 [pi-ai](https://github.com/earendil-works/pi/tree/main/packages/ai)（`@earendil-works/pi-ai`）的 Haskell 迁移：一个统一的大语言模型接口，提供模型目录、认证解析、流式事件、用量与成本统计，以及跨提供商的会话交接。

线格式、请求体和错误消息与上游逐字对齐，所以白泽可以读写 pi 的会话文件和 `auth.json`。类型层面则利用了 Haskell 能表达、TypeScript 只能写在注释里的约束，见 [docs/设计.md](docs/设计.md)。

## 包

| 包 | 内容 |
| --- | --- |
| `baize-core` | 不依赖网络的类型与纯逻辑：按 API 做类型索引的模型、类型态事件流、取消信号、流式 JSON 解析、转录回放、消息变换、成本、估算、线格式编解码、JSON Schema 校验、约束采样、溢出与重试判定 |
| `baize-ai` | 网络层：HTTP 传输、SSE、认证解析与凭据存储、提供商与模型集合、内置模型目录、各聊天/图像/分类 API 的适配器、全部内置提供商、OAuth 登录流程、faux 测试提供商 |
| `baize-ai` 的可执行程序 | `baize-ai` 命令行：登录 OAuth 提供商 |

## 已迁移的内容

- **11 个聊天 API**：Anthropic Messages、OpenAI Chat Completions、OpenAI Responses、Azure OpenAI Responses、OpenAI Codex Responses（含 WebSocket 传输）、Google Generative AI、Google Vertex、Google Interactions、Mistral Conversations、Amazon Bedrock Converse Stream、pi-messages。上游经由各家 SDK 调用的地方，白泽直接发 HTTP。
- **图像与分类**：OpenRouter 的两种图像 API、pi-image；TypeSafe System One、Cloudflare Workers AI、llama.cpp、OpenAI Decisions、pi-decision。
- **认证**：API 密钥与 OAuth 两种凭据，带加锁的令牌刷新；Bedrock 的 SigV4 签名与凭据链；Vertex 的服务账号与授权用户凭据。
- **内置提供商与目录**：43 个内置提供商，编译时嵌入 pi.dev 发布的模型目录（44 个提供商、1893 个模型）。
- **OAuth 登录流程**：Anthropic、GitHub Copilot、Google AI Ultra、Kimi、Meta、ChatGPT、Codex、OpenRouter、Radius、xAI。
- **模型集合**：`Models` 负责解析认证并把请求分派给拥有该模型的提供商，支持动态目录刷新。

各适配器与上游的有意差异写在对应模块的开头注释里，跨模块的差异见 [docs/设计.md](docs/设计.md)。

## 构建

本仓库以 GHC 9.14.2 和 `cabal-install` 3.18.2.0 构建。`cabal.project` 固定 Hackage 索引快照，避免后续发布或元数据修订改变依赖求解；两个发布包不逐一钉死依赖版本。各直接依赖的用途与版本取舍见[依赖审查](docs/依赖审查.md)。

```bash
cabal update
cabal build all
cabal test all
```

可执行程序与测试必须以 `-threaded` 链接（cabal 文件里已经设置）：取消与超时依赖阻塞的网络调用能被中断。

## 命令行

`baize-ai` 对应上游的 `pi-ai` 命令行，是一个开发用的工具：

```bash
cabal run baize-ai -- list                 # 列出支持 OAuth 登录的内置提供商
cabal run baize-ai -- login anthropic      # 登录一个提供商
cabal run baize-ai -- login                # 或从编号中选择
cabal run baize-ai -- help
```

`help` 的输出：

```text
Usage: baize-ai <command> [provider]

Commands:
  login [provider]  Login to an OAuth provider
  list              List available providers

Providers:
  ...
```

登录得到的凭据写进当前目录的 `auth.json`，与上游的格式相同；文件权限设为只有所有者可读写。这个命令行不保存安装 id，应用应在多次登录之间复用同一个。

## 从代码里使用

`Baize.AI` 是公开入口，再导出最常用的类型与函数，包括内置提供商（`Baize.Providers.All`）。下面是一次最小的请求，需要 `DataKinds` 与 `OverloadedStrings` 两个扩展：

```haskell
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

import Baize.AI

main :: IO ()
main = do
  models <- builtinModels defaultCreateModelsOptions
  found <- getModel models "anthropic" "claude-sonnet-4-6"
  model <- case found >>= narrowApi @'AnthropicMessages of
    Just narrowed -> pure narrowed
    Nothing -> ioError (userError "anthropic 目录里没有这个模型")
  let context = Context { contextSystemPrompt = Nothing
                        , contextMessages = [MUser (UserMessage (UserText "你好") 0)]
                        , contextTools = [] }
  message <- completeSimple models model context (plainRequest simpleStreamOptions)
  print (amStopReason message)
```

从目录里查到的模型，编译时不知道它的 API，所以类型是 `SomeModel`。`narrowApi` 按模型自己的 API 见证把它收窄到 `'AnthropicMessages`，对不上时得到 `Nothing`；之后 `completeSimple` 就只接受这个 API 的选项。

认证从环境变量或 `auth.json` 解析，例如 `ANTHROPIC_API_KEY`。没有配置时上面的程序打印 `StopError`，最终消息的 `amErrorMessage` 说明原因。

## 测试

`cabal test all` 运行两套测试，都不访问网络，HTTP 由注入的假传输回放：

| 套件 | 数量 | 内容 |
| --- | --- | --- |
| `baize-core-test` | 875 | 上游纯逻辑测试的移植，加上 JSON Schema 校验器对 draft-07 官方测试集的检查 |
| `baize-ai-test` | 954 | 上游各适配器、提供商、认证、OAuth 与 CLI 测试的移植，加上整份内置目录的不变量 |

上游测试里需要真实 API 密钥的在线用例没有移植。连续集成在 GHC 9.14.2 上将警告视为错误，并运行全部测试；另检查越过流阶段、构造无名自定义模型的用法不能通过编译。

## 许可证

MIT，与上游相同。
