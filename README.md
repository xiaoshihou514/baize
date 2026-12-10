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

## 通过 Git 引入 0.2.0

白泽 `0.2.0` 从 [Git 标签 `v0.2.0`](https://github.com/xiaoshihou514/baize/tree/v0.2.0) 分发，不需要在 Hackage 上安装白泽本身。使用 Cabal 时，把下面一段加到你项目的 `cabal.project`，保留原有的 `packages` 字段：

```cabal
source-repository-package
  type: git
  location: https://github.com/xiaoshihou514/baize.git
  tag: v0.2.0
  subdir: baize-core baize-ai
```

在你项目的 `.cabal` 文件中添加 `build-depends: baize-ai ^>=0.2.0`，然后运行 `cabal update` 和 `cabal build`。只用核心模块时，可以把 `subdir` 改成 `baize-core`，并依赖 `baize-core ^>=0.2.0`；如果直接导入核心模块，也应显式声明该依赖。需要锁定到具体提交时，可把 `tag` 的值换成该标签所指提交的完整哈希。

两个包均以 `GHC2024` 为默认语言，持续测试 GHC 9.12.4 与 9.14.2。这不会更改使用方项目自己的默认语言。

使用 `baize-ai` 时，GHC 9.12.4 不需要额外配置。使用 GHC 9.14 时，TLS 依赖链中的 `serialise` 和 `cborg` 仍限制 `base < 4.22`；Cabal 不会继承本仓库的构建配置，需要在你自己的 `cabal.project` 中加上：

```cabal
if impl(ghc == 9.14.*)
  allow-newer: serialise-0.2.6.1:base, cborg-0.2.10.0:base
```

## 从仓库构建

本仓库使用 `cabal-install` 3.18.2.0，固定 Hackage 索引快照；仅在 GHC 9.14 下放宽上述两个依赖各一个已知版本对 `base` 的上界。两个发布包只声明兼容的依赖版本范围，不逐一锁定版本。直接依赖的用途与版本取舍见[依赖审查](docs/依赖审查.md)。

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

`Baize.AI` 是公开入口，再导出最常用的类型与函数，包括内置提供商（`Baize.Providers.All`）。下面的请求以 `GHC2024` 为语言版本，并启用 `OverloadedStrings`：

```haskell
{-# LANGUAGE GHC2024 #-}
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

如需边接收边更新界面，改用 `streamSimple`，再用 `collectEvents` 逐个处理事件；它在流终止后返回最终的 `AssistantMessage`。每个 `EvBlock` 的 `blockPartial` 都是当时的不可变消息快照，可直接保留。准备请求失败时可能只收到 `EvError`，没有 `EvStart`。同一条流只应交给一个事件消费者；只需要最终消息时可以调用 `streamResult`，它不消费事件。

## 测试

`cabal test all` 默认运行以下两套离线测试：各服务的 HTTP 请求由注入的假传输回放，部分 OAuth 测试仅使用本机回环连接。在线套件没有显式配置时直接跳过。

| 套件 | 内容 |
| --- | --- |
| `baize-core-test` | 上游纯逻辑测试的移植，加上 JSON Schema 校验器对 draft-07 官方测试集的检查 |
| `baize-ai-test` | 上游各适配器、提供商、认证、OAuth 与 CLI 测试的移植，加上整份内置目录的编解码与不变量检查 |

连续集成解包并测试两份发布源码，将编译警告视为错误；另检查越过流阶段、构造无名自定义模型的用法不能通过编译。

### 在线集成测试

`baize-ai-integration` 移植了上游的流式回复与用量、工具调用及结果回传、请求取消等场景。它默认跳过，不访问网络；只有显式设置 `BAIZE_LIVE_BASE_URL` 才发送短请求。以下命令使用本机反代，顺序运行用例：

```bash
BAIZE_LIVE_BASE_URL=http://127.0.0.1:10100 \
  cabal test baize-ai-integration --test-show-details=direct --test-options='--num-threads=1'
```

默认用 Anthropic Messages 请求 `anthropic/claude-haiku-5-5`，用 OpenAI Responses 请求 `gpt-5.6-luna`。可用 `BAIZE_LIVE_ANTHROPIC_MODEL`、`BAIZE_LIVE_OPENAI_MODEL` 指定其它标识；把 `BAIZE_LIVE_OPENAI_API` 设为 `completions` 可改测 Chat Completions。若两个协议的反代地址不同，可分别设置 `BAIZE_LIVE_ANTHROPIC_BASE_URL` 和 `BAIZE_LIVE_OPENAI_BASE_URL`；地址末尾可有可无 `/v1`。

只在反代需要认证时设置 `BAIZE_LIVE_ANTHROPIC_API_KEY`、`BAIZE_LIVE_OPENAI_API_KEY`。套件不读取常用密钥环境变量或 `auth.json`；未提供专用密钥时使用测试占位值。在线请求可能计费，不包含大上下文、缓存预热或第三方登录用例。

## 许可证

MIT，与上游相同。
