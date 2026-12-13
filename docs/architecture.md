# 结构总览

本文是 Emacs 配置与 Noema 两个仓库的结构地图：每层在哪、谁依赖谁、改动该落在哪一层。
各层的契约细节不在这里重复，见文中链接的专题文档。Noema 自己的目录地图见
[`docs/noema/architecture.md`](noema/architecture.md)。

## 两个仓库

```text
~/.config/emacs/                 Emacs 配置仓库（本仓库）
└── site-lisp/noema/             Noema 产品仓库（独立 Git，origin Aaron-git:Noema/Noema；
                                 被本仓库 .gitignore 忽略，不是 submodule）
```

- Emacs 配置拥有 UI 组合和通用 agent 管理：窗口、buffer、键位、命令、Remote 框架、
  LSP、终端，以及可被多处调用的 agent 会话、组织、编辑器交互与通知。
- Noema 拥有知识/研究的数据与服务：Markdown 编辑面（CM6）、Node host、Go kernel、
  `.noema` 工作文档模型、研究能力选择与冻结，以及一组随产品发布的领域 Elisp
  （`lisp/noema-*.el`）。通用 agent 的既有代码位置不改变其职责归属。
- Emacs 是 Noema 唯一的第一方 UI；Node host 与 Go kernel 是 headless 服务。
- 文档只有一棵树：Noema 的文档也在本仓库 `docs/noema/`，Noema 仓库只保留贴着代码的
  `AGENTS.md`、`CLAUDE.md`、`README.md`、`UPSTREAMS.md`。
- 两个仓库分别提交。改动跨越边界时（例如 xwidget 协议、`host.json`、共享 KaTeX 宏）
  两边的测试和文档要在同一轮里一起更新。

## Emacs 配置：加载链与分层

```text
early-init.el → init.el → lisp/init-modules.el（唯一的模块顺序）
```

`init.el` 只做包管理初始化（`package.el` + `use-package`）、登录 shell 环境、
`load-path` 与 `etc/` 配置载入；之后由 `init-modules.el` 里的 `aaron!` 声明决定
一切：每个模块带 Doom 分类，`:optional`（失败记录、不中断启动）、`:after`（延迟）、
`:autoload`（只注册命令）、`:doctor`（模块自己的诊断）。加载器、加载账本、诊断与
模块面板见 [module-system.md](design/module-system.md)。

模块按 Doom 的分类放在 `lisp/分类/模块/`，加载顺序由 `aaron!` 声明决定。下表按依赖方向自下而上排列：

| 分类 | 模块 | 内容 |
| --- | --- | --- |
| `:core` | `lisp/core/aaron-*.el`：`aaron-lib`、`aaron-emacs`、`aaron-modules`、`aaron-doctor`、`aaron-modules-board`，以及 `aaron-utils`、`aaron-base`、`aaron-open`、`aaron-patches`、`aaron-funcs`、`aaron-packages`；同层还有 `config*.el`、`general.el` 和 `aaron-ui/` | 宏、生命周期 hook、模块系统、配置注册表、键位层、board 组件、工具函数、基础设置、打开路由、上游补丁、包工具 |
| `:os` | `macos`、`macos-tools`、`neomacs` | 平台与构建兼容层（只有 `os/neomacs` 知道当前是哪个构建） |
| `:remote` | `lisp/remote/remote-*.el`（框架库），`framework`（入口与 TRAMP 配置）、`gateway` | `/fs:TARGET:/path` 身份、target/pipeline/backend/session、进程、通道、环境胶囊、workspace 资源；深度 -100，永远紧跟核心与系统层。见 [remote-framework.md](design/remote-framework.md) |
| `:ui` | `theme`、`activity`、`tabbar`、`popup`、`windows`、`treemacs`、`workspaces`、`scrollview`、`session`、`rainbow-delimiters` | 主题与 mode-line、活动指示、标签栏、窗口显示规则、窗口与工作区 |
| `:completion` | `minibuffer`、`consult-project`、`search`、`search-extra`、`telescope`、`fzf` | 补全、搜索、选择器 |
| `:editor` | `evil`、`format`、`fold`、`navigation`、`navigation-extra`、`editing`、`snippets`、`file-templates`、`expand-region`、`harpoon`、`text`、`smartparens`、`avy`、`multiple-cursors` | 编辑、导航、折叠、格式化、模板 |
| `:emacs` | `dired`、`dirvish`、`files`、`smerge`、`scratch`、`dir-locals`、`rename` | 内置功能的配置与工作台 |
| `:checkers` | `problems`、`diagnostics`、`diagnostics-extra`、`spell`、`grammar` | 诊断面板、拼写、LanguageTool |
| `:tools` | `lsp`、`lsp-ops`、`lsp-hub`、`symbols`、`workspace-symbol`、`code-actions`、`git`、`project`、`project-local`、`run`、`task`、`test`、`output`、`debugger`、`debug-profile`、`jupyter`、`tree-sitter`、`direnv`、`agent`、`copilot`、`clutch`、`zoxide`、`connectboard`、`menus` | LSP（分层见 [lsp-workflow.md](design/lsp-workflow.md)）、Git、项目（Projectile + Perspective + Transient，见 [project-guide.md](guide/project-guide.md)）、运行/测试/调试、Jupyter 管理、AI |
| `:lang` | `filetypes`、`org`、`markdown`、`auctex`、`latex`、`python`、`java`、`lean`、`beancount`、`cpp`、`rust`、`elisp` 等 | 各语言；多数由 `tools/lsp` 在加载末尾 `require` |
| `:term` | `portal`、`shell` | 终端（Portal/Ghostel） |
| `:noema` | `bridge`（含 publish、agenda、note-code、portal、agent-bridge）、`roam`、`search`、`jupyter`、`activity` | Markdown → Noema 页面、xwidget 桥、知识搜索、roam 导航、Jupyter 桥、发布 |
| `:app` | `browser`、`calendar`、`joplin`（未声明） | 浏览器、日历 |
| `:config` | `default`（Doom 风格默认值）、`maintenance`、`config-tools`、`performance`、`health`、`server`、`background`、`compile`、`function-keys`、`hyper`、`mouse` | 运维、配置注册表 UI、性能观测、健康检查、后台应用（`bin/emacs-app`）、按键层 |

### 目录职责

Pi 的主／项目助手管理由 Noema 的 `noema-pi-router` 提供，独立 Session 记录由
`noema-pi-sessions` 持有，物理连接复用 Emacs `tools/agent/acp`。Dashboard、
Ibuffer 分别列出 Pi 与执行会话；Pi Sessions 按全局／项目作用域管理 Pi，
Agent Manager 管理执行会话，见 [Pi 会话与项目助手](design/pi-sessions.md)。项目 Agent 的协作分两层：
Pi 插件和 Emacs 组件执行，`noema-project-graph` pack 只是协议，见[用 Pi 协作](guide/pi-collaboration.md)。

```text
lisp/init-modules.el  aaron! 声明：全部模块、分类与加载顺序
lisp/core/            核心，以 Doom 的 doom-lib/doom-emacs/doom-modules 为模板；含 aaron-*.el、
                      config*.el、general.el 与 aaron-ui/（主题、ETAF 适配和浮窗宿主）
lisp/CATEGORY/NAME/   模块：config.el（provide CATEGORY/NAME/config）与同目录的其他文件
                      （provide CATEGORY/NAME/FILE），按需 init.el、autoload/、doctor.el、README.md
lisp/remote/          Remote 框架库（remote-*.el，public 命名）与 framework/、gateway/ 两个模块；
                      消费者留在各自模块
site-lisp/            自维护或 vendored 的 Elisp 包：
  portal/               原生 Ghostty 终端窗格
  ratex.el/             数学预览
  dape-toolbar/, remote_ikernel/
  vendored/             单文件第三方包（Andy Stewart 的 fingertip、thing-edit 等，
                        symbol-overlay、winpoint），原样保留上游头注释
  noema/                Noema 产品仓库（见下）
etc/                  私有配置与密钥：config-*.el、config-store.el、remote.json、
                      以及指向 Noema 共享资源的链接（katex-macros、noema/）
.agents/skills/       维护本配置与 Noema 代码用的 Skill（emacs-config、noema-development 等）；
                      .claude/skills 与 etc/noema/linked/emacs/skills 都链接到这里
var/                  运行时状态与缓存（eln-cache、remote/、noema/host.json …）
templates/            auto-insert 模板；templates/noema 链到 Noema 模板目录
bin/                  emacs-app（后台应用唯一入口）及辅助脚本
tools/                raycast-emacs（应用、终端与 Noema 入口）、macos-background 原生源码等
test/                 ERT 测试（*-tests.el）
docs/                 两个仓库的全部文档，入口 docs/README.md：guide/ 用法、design/ 现行机制、
                      acceptance/ 验收、ops/ 运维、records/ 审计与历史（带日期，不更新）、
                      works/ 进行中的项目；noema/ 下是 Noema 的文档，分类相同
```

### 横切机制

这些机制贯穿所有层，新代码复用它们而不是另起一套：

- 身份与执行：Remote 框架（`remote-*` API）。本机是 target `local`，消费者不按
  `file-remote-p` 或 target ID 分支。
- 配置值：核心里的 `config` 注册表（`lisp/core/config*.el`） + `etc/config-store.el`，见
  [config-management.md](design/config-management.md)。
- 键位：`general.el`；leader 前缀在 `editor/evil/config.el`，域内后缀在所属模块，见
  [daily-usage.md](guide/daily-usage.md)。
- 运行时资源：timer/进程/overlay 的生命周期规则见 `AGENT.md` “Resource Lifecycle Rules”。
- 观测：`+performance-*`、`config-health`、Remote Doctor、LSP Doctor、
  `+latex/preview-doctor`。

## Yi 的应用架构

| 层 | 职责 |
| --- | --- |
| 应用 | Agent Shell、Agent Flow、研究和项目管理各自定义工作流。 |
| 应用控制 | Elisp 模型、命令、ACP/MCP、Remote 和异步 I/O 持有状态与执行权限。应用动作可由 Emacs 命令调用。 |
| 界面框架 | 新的自建交互界面以 ETAF View、Runtime 和 ETAF UI 公开组件为默认入口。Aaron UI 提供主题、浮窗和配置内的集成。 |
| 展示与集成 | 原生 Buffer 处理编辑、选择、搜索和补全。ETAF Doc 与 SVG 用于排版和静态图形，EGFX 用于需要加速的交互图形，Native Canvas 用于外部像素输出，Portal.el 承载成熟的原生或 Web 应用。 |
| 宿主 | GNU Emacs 管理 Buffer、Window、Frame、输入与 redisplay。 |

应用模型和命令由所属模块维护。ETAF View 订阅显示所需的状态并把操作交还给命令。
ETAF 内部的 `etaf-portal` 管理界面定位，独立的 Portal.el 管理 macOS 原生视图。
浏览器、Ghostty 与 Noema 等现有集成可直接经 Portal 进入 Emacs。
组件选型、挂载入口和验证见 [Aaron UI 契约](design/elegant-ui.md#渲染后端与公共-api)。

### 演进顺序

1. 用现有 Aaron UI 模板建立公开组件、状态归属、挂载和性能的共同基线。
2. 在已接入日常入口的 ETAF Agent Shell 上继续验收和补足功能。ACP 复用
   `acp.el` 及现有 Agent Shell 会话能力，以 Agent Shell 的日常功能为基准，
   参考 etaf-pi 的 UI 结构。旧视图退役取决于功能与稳定性验收。
   [Agent Shell 现状与验收](design/agent-management.md#agent-shell-聊天-ui-重写)
3. Agent 内容的静态展示使用 ETAF Doc/SVG，交互 HTML 在受限的 Portal 环境运行。
   Agent Flow 由 Elisp 和 ETAF 管理项目与执行状态，节点编辑优先评估已有 Web 组件。
   事件桥只开放明确列出的操作，限制网络、文件、宿主 API 和凭据访问，涉及高权限的动作由用户授权。
4. 有真实像素渲染需求时再抽取 Native Canvas 公共组件，验证尺寸、DPI、可见性、
   坐标、刷新调度和释放，再评估上游贡献。有跨平台 WebView 需求时一并评估 egfx-browser。
5. 用 macOS Apple Silicon Retina 的功能与性能结果决定迁移。覆盖长会话、分屏、缩放、
   中文输入、滚动、重开及异常恢复，并记录延迟、主线程停顿、CPU 和内存。

Native Canvas 的跨应用组件、ETAF 与 Portal.el 的生命周期及通信桥仍待评估。
研究图、无限画布、数学和量子线路优先从已有工具或 SVG 出发。Jupyter、PDF、多媒体
沿用各自的编辑与展示入口，按具体交互需求选用 EGFX 或 Native Canvas。

## Emacs ↔ Noema 边界

```text
Emacs (lisp/noema/bridge/config.el)
  │ 启动并监督
  ▼
Node host  site-lisp/noema/web-host.mjs    HTTP/SSE、静态资源、server/Features/*
  │ 监督                  ▲ xwidget/Appine 加载 dist/pages
  ▼                       │
Go kernel  site-lisp/noema/kernel          Markdown 打开/保存(CAS)、索引、搜索、引用、
                                           研究 DAG、MCP
Raycast ──(var/noema/host.json → loopback /api)──▶ Node host
```

| 通路 | Emacs 侧 | Noema 侧 |
| --- | --- | --- |
| Markdown 页面 | `lang/markdown`（重定向）、`noema/bridge`（xwidget 桥） | `pages/`（页面）、`src/cm6/`（编辑器） |
| 按键 | `noema-xwidget-keys`、`+noema-keys-mode-map` | `pages/host-keyboard.ts`、`xwidget-key-guard.ts` |
| 页面文本给 Emacs 工具 | `noema-md-bridge` | 页面保存的选区 |
| 搜索与引用 | `noema/search` | `kernel/noema/wikisearch`、`references.go` |
| Agenda | `noema-agenda`、`noema/bridge/agenda-*` | `server/lib/agenda-*`、`kernel/noema/agenda` |
| 保留的研究模型 | `noema-research`（纯模型）与现有记录管理 | `kernel/noema/research`、`server/Features/Research` |
| Agent | `tools/agent/*` 通用运行时与 UI；`noema-agent-*` Research 适配 | `kernel/agent`、`kernel/mcp` 与研究持久记录 |
| Jupyter（`.ipynb`） | `noema/jupyter/*`、`tools/jupyter` | `server/Features/Jupyter`、`server/jupyter/`、`jupyter/` |
| 数学宏 | `lang/latex`（RaTeX） | `resources/katex-macros`、`shared/katex-macros.mjs` |

Noema 的 Elisp 由 `tools/agent` 把 `site-lisp/noema/lisp` 加入 `load-path`。约定：
Noema 维护 Markdown、知识库、研究 DAG、冻结 Run、Proposal 和 Finding；通用 agent
接入、会话、管理、组织、编辑器上下文及通知由 Emacs 的 `lisp/tools/agent/` 维护，
供多处调用。Noema 调用这些能力的胶水放在本仓库 `lisp/noema/`。
物理会话、用量、worktree、Compose/context 与管理视图均在通用层；Noema 的
`noema-agent-acp.el` 和 `noema-context.el` 保留薄业务适配。接口和边界见
[Agent 管理](design/agent-management.md)。

## 命令行入口

从 Emacs 外部调用的命令都在 `bin/`，每个只做一件事，细节在所列文档：

| 命令 | 作用 | 规格 |
| --- | --- | --- |
| `bin/emacs-app` | 后台 Emacs 的唯一入口：start/restart/kill/show/hide/status、白名单动作 `act`、`frame`、`terminal`、登录项 | `AGENT.md` “Background application”，[daily-usage.md](guide/daily-usage.md) “Emacs 作为后台应用” |
| `bin/neomacs-trial` | 独立试验入口：选择 Neomacs 并启用专用启动 patch，不改 GNU、Raycast 或登录项 | [neomacs-compat.md](design/neomacs-compat.md) |
| `bin/emacsopen` | 在运行中的 Emacs 打开文件，供 agent、脚本与终端调用：位置 `-o`/`-l`/`-r`/`-a`/`-b`/`-f`（其他窗口、四向分割、新 frame；默认选中窗口，`here`/`-o` 复用已显示该文件的窗口），`+行[:列]` 或 `文件:行[:列]`，`-n` 不抢焦点；每个文件输出一行 JSON（buffer、窗口、frame、是否复用与定位），失败退出非零；不依赖 Ghostty。实现 `aaron-open-place`（`lisp/core/aaron-open.el`）；`~/.local/bin/emacsopen` 链到这里 | `emacsopen --help` |
| `bin/install-remote-ikernel` | 安装 `site-lisp/remote_ikernel` | [jupyter-workflow.md](design/jupyter-workflow.md) |
| `bin/sage-jupyter-kernel` | SageMath kernel 启动包装，日志写 `var/log/`；由 Noema 的 sagemath kernelspec 模板调用 | — |
| `make <target>` | 编译、测试、锁文件、健康检查；`make help` 列出全部 | [maintenance.md](ops/maintenance.md) |

Raycast 打开应用和文件走 macOS，创建 Portal 终端调用 `bin/emacs-app terminal`。新增外部入口放进 `bin/`，并在这张表里占一行。

`bin/neomacs-trial` 通过 `NEOMACS_CONFIG_TRIAL=1` 启用 `os/neomacs/trial`。
普通启动不加载这份 patch，`emacs-app` 与 `emacsopen` 继续使用原来的 GNU 入口。

## 改动落点速查

| 想改的东西 | 落点 |
| --- | --- |
| 新本地模块 | 所属目录 + `init-modules.el` 中按依赖插入 |
| 可调设置 | `config-register` + `etc/config-store.el` |
| 文件/进程/网络/环境 | `remote-*` API；缺能力就扩展框架并实现 native 与远程 backend |
| 语言服务器 | `set-language-server!`，语言模块不维护本地/远程两套 |
| Noema 页面行为 | Noema 仓库 `pages/` 或 `src/cm6/`，不在 placeholder buffer 上实现 |
| Noema 数据、搜索、引用 | Go kernel；Node/Emacs 只转发与显示 |
| `.noema` 语义 | Noema `lisp/noema-research*.el` 与 kernel `noema/research` |

更细的“该改哪里”见 [settings-cookbook.md](guide/settings-cookbook.md)。

## 命名

符号命名照 Doom：核心 `lisp/core/` 用 `aaron-`（私有 `aaron--`，命令 `aaron/`），对应 Doom
的 `doom-`；模块的普通符号是 `+领域词-…`（如 `+noema-roam-root`，私有 `+…--…`），命令是
`+领域/动作`（如 `+git/board`、`+language-server/doctor`）；hook 函数以 `-h` 结尾，advice 以
`-a` 结尾；宏沿用 Doom 的 `!` 名字。`remote-*`、`config-*`、`noema-*`、`aaron-ui-*` 等公开
子系统保留自己的命名空间。旧的 `my/` 命名已全部迁移（对照表见
[records/migrations/naming-migration-2026-10.md](records/migrations/naming-migration-2026-10.md)），不留兼容别名。
`aaron-` 与下面的旧名 Aaronnote 无关。

Noema 早先叫 Aaronnote。两个仓库里的文件、模块、通道（`noema:api:*`）、环境变量
（`NOEMA_*`）、CSS 类与状态目录都已改为 `noema`；Noema 的页面源码目录是 `pages/`，
构建到 `dist/pages`。旧名只保留在读取既有数据的地方：`@aaronnote` 代码标记、配置里
保存的 `aaronnote` 主题 id、`core/aaron-base.el` 清理旧 `my/aaronnote-*` 命令历史，以及
`init.el` 启动时把 `var/aaronnote/` 一次性并入 `var/noema/`。不要新增 `aaronnote` 名字。

Jupyter 在 Emacs 侧分两部分：`lisp/tools/jupyter/`（kernelspec 管理、Jupyter Board）与
`lisp/noema/jupyter/`（Noema 的 notebook/cell 桥）；Noema 的 `jupyter/`
放 kernelspec 模板与安装脚本。
