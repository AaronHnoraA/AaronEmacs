# Maintenance

这份文档讲长期维护，不讲日常使用。

## Emacs+ 预编译版

本机 `/Applications/Emacs.app` 由本仓库管理，不由 Homebrew formula/cask 或 Nix 管理。
Apple Silicon macOS 26+ 使用 Emacs+ 官方主分支 cask 发布的预编译包，以使用 Emacs 32 的
canvas。渠道、版本、构建号与 SHA256 固定在 `config/emacs-binary.mk`。

```sh
make emacs-binary-install  # 安装锁定版本，替换 /Applications/Emacs.app
make emacs-binary-update   # 从锁定渠道读取最新构建，安装并更新锁文件
make emacs-binary-verify   # 检查 Emacs、emacsclient、NS、模块与 xwidgets
```

安装脚本先校验下载文件的 SHA256，再安装并验证；失败会恢复原 App。
升级前退出正在运行的 Emacs。`brew upgrade` 和 Nix 更新不会安装或升级 Emacs。

## Portal 的 Ghostty 外观

终端字体、20pt 字号、Catppuccin Mocha 背景 `#1E1E2E` 与 87% 不透明度
由 `lisp/core/aaron-ui/ghostty.conf` 管理，并链接到 `~/.config/ghostty/config`。
原生桥接改动放在 `config/portal-local.patch`，并登记在
`config/package-patches.el`。`package-vc` 安装时自动应用补丁；统一包升级先撤销补丁，
升级后再应用。新版源码若与补丁冲突，升级会明确报错，需调整补丁后重试。
补丁让终端读取这份 Ghostty 配置，字号以它为准，不跟随 Emacs 默认字体（上游
`portal-terminal-text-size-follows-emacs` 因此不适用）。终端命令写进该终端自己的
Ghostty 配置（`command = shell:…`），不放进 surface 选项：libghostty 对 surface
命令强制 `wait-after-command`，退出后会停在 “Press any key”，Emacs 收不到退出。
终端里 Cmd-V 与右键菜单的 Paste 走同一条 Ghostty `paste_from_clipboard`（复制的文件粘成路径，带 bracketed paste），取不到内容时才退回纯文本。
单独重建 Portal 时运行：

```sh
make portal-build
```

Portal 由 `package-vc` 锁定版本管理。`elpa/portal` 是加载入口，包的 VC 工作树
由其中的 `:vc-dir` 指向 `site-lisp/portal`。`make portal-build` 同样经由通用
补丁助手检查并应用补丁；不要直接在 VC 工作树保留未导出到补丁的改动。

其他 VC 包需要本地补丁时，把 `git diff` 导出到 `config/`，再在
`config/package-patches.el` 登记 `(包名 . "config/补丁.patch")`。
`make install` 会给新安装的包应用补丁；`M-x aaron/package-upgrade-all` 会在升级前
撤销、升级后重放。补丁冲突会停止升级并保留具体 Git 错误，修好补丁再继续。

构建后重启 Emacs 才能载入新的原生模块。Portal 终端与 Noema Portal 页面共用
`portal-input`；`xwidget-webkit` 只在显式选择该浏览后端时加载。

改动终端的 Remote 适配后运行 `make terminal-remote-test`（已纳入 `make remote-test`）。
`make remote-url-test` 检查明确来源的 URL 映射、项目资源复用、恢复后的句柄读取及
失败回滚，也由 `make remote-test` 执行。
`make remote-byte-check` 在独立库环境编译 Remote 公共库，再以完整初始化环境编译
`remote/framework/config.el`、`tramp.el` 两个配置入口和 Eshell / ACP / Agent queue、
config 四个 placement 消费模块；两轮都把告警当成错误，
产物只写临时目录并清理。
`TERMINAL_REMOTE_TARGET=local make terminal-remote-live` 检查 comint / Eshell；
`TERMINAL_REMOTE_TARGET=local make terminal-remote-gui-live` 通过 Portal GUI runner
检查真实 Ghostty / Web，依赖已有 native build。其中来源 URL 用例在目标启动
临时 HTTP 服务，再由终端 owner 打开客户端
Web 视图，核对内容和转发清理。换成已配置 target 可检查同一份
SSH 用例，`TERMINAL_REMOTE_BACKEND=tramp` 或 `tramp-rpc` 限定 Eshell 的异步进程首选；
它也限定 URL 用例的 port-forward 首选，filesystem 仍沿用默认首选。PTY 独立选路。
URL 恢复用例让临时 HTTP 服务脱离测试客户端独立运行，仅终止测试转发，核对自动
恢复后的文件写入与新响应；GUI runner 额外验证重开页面。服务结束前会核对 UID、
脚本与临时目录，避免 PID 复用时误杀其他进程。普通 batch 跳过的 GUI 项不算通过。
`make terminal-ui-regression-live` 在独立 GUI Emacs 验证 Raycast 的独立单窗格终端、
Cmd-T 四种放置及真实 shell `exit` 的原有关闭流程。
`TERMINAL_REMOTE_GUI=1 python3 test/terminal-remote-loopback.py` 使用临时本机 SSH
服务、独立 key/config 和与已安装 package 同版本的缓存 Darwin RPC server，测试后
释放；它不覆盖首次 server 部署或物理远端网络。
加 `TERMINAL_REMOTE_AGENT=1` 会在两条 SSH backend 上追加真实 stdio ACP fixture：
两个项目同时保持活动回合，终止其中一个项目的转发，核对局部恢复、原有 client /
进程 / 会话 ID 和 transport epoch 保留，并确认另一个项目仍收到协议响应。
fixture 不调用模型或读取登录凭据；`AGENT_REMOTE_BACKEND` 在这组用例同时限定
异步进程与 port-forward，filesystem 保持默认选路。

## 1. 依赖管理

先记住边界：

- Emacs 包依赖已经进入锁文件、恢复和审计链路
- 系统级依赖还在 `make` 之外，需要机器层自己满足
- 恢复和锁文件审计不应依赖整套配置加载

### 更新锁文件

执行：

```sh
make lock
```

校验当前环境和锁文件是否一致：

```sh
make audit-lock
```

LSP 协议对象以 plist 编译。升级 `lsp-mode` 或相关客户端后，退出 Emacs，运行
`make lsp-protocol-rebuild`，再启动 Emacs。这个目标使用 `LSP_USE_PLISTS=1`
重编 lsp-mode、lsp-ui、lsp-docker、lsp-java、lsp-treemacs、sideline-lsp、
dap-mode、lean4-mode 和 elsa，并清理它们的旧 native cache；编译失败时恢复
原字节码。日常启动时 `early-init.el` 会在包加载前设置同一环境变量。

Aaron UI / Noema 设计 token 另有一条不依赖 Noema 构建的审计链：

```sh
make ui-tokens
make ui-test
make audit-ui-tokens
```

修改 `lisp/core/aaron-ui/aaron-ui.el` 中的 token 后运行 `make ui-tokens`，
把确定性 CSS 导出物一并提交。Noema 运行时只读取该 CSS，不依赖 Emacs。

### 什么时候该更新锁文件

- 你新增了 package
- 你删除了 package
- 你把 VC 包 recipe 改了
- 你在另一台机器上完成了一次安装整理，想同步回来

### 第三方兼容补丁

针对 Emacs/ELPA 版本错配的临时修复统一放在
[`lisp/core/aaron-patches.el`](../../lisp/core/aaron-patches.el)，并由
`init-modules.el` 的早期加载阶段统一启用。不要把这类 workaround 散落到业务模块
或 `init.el`。包更新后重新运行启动检查；如果上游已经修复，应删除对应补丁和注释，
而不是继续保留无效兼容代码。

### 当前已经解决到什么程度

就 Emacs 自身 package 依赖而言，现在已经可以：

- `make install`
  确定性恢复锁文件里的包；每个包都会尝试，有包失败时以非 0 退出
- `make audit-lock`
  检查当前环境和锁文件是否漂移
- `make up`
  做一键恢复 + 验收

其中前两步故意只依赖：

- `bootstrap.el`
- `package-lock.el`

不会先加载 `init.el`。

但像这些仍然属于系统外部依赖：

- `rg`
- `git`
- `latexmk`
- `dvisvgm`
- `hunspell`
- `gls`
- 本地编译工具链

这层目前还没有做成自动安装，只能检查、记录、补装。

### 本地 vendored Elisp

`site-lisp/` 里放的是不走 package-lock 的本地 Elisp。

单文件第三方包集中在 `site-lisp/vendored/`（`init.el` 加入 `load-path`，`core/aaron-base.el` require）。更新时整文件替换并保留上游头注释，不在其中写本地改动。

本配置自己的基础设施不在 `site-lisp/`，而在核心 `lisp/core/`：`config` 注册表、
`aaron-ui/`（含 `vendor/` 里的 Kanagawa 主题和 `ghostty.conf`），以及完全内化的
按键 DSL [lisp/core/general.el](../../lisp/core/general.el)。`general.el` 源自
noctuid/general.el（GPLv3，文件头保留许可声明），现在按本配置的代码维护：可以直接修改，
`general-route-*` 就是在这里加的；上游测试移到 `test/general/`。它是启动依赖，
`lisp/core` 在 `load-path` 上即可 `require`。

#### site-lisp/ratex.el —— 带本地改动的 fork

数学公式预览引擎（见 [latex-preview.md](../design/latex-preview.md)）。上游是
`gongshangzheng/ratex.el`，本仓库在其上有实质改动，升级时必须逐条 rebase，
不能直接覆盖：

- `lisp/ratex-core.el`：JSON `false` 按假值解析（上游把它解析成关键字，而关键字在
  Elisp 里是真值，导致**每一条后端错误都被当成成功**）；`ratex--response-ok-p`；
  debug 日志截断与缓冲区上限；`kill-emacs-hook` 停止后端；`ratex-preamble-function`
  与 `ratex-compat-rewrite-function` 两个通用钩子；`ratex-fragment-max-chars`。
- `lisp/ratex-math-detect.el`：新增 `$$…$$` 与 `\begin{…}` 环境识别；
  at-point 扫描器从二次复杂度改为窗口内一次线性扫描。
- `lisp/ratex-render.el`：失败渲染在 posframe 里显示错误而不是静默消失；负缓存；
  真正 arm 那个此前是死代码的 staleness 定时器；posframe 连续失败计数；
  状态复位改为原地 `clrhash`，不再丢弃在途请求。
- `lisp/ratex.el`：全局钩子从 `buffer-list-update-hook` 换成 window-change 钩子；
  最后一个 ratex buffer 关闭时停掉后端。
- `backend/src/main.rs`：渲染缓存加容量上限与 LRU 淘汰（上游无上限，每条都是内嵌
  字形的完整 SVG）。这是唯一需要 `cargo` 的部分：`M-x ratex-build-backend`。
- `test/ratex-tests.el`：新增上述行为的测试；其中断言"`$$` 不被识别"的那条旧用例
  已按新契约改写。

`ratex-auto-download-backend` 在 `lang/latex/config.el` 里被设为 `nil`：默认值 `t` 会在
启动失败时删掉本地编译的二进制，换成上游 release，版本可能与 vendored
`ratex-core` 不匹配。

#### 共享资产软链接

`etc/` 与 `templates/` 下指向 `site-lisp/noema/resources/` 的五条链接
（`katex-macros`、`prose-accepted-words.txt`、`templates/latex|tex|noema`）
**必须是相对路径**。它们曾经被以绝对路径提交，指向一个后来搬走的 Noema 检出；
断链之后 Emacs 仍会把死路径通过环境变量交给 Noema，两边都静默加载不到宏和模板。
`make doctor` 现在会检查这五条链接。

### 新机器迁移时怎么做

执行：

```sh
make up
```

如果需要把旧机器的本地状态一起带回来：

```sh
make up SNAPSHOT=/path/to/emacs-state-YYYYMMDD-HHMMSS.tar.gz
```

这个入口的目标是：

- 可选先恢复状态快照
- 按 `package-lock.el` 恢复依赖
- 跑完整 bootstrap health
- 尽早暴露 `pdf-tools` / `portal` / VC checkout / 锁文件漂移这类迁移问题

更轻量的路径才是：

```sh
make setup
```

这条命令的目标是：

- 按 `package-lock.el` 恢复依赖
- 避免把“本地碰巧已有几个包”误判成已有开发环境
- 立刻跑一次启动 smoke check，尽早暴露 `pdf-tools` / `portal` / VC checkout 这类迁移问题

如果你想把这一步提升成更接近“迁移验收”的流程，执行：

```sh
make bootstrap-health
```

它会把：

- install
- startup / byte / native health
- critical doctor
- lock drift audit

串起来一次跑完。

如果你要做真正的跨机器恢复，推荐顺序是：

1. 旧机器执行 `make state-backup`
2. 新机器 clone 后执行 `make up SNAPSHOT=/path/to/archive.tar.gz`
3. 确认 `make audit-lock` 仍然是干净的

## 2. Elisp 编译

文件：

- [lisp/config/compile/config.el](../../lisp/config/compile/config.el)

常用入口：

- `make pi-live-smoke`
  使用已安装的 Pi ACP 和隔离的原生历史 fixture，检查主／项目 Pi、原生恢复、
  物理重启、父子关系与后台窗口保持。没有模型请求，也不修改用户会话。
- `make state-baseline` / `make state-check`
  证明一次改动没有改变行为（`AGENT.md` “Verification” 的硬性要求）：改动前取启动状态基线，改动后再取一次并逐行比较。比较的内容包括全部 feature、每个 hook 的函数及顺序、advice、所有 keymap 绑定、所有 custom 变量、待运行的 timer。每次取快照前会先做一次预热启动，让生成的 autoloads 已经是最新的。主机名这类和机器相关的值不参与比较。有意的改名用 `STATE_RENAMES=文件`（`(OLD . NEW)` alist）先换算基线。文件放在 `var/state-check/`，工具是 `scripts/state-snapshot.el`。
- `make test-baseline` / `make test-check`
  在完整配置下逐个运行 `test/` 中的测试文件，与基线逐文件比较结果，live/smoke/e2e/benchmark 除外。`TEST_JOBS=4` 并行运行；脚本是 `scripts/test-all`。
- `M-x module-board` / `M-x module-doctor`
  模块面板：每个模块的状态、加载耗时、装了哪些 hook/advice/timer/键、键冲突、策略命中；
  `module-doctor` 先诊断全部模块。`make doctor` 在批处理里输出同一份诊断，`make core-test`
  跑核心库与模块系统的测试。见 [module-system.md](../design/module-system.md)。
- `M-x config-health`
  查看当前会话、依赖和服务状态；打开及 `g` 刷新不启动批处理 Emacs。
  面板内 `s` / `c` / `N` 才运行 startup / byte / native 检查，结果保存在当前会话并显示在面板里。
  `M-x config-health-menu` 打开检查菜单。
- `M-x config-compile` / `M-x config-compile-menu`
  容易从 `M-x` 搜到的编译板 / 菜单入口；下面是它们背后的 `+compile/…` 命令。
- `M-x +compile/board`
  统一 board。看状态、做编译、做清理、跑 smoke check。
- `M-x config-compile-menu`
  transient 菜单版入口。
- `M-x +compile/byte-compile-config`
  编译整套本地配置。
- `M-x +compile/native-compile-config`
  对整套本地配置排队 native compile。
- `M-x +compile/byte-compile-current-file`
- `M-x +compile/native-compile-current-file`
- `M-x +native-comp/open-log`

编译板及整套配置的编译、清理总在这台 Emacs 所在机器的配置目录和进程环境中执行；
即使从 Remote buffer 打开菜单，也不会把本机配置文件当作目标机文件。编译“当前文件”
会先确认它是这套本机配置中的 Emacs Lisp 文件，再保存并在本机编译。

命令行入口：

- `make help`
- `make compile`
- `make compile-byte-force`
- `make compile-native`
- `make compile-native-force`
- `make clean-build`
- `make clean-eln`
- `make clean-eln-stale`
- `make health`

leader 入口：

- `SPC c b`
  打开 compile board
- `SPC c B`
  打开 compile dispatch
- `SPC c e`
  byte-compile `lisp/`
- `SPC c E`
  native-compile `lisp/`

默认策略：

- package 安装时允许 native compile
- native compile cache 统一放到 [var/eln-cache](../../var/eln-cache)
- 测试里用 `cl-letf` 替换 C 原语会让 libgccjit 现编一个 trampoline，它要链接 gcc
  版本目录下的 `libemutls_w`。Emacs.app 在构建时把该目录写进自己的
  `LSEnvironment`，gcc 升级后旧路径随之失效，表现为启动或测试报
  `native-compiler-error … library 'emutls_w' not found`。`early-init.el` 从
  Homebrew 的 `gcc/current` 稳定路径寻找当前库，并在安装 advice 前修正本进程的
  `LIBRARY_PATH`；无需改动 Emacs.app。`Makefile` 对不加载 `early-init.el` 的
  批处理也自行探测该目录并导出 `LIBRARY_PATH`；不经 `make` 直接跑这类测试时
  仍需自己设置，纯 `-Q` 的 remote 单元测试则直接关闭 trampoline
- JIT native compile 开启
- async warning 策略走 `silent`
- `custom.el` 不纳入统一编译目标
- 不自动做 byte compile
- 编译目标目录为 `lisp/`（含核心里的 config 注册表和 `general.el`，纳入 `+compile/byte-compile-config` / `+compile/native-compile-config`）
- 启动时会删除本配置自有的 `lisp/` 和 `site-lisp/` 下 `.elc`，避免坏字节码或较新的错误 `.elc` 压过源码；`elpa/` 包字节码不受影响
- 因为 `.elc` 每次启动都会被删，config 的启动加速来自 **native compile** 的 `.eln`（持久缓存在 `var/eln-cache/`，加载源码时自动采用）；byte compile 仅用于诊断 warning
- 可选自动 native compile on save，由 board / dispatch 统一开关

编译策略：

- 日常入口用 `make compile`、`make compile-byte`、`M-x +compile/byte-compile-config` 或 compile board 的 `[byte config]`
- 这些入口主要用于诊断 byte-compile warning/error；生成的本地 `.elc` 是可丢弃产物，下一次正常启动会自动删除
- 在同一个 Emacs 会话内重复运行时，这些入口仍是增量编译，只会处理缺失或源码比 `.elc` 更新的文件
- 只有明确需要重建字节码时才用 `make compile-byte-force`、compile board 的 `[force byte]` 或 dispatch 里的 `force byte config`
- 修启动链、清理过旧字节码、怀疑 `.elc` 内容坏了时，才算需要 force

## 3. 性能 / 功耗观察

文件：

- [lisp/config/performance/config.el](../../lisp/config/performance/config.el)
- [lisp/core/aaron-ui/aaron-ui-performance.el](../../lisp/core/aaron-ui/aaron-ui-performance.el)

常用入口：

- `M-x +performance/watch`
  打开运行时观察 board。
- `SPC h p`
  同上。

这个 buffer 在 GUI 中使用 Aaron UI 共用浮窗，不改变主窗口分屏。页面用 ETAF
排列数据，仍使用 Aaron UI 原有色板和图标；`1`～`6` 或顶部按钮切换
Overview、Processes、Buffers、Hooks & timers、后台任务、Noema。皮卡丘直接打开
同一个监控面板的后台任务页。默认只在打开和按 `g` 时采样；
如果按 `a` 临时开启自动刷新，隐藏或关闭面板时会停止刷新 timer。
原来的纯文本完整报告可用 `y` 复制。ETAF 在第一次打开整页时才加载，
启动和简单的 Transient dispatch 不加载它。里面可以看：

- `ps` 里的 Emacs CPU、内存、RSS、子进程（原始 `ps` 行，只到直接子进程）。
- **Toolchain Memory**：Emacs 整个后代进程树（递归，不止直接子进程）的 RSS
  汇总——包含 Noema web-host 自己再 spawn 出来的 Copilot LSP、Jupyter
  kernel 这类"孙进程"，用缩进树 + 合计展示，不用再手动拼 `ps`/`pgrep` 审计
  工具链内存。结构化数据对应 `(+performance-snapshot)` 里的
  `:children-rss-kb`/`:children-count`（只加进结构化 sample，没有写入 TSV
  记录，避免改动已有时序数据的列结构）。
- Emacs runtime：buffer/process/timer/GC/read-process-output-max/memory-use-counts。
- Emacs process 列表。
- hook 表的全局和当前 buffer-local 激活数量。
- Noema host 的 CPU/RSS、页面/客户端、活动任务、忙碌 agent、事件和通知队列；
  Noema 页可进入 Wiki、Agenda、任务页，或经确认停止 host。采样不会启动 host。
- RaTeX 公式预览的 buffer、缓存和排队数量。
- 最大 buffer 列表和 timer/idle timer 分组。

给 agent 或批处理用的只读 API：

- `(+performance-report-string &optional inspected-buffer)`
  返回完整纯文本报告，不打开 board，也不启动刷新 timer。
- `(+performance-snapshot &optional inspected-buffer)`
  返回结构化 plist，包含当前采样、hook、Noema、最大 buffer、timer 和 idle timer 摘要。
- `(+performance-hook-snapshot &optional buffer hooks)`
  返回指定 buffer 的 hook 计数和本地条目。
- `(+performance-noema-snapshot)`
  只读缓存及现有 host 进程的状态，不启动或请求 Noema。

默认低功耗取向：

- macOS 默认使用普通滚轮/触控板滚动，不常驻 `pixel-scroll-precision-mode`；
  需要更顺滑手感时可以运行 `M-x +macos/toggle-pixel-scroll-precision` 临时打开。
- 原生 GUI scrollbar 保持关闭；`scrollview` 只在编辑/阅读 buffer 绘制右 fringe
  全文概览。大 buffer 自动停用标记收集，但保留低成本滚动块。
- macOS 的显式 idle GC 只在焦点离开后作为补充清理，默认不再每次退出 minibuffer 后排一个 GC；
  普通活跃/空闲 GC 交给 `gcmh`。
- 行号不再全局绘制，只在代码/配置类 buffer 自动打开；普通文本、帮助、终端、侧边栏可手动用
  `SPC w l` / `M-x aaron/toggle-line-numbers` 打开。
- ligature 不再全局启用，只在代码/文本/配置/Markdown 等编辑 buffer 本地启用。
- TODO 高亮不再全局启用，只在编辑 buffer 本地启用。
- `whitespace-mode` 默认只检查本地的代码/配置文件，跳过文本、大文件、远程文件和 `so-long` buffer。
- auto-revert 优先使用文件通知，普通 buffer 不做高频轮询；PDF buffer 单独保留较快刷新。
  新打开且支持通知的普通文件立即注册 watch，不必等下一次 5 秒扫描；agent 在后台改写已打开的
  文件时，未修改的 buffer 自动从磁盘更新，含未保存编辑的 buffer 保留本地内容。
  远程 buffer 在路由声明 `push` 通知（`remote-file-watch-cost`，如 tramp-rpc）时
  由服务端推送；`batched` 路由可在焦点事件检查，`round-trip` 路由只在 ACP 完成或
  显式冲突处理或旧 buffer 再次显示时检查。shell TRAMP 远程文件不做周期性轮询，
  主动断开的目标不重连。
- agent-shell/ACP 发出 `turn-complete` 时，Noema 订阅现成事件（包括未登记的 Claude
  agent-shell buffer），对已打开的 Markdown 页面各检查一次文件时间戳；未变化就不读取
  正文。其他 buffer 只检查可见及最近 12 个，按 buffer-local 刷新函数分发；普通文件走
  安全 auto-revert，旧 JuText 专用同步器已经移除；
  Markdown 页面通过同一次事件的全局刷新 hook 接收通知。普通文件先比较已访问文件的
  时间戳，只有变化时才额外检查文件是否存在；Markdown 在 ACP 完成时先比较时间戳，
  未变化就不计算整文件 SHA，文件通知则强制核对修订以覆盖同时间戳的写入。
  不增加周期性轮询。
  笔记库也复用 web-host 的单个递归 watcher，250 ms 合并后按路径通知页面，没有新增常驻 watch。
  Noema 和远程文件桥接只过滤与自身保存后文件指纹一致的事件；有未保存草稿的页面只提示冲突。
- `amx` 不保留重复 idle 更新 timer；命令索引在交互入口按需刷新。
- `direnv` 不挂 `post-command-hook`；打开文件、切换 buffer/window、加载 dir-locals
  时异步刷新，避免远程 Nix 环境阻塞文件访问；只有 compile/task/LSP 等即将启动
  target 进程的显式边界才等待环境就绪。同一 envrc root 的自动触发合并为一次
  enter 报告；选中 buffer 离开 envrc 树时恢复该 buffer 的基础环境并报告 leave。
  环境仍然是 buffer-local capsule，不会因为切换窗口而破坏其他项目 buffer。
- tab line 的 buffer-list 高频缓存失效走短 idle 合并。
- Treemacs 文件/符号跟随只在 Treemacs 窗口可见时安装按键级 hook；隐藏后自动卸载并取消等待中的
  idle timer。
- symbol-overlay 的编辑刷新 hook 只在当前 buffer 开启模式或存在高亮时安装，不再全局空跑。
- LSP/Flymake/Copilot/company/Treemacs 的自动后台工作都做了短延迟合并，避免每次按键后立刻唤醒一串任务。
  Copilot、Company、Flymake 默认等待更明确的输入停顿后再启动。
- diagnostics mode line 使用缓存，只在 buffer 变化或 Flymake 发布新诊断后重新统计。

记录保存在 [var/performance/](../../var/performance)：

- `s` 会把当前采样追加到当天的 `performance-YYYYMMDD-v2.tsv`；新格式包含 Noema 指标。
- `R` 会切换录制模式，录制开启后每次刷新都会追加一条。
- `o` 打开记录目录。

按键：

- `g` 立即刷新。
- `G` 手动执行一次 `garbage-collect`，并报告 RSS 前后变化。
- `y` 复制当前完整页面，方便粘给 agent 或 issue。
- `a` 切换自动刷新。
- `s` 保存当前采样。
- `R` 切换录制模式。
- `o` 打开记录目录。
- `p` 启动 CPU profiler。
- `P` 打开 profiler report。

## 4. 状态目录

集中在 [var/](../../var)：

- backup
- auto-save
- lockfiles
- tramp
- eln-cache
- company
- copilot
- projectile
- transient
- dirvish
- treemacs

backup、auto-save 和 lockfiles 的文件名把被访问文件的完整路径拼成一个名字（`/`
换成 `!`），一眼能认出是哪个文件。名字超过 180 个字符时（APFS 单个文件名上限是
255 个字符，深层目录、远程路径会超过），改为“SHA-1 + 原名末尾 40 个字符”，否则
Emacs 会不报错地跳过这次自动保存和文件锁（`aaron-state-file-name-fit`）。
删掉一大段内容后自动保存照常进行（`auto-save-include-big-deletions`）；Emacs
默认会在这时关掉这个 buffer 的自动保存，直到下次手动保存。

`savehist` 除了 minibuffer 历史，还保存 kill ring 的前 50 条。写入时只在
savehist 的临时 buffer 里去掉文本属性：带图片、overlay 之类属性的条目会让
savehist 整个丢掉这个变量，而当前会话里的 kill ring 保留原来的属性。mark ring
里是 marker，无法保存，所以不在保存列表里。

关闭已被 `recentf` 记录的真实文件 buffer 时，它先更新最近文件列表，再由后台进程
静默写入 `var/recentf-save.el`。虚拟 buffer 和仅关闭窗口不会触发；连续关闭多个文件
会按顺序完成写入，只保留最新的待写快照。正常退出也会保存。默认没有定时写盘。
`config-board` 中的 `recentf-autosave-interval` 可以按需开启定时保存，
`recentf-show-messages` 可以开启写盘提示。

undo-tree 历史保存在 `var/undo-tree-history/`，但加密文件（`.gpg`、`.age` 及其备份）
和 Git 的提交/合并/rebase 消息文件不保存：前者的历史里是解密后的明文，后者每次都被
重写（`aaron-undo-tree-history-excluded-regexp`）。

这意味着：

- 项目目录更干净
- 状态问题可以定向删除
- 出故障时比“散落在仓库里”更容易排查

### 状态备份与恢复

这套配置现在提供本地状态快照：

```sh
make state-backup
make state-restore SNAPSHOT=/path/to/emacs-state-YYYYMMDD-HHMMSS.tar.gz
```

它会优先覆盖迁移价值高但不该进 git 的内容，例如：

- `etc/`
- project / projectile / transient 状态
- session / recentf / savehist / save-place

不会把 `eln-cache`、包目录、其他重建型缓存也打进去。

快照默认写到：

- [var/backup-snapshots](../var/backup-snapshots)

### Noema Go kernel 与 Wiki 索引

Wiki 索引 `wiki.db` 由 Go kernel 构建（`docs/noema/design/wiki-workspace.md` “Index
ownership”），kernel 与 Noema host 同生同灭。更新 Noema 源码后在 `site-lisp/noema` 里运行
`make kernel-build` 再重启 Noema；kernel 二进制早于刷新接口时，刷新会报错并给出这条提示，
不会退回旧的构建方式。编译到临时文件再替换安装位置的文件，不影响正在运行的 kernel。

### Agent 运行时与项目缓存

托管 Pi 的运行时由 `make pi-setup` 按 `config/pi/runtime/` 的 lock 安装到
`var/agent/pi/runtime/`，`make setup` 和 `make setup-full` 都会执行；私有配置在忽略的
`etc/noema/pi/`，原生会话在 `var/noema/pi/`。Hy Memory 用 `make memory-setup` 单独安装。

每个 Noema 项目的运行状态在 `.agent/`，由 Go kernel 持有，Git 不跟踪。用
`agent:project:status` 查看占用，`M-x noema-agent-worker-maintain-cache` 或
`agent:project:maintain` 立即维护；Run 结束后也会自动维护，至多一小时一次。维护只移除
可再生的数据，仍报告 `pressure` 时剩下的都是登记过的持久数据，不要手动删除
`.agent/` 下的文件。

## 4. 常见清理

### 清编译产物

优先直接在 `+compile/board` 里做：

- clean `.elc`
- clean config `.eln`
- reset eln cache
- purge old ELN（`P`）：只删其他 Emacs 构建留下的版本目录
- clean all managed artifacts

每个 Emacs 构建只读 `var/eln-cache/` 下自己的 `comp-native-version-dir`，升级
Emacs 后旧版本目录不再被加载，却一直占着空间。board 的 “Other builds” 一行列出
它们；`P` 或 `make clean-eln-stale` 只删这些目录，当前构建的 native code 保留，
不需要重新编译。reset eln cache 则清空整个缓存，之后所有包重新编译。

### 清 transient 历史

删：

- [var/transient](../../var/transient)

### 清 projectile 历史

删：

- [var/projectile](../../var/projectile)

### 清 dirvish / treemacs 状态

删：

- [var/dirvish](../../var/dirvish)
- [var/treemacs](../../var/treemacs)

### 清 backup / auto-save

删：

- [var/backup](../../var/backup)
- [var/auto-save](../../var/auto-save)

### 清 TRAMP 状态

删：

- [var/tramp](../../var/tramp)

### 临时机器

[var/remote](../var/remote) 保存手动添加的临时机器：`machines.json`（含明文密码，
权限 `0600`）、由它生成的 `machines.authinfo` 和 `askpass.sh`。不要手改 `machines.authinfo`，它在每次保存时重写；增删改走
`M-x remote-machines`。整个目录删掉等于忘记全部临时机器。备份 `var/` 时注意
这里有凭据。见 [remote-files.md](../design/remote-files.md)。

## 5. 升级 package 的基本原则

- 普通包：优先 `use-package :ensure t`
- VC 包：优先 `aaron-package-ensure-vc`
- 不要到处手写零散的 `package-vc-install`
- 包职责尽量放回对应模块，不要堆到 `init.el`

## 6. 当前需要记住的结构边界

- [lisp/core/aaron-base.el](../../lisp/core/aaron-base.el)
  基础行为、字体、系统交互、状态目录
- [lisp/ui/theme/config.el](../../lisp/ui/theme/config.el)
  主题、dashboard、help、window behavior
- [lisp/completion/minibuffer/config.el](../../lisp/completion/minibuffer/config.el)
  vertico/orderless/consult/embark
- [lisp/completion/search/config.el](../../lisp/completion/search/config.el)
  ivy/counsel/swiper
- [lisp/completion/telescope/](../../lisp/completion/telescope)
  `telescope` 统一入口，以及 diagnostics picker 这类 Telescope 风格的选择器
- [lisp/tools/lsp/config.el](../../lisp/tools/lsp/config.el)
  company/eglot/lsp-mode/flymake/dape
- [lisp/tools/lsp-hub/config.el](../../lisp/tools/lsp-hub/config.el)
  language server hub / doctor / dispatch / runtime knobs
- [lisp/term/shell/config.el](../../lisp/term/shell/config.el)
  shell/eshell/portal/ssh

## 7. 常见故障排查

### Emacs 能启动，但某功能没反应

先看：

1. 这个命令是不是懒加载的
2. 依赖包是否已安装
3. 外部工具是否在 PATH

### warning 老是冒出来打断操作

现在普通 `warning` 默认只记录到 `*Warnings*`，不会自动弹窗。

需要手动查看时：

1. `SPC h w`
2. 或者 `M-x aaron/show-warnings-buffer`
3. native compile 相关问题先看 `M-x +native-comp/open-log`

### LSP 挂了

看：

1. `M-x +language-server/doctor`
2. 当前 buffer 的 route policy / active backend 对不对
3. 语言服务器 executable 或 feature 是否存在
4. `M-x +language-server/manager` 里能不能直接开 log / session
5. 当前 major mode 是否真的命中了你以为的那条路由

### 远端变慢，或 tramp-rpc route 一直回退 TRAMP

`M-x remote-doctor` 会报告 tramp-rpc 是否停在干净的精确 release tag。
`package-lock.el` 把它锁在 `:last-release`；一旦 checkout 漂到 tag 之后的提交
（例如手动 `package-vc-upgrade`），upstream 会改用 source-keyed binary id，
拒绝下载已发布的 server，并尝试在本机交叉编译。macOS 造不出 Linux 二进制，
于是每次远端操作都先失败一遍 tramp-rpc 再走 TRAMP。

恢复锁定的 release（`REV` 取 `package-lock.el` 里 tramp-rpc 的 `:rev`）：

```sh
cd elpa/tramp-rpc
git fetch --tags origin
git checkout "$REV"
command rm -f lisp/*.elc
cd ../..
# lisp/ 的 autoloads 必须带 load-path 前言，否则 init 找不到 tramp-rpc。
emacs --batch -Q --eval "(progn (require 'loaddefs-gen) (let ((out (expand-file-name \"elpa/tramp-rpc/lisp/tramp-rpc-autoloads.el\"))) (when (file-exists-p out) (delete-file out)) (loaddefs-generate (expand-file-name \"elpa/tramp-rpc/lisp\") out nil \"(add-to-list 'load-path (or (and load-file-name (directory-file-name (file-name-directory load-file-name))) (car load-path)))\n\" nil t)))"
emacs --batch -Q -L elpa/tramp-rpc/lisp -L "$(ls -d elpa/msgpack-*/ | head -1)" \
  --eval "(progn (require 'tramp) (byte-recompile-directory (expand-file-name \"elpa/tramp-rpc/lisp\") 0 t))"
```

之后首次连接会自动下载并部署匹配的 server 二进制。

升级到新的 tramp-rpc release 时，checkout、autoloads 与编译同上，另外：

1. 逐行复核 `remote-backend-tramp-rpc--shims` 与 metadata 契约所依赖的 upstream
   代码：upstream 已修好的移进 `remote-backend-tramp-rpc--retired-shims`，仍需要的
   按新代码改写；arity 不变但返回形状或数据表示变了的，同样要改。
2. 更新 `remote-backend-tramp-rpc--verified-client-version`、`-revision` 与
   `package-lock.el` 的 `:rev`，再改契约表。
3. `make remote-contract-test`，然后完整 init 下看
   `(remote-backend-tramp-rpc-compat-report)`：每行应为 `active`，退役 advice 不残留。
4. 在测试机上跑 `REMOTE_E2E=1 REMOTE_E2E_TARGET=… make remote-e2e`（共享 ControlMaster
   时跳过断开 target 的用例）和 `remote-ssh-visit-benchmark` /
   `remote-ssh-write-benchmark`，往返次数不应比旧版本多。
5. 已在运行的 Emacs 仍是旧代码，重启后生效。

### `+portal/ssh` 没读到主机

看：

1. `~/.ssh/config` 是否可读
2. Host 行是不是通配符
3. 是否真的写成了独立 Host 条目

### Dired 排版奇怪

看：

1. `gls` 是否存在
2. macOS 上 coreutils 是否装好

### Lean / Noema 孤儿进程占内存

Lean 4 LSP 是 watchdog 架构：eglot 管理的是 `lean --server`/`lake serve`
(或经 `lean-proxy.mjs` 包装的版本)，它为每个打开的 `.cell/*.lean` 文件 fork
一个 `lean --worker` 子进程，真正的 elaboration 堆（常常几 GB）在 worker 里。
如果 watchdog 被硬杀（Emacs 崩溃、`kill -9`），worker 会被 reparent 到 PID 1
并常驻。

- 正常路径：`kill-emacs-hook` 里的 `+eglot-shutdown-all-on-exit-h`
  （`lisp/tools/lsp/config.el`）会在退出时干净关闭所有 eglot 服务器；
  `lean-proxy.mjs` 收到 SIGTERM/SIGINT 时会用 `killDownstream()` 杀整个下游
  进程组，而不只是直接子进程。
- 自愈路径：`+lean/lean-sweep-orphan-workers`（`lisp/lang/lean/config.el`，
  模块加载时空闲 5 秒后自动跑一次，也可以手动 `M-x` 调用）只会杀
  **ppid=1 且命令行匹配 `.cell/` 路径**的 `lean --worker`，不会碰任何还有活
  watchdog 父进程的 worker。
- 排查：`pgrep -fl 'lean --worker'` 看 ppid 是不是 1；`ps -p <pid> -o rss`
  看占了多少内存。

Noema 的 Jupyter kernel 同理：`server/jupyter/kernel-process.mjs` 用
`detached: true` 启动 kernel，一旦孵化它的 node 进程（web-host 或某个临时
诊断 harness）整体退出而没有干净调用 `shutdown()`，kernel 会被 reparent 到
PID 1。`server/jupyter/kernel-registry.mjs` 的 `sweepOrphanKernels` 只能靠
per-runtimeDir 的 `noema-owned.json` sidecar 回收**同一个 runtimeDir 的
上一轮**孤儿；如果调用方每次都 `mkdtemp` 一个新的临时 runtimeDir（例如一次性
诊断脚本），sidecar 永远追不上。`web-host.mjs` 启动时额外跑一次
`sweepGlobalOrphanKernels`：只要是 ppid=1 且命令行匹配
`ipykernel_launcher ... noema-kernel-*.json` 的进程，不管来自哪个
runtimeDir 一律清理（这个命名模式只有本模块会用到，正常存活的 kernel
ppid 是它的 node 宿主进程，不会命中）。

Emacs broker 放置的 kernel 走的是**另一条**路径，上面那个 sweep 覆盖不到它：
它的连接文件叫 `noema-<hex>.json`，而 `sweepGlobalOrphanKernels` 匹配的是
`noema-kernel-*.json`；而且那个 sweep 在 Noema 宿主机上跑 `ps`，远端 target
上的 kernel 它根本看不见。**不要试图靠放宽那个正则来"修好"它** —— broker kernel
是 `start_new_session=True` 启动的，即使 Emacs 还活着它的 ppid 也是 1，放宽正则
会让 web-host 启动时把用户正在用的 kernel 杀掉。

正确的归属是：谁放置谁回收。`+noema-jupyter-shutdown-all-on-exit-h`
（`lisp/noema/jupyter/runtime.el`，挂在 `kill-emacs-hook`）在 Emacs
退出时逐个关闭 `+noema-jupyter-runtimes` 里的 runtime，并且对单个 target 不可达
的情况只报错继续，不会因为一个连不上就漏掉其余的。每次关闭前还会把 runtime ID、
target、PID 和专属连接文件路径写入本机
`var/noema/jupyter/pending-shutdown/`，不写 HMAC key；确认关闭后删掉记录。
退出时断线留下的记录会在下次 Jupyter Board 选中该 target 时显示，用户可确认后重试。
重试只在目标 PID 的命令行仍包含专属连接文件名时发 TERM，不能确认就保留记录。
同一 Emacs 会话内重试 `shutdown-pending` 也做这项核对，不直接复用旧 PID。
kernel 进程已经启动、但之后的通道或 workspace 注册失败时，也走同一关闭路径；
若回滚时 target 正好断线，runtime 与连接文件会留下供 Board 重试。
Emacs 被 `kill -9` 且此前没有进入关闭流程仍可能留下无记录的 kernel；排查方式与
Lean worker 相同：`pgrep -fl ipykernel_launcher` 看 ppid。

**写临时诊断脚本时的规则**：不要给 `createJupyterCellService`/
`createKernelRegistry` 传一次性 `mkdtemp` 出来的 runtimeDir 然后直接退出；
要么复用稳定的 vault runtimeDir，要么显式 `await service.shutdown()`
之后再退出。

### 稳态内存调参

孤儿进程之外，长期运行的稳态 RSS 主要由三个参数决定，都走 config
registry(`etc/config-store.el`，改值用 `config-set` 或直接编辑该文件,
不要散落 `setq`):

| 键 | 位置 | 默认 | 作用 |
|---|---|---|---|
| `+gcmh-high-cons-threshold` | `lisp/tools/menus/config.el` (gcmh) | 128 MB | Emacs 空闲 GC 前允许堆积的垃圾上限；LSP 活跃时会被 `lisp/tools/lsp/config.el` 的 `+language-server-performance-gcmh-factor`(默认 2) 临时翻倍。之前是 512 MB(LSP 活跃时 1 GB),下调后 GC 更勤但单次更短,交互延迟影响很小。 |
| `+gcmh-low-cons-threshold` | `lisp/tools/menus/config.el` (gcmh) | 32 MB | 空闲 GC 之后留在原位的阈值。gcmh 默认的 800 KB 让定时器和进程输出在无人操作时约每 40 秒触发一次全堆 GC(每次约 70 ms)。 |
| `+copilot-server-max-heap-mb` | `lisp/tools/copilot/config.el` | 1024 | Emacs 自己 spawn 的 Copilot language server 的 V8 堆上限,通过 `NODE_OPTIONS` 注入(该 LS 不是走命令行参数,`copilot-server-args` 只能传给二进制本身,包不去掉支持自定义 env,所以用 `copilot--make-connection` 的 advice)。同一个键的值会通过 `NOEMA_COPILOT_MAX_HEAP_MB` 环境变量传给 Noema 侧自己 spawn 的第二份 Copilot LSP 实例(`server/lib/runtime.mjs` 的 `CopilotLspClient`),两边共享一个上限。**实测 384/512 MB 都会让该 LS 在启动几秒内以 `SIGABRT`(V8 `Ineffective mark-compacts near heap limit` OOM)崩溃退出——它自身(sharp 原生模块 + tf-idf/diff worker 的宿主进程)启动期就需要 ~700 MB old-space,768 MB 是实测最低可用值;1024 MB 留出安全余量,仍比不设上限时的 4 GB 默认值收紧很多。改这个键前先用 `node --max-old-space-size=<N> dist/language-server.js --stdio` 走一遍 initialize 握手再空闲等 20s 确认不 OOM,不要凭感觉调小。** |
| `+noema-web-host-max-heap-mb` | `lisp/noema/bridge/config.el` | 512 | Noema `web-host.mjs` 自身的 V8 堆上限,**必须用 `--max-old-space-size` 命令行 flag 而不是 `NODE_OPTIONS` 环境变量**——web-host 的 `process.env` 会原样传给它 shell 出去的 codex/claude/opencode CLI(LaTeX export 用),用环境变量会把堆上限错误地传染给这些 node 程序。 |
| `+noema-latex-export-agent-idle-timeout` | `lisp/noema/bridge/config.el` | 180 | LaTeX export agent 无输出多久后做一次存活检查；活着就继续等，不会 kill。 |
| `+noema-latex-export-agent-hard-timeout` | `lisp/noema/bridge/config.el` | 900 | 单次 agent attempt 的绝对上限；先 SIGTERM，默认留十秒收尾后才 SIGKILL。 |

Noema 侧的 Copilot LSP 实例(`CopilotLspClient`)另外做了**空闲 TTL 自动
停止**:`NOEMA_COPILOT_IDLE_TTL_MS`(默认 15 分钟,0 关闭)内如果没有
真实的补全请求(inline/shown/accept,不含单纯的 status 轮询)、且没有
pending 请求,就会自动 `stop()`;下次任何请求经 `ensureReady()` 自动重启。
用一次 web 端 copilot 不会永久多驻留一个 ~400 MB 的进程。

排查:`(+performance-report-string)` 的 Toolchain Memory 区块能直接看到
两份 Copilot LSP(如果都在跑)和它们各自的 RSS。

## 8. 推荐维护节奏

每隔一段时间做一次：

1. 更新依赖
2. 跑一次 batch 启动检查
3. 清理不用的键位和旧包
4. 同步更新 [docs/](..)

如果你继续大改配置，记得同时更新 [docs/README.md](../README.md) 里的索引。
