# Settings Cookbook

这份文档回答“我要改点什么，应该改哪里”。

## 0. 统一配置入口（优先看这里）

已注册进 `config` 注册表的项，直接用原生 Customize 改即可——**即时生效、自动持久化**，
不用找模块、不用重启：

- `M-x config-board` / `M-x customize-group RET config RET`；leader `SPC h c` 打开设置菜单，再按 `c` 打开面板。
- Lisp：`(config-get 'X)` / `(config-set 'X V)` / `(config-reset 'X)`。

注册表与注册语法见 [config-management.md](../design/config-management.md)。下面各节是「该改哪个
文件」的底层说明；当某项尚未注册时按下面的指引改源码，并顺手把它注册进 `config`。

## 0.1 涉及开发路径、进程或连接时先看 Remote 框架

Remote 是核心开发模型，不是只有 SSH 场景才需要看的附加模块。任何设置或功能如果
涉及文件身份、project/workspace root、进程、可执行文件、PATH/toolchain、watch、
terminal、service、socket 或端口，都先读
[remote-framework.md](../design/remote-framework.md)，再决定修改位置。

- 通用 target/pipeline/backend、路径投影、process/channel 与生命周期能力：
  改 [lisp/remote/](../../lisp/remote) 并同时补 native 与 remote 测试。
- 某个语言或 package 的业务规则：留在所属模块，但只调用 `remote-*` API，不自己
  解析 TRAMP、拼 SSH 命令或按 `"local"`/`file-remote-p` 分叉。
- target、pipeline 与 backend 配置：改 [etc/remote.json](../../etc/remote.json)。
- 本地也是 target `local`。consumer 应走与远程相同的 API；普通本地 buffer 只在
  框架外保留原生文件名，以继续兼容 Emacs package。

LSP 尤其严格：workspace root、URI、server、环境、watcher、helper 和 channel 必须
来自同一个 target context。若一个语言接入需要分别写“local contact”和“remote
contact”，优先补齐 Remote/LSP adapter，而不是把分支写进语言模块。

## 1. 我要改主题

文件：

- [lisp/ui/theme/config.el](../../lisp/ui/theme/config.el)

现在默认：

- `kanagawa-wave`

改法：

1. 换掉 `load-theme`
2. 如有主题包依赖，改对应 `use-package`

## 2. 我要改字体

文件：

- [lisp/core/aaron-base.el](../../lisp/core/aaron-base.el)
- [lisp/editor/text/config.el](../../lisp/editor/text/config.el)
- [lisp/lang/auctex/config.el](../../lisp/lang/auctex/config.el)

重点变量：

- `aaron-font-body`
- `aaron-font-code`
- `aaron-font-title`
- `aaron-font-cn`
- `aaron-font-body-width`
- `aaron-h-body`
- `aaron-h-code`
- `aaron-h-title`
- `aaron-scale-cn`
- `aaron-prose-line-spacing`

职责：

- `lisp/core/aaron-base.el`
  基础字体族、字号、中文 fontset 绑定、共享排版 helper。
- `lisp/editor/text/config.el`
  Markdown 里什么时候启用 prose 排版。
- `lisp/lang/auctex/config.el`
  LaTeX 里什么时候启用 prose 排版。

改完后可以执行：

- `M-x font-refresh`

## 3. 我要改 LaTeX 构建/预览

文件：[lisp/lang/auctex/config.el](../../lisp/lang/auctex/config.el)（AUCTeX、latexmk 命令、
PDF Tools/SyncTeX 预览）、[lisp/lang/latex/config.el](../../lisp/lang/latex/config.el)（texlab/
digestif、BibTeX、Zotero）。

`C-c C-c` 保留 AUCTeX 原有的命令选择；选择 `XeLaTeXMk` 或 `PdfLaTeXMk` 后，
在命名 Eshell 中运行，成功时保持会话隐藏，失败时显示。`C-u C-c C-c` 仍按 AUCTeX
原有语义确认命令；`C-c C-p` 经同一队列编译并查看。
自动命令沿用 `TeX-engine`、`TeX-output-dir`、`TeX-command-extra-options`；项目需要覆盖时，
可在受信任的 `.dir-locals.el` 中设置 `+auctex-eshell-build-command`。
Eshell 构建传给 latexmk 的 PATH 会去掉目录末尾多余的 `/`，避免 Homebrew TeX Live
在解析 `xelatex` 时产生双斜杠路径。

`latexmk` 可执行文件通过 `remote-executable-find`（AUCTeX 侧）/
`+language-server-executable-find`（texlab 侧）按当前 buffer 的 Remote target 解析，不写死
本机路径；两个 latexmk 命令（`XeLaTeXMk`/`PdfLaTeXMk`）在 `+auctex-setup-build-workflow` 里按
buffer 注册，而不是启动时算好一份全局命令。手动调用 AUCTeX `TeX-command` 时，
远程 target 上的命令会被 `+auctex-guard-remote-master` 拒绝——AUCTeX 自己的 `TeX-run-command` 用 `start-process`，遇到远程
`default-directory` 会静默回退到本机 `~` 编译，而不是报错，所以选择在框架层面显式拒绝。texlab 的
诊断/补全走 lsp-mode 共享的 `language-server` remote adapter，本身已经是 target-aware 的。

**buffer 内的公式预览是另一条链路**：RaTeX（vendored 在 `site-lisp/ratex.el/`），
在 [lisp/lang/latex/config.el](../../lisp/lang/latex/config.el) 配置，表现为光标上方的
posframe 弹窗而不是 inline overlay。支持 `$…$`、`$$…$$`、`\(…\)`、`\[…\]` 和
白名单内的 `\begin{…}` 环境。数学宏与 TeX 兼容规则以
`site-lisp/noema/resources/` 为唯一来源，Emacs 与 Noema 读同一批文件——
改宏请改那里，不要在 Elisp 里另写一份。出问题先跑 `M-x latex-preview-doctor`。
完整契约见 [latex-preview.md](../design/latex-preview.md)。

## 4. 我要改 AI 助手配置

文件：

- [lisp/tools/agent/config.el](../../lisp/tools/agent/config.el)

共享 Agent 配置位于 Emacs `lisp/tools/agent/`；Noema 公共入口和领域适配位于
`site-lisp/noema/lisp/`。agent-shell、acp.el 和 shell-maker 使用固定版本的
package-vc 依赖；可选 gptel/Magent 源码的所有权见 `site-lisp/AGENT-UPSTREAMS.md`。
Noema 的上下文、Markdown 提案和 Pi 不依赖 gptel。Pi 配置与独立 Session 约定见
[Pi 会话与项目助手](../design/pi-sessions.md)。

### Claude Code

变量：

- `claude-code-ide-cli-path`  — Claude CLI 可执行路径（默认 `/Users/hc/.local/bin/claude`）

旧的独立 Claude Code IDE 菜单已退役；兼容源码仍在 Noema 的 ACP 适配层使用。
这里的 CLI 路径由 Noema 的 agent/export 工作流读取。

### Codex CLI

变量：

- `codex-cli-executable`      — Codex 可执行文件名（默认 `"codex"`）

旧的独立 Codex 终端界面已退役；这个路径由 Noema 的 agent/export 工作流读取，
Codex 会话走 agent-shell。

### Noema LaTeX 导出（CMD+P）

变量（`config-defvar`，组 `+noema`，落盘 `etc/config-store.el`）：

- `+noema-latex-export-engine`      — `"codex"`（先验证 Pandoc 稿，再做至多一次 gated polish；编译失败时才允许多轮 repair）或 `"mechanical"`（从不启动 agent）
- `+noema-latex-export-agent`       — polish/repair 后端，默认 `"agy"`，可选 `"codex"`、`"claude"`、`"opencode"`
- `+noema-latex-export-agy-model` — Antigravity 的 ACP 模型 ID，默认 `"gemini-4-neon"`
- `+noema-latex-export-agy-effort` — Antigravity 的思考强度，默认 `"high"`
- `+noema-latex-export-max-attempts` — 有具体编译反馈时的 repair 上限（默认 3；保真 gate 失败会立即回退，不消耗重复尝试）
- `+noema-latex-export-model`        — 传给当前后端的模型 id（空 = 默认）
- `+noema-codex-model`               — 仅 codex 的模型 id（空 = 默认）
- CLI 路径复用：codex → `codex-cli-executable`，claude → `claude-code-ide-cli-path`，opencode → `+noema-opencode-executable`

模板：`templates/latex/*.tex`（`noema-article` / `noema-report` /
`noema-assignment`），每个文件首行 `% noema-template: {json}` 可声明显示名、
编译引擎、document role、共享文件及 typed fields（text/select、required、options、
placeholder、description、group、escape）。新增模板即放一个带该首行的 `.tex`。契约见
`agents/latex-export/AGENTS.md` 与 `docs/latex-export-style.md`。

### 窗口切换 / 交换

文件：

- [lisp/ui/windows/config.el](../../lisp/ui/windows/config.el)

现有快捷键：

- `M-o` — `ace-window`，快速选择目标窗口
- `M-S-o` — 交换当前窗口和另一个窗口
- `M-<left/right/up/down>` — `windmove`，按方向切换窗口

交换窗口的策略：

- 只有两个窗口时，直接和另一个窗口交换
- 多于两个窗口时，用 `ace-window` 选目标窗口再交换

## 6. 我要改默认打开方式

文件：

- [lisp/core/aaron-open.el](../../lisp/core/aaron-open.el)
- [lisp/core/general.el](../../lisp/core/general.el)

改默认 URL / 搜索 / 文件 / PDF 打开方式时，优先改 `lisp/core/aaron-open.el`
里的 `aaron-open-routes`。

`aaron-open-routes` 使用 `general.el` 提供的 `general-route-*` DSL helpers：
具体策略留在 `core/aaron-open.el`，通用的 route 读取、别名归一和菜单选择逻辑在
`lisp/core/general.el`。

常用值：

- `url` 的 `:default menu` 表示 `browse-url` 每次弹菜单
- `url` 的 `:menu-default xwidget` 表示菜单默认项是 `xwidget`
- `system` 表示 macOS `open` / Linux `xdg-open` / Windows shell open
- `pdf` 默认走 `system`，普通 `find-file` 打开 PDF 仍由 `pdf-tools` 处理

## 7. 我要增删 leader 键

文件：

- [lisp/editor/evil/config.el](../../lisp/editor/evil/config.el)
- [lisp/core/aaron-funcs.el](../../lisp/core/aaron-funcs.el)
- [lisp/core/general.el](../../lisp/core/general.el)

你会看到：

- 全局 leader
- 模式 localleader
- Elisp localleader

当前按键绑定链路：

- `define-leader-key!` / `define-localleader-key!` 是 leader / localleader 入口，
  共享前缀的绑定列表在 `lisp/editor/evil/config.el`，域内后缀在各自模块
- `map!` 是 Doom 的统一绑定宏，和这两个 definer 一起定义在
  `lisp/core/aaron-keybinds.el`
- `general.el` 是底层的按键绑定 DSL，已收进核心：`lisp/core/general.el`

`general.el` 的职责很窄：声明式定义快捷键。它不是 UI、补全、LSP 或包管理框架。这里引入它，主要是为了统一处理 Evil state、keymap、leader key 和批量绑定，尤其是符号 keymap，例如 `'global`。

这些入口最终都走 `general-define-key`，模块账本因此知道每个键是哪个模块绑的。
新代码用 `map!`：

示例（键是虚构的，用前先查冲突）：

```elisp
(map! :leader
      :desc "find file" "xf" #'find-file          ; SPC x f
      (:prefix ("xo" . "open")                    ; SPC x o，which-key 显示 open
       "d" #'dired-jump))

(map! :map dired-mode-map
      :n "h" #'dired-up-directory                 ; Evil normal state
      "C-c C-e" #'wdired-change-to-wdired-mode)   ; 不分 state

(map! :localleader :map org-mode-map "e" #'org-export-dispatch)  ; SPC m e
(map! :after magit :map magit-mode-map "C-c C-o" #'magit-browse-thing)  ; magit 加载后
```

真实 keymap object 仍然优先用 Evil 自己的 `evil-define-key*`。所以日常加 leader 键时，不需要直接改 `general.el`，只需要改 `define-leader-key!` 的绑定列表。
加键前看 `M-x module-board` 的键冲突：两个模块绑同一个键时，后加载的那个生效。

改法：

1. 找到 `define-leader-key!`
2. 在对应分组加命令
3. 如果是 mode 专属功能，优先放 localleader

## 8. 我要加一个新包

### 普通包

直接在对应模块里：

```elisp
(use-package some-package
  :ensure t
  ...)
```

### VC 包

用：

```elisp
(aaron-package-ensure-vc 'some-package "https://github.com/owner/repo.git")
```

文件：

- [lisp/core/aaron-packages.el](../../lisp/core/aaron-packages.el)

改完后执行：

```sh
make install
```

或者：

```sh
emacs --debug-init -q -l ./bootstrap.el
```

把锁文件更新掉。

## 8.1 我要改数据库客户端配置

文件：

- [lisp/tools/clutch/config.el](../../lisp/tools/clutch/config.el)
- `etc/clutch-config.el`（本地私有配置，默认不进 Git）
- [etc/clutch-config.el.example](../../etc/clutch-config.el.example)

职责：

- `lisp/tools/clutch/config.el`
  负责 `clutch` 的 VC 包声明、懒安装、懒加载和入口命令。
- `etc/clutch-config.el`
  放你自己的 `clutch-connection-alist`、超时设置和连接别名。
- `etc/clutch-config.el.example`
  只是示例结构，方便对照。

入口：

- `M-x clutch-query-console`
- `SPC o q`

建议：

- 密码优先放 `auth-source` / `pass`，不要把 `:password` 直接写进主配置。
- 如果你只是改连接列表，通常只需要动 `etc/clutch-config.el`。

## 9. 我要改 snippet

文件：

- [snippets/](../../snippets)
- [lisp/editor/snippets/config.el](../../lisp/editor/snippets/config.el)

入口：

- `C-c y n`
  新建 snippet
- `C-c y v`
  找 snippet 文件

规则：

- `snippets/` 也是 Noema 的共享 catalog（`site-lisp/noema/resources/snippets`
  是指向它的链接），Noema server 会扫描整个目录。研究笔记 snippet 放
  `markdown-mode/`，数学放 `tex-mode/`。
- `;`、`:` 这类仅供 Emacs 使用的数学快捷片段由 `lisp/editor/snippets/config.el`
  在 Yasnippet reload 后注入对应 mode，不放进共享目录；Markdown
  使用 Noema 的 `\(…\)` / `\[…\]` 分隔符，Noema 自己维护浏览器端的快捷片段。
  Company 在输入 `;`、`:` 后也会显示这两个候选。
- 继承关系用 Yasnippet 自己的 `.yas-parents` 声明，不写 Lisp：`markdown-mode`
  继承 `tex-mode`；旧 JuText 的 snippet 继承适配已经移除，所以
  `.noema` 与 Markdown 笔记用同一套 snippet。
- `fundamental-mode/` 在所有 buffer 生效，只放跨语言的片段；Lean 等语言语法放
  各自的 mode 目录（Lean 在 `lean4-mode/`，`lean-mode` 通过 `.yas-parents` 继承）。
- `.yas-compiled-snippets.el` 是 `yas-recompile-all` 的缓存（已 gitignore）。
  比源文件旧的缓存会被忽略、直接读源文件，所以新增 snippet 不必手动重编译；
  重编译只影响加载速度。
- Yasnippet 在 source buffer 空闲后才启用；LSP 补全、Company 等直接调用
  `yas-expand-snippet` 时会先在当前 buffer 启用它，本地与远端文件相同。

## 10. 我要改补全行为

看这些文件：

- [lisp/completion/minibuffer/config.el](../../lisp/completion/minibuffer/config.el)
- [lisp/completion/search/config.el](../../lisp/completion/search/config.el)
- [lisp/tools/lsp/config.el](../../lisp/tools/lsp/config.el)
- [lisp/tools/lsp-ops/config.el](../../lisp/tools/lsp-ops/config.el)
- [lisp/tools/lsp-hub/config.el](../../lisp/tools/lsp-hub/config.el)
- [lsp-workflow.md](../design/lsp-workflow.md)

职责划分：

- `completion/minibuffer/config.el`
  `vertico/orderless/consult/embark`
- `completion/search/config.el`
  `ivy/counsel/swiper`
- `tools/lsp/config.el`
  `company/company-box/eglot/lsp-mode` 核心路由
- `tools/lsp-ops/config.el`
  organize imports / restart / shutdown / log / session 这类 backend-agnostic 操作
- `tools/lsp-hub/config.el`
  Hub / Doctor / dispatch / runtime 调参

通用 breadcrumb 与 LSP breadcrumb 都显示在 buffer tab line 左侧；LSP ready 时只
原位替换 provider。它是非 tab 的展示型 underlay，不占用 tab 的布局宽度：中央 tabs 使用整条
tab line，相交处由 tab 覆盖 breadcrumb，但长路径会在 tab group 右侧继续显示。
breadcrumb 不继承 tab 的切换/关闭行为；
其唯一 mouse-1 动作会 ensure-open Treemacs，定位当前 Imenu node 并 pulse。Jupyter
或语言模块不需要单独改 `header-line-format`。

如果你是新增某个语言服务器映射：

- 自定义 lsp-mode client 用 `set-language-server!`；包自带的 client（如 JDTLS）用
  `set-language-server-feature!` 声明
- 工具链和运行时 provider 用 `set-language-server-toolchain-provider!` /
  `set-language-server-runtime-provider!`
- server 默认放在 workspace target；不要用 `file-remote-p` 注册另一套 contact
- executable、环境和 URI 必须从 server 所属 logical root 推导，不能依赖当前
  buffer 恰好位于本地还是远端
- client-side UI helper 必须显式声明 client placement，并通过 Remote bridge/channel
  连接 target peer

不要在语言模块里手写 `lsp-register-client`，也不要启用 Eglot：lsp-mode 是唯一的语言服务器客户端。

## 11. 我要改远程和终端行为

文件：

- [lisp/remote/](../../lisp/remote)
- [etc/remote.json](../../etc/remote.json)
- [lisp/term/shell/config.el](../../lisp/term/shell/config.el)

重点：

- `remote-board`
- `remote-register-target` / `remote-register-pipeline` / `remote-register-backend`
- `remote-make-process` / `remote-exec`
- `remote-make-network-process` / `remote-open-network-stream` / `remote-port-forward`
- `remote-environment-ensure` / `remote-environment-derive`
- `remote-client-ssh-program`（`config-board` 中选择本机 SSH；nil 使用客户端 PATH）
- `+portal/ssh`

target、pipeline、TRAMP/tramp-rpc backend、逻辑 `/fs` 路径和 PATH 环境层的完整
设计见 [remote-framework.md](../design/remote-framework.md)。`lisp/remote/` 只放通用框架；
具体插件接入留在所属模块，但不得重新拥有物理路径、spawn、连接、转发或恢复逻辑。

## 12. 我要改项目管理行为

文件：

- [lisp/tools/project/config.el](../../lisp/tools/project/config.el)
- [lisp/editor/evil/config.el](../../lisp/editor/evil/config.el)

重点：

- `+project-search-paths`
- `project-menu`
- `+project/open-workbench`
- `+project/switch`
- `show-imenu`

职责：

- `tools/project/config.el`
  项目工作流本体：Projectile / Perspective / Treemacs / transient / `show-imenu`
- `editor/evil/config.el`
  `SPC p` 这一组项目快捷键，以及 `SPC c i`

如果你想改“项目切换后自动做什么”，优先看：

- `+project/switch`
- `+project/open-workbench`

如果你想改“自动发现项目从哪里找”，改：

- `+project-search-paths`

## 13. 我要调整 Dired / Dirvish

文件：

- [lisp/emacs/dired/config.el](../../lisp/emacs/dired/config.el)
- [lisp/ui/windows/config.el](../../lisp/ui/windows/config.el)

职责：

- `emacs/dired/config.el`
  基础 dired 行为
- `ui/windows/config.el`
  `dirvish` 的 UI 和键位

## 14. 我要改运行时状态目录

文件：

- [lisp/core/aaron-base.el](../../lisp/core/aaron-base.el)

重点变量：

- `aaron-state-dir`
- `aaron-backup-dir`
- `aaron-auto-save-dir`
- `aaron-lockfile-dir`

现在所有这些都写到 [var/](../../var)。

## 15. 我要改新建文件模板（auto-insert）

文件：

- [lisp/editor/file-templates/config.el](../../lisp/editor/file-templates/config.el)
- [templates/](../../templates)

入口：

- `SPC f t`
  选择并切换当前 buffer 对应 kind 的模板（会用新模板替换当前 buffer 内容）
- `SPC f T`
  查看当前 buffer 命中的 kind、当前选择的模板、以及是否会自动插入

默认策略：

- `auto-insert-mode` 全局开，但只对 `+template-auto-insert-enabled-kinds` 里的 kind 生效
- `org` 默认不在 allowlist 里（避免干扰 `org-capture` 和 note 模板）
- 模板存放在 `templates/<kind>/`；模板里的占位符支持 `{{date}}` / `{{title}}` / `{{file}}` / `{{author}}` / `{{cursor}}` 等；`{{file}}` 写入文件在其所在机器上的路径（远端文件不会写出 `/fs:` 名字）

Noema / Roam Node 的 Markdown 模板集中在
[templates/noema/](../../templates/noema)。该目录与 `templates/latex/`、`templates/tex/`
链接到 Noema 仓库；其它模板目录由 Emacs 仓库维护。它们使用 Noema 的
snippet-style header、`{{title}}` / `{{date}}` / `{{tags}}` 等变量和 `$0` tabstop，
由 Noema runtime 展开，不进入普通 `auto-insert` allowlist。
`M-x roam-new-note` 与 `M-x markdown-new-document` 共用创建表单，模板头的
`# type: roam` / `# type: regular` 决定各自的候选；新增场景模板应明确标类型，
保留一个可直接填写的正文入口。`RENDER KIND` 是 Noema 页面呈现类型，不是
Roam 与普通 Markdown 的开关。

项目内按目录开关（`.dir-locals.el`）：

```elisp
((nil . ((+template-auto-insert-enabled . t)
         (+template-auto-insert-enabled-kinds . (c cc sh python js ts tex))
         (+template-current-override . ((python . "module.py")
                                          (tex . "ctex-article.tex"))))))
```

说明：

- `+template-current-override` 只接受”文件名”（不能带路径分隔符），指向 `templates/<kind>/` 下的模板文件
- 新建文件模板只保留这一套内置 `auto-insert`（已移除 Doom 那套 Yasnippet file-templates 的遗留实现，避免重复/分叉维护）

## 16. 我要配置 Jupyter

### 远程 Jupyter server（HTTP/HTTPS）

服务器清单是注册过的 config 项 `+noema-jupyter-servers`，值放在
`etc/config-store.el`（或 config board 里改），**不要用 `setq`**：

```elisp
(+noema-jupyter-servers
 ((:id "hpc" :name "Cluster Lab"
   :url "http://127.0.0.1:8888/"   ; 也可以整条粘贴 jupyter 打印的 ?token=... URL
   :kind server                    ; server（默认）或 gateway
   :auth token                     ; token / password / hub / none
   :target "cluster")))            ; 拥有它的 Remote target，默认 "local"
```

密钥不写在这里。`:auth token` / `:auth password` 通过 `auth-source-search`
按 URL 的 host（以及 `:user`）查找，所以放在 authinfo/GPG 里：

```
machine lab.example.org login aaron password <token>
```

`:target` 不是 `local` 时，Emacs 先在那个 target 上开 `remote-port-forward`，
把 `127.0.0.1:<本地端口>` 的 URL 交给 Noema，并附带真实主机名供 TLS 校验。
**target 开不出通道时会直接报错**，不会退回到本机直连 —— 远端 server 通常绑在
loopback，本机同端口很可能是另一个进程。

自签名证书用 `:insecure t`（只对这一台生效）。

### 默认 kernel / 语言 / session

按项目设置，写在项目的 `.dir-locals.el` 里：

```elisp
((nil . ((eval . (setq-local +project-local-settings
                             '(:noema-jupyter (:language python
                                                   :kernel sagemath
                                                   :session research))))))))
```

这里的 `python` 是 notebook language；`sagemath` 才是 kernelspec 名。

### 超时和输出上限

Noema 侧用环境变量，默认值和含义见
`site-lisp/noema/jupyter/README.md` 的 Environment variables 表
（执行超时、stdin 等待上限、stream 字节上限、实时输出合并窗口等）。

### 诊断

`M-x remote-doctor`（带 probe）会检查目标上的 `python3`/`jupyter`，
并对每台配置的 server 解析连接、请求 `/api/status`，所以坏掉的 forward
会作为 server 故障直接报出来，而不是过一会儿变成莫名其妙的 kernel 失败。

kernelspec 本身用 `M-x jupyter-board`（Hyper `j`）管理。

## 17. 我要配置项目本地 `.dir-locals.el`

文件：

- [lisp/emacs/dir-locals/config.el](../../lisp/emacs/dir-locals/config.el)
- [templates/emacs/](../../templates/emacs)

入口（`SPC p e`）：

- `SPC p e e`  编辑当前项目的 `.dir-locals.el`
- `SPC p e c`  从模板创建 `.dir-locals.el`（如已有则确认替换）
- `SPC p e m`  将某个模板合并进现有 `.dir-locals.el`（按 mode key 合并，模板优先）
- `SPC p e r`  重新加载当前 buffer 的 dir-locals，并刷新 direnv 环境（PATH 等）
- `SPC p e s`  将文件里的非 `eval` 变量全部加入 `safe-local-variable-values` 并保存
- `SPC p e d`  查看哪些 dir-locals 条目对当前 buffer 的 major-mode 生效

首次遇到未知的目录变量时，Emacs 会给出确认提示：`+` 信任并记住这份
`.dir-locals.el` 的来源目录（整个项目使用它时不再询问）；`!` 只记住当前列出的
变量和值；`y` 只接受这一次。额外批准结果写在本机的 `etc/custom.el`。
`~/Documents/Noema/` 与 Emacs 配置目录由基础配置默认完整信任，文件本地变量和目录变量
都会应用。`SPC p e s` 仍只批准文件里当前的非 `eval` 值。

可用模板（`templates/emacs/`）：

| 模板名 | 用途 |
|---|---|
| `python-venv` | Python `.venv` 虚拟环境 |
| `python-uv` | Python uv 项目 |
| `python-conda` | Python conda 环境（替换 `myenv`）|
| `cc-cmake` | C/C++ CMake 外构建 |
| `cc-meson` | C/C++ Meson 构建 |
| `nix-flake` | 本地 nix flake（`nix develop`）|
| `nix-gcc` | GCC 工具链，通过 nix-shell |
| `nix-clang` | Clang 工具链，通过 nix-shell |
| `nix-shell` | 通用 nix-shell 任务包装 |
| `sagemath` | SageMath 脚本 / Jupyter 内核 |
| `node` | Node.js / npm / TypeScript |
| `lsp-workspace` | 自定义 Eglot workspace 配置 |
| `emacs-lisp` | Emacs Lisp 包项目 |
| `indent-2` | 项目全局 2 空格缩进 |
| `indent-4` | 项目全局 4 空格缩进 |
| `direnv` | direnv 任务占位 |

**合并策略**：按 mode key（`nil` / `python-ts-mode` 等）合并，每个 mode 内按变量名合并，模板值覆盖旧值，新 mode 追加到末尾。

**env 刷新**：`SPC p e r` 在 dir-locals 重载后会调用
`+direnv-update-environment-maybe`。仓库内置的
[lisp/tools/direnv/direnv.el](../../lisp/tools/direnv/direnv.el) 把 direnv 注册为 Remote 框架的 workspace
environment maintainer；本地与远端都生成隔离的 `target@workspace` 环境实例，
远端执行优先 tramp-rpc、回退 TRAMP。PATH、编译器路径等变量只投影到所属 buffer
和它启动的进程，不需要重启，也不会污染别的 target。

**`eval` 说明**：`silence` 命令跳过 `eval` 条目（涉及安全确认）。如需 silence `eval` 形式，手动将其加入 `safe-local-eval-forms`。

---

## 我在 Neomacs 上跑，快捷键 / 鼠标 / 打开文件不对

不要去改 `os/macos/config.el` 的绑定，也不要在各模块里加构建判断。所有 GNU Emacs 与
Neomacs 的差异都收在 `lisp/os/neomacs/config.el` 一个边界里：

- 修饰键错位（`H-` 层失效、`M-c` / `M-v` 剪贴板失效、`H-C-M-` 鼠标层失效）：
  `+neomacs-modifier-remap`。
- 打开文件报 `number-or-marker-p nil`：fringe frame 参数修复，见同一个模块。
- 启动后窗口没有反应：`early-init.el` 的预隐藏开关和 `+neomacs/reveal-frames`。
- 打开 `.el` 文件时机器被压满：`+elisp-elsa-worker-limit`。

两个可调项都在 `config` registry 里，用 `M-x config-board` 改。完整背景、原因和
仍然存在的上游差异见 [neomacs-compat.md](../design/neomacs-compat.md)。

---

## 我要改后台任务指示器

文件：

- [lisp/ui/activity/config.el](../../lisp/ui/activity/config.el) —— 指示器、分类、注册表、板面数据与动作
- [lisp/core/aaron-ui/aaron-ui-activity.el](../../lisp/core/aaron-ui/aaron-ui-activity.el) —— Activity 的 ETAF 整页布局；继续取 Aaron UI 色板和原有图标
- [lisp/noema/activity/config.el](../../lisp/noema/activity/config.el) —— Noema Core task / agent 工作快照与原生取消
- [assets/activity/](../../assets/activity) —— 皮卡丘的 XPM 帧和画它的脚本

皮卡丘使用 28×20 的正面圆脸像素画，静止一帧、跑动四帧；基础帧底部
留出一行透明像素，向下起伏时不会裁掉脚。`pikachu-preview.png` 是五帧的放大预览。

出现机理（`(process-list)` 做枚举根、只数 `task` 一类）见
[daily-usage.md](daily-usage.md#后台任务指示器)。

| 想改什么 | 怎么改 |
| --- | --- |
| 改皮卡丘的像素 | 直接编辑 `assets/activity/*.xpm`（纯文本，一个字符一个像素，颜色表在文件开头），然后 `M-x activity-reload-sprites` |
| 重画 / 加帧 | 改 `assets/activity/pikachu.py` 里的字符网格，`python3 pikachu.py -p /tmp/p.png` 会同时写回 XPM 并导出放大预览，**改像素画一定要看预览** |
| 换成别的动画 | `M-x config-set RET +activity-indicator-style`；值是 `+activity-frame-sets` 的 key，找不到就回落到 `spinner` 包的 `spinner-types` |
| 改跑动快慢 | `M-x config-set RET +activity-indicator-fps` |
| 改多久发现一个新任务 | `M-x config-set RET +activity-poll-interval`（秒；这不是帧率） |
| 给别的慢操作也加上 | 用 `+with-activity "标签"` 包住那段代码 |
| 让某种新后台工作被**计数** | 有进程 owner 时接入 `+activity--owned-task-processes`；像 Eshell 命令队列这样由 buffer 持有的工作，用 `+activity-provider-functions` 提供快照。只想出现在进程板面上则**不需要改任何代码** |
| 接入没有 Emacs 子进程的异步工作 | `+activity-provider-functions` 返回缓存的 `+activity` 列表,`+activity-poll-functions` 异步更新快照;Noema 适配器是现成例子 |

| 改自动刷新快慢 | `M-x config-set RET +activity-board-refresh-interval`（板面里 `a` 开关，默认关） |
| 给板面加一个跳转按钮 | 往 `+activity-board-native-links`（原生）或 `+activity-board-config-links`（本配置）加一条 plist；命令不存在时按钮自动不显示 |

两条不要踩的线：

- **不要在 `+activity-mode-line-text` 里做任何扫描。** 它在每个窗口每次 redisplay
  都会跑，只能读 `+activity--count` 和 `+activity--frame-index` 两个缓存值。
- **不要靠进程名或命令行判断是不是任务。** 任务身份一律由已有的 owner 注册表认领，
  否则每加一个工具就要多一条正则。
- **不要把 `process-attributes` 放进渲染路径。** 它是每进程一次系统调用。现在只有两处
  调用它：`d` 的详情页，和某进程首次出现时取真实启动时间（之后缓存在弱键表里）。
- **Activity 的 ETAF 页继续用 `j/n` 下移、`k/p` 上移、`RET` 打开。**
  这些键在 `+activity-board-keys-mode-map` 中路由到 ETAF 焦点；停止类操作
  仍放在 `x`/`i`/`X`，不要占用导航键。其他 Aaron UI board 的映射不变。
- **不要在板面里重写原生管理器。** `list-processes` / `list-timers` / `list-threads` /
  `proced` / `memory-report` 各自更称职，板面只负责分组、动作和跳转。
- **ETAF 行以稳定 `:ref` 对应原进程或任务。** 快捷键从当前焦点取对象，
  不依赖文本属性；其他旧 board 继续遵守原来的行内映射规则。
- **provider 只读缓存,轮询走异步 API。** Noema 的 agent 状态由 ACP boundary 提供,
  Core task 由已有 `tasks:list` / `tasks:cancel` 接口提供,不要猜子进程命令行。

终端下没有图形界面，指示器自动降级为颜文字；`+activity-frame-sets` 里一个帧集的
`:frames` 字符串必须等宽，否则 mode line 每帧都会抖。

改动后运行 `make activity-test` 验证任务生命周期、Noema 快照、动画和 ETAF 键盘操作;
共享 board 的键盘回归也包含在 `make ui-test` 里。

## 改启动 Dashboard 的内容或顺序

启动画面的条目顺序在 `lisp/ui/theme/config.el` 的 `dashboard-startupify-list` 里；Agenda 卡片
（`+dashboard-insert-agenda`）排在最后，Roam 热力图（`+dashboard-insert-roam-heatmap`）
在 items 之前。每个条目都是普通的 insert 函数，居中交给 `+dashboard--center-lines`。

Agenda 卡片在插入阶段只读本机最近一次完整快照；Dashboard 可见时再异步请求 Noema
host。请求共用一次 15 秒超时，失败显示可点击的 `[retry]`，隐藏的 Dashboard 只标记
缓存过期。缓存文件写入用同目录临时文件原子替换；读取时禁用 Lisp reader 的求值。

## 新建交互界面或浮窗

新的 Emacs 自建交互页优先使用 ETAF View 和 ETAF UI 公开组件；在顶层 Component
的 `:setup` 中调用 `(aaron-ui-etaf-provide-theme)`，继承 Aaron 主题色，
并让浮窗边框与顶栏使用同一色板。普通 View 使用 `etaf-mount`，需要 EGFX
时调用 `aaron-ui-etaf-mount-graphics`。小型上下文界面通过 `aaron-ui-float-show-view`
打开，在 GUI 中取得独立浮窗；
TTY 入口要退回普通 buffer 或原生命令。用
`M-x aaron-ui-etaf-preview` 查看主题下的控件实例。设计规则和生命周期见
[elegant-ui.md](../design/elegant-ui.md)，实现范例见 [dev-guide.md](dev-guide.md) §10。

Dashboard 的 `[config]` 或 `config-dispatch` 的 `c` 打开原生 Config
Customize，编辑、校验和保存继续由官方 Custom 与 Config 后端承担。
`[docs]` 或菜单 `h` 打开 Emacs、Noema 与配置文档地图。文档浮窗中的
“Ask · 询问配置”通过现有 agent-shell → ACP 后端回答，输入和回复都在
minibuffer；模型在 Config 的 `+config-ask-model` 项修改。
`m` / `M-x config-manual-panel` 打开个人配置文档，`i` 打开 Emacs 官方
Info 手册。
`M-x aaron-ui-document-panel` 可阅读仓库中其他 Markdown 文档。

## 新建简单只读 dashboard / report / hub buffer

只需展示静态内容、使用 `special-mode` 风格的简单报告，可继续使用
`aaron-ui-board`，不要手工构建 face 和 insert 样板：

```elisp
(require 'aaron-ui-board)

(define-derived-mode +foo-mode aaron-ui-board-mode "Foo")

(defun +foo-refresh ()
  (interactive)
  (let ((inhibit-read-only t))
    (aaron-ui-board-render
     (lambda ()
       (aaron-ui-board-insert-page-header "Foo" :icon 'gear)
       (aaron-ui-board-insert-section "Details")
       (aaron-ui-board-insert-field "Key" "Value")
       (aaron-ui-board-insert-key-hints "Keys: g refresh  q quit")))))

(defun +foo ()
  (interactive)
  (with-current-buffer (get-buffer-create "*Foo*")
    (+foo-mode)
    (aaron-ui-board-set-header "Foo" 'gear)
    (setq-local aaron-ui-board-refresh-function #'+foo-refresh)
    (+foo-refresh))
  (pop-to-buffer "*Foo*"))
```

完整 API 见 [dev-guide.md](dev-guide.md) §10。

## 新建 transient dispatch 菜单

直接用 `transient-define-prefix` 即可。`aaron-ui-transient` 在启动时自动将 Kanagawa
palette 应用到所有 transient 共享 faces，**新菜单无需单独配色**。如需调整颜色，
修改 `lisp/core/aaron-ui/aaron-ui-transient.el` 中的 `aaron-ui-transient-apply-faces`
即可影响全部菜单。详见 [dev-guide.md](dev-guide.md) §11。
