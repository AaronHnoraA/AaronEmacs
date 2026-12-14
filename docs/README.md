# Emacs Docs

Documentation for the Emacs configuration. The documents are written in Chinese; this README stays in English so README files remain consistent across repos.

## How this directory is organized

This tree holds the documentation of both repositories: the Emacs configuration at the top level and Noema, which is maintained as its own repository in `site-lisp/noema/`, under [`noema/`](noema/). Both halves use the same categories. Every document is Markdown and lives in exactly one place, chosen by what it is:

| Directory | Contains | Rule |
| --- | --- | --- |
| `architecture.md` | The structure map | Layers, directories and boundaries; read it first. |
| `guide/` | How to use it | Current behaviour only. |
| `design/` | How it works now | Current behaviour only; no dates or change logs. Git log is the history. |
| `acceptance/` | What done means | Criteria, not evidence. |
| `ops/` | Maintenance and recovery | Current procedure only. |
| `records/` | Audits and studies, change logs, incidents, measurements, retired notes | Named `topic-YYYY-MM.md`, written once and not updated to follow later code. A record never overrides a structural doc. |
| `works/` | Projects in progress | One folder per project with a `README.md` workbench; third-party clones sit in its ignored `upstream/`. Never authoritative: settled results move into `design/` and `AGENT.md`, and the finished workbench moves to `records/`. |

A new document takes a slot in this map before it is written. Agents may write a document's body; adding a document or moving one between directories is a change to this map and is reviewed as one.

## Changing behaviour through the documents

A behaviour change or a bug fix starts in the owning `design/` document, not in a
prompt. The person settles the design there; an agent then reads the document and
implements it; tests and audits are checked against it. For that to work every
`design/` document is written with these sections (see
[window-lifecycle.md](design/window-lifecycle.md) for an example):

| Section | Holds |
| --- | --- |
| 范围 | What the document owns and what it leaves to others. |
| 模型 | The concepts and states, as the code implements them now. |
| 契约 | Numbered rules (`C1`, `C2`, …) that hold now and must keep holding. Numbers are stable; tests and commits cite them. |
| 实现位置 | Where each part lives in the code. |
| 已知差距 | Numbered gaps (`G1`, …): a rule that does not hold yet, or behaviour nobody has defined. A bug report is written here first. |
| 待定设计 | Questions only the person can decide. Once decided, the answer moves into 模型 and 契约. |

The loop:

1. **Record.** Describe the bug as a gap (`Gn`) in the owning document, or add the
   document if none owns the behaviour.
2. **Design.** The person answers the open questions and writes the target rules as
   contracts. An agent may draft, but the document must stay inside the person's
   model of the system.
3. **Implement.** An agent reads the document, changes the code to satisfy the
   contracts, and adds tests named after them.
4. **Close.** In the same commit the gap is deleted and its contract added; the
   document again describes what the code does.
5. **Audit.** An audit compares contracts with code and tests and is filed under
   `records/audits/`; findings go back to step 1.

Older design documents predate this structure and are converted when they are next
changed.

## Core Architecture

Yi 的应用分层、渲染选型与迁移顺序见 [架构总览](architecture.md#yi-的应用架构)。现有界面参见 [Aaron UI 契约](design/elegant-ui.md) 和 [Emacs UI 模板](../templates/emacs-ui/README.md)。

Pi 的会话所有权与工作流程见 [Pi 会话与项目助手](design/pi-sessions.md)，观察项（倒计时、hook、脚本）见 [Pi 的观察项](design/pi-watches.md)。

The [Remote framework](design/remote-framework.md) is the repository's core execution
model, not an SSH-only feature. Filesystem-, project-, process-, environment-,
LSP-, service-, and socket-aware development must use it from the start, with
the client represented as target `local` rather than a parallel local
implementation. [Remote parity](acceptance/remote-parity.md) defines completion, and
[the LSP workflow](design/lsp-workflow.md) applies the rule most strictly to
workspace roots, URIs, server placement, environments, watchers, helpers, and
channels.

# Emacs configuration

- [architecture.md](architecture.md) Structure map of this config and Noema: load order, layers, directory ownership, the Emacs ↔ Noema boundary, and where a change belongs.

## works/ — projects in progress

- [Emacs UI 技术栈迁移](works/emacs-ui-stack/README.md) 记录 EGFX + WebKit、Portal-Ghostty 的迁移步骤与切换验收。

- [agent-document-workspace](works/agent-document-workspace/README.md) Draft: document-driven tasks, a native Emacs sidebar, execution feedback and human review; [source study](works/agent-document-workspace/sources.md), [implementation plan](works/agent-document-workspace/implementation.md).
- [nocodb](works/nocodb/README.md) Study: NocoDB's database views, grid feel, two Markdown parsers, workflow expression engine and AI use-case routing against Noema, with a per-module Noema audit (full test results, a live host run, fixes and recorded gaps); adopted as `noema-attribute-view` and the CSV/Markdown table grid.
- [markdown-detail](works/markdown-detail/README.md) Study: Pele and AutumnMark against Noema Markdown details. [ETAF Markdown study](works/markdown-detail/etaf-md.md) covers the interface, parser, incremental rendering and the full component catalog.
- [Flutter 迁移清单](works/flutter-etaf-migration.md) 记录 AaronEmacs 的 ETAF 界面、依赖和迁移验收。
- [Agent Shell Flutter 聊天](works/agent-shell-flutter/README.md) 记录 Codex CLI 交互对照、聊天前端方案和切换条件。[实施计划](works/agent-shell-flutter/implementation.md)

The ignored upstream clones remain under `works/doom-template/upstream/` and `works/neo-emacs/upstream/` for reference.

## guide/ — how to use it

- [quick-start.md](guide/quick-start.md) First-time setup, system dependencies, fonts, path conventions, and bootstrap.
- [daily-usage.md](guide/daily-usage.md) Daily entry points, high-frequency keybindings, and leader-group layout.
- [documentation-center.md](guide/documentation-center.md) Reading map for this Emacs configuration, Noema, configuration settings, and the official Emacs manual.
- [settings-cookbook.md](guide/settings-cookbook.md) “I want to change X” guidance that tells you where each kind of change belongs.
- [dev-guide.md](guide/dev-guide.md) Programming, completion, LSP, debugging, terminals, remote work, browser integration, and AI.
- [pi-collaboration.md](guide/pi-collaboration.md) Agents working together in a Project: reaching Pi, leaving work for later, the task graph and what they cost.
- [project-guide.md](guide/project-guide.md) Project switching, project workbench flow, and how Treemacs / Perspective fit together.
- [research-notes-workflow.md](guide/research-notes-workflow.md) Division of labor between notes, Jupytext notebooks, Jupyter, and reusable source code.
- [workbench-tools.md](guide/workbench-tools.md) Adopted Xenodium editing, file, GitHub, Bazel, calendar, Org, and macOS workbenches, with keybindings and design boundaries.
- [publish-workflow.md](guide/publish-workflow.md) Personal site: where the hand-written pages live, the `make publish*` targets, the completeness/licence check, and the deploy path.

## design/ — how it works now

- [agent-management.md](design/agent-management.md) Emacs agent ownership, provider boundaries, session state, quiet notifications and the shared runtime/Noema adapter boundary.
- [module-system.md](design/module-system.md) The module system: `aaron!` declaration with Doom categories, load phases with Remote as the foundation layer, `modulep!`, the load ledger (hooks, advice, timers, keys, files per module), the doctor and policy checks, and the module board.
- [remote-framework.md](design/remote-framework.md) Core `/fs` identity plus target/pipeline/backend/session routing, process and channel APIs, compatibility boundaries, and current implementation gaps.
- [remote-files.md](design/remote-files.md) Temporary machines remembered under `var/`, and file transfer from inside Dired/Dirvish: rsync upload/download/sync through a pop-up chooser, with jobs in the activity board.
- [lsp-workflow.md](design/lsp-workflow.md) Language-server routing, Hub/Doctor tooling, and the maintenance model.
- [jupyter-workflow.md](design/jupyter-workflow.md) Kernel sources (kernelspec, `attach:`, remote Jupyter servers over HTTP(S)), protocol coverage, Remote routing rules, and the Jupyter Board.
- [jupyter-project-context.md](design/jupyter-project-context.md) How a kernel gets its project: the Remote target owns connection identity, the kernelspec owns execution settings.
- [emacs-gateway.md](design/emacs-gateway.md) `remote-gateway`, the loopback JSON-RPC/WebSocket control plane through which Lean, Noema and other processes reach Emacs.
- [config-management.md](design/config-management.md) Unified `config` registry: one front door (`config-get`/`config-set`, `M-x config-board`) to view, edit, live-apply, and persist every registered setting.
- [command-shell.md](design/command-shell.md) The command shell: eshell per target context, the `+eshell-run` / `+eshell-run-sync` automation API with queueing and results, and `SPC o s`.
- [local-variable-trust.md](design/local-variable-trust.md) File and directory local variable trust: default roots, one-time approval, and persistent project decisions.
- [latex-preview.md](design/latex-preview.md) In-buffer math preview: supported delimiters, the shared macro source Emacs and Noema both read, the doctor, and the troubleshooting order.
- [elegant-ui.md](design/elegant-ui.md) Aaron UI, the design tokens Emacs and Noema share, and where each side keeps its own styling.
- [modeline.md](design/modeline.md) Doom modeline state block, theme colors, and native input ownership.
- [window-lifecycle.md](design/window-lifecycle.md) Windows, buffers and closing: the shown/undisplayed/ended state machine, close actions as verbs, single-instance buffers, and what a window falls back to.
- [macos-boundary.md](design/macos-boundary.md) The boundary between Emacs and macOS: what Finder, drops and quit requests hand to Emacs, what Emacs hands to the system, and the one layer both cross.
- [neomacs-compat.md](design/neomacs-compat.md) Optional Neomacs startup trial: native modifiers with an older-build fallback, an isolated opt-in entry patch, and unverified native integrations. GNU Emacs remains the default.

## acceptance/ — what done means

- [remote-parity.md](acceptance/remote-parity.md) VS Code Remote-level acceptance matrix, current coverage, completion criteria, and staged roadmap.

## ops/ — maintenance and recovery

- [maintenance.md](ops/maintenance.md) Package management, lock workflow, state directories, cleanup, troubleshooting, and maintenance cadence.
- [migration.md](ops/migration.md) New-machine setup, restore workflow, and the migration lessons learned from this configuration.

## records/ — history

Dated and append-only. Read them for why something is the way it is, never for how it is now.

### records/audits/

- [open-math-harness-2026-11.md](records/audits/open-math-harness-2026-11.md) Open Math Harness 源码审计：数学工作完整周期对照、Lean 判定与 Ultramath 的翻译取舍、项目识别与记忆分层。
- [agent-task-isolation-2026-11.md](records/audits/agent-task-isolation-2026-11.md) Temporary ACP task isolation plan, regression evidence and live verification of unchanged ordinary-session defaults.
- [marginnote-acp-pi-2026-11.md](records/audits/marginnote-acp-pi-2026-11.md) Mac-only MarginNote workflow, checkpoint history, task setting verification and live Pi/service integration audit.
- [code-audit-2026-10.md](records/audits/code-audit-2026-10.md) Line and contract audit of the Emacs configuration: what was read, what was fixed, what stays open.
- [eca-hq-agent-management-2026-10.md](records/audits/eca-hq-agent-management-2026-10.md) Source audit of ECA, eca-emacs and agent-shell-hq against Emacs agent ownership, management, interaction and notification contracts.
- [agent-manager-lifecycle-2026-10.md](records/audits/agent-manager-lifecycle-2026-10.md) Direct Agent Manager, Aaron UI workspace grouping and popup integration, with restart, cancellation, recycling and callback lifetime verification.
- [agent-manager-workflow-2026-10.md](records/audits/agent-manager-workflow-2026-10.md) Unified management views and native chat preview, source groups including Noema/Pi, Emacs-owned retention, and real protocol/GUI workflow verification.
- [agent-project-pool-display-2026-10.md](records/audits/agent-project-pool-display-2026-10.md) Project-wide agent pools, window-owned placement and return, restart/resume races, and real multi-frame navigation audit.
- [echo-agent-management-2026-11.md](records/audits/echo-agent-management-2026-11.md) Source study of echo-agent with adopt/reject decisions; held queues, client exit, attention navigation, saved conversations and session changes.
- [agent-remote-performance-2026-11.md](records/audits/agent-remote-performance-2026-11.md) ACP placement and performance against VS Code's extension boundaries: shared local/SSH routing, startup lookup reuse, activity event costs, and Aaron-PC lifecycle verification.
- [terminal-remote-placement-2026-11.md](records/audits/terminal-remote-placement-2026-11.md) Portal/Ghostty, Web and Eshell placement: workspace ownership versus cwd, native PTY plans, client environment and lifecycle verification.
- [zcode-llm-wiki-agent-2026-11.md](records/audits/zcode-llm-wiki-agent-2026-11.md) Study of ZCode and Karpathy's LLM Wiki with adopt/reject decisions; filing replies into the Wiki, the Portal Wiki open fix, and the session-rewind gap.
- [zcode-llm-wiki-followup-2026-11.md](records/audits/zcode-llm-wiki-followup-2026-11.md) Follow-up source comparison: late permission decisions, native turn ownership, and the difference between document editing APIs and a source-ingest workflow.
- [sharpmd-agent-native-2026-11.md](records/audits/sharpmd-agent-native-2026-11.md) SharpMD 产品与源码学习：文档原处协作、Emacs 生命周期边界，以及命令入口、批注身份和看板选择的修复与验证。
- [doom-template-2026-10.md](records/audits/doom-template-2026-10.md) Completed Doom-template restructuring workbench.
- [doom-template-comparison-2026-10.md](records/audits/doom-template-comparison-2026-10.md) Source-by-source Doom audit and optional behavior differences.
- [entrypoint-audit-2026-10.md](records/audits/entrypoint-audit-2026-10.md) Current entry map, comparisons with Lunarymacs, Doom, Spacemacs and Prelude, and the ongoing command and lifecycle review.
- [jupyter-parity-audit-2026-09.md](records/audits/jupyter-parity-audit-2026-09.md) VS Code alignment register, filesystem placement distinctions, Aaron-PC live evidence, and remaining acceptance work.
- [neo-emacs-2026-10.md](records/audits/neo-emacs-2026-10.md) Completed neo-emacs workbench.
- [neo-emacs-inventory-2026-10.md](records/audits/neo-emacs-inventory-2026-10.md) Each neo-emacs item’s final disposition.
- [neo-emacs-structure-2026-10.md](records/audits/neo-emacs-structure-2026-10.md) Historical framework comparison and migration plan.
- [remote-io-review-2026-07.md](records/audits/remote-io-review-2026-07.md) `emacs-io` audit, adopted resource ideas, rejected ownership/POSIX shortcuts, and Remote performance criteria.

### records/migrations/

- [naming-migration-2026-10.md](records/migrations/naming-migration-2026-10.md) Lookup table from the old `init-*.el` files and `my/` symbols to the Doom-templated `lisp/CATEGORY/NAME/` modules and `+DOMAIN-` / `+DOMAIN/COMMAND` / `aaron-` names.

### records/measurements/

- [remote-performance-2026-09.md](records/measurements/remote-performance-2026-09.md) Reproducible local/SSH latency measurements, implemented optimizations, version boundary, and remaining gaps.

### records/retired/

- [neopyter-protocol-notes.md](records/retired/neopyter-protocol-notes.md) Historical: the Neopyter JupyterLab wire protocol. The client was removed; kept as reference only.

# Noema

Noema is developed in its own repository (`site-lisp/noema/`); its documentation lives here. Code-adjacent contracts stay in that repository: `AGENTS.md`, `CLAUDE.md`, `README.md` and `UPSTREAMS.md`.

- [noema/architecture.md](noema/architecture.md) Repository map: what each top-level directory owns and where a change belongs.

## noema/guide/ — how to use it

- [agenda.md](noema/guide/agenda.md) Noema `@@todo`/`@@project`/`@@clock` syntax, server agenda/project/clock view-model, repeaters, dependencies, and Web/Emacs entry points.
- [layout-usage.md](noema/guide/layout-usage.md) Noema 自由排版：使用指南
- [plugin-merge-usage.md](noema/guide/plugin-merge-usage.md) 表格、关联笔记、Agent 与中文输入
- [research-workflow.md](noema/guide/research-workflow.md) Guided research workflow
- [snippets-and-jumps.md](noema/guide/snippets-and-jumps.md) Snippets and Cmd+[ / ] navigation
- [vim.md](noema/guide/vim.md) Noema 编辑器的 Vim 按键

## noema/design/ — how it works now

- [agent-context.md](noema/design/agent-context.md) Noema Agent 上下文管理：普通会话引用、研究 Run 冻结输入、预算、记忆、换代与回执契约。
- [agenda-dsl.md](noema/design/agenda-dsl.md) Agenda / Planning DSL
- [capabilities.md](noema/design/capabilities.md) Project Skills and MCP capabilities
- [codex-session-lifecycle.md](noema/design/codex-session-lifecycle.md) ACP session reuse, Codex Remote ownership limits, and the optional mobile-to-Noema message bridge.
- [current-architecture.md](noema/design/current-architecture.md) Noema 当前架构
- [elisp-api.md](noema/design/elisp-api.md) Noema semantic Emacs Lisp API
- [hy-memory.md](noema/design/hy-memory.md) Noema 自动记忆
- [comments.md](noema/design/comments.md) 批注即任务：选中文字的锚点、文件夹旁的批注日志、光标处弹出的卡片、交给 Agent 与 Agenda（C80）
- [interaction-plan.md](noema/design/interaction-plan.md) Noema composition and writing plan
- [latex-export-style.md](noema/design/latex-export-style.md) Noema LaTeX Export — Style Contract
- [magent-runtime.md](noema/design/magent-runtime.md) Noema + internalized Magent runtime
- [mcp.md](noema/design/mcp.md) Noema MCP
- [marginnote-agent-bridge.md](noema/design/marginnote-agent-bridge.md) MarginNote 官方 Bridge 优先的双端 agent 通道，与原生插件 JavaScript 执行接口。
- [rendered-constructs.md](noema/design/rendered-constructs.md) 渲染组件（Rendered Constructs）统一架构
- [pi-collaboration-2026-11.md](records/audits/pi-collaboration-2026-11.md) Pi 协作与观察项的设计收敛、实测问题和占用数字（记录）。
- [math-exploration.md](noema/design/math-exploration.md) 数学探索与 Lean 判定：冻结陈述协议、Markdown 笔记本的并行探索、裁判回路与监督契约。
- [project-graph.md](noema/design/project-graph.md) 项目任务图谱：`.agent/tasks/` 的数据、规则由代码执行的契约、Skill pack 与只读页面。
- [research-synthesis.md](noema/design/research-synthesis.md) Research synthesis and Proposals
- [scroll-ownership.md](noema/design/scroll-ownership.md) 视口归属：滚动只有一个主人
- [snippet-catalog.md](noema/design/snippet-catalog.md) Snippet catalog and upstream synchronization
- [syntax.md](noema/design/syntax.md) Noema source syntax: every form, its parser and its spec
- [wiki-workspace.md](noema/design/wiki-workspace.md) Noema Wiki workspace

## noema/records/ — history

### noema/records/audits/

- [adjustable-media-layout-study-2026-10.md](noema/records/audits/adjustable-media-layout-study-2026-10.md) Adjustable Media layout study
- [agenda-org-integration-study-2026-09.md](noema/records/audits/agenda-org-integration-study-2026-09.md) Org Agenda UI reuse over native Markdown/WorkNode data, project-scoped indexing, and explicit Apple global attention; includes an isolated prototype.
- [agent-fleet-noema-audit-2026-10.md](noema/records/audits/agent-fleet-noema-audit-2026-10.md) Source-linked review of the Herdr-based Agent Fleet: why it is not merged (second agent runtime, local-only socket, screen-detected state), and the worktree-isolated session and persistent parallel-attempt plan absorbed into Noema.
- [agent-workflow-landscape-audit-2026-10.md](noema/records/audits/agent-workflow-landscape-audit-2026-10.md) Source-linked shortlist across agent sessions, human collaboration, durable DAG workflows, autonomous research, and software agents.
- [capability-architecture-report-2026-09.md](noema/records/audits/capability-architecture-report-2026-09.md) Semantic API and capability architecture report
- [cherry-markdown-interaction-study-2026-07.md](noema/records/audits/cherry-markdown-interaction-study-2026-07.md) Cherry Markdown interaction study
- [classic-workflow-dag-noema-audit-2026-10.md](noema/records/audits/classic-workflow-dag-noema-audit-2026-10.md) Classic workflow lessons for dependency convergence, incomplete outputs, result staleness, and verifiable completion; includes the recent-event window fix.
- [emacs-vibe-package-2-noema-audit-2026-10.md](noema/records/audits/emacs-vibe-package-2-noema-audit-2026-10.md) Source-linked review of conversation trees, temporary forks, Typst preview, and native Jupyter; includes the Noema Agent integration.
- [git-ui-audit-2026-08.md](noema/records/audits/git-ui-audit-2026-08.md) 版本控制 UI 审计（2026-08-30）
- [langgraph-openhands-letta-noema-audit-2026-10.md](noema/records/audits/langgraph-openhands-letta-noema-audit-2026-10.md) Source-linked review of checkpoint versions, event/context views, subagent handoff, and memory isolation.
- [lexora-orca-noema-audit-2026-10.md](noema/records/audits/lexora-orca-noema-audit-2026-10.md) Feature-by-feature source review, Noema upgrade decisions, and permission-boundary fixes.
- [markdown-editors-line-audit-2026-10.md](noema/records/audits/markdown-editors-line-audit-2026-10.md) Marker / MarkText / files.md 逐文件行号清单（2026-10）
- [markdown-editors-noema-audit-2026-10.md](noema/records/audits/markdown-editors-noema-audit-2026-10.md) Source-linked comparison of three Markdown editors with Noema: merged format toggles, CJK emphasis, context-aware paste, code-block input, word-sized undo, range-selection rendering, CRLF save and save retry; with a [per-file line inventory](noema/records/audits/markdown-editors-line-audit-2026-10.md).
- [marker-marktext-filesmd-study-2026-10.md](noema/records/audits/marker-marktext-filesmd-study-2026-10.md) Marker / MarkText / files.md editor study (round 2)
- [marginnote-plugin-audit-2026-11.md](noema/records/audits/marginnote-plugin-audit-2026-11.md) Noema 的 MarginNote 通道安全、重试、安装包和双端能力审计；包含图文定位到独立批注的 skill 验证。
- [markwright-line-audit-2026-09.md](noema/records/audits/markwright-line-audit-2026-09.md) MarkWright 固定提交的逐文件行号清单
- [markwright-noema-audit-2026-09.md](noema/records/audits/markwright-noema-audit-2026-09.md) Source-linked comparison of MarkWright with the Noema editor: merged slash-menu, inline HTML and print details; rendering, CSS, theme and lifecycle findings; with a [per-file line inventory](noema/records/audits/markwright-line-audit-2026-09.md).
- [mediawiki-roam-ux-audit-2026-10.md](noema/records/audits/mediawiki-roam-ux-audit-2026-10.md) Noema Wiki / Roam 创建与管理交互审计（对照 MediaWiki）
- [mellos-thirdspace-noema-audit-2026-10.md](noema/records/audits/mellos-thirdspace-noema-audit-2026-10.md) What remains to absorb from Mellos after the 2026-09-21 pass (whole-graph reads, affected consumers, verified baselines, ready frontier) and which ThirdSpace vault ideas fit Noema (agent routing contract, inbox default, report-only meta diagnostics).
- [noema-agenda-navigation-2026-11.md](noema/records/audits/noema-agenda-navigation-2026-11.md) Agenda 返回 Markdown 窗口、任务定位与异步取消的修复和验收边界。
- [noema-agent-upstream-audit-2026-09.md](noema/records/audits/noema-agent-upstream-audit-2026-09.md) agent-shell / ACP audit and the move to package-managed upstreams, with the 2026-09-26 upgrade.
- [noema-audit-2026-06.md](noema/records/audits/noema-audit-2026-06.md) Noema 审计报告 (2026-06)
- [noema-audit-2026-07.md](noema/records/audits/noema-audit-2026-07.md) Noema 全面工程审计
- [noema-xwidget-audit-2026-06.md](noema/records/audits/noema-xwidget-audit-2026-06.md) Full-chain stability, HCI, and security audit of the Emacs ↔ xwidget ↔ noema bridge.
- [org-roam-study-2026-08.md](noema/records/audits/org-roam-study-2026-08.md) org-roam and org-roam-ui architecture study
- [overleaf-source-editor-study-2026-07.md](noema/records/audits/overleaf-source-editor-study-2026-07.md) Overleaf Source Editor 架构审读与 Noema 迁移矩阵
- [planweave-trace-canvas-audit-2026-11.md](noema/records/audits/planweave-trace-canvas-audit-2026-11.md) PlanWeave and Trace Canvas against real Noema data: what the project task graph adopted, improved and rejected.
- [pisper-agent-lifecycle-study-2026-09.md](noema/records/audits/pisper-agent-lifecycle-study-2026-09.md) Pisper study for Noema: agent management and interaction
- [siyuan-merge-audit-2026-08.md](noema/records/audits/siyuan-merge-audit-2026-08.md) 思源 → Noema：全量代码研判（值得 merge 的功能 / 特性 / 优化）
- [typora-syntax-survey-2026-07.md](noema/records/audits/typora-syntax-survey-2026-07.md) Typora 语法特性调研
- [vibemux-noema-audit-2026-10.md](noema/records/audits/vibemux-noema-audit-2026-10.md) Source-linked comparison of both Vibemux projects with Noema's Agent sessions, attention, recovery, and permission model.
- [zditor-interaction-study-2026-07.md](noema/records/audits/zditor-interaction-study-2026-07.md) Zditor interaction study for Noema

### noema/records/changes/

- [agenda-implementation-2026-09.md](noema/records/changes/agenda-implementation-2026-09.md) Noema Agenda 实装记录
- [perf-memory-upgrade-2026-07.md](noema/records/changes/perf-memory-upgrade-2026-07.md) Noema 性能 / 内存 / 页面清退升级
- [product-upgrade-2026-09.md](noema/records/changes/product-upgrade-2026-09.md) Noema product logic and 2026-09-25 upgrade

### noema/records/incidents/

- [noema-run-completion-2026-09.md](noema/records/incidents/noema-run-completion-2026-09.md) When an Agent Run counts as finished, model selection at session start, and derived Run state.
- [opencode-acp-recovery-2026-09.md](noema/records/incidents/opencode-acp-recovery-2026-09.md) The OpenCode ACP prompt-stage regression and how it was worked around.

## Working files

- [agent.md](agent.md) Prompt for the docs Q&A agent (`+agent-interaction-docs`, `lisp/tools/agent/interaction-docs.el`); it reads this directory to answer questions about the config.
- [TODO.md](TODO.md) Collected feature ideas and bugs waiting to be handled together.

## Shortest Path

- Want to install it: [quick-start.md](guide/quick-start.md)
- Want keybindings: [daily-usage.md](guide/daily-usage.md)
- Want Noema tasks/agenda: [agenda.md](noema/guide/agenda.md)
- Want to change behavior: [settings-cookbook.md](guide/settings-cookbook.md)
- Want the project workflow: [project-guide.md](guide/project-guide.md)
- Want math preview behaviour or a formula that will not render: [latex-preview.md](design/latex-preview.md)
- Want programming / LSP / remote details: [dev-guide.md](guide/dev-guide.md)
- Want maintenance and lock/state guidance: [maintenance.md](ops/maintenance.md)
- Running on Neomacs instead of GNU Emacs: [neomacs-compat.md](design/neomacs-compat.md)
- Want Noema's editor, agenda or capabilities: [noema/architecture.md](noema/architecture.md), then the matching `noema/design/` doc
