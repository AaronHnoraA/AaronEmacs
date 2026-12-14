# AaronEmacs 的 ETAF 迁移

下方迁移前依赖盘点基于 AaronEmacs 的 `9c6af0be`。文件路径相对于 AaronEmacs 根目录。
独立框架提供 Canvas 宿主与 Flutter 通道，业务适配与入口在 AaronEmacs 内实现。
框架通过 EGFX 呈现 Flutter 帧，默认使用 EGFX 的原生 GPU 后端，回退到
EGFX 的 Emacs Native Canvas 后端。Flutter Engine 当前使用软件光栅化。
目前图形 Agent Shell、队列、会话管理器及文档阅读器使用 Flutter。
Agent Shell 的草稿、历史、监控和 RaTeX 公式预览由 Emacs 原生界面承载。

本机的旧包、归档缓存和编译缓存移至
`var/emacs-flutter/etaf-retirement.s20chasn/`。隔离包目录和清理后的日常配置
均已启动验证。

## 迁移顺序

退役按可独立测试的入口推进。文档沿用 Flutter 读者，无法使用图形后端时打开
原生只读文档。历史保留分页、原文和恢复命令。监控保留采样、任务操作和隐藏时
停止计时器的契约。RaTeX 继续使用原生编辑缓冲区和标准 posframe。

- [x] 切换文档、历史、监控和公式预览的运行时入口。
- [x] 通过现有命令验收 Flutter 会话窗口和原生聊天回退，移除旧聊天分支。
- [x] 移除包归档、锁文件项目及专用实现，更新模板和验收用例。
- [x] 在排除 ETAF 安装路径的进程中检查启动和日常入口，再清理本机旧包。

| 顺序 | 迁移前入口及依赖 | 迁移目标 |
| --- | --- | --- |
| 1. Agent 队列 | `lisp/tools/agent/queue.el`，ETAF 列表、行焦点与按钮。 | 可作为小型验证应用。验证选中行、键盘操作、重排、编辑、暂停、恢复、发送与关闭。继续调用原有的队列命令。 |
| 2. 管理器、活动与性能 | `lisp/tools/agent/manager.el`、`lisp/tools/agent/ui.el`、`lisp/core/aaron-ui/aaron-ui-{activity,performance}.el`、`lisp/config/performance/config.el`、`lisp/ui/activity/config.el`。 | 会话列表、筛选、项目切换、详情、用量、监控页签、后台任务与回到原窗格。沿用共享 Agent 状态和监控数据。 |
| 3. 文档、历史预览与浮窗 | `lisp/core/aaron-ui/aaron-ui-docs.el`、`lisp/tools/agent/history-ui.el`、`lisp/core/aaron-ui/aaron-ui-float.el` 使用 ETAF Doc、Runtime 或 Posframe。`site-lisp/ratex.el/lisp/ratex-render.el` 也使用 ETAF Posframe。 | Markdown 目录、锚点、链接、回退与历史分页。Flutter 负责内容，Emacs 接管浮窗的打开、锚定、焦点、隐藏和释放，包括目前通过 ETAF 子帧池承载的普通 buffer 和 RaTeX 公式预览。 |
| 4. Agent Shell | `lisp/tools/agent/gpu-chat.el` 及 `aaron-ui-etaf-{code,inline,scroll,selection}.el`，另有 `lisp/tools/agent/acp.el` 的显示接入。 | Flutter 显示消息、Markdown、工具和审批状态。保留真实的 Emacs 草稿缓冲区、中文输入法、补全和键位。验证流式追加、稳定滚动锚点、历史恢复、复制、附件、公式、文件链接、审批及同一会话的多个窗格。 |
| 5. 剩余基础设施 | `lisp/core/aaron-ui/aaron-ui-etaf.el`、`aaron-ui-starter.el`、`lisp/ui/theme/config.el`、`lisp/core/aaron-patches.el`、模板、测试和配置文档。 | 颜色继续来自 Aaron 色板，向 Flutter 传主题值。各入口都切换后，重新盘点 ETAF、ETAF UI、ETAF Doc、ETAF Posframe 和 EGFX 的直接调用、包注册、补丁和锁。独立使用 EGFX 的消费者需要单独核对。 |

Agent Shell 的 ACP 客户端、执行 buffer、会话持久化、Remote 路由和 Noema
的调用留在原有业务模块。界面继续从这些模块读取状态、调用同一批操作。TTY 或
无 Canvas 的配置最终走应用的原生 Emacs 文本入口。

## 一体化验收

- Cocoa 用例通过 ace-window 切到 Flutter 正文，确认原生草稿也可选中。
  该用例同时覆盖 Dired 打开真实文件、Evil 在草稿进入 Insert、Magit 从 Flutter
  正文确定正确的 Git 根目录，以及关闭会话时保留旁边的编辑窗口。
- 真实 ACP 聊天用例覆盖原生草稿、中文文本提交、默认字体取值、局部缩放同步和审批回合。
- Cocoa 队列用例使用真实 ACP，覆盖队列重排、管理器入口、恢复发送、回到源窗口和审批导航。
- `make ui-test` 通过 435 项，跳过 6 项需要图形会话的用例。`make activity-test`、
  `make performance-test` 和 `make latex-preview-test` 分别通过 37、8 和 91 项。
- 皮卡丘使用 Emacs 原生 XPM，缓存显示字符串。固定时钟模拟的 120 帧触发
  1 次任务扫描，优化前触发 120 次。电池功耗未测量。
