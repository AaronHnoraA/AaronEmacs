# Agent Shell Flutter 原型记录

本文保留旧渲染器的设计和性能基线。现行入口见 [Agent Shell WebView](../agent-shell-webview.md)。

Agent Shell 的图形入口默认打开 Flutter 会话。TTY 和 Flutter Canvas 不可用时显示原生文本会话。

AaronEmacs 逐步移除所有 ETAF 依赖。Agent Shell 按日常主力界面验收，以开源 Codex CLI 的外观、交互和反馈速度为参照。会话、工具调用、权限请求、队列、历史和远程路由继续使用现有 Agent Shell 与 ACP 接口。其他界面的替换顺序见 [Flutter 迁移清单](../flutter-etaf-migration.md)。

## 界面

界面以 Codex CLI 的单列对话和淡色提示块为主。新会话可展开 Agent Shell 在启用欢迎信息时提供的 Codex 或 Claude 标识，原生输入区显示独立的 `❯`。参考 dsh-emacs 的工具行，用小状态点和文字区分待运行、运行中、完成及失败。详情展开后使用低对比度的代码底色。

Flutter 界面复用 Aaron 的 Wave、Dragon 和 Lotus 语义色。顶部的代理、模型、推理强度和模式沿用 Agent Shell 的段落与原生 macOS 菜单。窄窗优先显示代理、模式、历史入口和输入操作。正文、次要标签、链接和审批文字随背景保持对比度，细状态点同时有文字提示。单列阅读面沿左侧对齐，窄窗优先缩短目录和模型名，保留连接、待审批和队列状态。原生输入保留中文输入与编辑键位，Flutter 文本可在浅色和深色主题下独立检查。 [dsh-emacs 样式](https://github.com/vritser/dsh-emacs/blob/main/docs/ui-styling.md) · [Apple Design skill](https://github.com/dickwu/apple-design-skill) · [Apple HIG 色彩](https://developer.apple.com/design/human-interface-guidelines/color) · [Apple HIG 布局](https://developer.apple.com/design/human-interface-guidelines/layout)

```text
╭─ Agent Shell ── Codex · gpt-6 · ~/project ─╮
│                                            │
│ › 检查渲染链路，先看滚动和长输出。          │
│                                            │
│   ▸ Explored 2 files · Ran 1 command       │
│                                            │
│ • 已定位绘制开销。旧记录在每次更新时也会…  │
│                                            │
│   ⠋ Working                               │
│                                            │
│ › 我还能在这一轮继续输入。                  │
│   Enter 追加 · Tab 排队 · Esc 停止 · 1 排队 │
╰────────────────────────────────────────────╯
```

图中的快捷键属于 Codex 键位方案。聊天进入后直接可写。活动结束后保留结果和展开入口；正文静默时显示单行等待状态。向上阅读时维持当前阅读位置，底部显示「回到最新」和未读数量。审批或问答在输入区上方显示请求对象和选项，保留未发送的草稿。

| Codex CLI 参照 | Agent Shell 对应行为 |
| --- | --- |
| 已提交的历史单元和可变活动尾部 | 用户回合、回复、计划、思考摘要及工具用稳定 ID。追加只改变活动尾部。工具完成时在原位置更新。 |
| 底部输入区、提示行、候选浮层 | 多行输入固定在底部。斜杠命令和文件候选在输入旁打开。打开和关闭浮层都保留输入内容、选择与光标。 |
| 审批选择和问题交互 | 使用后端请求和选项 ID。可以阅读路径、命令和 diff，再选择本次允许、拒绝或当前请求实际提供的选项。 |
| 回看、召回、排队与追加指令 | 支持末尾跟随、独立历史阅读、草稿历史搜索、运行中排队和 steer。模型、模式、恢复和工具功能根据提供商能力显示。 |

[Codex 聊天视图](https://github.com/openai/codex/blob/main/codex-rs/tui/src/chatwidget.rs) · [历史单元](https://github.com/openai/codex/blob/main/codex-rs/tui/src/history_cell/mod.rs) · [输入区](https://github.com/openai/codex/blob/main/codex-rs/tui/src/bottom_pane/chat_composer.rs) · [审批浮层](https://github.com/openai/codex/blob/main/codex-rs/tui/src/bottom_pane/approval_overlay.rs)

## 输入与焦点

Flutter 正文固定在 Emacs 窗格上部，底部是当前 buffer 的可编辑区域。它与原生 Agent Shell 共享提示词文本，保留 Cocoa 输入法、Evil、补全、选区和撤销。输入区预留三行，窗口过小时按可用高度缩减，长草稿可在输入区内滚动。用 Emacs 的原生命令上下或左右分屏时，两个窗格继续显示同一个 buffer，正文视图按各自窗口的尺寸渲染。切到另一个会话只替换选中的窗格。无图形会话使用原生 Agent Shell 文本入口。

底部工具栏和原生输入区共用背景。运行状态和计时显示在工具栏内，隐藏窗格时暂停计时刷新。`Cmd-C` 复制聊天正文或草稿中的选区。`Cmd-W` 使用 Emacs 的关窗格动作，`Cmd-Shift-W` 在 Perspective 里选中聊天后执行 Agent Shell 的会话关闭确认。

| 场景 | Codex 键位方案 | Aaron 键位方案 |
| --- | --- | --- |
| 编辑草稿 | `Shift+Enter` 或 `C-j` 换行，保留 Markdown 列表续写 | `RET` 或 `S-RET` 换行 |
| 空闲提交 | `Enter` 提交 | `Cmd+Enter` 或 `Cmd+Shift+Enter` 提交 |
| 回合运行中提交 | `Enter` 追加指令，编辑状态下图形 `<tab>` 排队 | `Cmd+Enter` 追加指令，`Cmd+Shift+Enter` 排队 |
| 无法追加指令 | 复用现有提交策略，提示行明确显示排队 | 同左 |
| 已打开候选或审批 | 候选先消费导航和确认。审批需要显式选择后端提供的决定。 | 同左 |

Flutter 默认使用 Aaron 键位，Codex 键位可在会话中显式开启。底栏随生效的键位和提供商能力更新。两套键位都保留 `Cmd+Enter` 及 `Cmd+Shift+Enter`。发送前先交还输入法和补全。正在输入的标记文本、被遮住的草稿和会话恢复中的草稿都不能触发发送。操作失败时保留草稿。提交结果关联当前会话和草稿版本，迟到的结果不能清掉后来输入的文字。

Aaron 键位的 `Tab` 保留缩进或补全。Codex 键位只有在可以区分图形 `<tab>` 和 `C-i`、Evil Insert 态、无补全和无预编辑且当前不需列表缩进时，才把 `<tab>` 用于排队。Evil Insert 中的 `Esc` 先回 Normal。停止回合仍可用 `C-c C-c`，提示栏显示真实的停止键。首行命令前缀触发 `/`，行首或空白后的 `@` 触发文件候选，远端候选的等待不阻塞键入。普通上下移动先跨草稿的视觉行，到首尾时才翻历史，退出历史时恢复原草稿。

键盘输入默认交给当前窗格底部的编辑区。正文滚动、复制和展开都无需移走编辑焦点。帮助、输入法和补全先处理自己的退出键。审批与问答到达时显示常驻提示，不自动取得键盘焦点。只有显式进入卡片后，审批才接收确认键。请求按到达顺序显示并标记当前项和总数，提交后以请求 ID 锁定，直到收到结果。折叠卡片仍保留未决提示；阻塞中的提交或 steer 明确提示处理现有请求。同一会话的两个聊天视图共享草稿、队列和待决请求，各自保存滚动、选区和展开状态。已有的提交、选项应答、停机和窗口命令保持可调用。 [现有输入契约 C53、C56](../../design/agent-management.md#契约)

待发队列在草稿上方预览并可进入现有队列编辑。输入和排队不改变上方阅读位置。主动滚回末尾、点击「回到最新」或成功发出新回合使当前视图恢复跟随，其他视图的阅读位置保持。

## 数据与发布

`+agent-view-present` 仍是聊天入口。Flutter 聊天使用现有 Aaron Flutter bundle 及能力协商，在本地聊天适配层维护 `chat/*` 能力。会话级订阅接收标准 ACP 事件，连接时从会话投影读取近期内容和待决项。用于构建批次的 ID、增量序号和视图世代只存在于呈现层。Flutter 侧按视图保存滚动锚点、展开状态和布局缓存。

首次挂载读取原生对话的近期片段。活跃正文按稳定单元 ID 发送追加的字符和基础修订号，慢视图只补发它落后的行。Flutter 保留历史单元的 Widget 和滚动锚点，流式更新单独刷新正文。移出近期列表的记录批量写入临时历史，由视图按页读取。原生输入窗口处理运行中的动画，因此静默等待期间无需刷新 Flutter 帧。宿主支持共享像素缓冲的对照测试，在 ACK 之前保留已经发布的像素。当前默认保留原有文件传输。

沿用现有 Markdown、Remote 文件和媒体入口验证代码围栏、表格、公式、链接、附件、复制和选择。Markdown 块外壳可以随 Flutter 替换，原文、文件路径和 diff 仍取自归属会话。工具操作和审批用请求 ID 在 Emacs 侧核验当前状态，两个窗格不能对同一请求重复作答。架构参照 [Codex 增量流](https://github.com/openai/codex/blob/main/codex-rs/tui/src/streaming/mod.rs) 和 [Flutter-Canvas 协议](../../../site-lisp/webview-canvas/docs/protocol.md)。

## 切换与验收

1. 先跑 Flutter 正文与配对原生输入窗口原型。确认关闭、分屏、缩放、长句拼音预编辑、候选框锚定、Evil 撤销和重做。用户正在用 Enter 或数字上屏时，注入一个待决审批，确认键仍由输入法接收。
2. 以现有 ACP fixture 跑完整的发送、流式回复、活动、工具详情、审批、问答、队列、停止与恢复。连同历史、媒体、Remote 和现有调用入口验证兼容。
3. 用同一事件回放比较 ETAF 与 Flutter。记录事件到像素发布及图形可见的 p50/p95、最大停顿、帧构建和上传时间、全量与增量载荷字节。测试不同历史长度、超长单条回复、详细工具输出和双窗格。分开记录程序内呈现信号与实际屏幕观察。
4. 在 Retina 图形实例验证窄/宽、浅/深主题，输入法、剪贴板、键盘、鼠标和触控板。AGY 复看图形产物和交互录屏。上线判断同时使用视觉走查、回归测试和与 ETAF 对照的实测。
5. 同入口启用 Flutter 后，以原生 Agent Shell 文本视图覆盖 TTY 和 Flutter 不可用时的使用。确认无入口加载 ETAF 聊天，再清除其兼容路径。其他 ETAF 依赖按迁移清单逐项清除。

## 当前基线

- Apple Silicon 的 Aaron 面板构建生成 Flutter release AOT 快照。Agent Shell 正常入口优先启动配套的 release 宿主。Flutter 用 Impeller 和 Metal 光栅化，按需出帧，活动时最高 60 FPS。共享帧传输按 ACK 合并过时帧。Aaron 的本地 EGFX 模块对映射的 BGRA 帧直接执行 Metal 拷贝。
- 同机 2× Retina 回放含 160 条历史、48 次流式更新和 48 次往返滚动。3572×1880 的已安装 release 入口，流式与滚动的 p50/p95 分别为 11.9/15.6 ms 和 7.5/10.0 ms。旧软件宿主的两项 p95 为 60.6 和 59.7 ms。3540×2032 的原生 Agent Shell 对照为 18.6 和 15.4 ms。Flutter 计至 EGFX 接收帧，原生计至 Emacs redisplay 返回。两者均未采集屏幕扫描输出。
- 同一回放里，macOS 的进程磁盘计数显示旧宿主写入约 11.0 GB，新宿主为 0。Emacs 与 Flutter 宿主的进程归属能耗估算合计从约 17.6 J 降到 0.43 J。该计数不含 WindowServer 和其他进程，无法替代整机功耗测量。稳定空闲 5 秒和运行中无新正文的 1.35 秒采样均提交了 0 帧。
- 已安装入口通过 5,000 条历史回放，载入、近期窗口、旧历史分页和流式更新均完成。流式 p95 为 14.2 ms，滚动为 22.8 ms。相同条数的原生隔离对照在初始构造 94 秒后仍占用一个 CPU 核心，测试于该点停止，未取得原生长会话的延迟样本。
- 计时器仍在 Emacs 状态行时，空闲专项回放每种状态采样 8 秒。静止、等待输出与隐藏三种状态都提交了 0 个 Flutter 帧。当前版在 Flutter 工具栏显示计时，仅在窗格可见且运行中时每秒刷新一次。
- AppKit 窗口移出屏幕的隔离测试触发了 Flutter 暂停。隐藏后当前帧文件被回收，后台写入的 24 条消息继续更新 Emacs 中的会话。重新显示时，Flutter 补到最新修订且运行计时延续。
- Cocoa fixture 覆盖鼠标拖选中文、普通入口投影、原生菜单路由、字体缩放、贴图引用、权限和问答。空闲和没有新正文的运行状态各采样 1.35 秒，Flutter 没有额外提交帧。
- GNU Emacs 32.0.50，现有 [Agent Shell UX 回归](../../../test/init-agent-shell-ux-tests.el) 26 项通过。
- `make agent-remote-test` 47 项通过，Metal 选区测试在批处理模式跳过。隔离的 Cocoa Emacs 默认走了 ETAF 文本回退。指向现有本地 EGFX 构建并确认 Metal 启用后，同一选区用例通过，覆盖中文拖选、复制和字号缩放。
- [Markdown 微基准](../../../test/agent-shell-render-benchmark.el) 每个样本 82 次追加。16、256 和 1024 个历史块的 p95 分别为 0.331、0.323 和 0.377 ms。这个结果只覆盖原生 Markdown 追加和渲染函数，端点与 Flutter 帧测试不同。
- Cocoa Flutter fixture 验证了右侧 dock 的真实 ACP 启动、原生草稿提交、中文回复出帧、审批去重、问答、双视图共享草稿和先后关闭时保留后端会话。
- 1546×1672、2× 缩放的 Flutter Canvas 逐个回放 24 个短正文增量。40 ms 合并下事件到 EGFX 帧提交 p50 87.22 ms、p95 93.10 ms。16 ms 合并下分别为 66.08 ms、93.98 ms。中位数下降，尾部延迟仍在约 94 ms。这组数据没有采样屏幕扫描输出或输入法。
- 同一增量序列的 ETAF Metal 参考运行，事件到场景刷新计数的 p95 为 72.59 ms。两边记录的渲染信号不同，尚需用统一的出屏端点和更长回放比较。
- 按 Wave、Dragon、Lotus 的生效 RGB 计算，主要文字、次要文字、强调文字、审批文字和提示块正文对比度均达到 4.5∶1。Wave 与 Lotus 分别在 Cocoa 中输出了可检查的窄窗截图。

## AGY 审阅

输入区和运行状态复审 `agent-4354-1` 给出 **APPROVE**。AGY 核对了合成运行态与空闲态的工具栏、原生输入区底色及文本对齐。

单窗格输入和双会话分屏复审 `agent-87837-1` 给出 **APPROVE**。审阅使用 Cocoa Emacs 双窗截图，数据来自本地模拟 ACP，覆盖窗格边界、输入区与工具栏的对齐和左右边距。

滚动控制复审 `agent-67661-1` 给出 **APPROVE**。AGY 检查了贴底和翻阅旧消息的两张合成会话截图。翻阅时的 `↓ Latest` 位于原有工具栏，正文区域高度和发送控件位置保持一致。

本轮复审 `agent-15978-4` 给出 **APPROVE**。验收图覆盖 370 pt 侧栏的完整代理名和模式、模型省略号、双行输入控制、工具行对齐和中英字形。

Emacs ACP 请求 `agent-73826-1` 以 `end_turn` 完成，Gemini 4 Carbon 给出 **APPROVE WITH CHANGES**。已采纳的修改包括配对原生窗口、默认 Aaron 键位、审批显式切焦及去重、会话级稳定单元 ID 与双向滚动锚点。原型需实测中文预编辑、配对窗口和真实焦点。视觉复审使用图形原型。

审批一律由用户显式切焦，未采纳 AGY 建议的空闲时自动切焦和计时保护。Evil 退出和停止回合继续由各自的键位处理。AGY 提议的 16 ms 键入延迟记作性能观察目标。以同机、同帧率的原生输入和 ETAF 基线对照报告实测，再据此判断是否适合替换。

AGY 首次看图要求弱化顶栏次要信息并补齐待审批画面。重新截取实际挂起帧并显示 `C-c C-a` 指引后，复审请求 `agent-85311-2` 给出 **PREVIEW APPROVE**。复审范围是 Flutter 对话区截图。

按 Codex CLI 主导、dsh-emacs 工具状态和 Apple HIG 对比度的方向调色后，AGY 用 Wave 深色与 Lotus 浅色窄窗实拍复审，请求 `agent-92041-1` 给出 **PREVIEW APPROVE**。文字对比度用本地配色值另行计算；素材未包含原生输入区。
