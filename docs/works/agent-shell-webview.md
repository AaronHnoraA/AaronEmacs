# Agent Shell WebView

图形入口通过 `+agent-view-present` 挂载 EGFX WebView。TTY 或原生后端不可用时打开 Agent Shell 文本 buffer。WebView 正文独立于下方的原生草稿，两个窗格可共享同一会话和草稿，各自显示滚动位置。

使用 Emacs 的 `C-x 2`、`C-x 3` 分屏，按平常的方式切换 buffer。同一聊天 buffer 在多个窗口共享草稿，正文各自滚动。在其中一个窗口显示另一会话时，两个会话使用各自的 ACP 客户端。关闭窗口只释放该窗口的视图。

每个窗格使用它实际显示的 Emacs buffer 来确定正文和代码字体、汉字及符号回退、字号、字重、行高和选区颜色。换主题、重新应用字体配置、局部缩放及重新显示窗格后同步这些值。原生草稿预留行使用同一行高。

顶部代理、模型、推理强度、会话模式和目录使用 macOS 原生弹出菜单。菜单锚点取自点击位置。模型、推理强度和会话模式在 ACP 确认后刷新，同一会话的各窗格同步更新。正文选区可从原生菜单复制或引用到草稿，中文输入、补全和提交由 Emacs 缓冲区处理。

`chat-webview.el` 复用 ACP 会话投影、稳定消息 ID、增量正文和磁盘历史分页。页面使用 HTML、CSS、JavaScript 和本地 Markdown 解析器。权限、问答、队列、文件和模型菜单交给现有的 Emacs 命令。页面通过已登记的异步消息调用这些命令。

Codex CLI 的流式控制器把已稳定的正文与仍在编辑的尾部分开，帧调度器合并密集的刷新请求。WebView 采用同样的分工，稳定段追加到页面，未稳定的内容先显示文本，回合结束再渲染完整 Markdown。连续的读取与搜索合并成可展开摘要。上下文余量读取 ACP 提供商的 token 用量，压缩沿用提供商自己的会话机制。[流式控制器](https://github.com/openai/codex/blob/main/codex-rs/tui/src/streaming/controller.rs) · [帧调度器](https://github.com/openai/codex/blob/main/codex-rs/tui/src/tui/frame_requester.rs) · [上下文压缩](https://github.com/openai/codex/blob/main/codex-rs/core/src/compact_remote_v2.rs)

窄窗格里的命令摘要以单行显示，完整命令可展开查看。长代码和表格在各自的内容区域滚动，顶部控件、状态行和发送按钮留在窗格内。持续输出合并为约每秒 20 批，首批正文和交互请求及时发布。同一窗格确认过的元数据可用于后续增量。原生聊天隐藏后暂停动画，显示后恢复。

固定回放向一个窗格发送 629 批、每批 48 字符的追加，每批收到确认后发送下一批。桥接 JSON 从 528,014 字节降至 191,406 字节，120 次会话状态相同的刷新由 120 条桥接消息降到 0 条。8 个模拟活跃的会话隐藏 3 秒时，原生动画 tick 从 239 次降到 0 次。WebKit 27.2 中，长命令、宽表格和代码块在 365、640、800 px 的窗格内均未造成整页横向溢出。这些指标衡量界面工作量和显示边界。

## macOS 能耗回放

在 Mac14,5、macOS 27.2.1、Emacs 32.0.50 `93fd5a4af1bc` 上接电测试。两个前台 Cocoa 视图各跑两次，使用相同的 110 × 38 字符帧。热身后先等待约 10 秒，再由本地 ACP 模拟器每 16 ms 调度一批至多 60 字符的正文，共 30,150 字符，包含中文、标题、链接、表格和代码。回放正文的 UTF-8 SHA-256 为 `158c5c0325c2ecd901cb772a029fc335e6708f4607642e9cc36b90b469f9502a`。

| 指标 | 原生 Agent Shell，两次 | WebView，两次 |
| --- | --- | --- |
| 持续输出的 CPU 能耗 | 19.74 / 19.89 J | 3.10 / 3.39 J |
| 短时待机的平均 CPU 功率 | 9.31 / 8.96 mW | 11.90 / 11.86 mW |

持续输出的平均 CPU 能耗降低 83.6%，短时待机平均高 2.74 mW。使用 `proc_pid_rusage` 的 `ri_energy_nj` 差值，计入 Emacs 及预热时由测试实例启动的 WebKit WebContent、GPU 和 Networking 进程的 CPU 能耗。GPU 硬件、WindowServer、屏幕和整机电量在此测量范围之外。另一次批处理 ACP 回放中，关闭隐藏缓冲区的流式计时器后，原生缓冲区写入由 143 批降到 1 批，合并正文的字符数与哈希均一致。[计数器说明](https://nosleeplab.com/notes/per-app-power-apple-silicon-mach-ticks-ri-energy-nj)

独立的 10 秒 WebView 待机跟踪中，聊天发布和原生流式转录写入均为 0 次。EGFX 使用事件管道，记录到 16 次随 Emacs 重绘触发的几何同步入口。这个跟踪仅记录调用次数。

原生模块取自 `egfx-browser` 的 WebView provider。把 [Webview-Canvas.el](https://github.com/AaronHnoraA/Webview-Canvas.el) 克隆到 `site-lisp/webview-canvas`，再运行 `make -C site-lisp/webview-canvas test` 构建模块并运行后端测试。`make ui-test` 覆盖 Agent Shell 投影和原生回退。Cocoa 集成用例位于 `test/agent-webview-chat-tests.el`。
