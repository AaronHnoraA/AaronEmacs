# Agent Shell WebView

图形入口通过 `+agent-view-present` 挂载 EGFX WebView。TTY 或原生后端不可用时打开 Agent Shell 文本 buffer。WebView 正文独立于下方的原生草稿，两个窗格可共享同一会话和草稿，各自显示滚动位置。

使用 Emacs 的 `C-x 2`、`C-x 3` 分屏，按平常的方式切换 buffer。同一聊天 buffer 在多个窗口共享草稿，正文各自滚动。在其中一个窗口显示另一会话时，两个会话使用各自的 ACP 客户端。关闭窗口只释放该窗口的视图。

每个窗格使用它实际显示的 Emacs buffer 来确定正文和代码字体、汉字及符号回退、字号、字重、行高和选区颜色。换主题、重新应用字体配置、局部缩放及重新显示窗格后同步这些值。原生草稿预留行使用同一行高。

顶部代理、模型、推理强度、会话模式和目录使用 macOS 原生弹出菜单。菜单锚点取自点击位置。模型、推理强度和会话模式在 ACP 确认后刷新，同一会话的各窗格同步更新。正文选区可从原生菜单复制或引用到草稿，中文输入、补全和提交由 Emacs 缓冲区处理。

`chat-webview.el` 复用 ACP 会话投影、稳定消息 ID、增量正文和磁盘历史分页。页面使用 HTML、CSS、JavaScript 和本地 Markdown 解析器。权限、问答、队列、文件和模型菜单交给现有的 Emacs 命令。页面通过已登记的异步消息调用这些命令。

Codex CLI 的流式控制器把已稳定的正文与仍在编辑的尾部分开，帧调度器合并密集的刷新请求。WebView 采用同样的分工，稳定段追加到页面，未稳定的内容先显示文本，回合结束再渲染完整 Markdown。连续的读取与搜索合并成可展开摘要。上下文余量读取 ACP 提供商的 token 用量，压缩沿用提供商自己的会话机制。[流式控制器](https://github.com/openai/codex/blob/main/codex-rs/tui/src/streaming/controller.rs) · [帧调度器](https://github.com/openai/codex/blob/main/codex-rs/tui/src/tui/frame_requester.rs) · [上下文压缩](https://github.com/openai/codex/blob/main/codex-rs/core/src/compact_remote_v2.rs)

原生模块取自 `egfx-browser` 的 WebView provider。把 [Webview-Canvas.el](https://github.com/AaronHnoraA/Webview-Canvas.el) 克隆到 `site-lisp/webview-canvas`，再运行 `make -C site-lisp/webview-canvas test` 构建模块并运行后端测试。`make ui-test` 覆盖 Agent Shell 投影和原生回退。Cocoa 集成用例位于 `test/agent-webview-chat-tests.el`。
