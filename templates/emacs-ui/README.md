# Emacs UI 模板

图形正文可用 [WebView Canvas](../../site-lisp/webview-canvas/README.md) 在 EGFX 原生视图中挂载 HTML。业务模块负责事件、状态和 Emacs 命令。原生编辑使用普通 Emacs Buffer。

`M-x aaron-ui-starter-open` 打开原生 Aaron UI 示例，包含更新计数和打开
可编辑笔记的按钮。加前缀运行同一命令可观察 Native Canvas 示例，按 `g`
更新像素。浮窗由 `aaron-ui-float-show` 管理。

[公共 API 与验收](../../docs/design/elegant-ui.md)
