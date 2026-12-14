# Emacs UI 模板

复杂 GUI 使用 [Flutter Canvas](../../site-lisp/emacs-flutter/README.md) 的
`tools/new-app` 和 `tools/build-assets`。接入 Aaron UI 时，用
`aaron-ui-flutter-open` 注册应用的 Elisp 能力，图形窗格通过 EGFX 呈现。
原生编辑使用普通 Emacs Buffer。

`M-x aaron-ui-starter-open` 打开原生 Aaron UI 示例，包含更新计数和打开
可编辑笔记的按钮。加前缀运行同一命令可观察 Native Canvas 示例，按 `g`
更新像素。浮窗由 `aaron-ui-float-show` 管理。

[公共 API 与验收](../../docs/design/elegant-ui.md)
