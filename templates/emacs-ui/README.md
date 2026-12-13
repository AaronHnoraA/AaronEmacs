# Emacs UI 基础工程

从 [Aaron UI 示例](../../lisp/core/aaron-ui/aaron-ui-starter.el) 开始开发新应用。
复制文件到项目根目录并改名，将
业务状态与会话操作放在自己的模块，ETAF View 接收显示和交互所需的数据。
图形界面使用 ETAF + EGFX，像素组件使用 Emacs Native Canvas。TTY 用同一
View 的文本后端。

## 运行

此模板使用当前配置的 Aaron 主题与挂载入口，依赖 ETAF、ETAF UI 和 EGFX。
macOS 通过 EGFX 官方归档安装 `egfx`，在 Emacs 中运行
`M-x egfx-install-native RET egfx RET` 安装匹配架构的原生模块。
[EGFX 归档](https://emacs-gfx.github.io/packages/) · [预编译模块](https://etaf.top/native/)

在正常启动的配置中运行 `M-x aaron-ui-starter-open`。

- 点击 **Update view** 检查事件和响应式更新。
- 运行 `M-x aaron-ui-starter-renderer`。图形验收要求
  `:active t` 和 `:backend gpu`，更新后 `:flush-count` 应增加。
- 点击 **Native Canvas** 打开像素窗格，按 `g` 更新。图像挂在 Buffer 的
  `display` 属性上，保留同一个 image spec 直到关闭窗格。

对照测试共用同一份数据、View 和视口，分别挂载文本后端和 EGFX 后端。
处理长内容时记录 p95 发布延迟、最大停顿和关闭后的资源回收。应用接管原生
编辑区域时验证中英文输入、选择和撤销。
[UI 开发规范](../../docs/design/elegant-ui.md#渲染后端与公共-api)

## 浮窗

`M-x aaron-ui-etaf-preview` 使用共享 ETAF Posframe 宿主。应用可以用
`aaron-ui-etaf-show-panel` 打开同一 View，关闭后由宿主释放 Runtime。
把跨打开和关闭保留的状态放在业务模块。已有交互 Buffer 用
`aaron-ui-float-show`，按应用选择隐藏时保留 Buffer、关闭时释放。
[ETAF 浮窗 API](https://etaf.top/posframe-panels/)

## 主题与控件

原生文本与 `display` 字符串用 `aaron-ui-surface-face`，ETAF 用
`aaron-ui-etaf-provide-theme`，像素颜色用 `aaron-ui-canvas-color`。
以正文为主，面板用低对比底色和间距建立层级，保留一个主要操作。
状态同时用文字说明。在 macOS 检查键盘焦点、窄窗布局和浅深主题下的可读性。
[Apple Design Skill](https://github.com/dickwu/apple-design-skill) · [Apple HIG 布局](https://developer.apple.com/design/human-interface-guidelines/layout) · [Apple HIG 色彩](https://developer.apple.com/design/human-interface-guidelines/color)
