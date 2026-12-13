# Yi · Emacs UI 基础工程

从示例开始开发新应用。复制到所属模块并改名，由应用模块持有业务数据和命令。
ETAF View 接收展示和交互所需的状态及操作。需要文本编辑时直接打开原生 Buffer，
保留输入法、选择、撤销与搜索。示例的笔记 Buffer 可独立于页面切换和关闭。
[Aaron UI 示例源码](../../lisp/core/aaron-ui/aaron-ui-starter.el)

## 运行

普通 UI 依赖 ETAF 与 ETAF UI。需要对照 GPU 时，在 macOS 通过 EGFX 官方
归档安装 `egfx`，再运行 `M-x egfx-install-native RET egfx RET` 安装匹配架构的模块。
[EGFX 归档](https://emacs-gfx.github.io/packages/) · [预编译模块](https://etaf.top/native/)

在正常启动的配置中运行 `M-x aaron-ui-starter-open`，用 `C-u M-x aaron-ui-starter-open` 请求 EGFX。

- 点击 **Update view** 检查事件和响应式更新。
- 点击 **Edit notes** 或运行 `M-x aaron-ui-starter-edit-notes` 打开原生文本，输入后回到页面切换后端，再打开笔记检查内容与选择。
- 用 `M-x aaron-ui-starter-renderer` 检查实际后端。文本显示 `:backend text`；
  图形验收要求 `:active t` 和 `:backend gpu`，更新后 `:flush-count` 应增加。
- 点击 **Native Canvas** 打开像素窗格，按 `g` 更新。图像挂在 Buffer 的
  `display` 属性上。关闭 Buffer 或切换主模式会释放像素数据，并从图像缓存逐出
  同一个 image spec。按钮只在支持 Native Canvas 的 GUI 中显示。

用同一份数据、View 和视口对照文本与 EGFX。用 `make ui-test` 跑批量基线。
在 macOS GUI 中加载 `test/aaron-ui-etaf-tests.el`，再用 `M-x ert` 运行
Metal、浮窗与 Native Canvas 用例。处理长内容时记录 p95 发布延迟、最大
停顿、CPU、内存和关闭后的资源回收，覆盖分屏、缩放、中英文输入、选择和撤销。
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
