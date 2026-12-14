# Aaron Elegant UI

## 范围

本文记录 Yi 现有界面的构建方式、主题来源和浮窗边界。新建复杂 GUI 采用
Flutter/Dart 的方向见 [Yi 的应用架构](../architecture.md#yi-的应用架构)。原生
Customize 仍负责编辑 `config` 设置，Transient 仍负责命令菜单；Noema 的
CSS 与编辑器组件由 Noema 自己维护。

## 模型

Aaron UI 是 Emacs 与 Noema 共用的设计系统。深色 Kanagawa Wave 是 Emacs
的默认基调；`lisp/core/aaron-ui/aaron-ui.el` 提供语义角色、间距和形状 token。
Noema 继续由自己的 `pages/style.css` 独占现有配色和 Markdown 宽度，
共享层不会覆盖这些变量或布局规则。

在 Emacs 中用 `M-x aaron-ui-load-theme` 选择 Wave、Dragon 或浅色 Lotus。
启动时使用 `aaron-ui-default-variant`；三种主题的界面语义色都跟随各自的
底色。标签栏、mode line、Org 标题和补全列表使用同一套主题色，减少
与正文竞争注意力的高饱和色块。Noema 的已提交 CSS token 仍导出 Wave。

复杂 GUI 使用 Flutter Widget。Aaron UI 提供主题色、字形和浮窗，
业务模块持有可复用的命令、事件与状态。Dart 通过注册的异步能力读取模型和提交操作。
设置、诊断、监控和历史预览使用各自的原生 Buffer。

`aaron-ui-float-show` 负责子 Frame 的位置、标题栏、焦点、隐藏及关闭。
隐藏保留 Buffer，关闭按调用者设置释放资源，空闲子 Frame 交回父 Frame 的池。
监控的 Dashboard 和 mode line 入口共用 Performance Watch。后者选择后台任务。
监控在隐藏时停止采样和任务刷新。

## 渲染后端与公共 API

| 用途 | 当前 API |
| --- | --- |
| Flutter 应用 | `aaron-ui-flutter-open` 复用独立宿主，EGFX 选择 GPU 呈现或 Emacs Native Canvas。 |
| 原生报告与工具 | `aaron-ui-board`、Customize、Transient 和现有 Emacs 模式。 |
| 浮窗 | `aaron-ui-float-show` 和 `aaron-ui-float-preview-buffer`。 |
| 编辑 | 原生 Buffer、Window、Keymap 和 Minibuffer。 |
| 外部像素 | `aaron-ui-native-canvas-available-p`、Canvas 图像和 `canvas-refresh`。 |
| WebView 与 Ghostty | Portal.el 管理独立原生视图。 |
| 未加载的依赖 | 首次打开相关入口才初始化 Flutter 和 EGFX。 |

## 契约

- **C1** Aaron UI 提供统一语义色。Flutter 应用按宿主发送的主题和外观状态更新。
  Agent Shell 的正文和代码使用 Emacs 的默认字体和汉字回退字体，草稿保留原生字体设置。
- **C2** 复杂 GUI 使用 Flutter，原生报告可使用 `aaron-ui-board`。
- **C3** `aaron-ui-float-show` 展示普通 Buffer，共用标题栏、焦点、隐藏和关闭。
  Flutter 会话管理器、队列和文档首次打开的尺寸上限分别为父窗的
  96 列 × 30 行、70 列 × 22 行和 100 列 × 31 行。显式放大后可恢复。
- **C4** Config 管理直接使用原生 Customize；注册表、校验、应用与存储由
  Config 后端负责，不另建设置界面。
- **C5** Flutter 应用与 EGFX 在相关入口打开时初始化。
- **C6** 文档浮窗使用 Flutter Markdown，保留导航历史、目录和链接。TTY 及
  图形宿主不可用时打开原生只读文档。
- **C7** 启动 Dashboard 的 `[config]` 仍调用原生 `config-board`，设置的
  控件、校验和保存只由 Customize 与 Config 后端负责。
- **C8** `[docs]` 使用 Flutter 文档浮窗打开 `documentation-center.md`，再从
  该页进入 Emacs、Noema 和 Config 的现有 Markdown 文档；官方 Emacs 手册
  仍用 Info。相同入口在 `config-dispatch` 的 `h`。Dashboard 导航按钮在窗口
  显示后按实际字形宽度居中，不触发滚动；导航区域的结束 marker 不随随后
  插入的内容移动。Recent Files、Projects 与 Agenda 各自按最长可见条目
  测量内容块宽度，把整个块居中，块内条目共用左边界；各标题分别居中。
  长路径使用 Dashboard 自带的中间截短展示。
- **C9** 文档浮窗的“Ask · 询问配置”直接调用已有的 Noema agent-shell → ACP
  后端；只用 minibuffer 输入问题，并在回显区显示回复。后台会话不打开窗口，
  用仓库真实路径作为工作目录，单次提问只显示最终答案，回答后释放。
  默认 Codex `gpt-6-luna` 模型由 Config 注册项
  `+config-ask-model` 修改，沿用现有 Codex 登录态。
- **C10** 文档浮窗标题栏右侧不另放翻页文字；红色关闭、黄色隐藏，绿色左键
  上一页、右键下一页。`C-c C-=` 切换大小。同一 Flutter reader 中切换文档，
  保留用户拖动后的位置。
- **C11** `[monitor]`、`+performance/watch` 和皮卡丘的 `+activity/board`
  共用一个 Performance Watch buffer 和一组红黄绿标题栏。任务数据、筛选、行操作
  与原生管理器入口位于“后台任务”页签；Noema 页签显示现有宿主和任务缓存，
  提供 Wiki、Agenda、任务和停止宿主入口。切离后台任务页签或隐藏浮窗时停止任务页自动刷新，
  隐藏浮窗也停止性能采样。长页面在浮窗内部滚动，打开原生管理器不占用 child frame。
  测试：`+activity-and-monitor-share-one-buffer`、
  `+activity-pikachu-opens-monitor-in-shared-float`、
  `+performance-hidden-monitor-stops-both-refresh-timers`。
  皮卡丘的帧使用 Emacs 原生 XPM 图像。mode line 复用已格式化的帧，任务扫描和动画
  使用各自的采样频率。测试 `+activity-animation-reuses-the-mode-line-frame`。

- RaTeX 的公式编辑预览使用原生 posframe 的被动子窗口。预览锚定公式起点，
  保持当前编辑焦点，离开公式时关闭浮窗。原有预览设置接受 `posframe`。

- **C12** 浮窗可通过公共 `aaron-ui-float-preview-buffer` 在原内容旁显示已有 buffer，
  使用 `aaron-ui-float-clear-preview` 撤下临时窗口。预览不复制 buffer，不改变显示
  owner；隐藏、关闭时先释放预览窗口。Flutter 按内容窗口重新布局，
  不使用当前选中的预览窗口宽度。

- **C13** 文档浮窗的阅读区居中，至多 112 字符单元。宽度达到 102 单元且有
  目录时，左栏占 26 单元，与正文各自滚动；中间用主题细线区分。更窄时正文
  占满阅读区，工具行的「目录」按钮打开可滚动的目录抽屉，选择标题跳转并收起，
  取消时保留正文位置。两种布局的动作区与阅读区左边缘对齐。
- **C14** Flutter 宿主由 EGFX 在允许的窗口选择原生 GPU 呈现或 Canvas 回退。
- **C15** Flutter 项目从独立宿主的脚手架开始。原生 Canvas 示例可单独运行。
- **C16** 文档浮窗在本次阅读历史内复用相同文件版本的 Markdown 内容。
  阅读历史保留最近 64 项。解析版本持有自己的标题引用表，随历史淘汰或浮窗关闭
  一同释放。重新打开当前同一页保留 Runtime、位置和导航历史，检测到文件版本
  变化时重新解析。延迟标题跳转只作用于仍显示目标文档的 Runtime。
- **C17** 父 Frame 或子 Frame 被原生删除时，浮窗释放 Runtime、临时预览及自己
  拥有的展示资源。借用 Buffer 保留，红灯关闭仍按调用方的 `:kill-on-close`
  和原生 kill query 处理。杀 Buffer、模式切换或挂载取消也注销对应浮窗，最后一个
  浮窗释放后撤下全局 Frame 钩子。未显示成功的临时 View 交回构建方清理。
  子帧回池时清空窗口的前后 Buffer 历史和 marker。
  已有浮窗拒绝关闭时，保留该 key 的原 owner。
- **C18** Native Canvas 示例由像素 Buffer 持有素材。Buffer 关闭或切换主模式时，
  移除示例生成的显示内容，从各 Frame 的 redisplay 图像缓存逐出该 image spec，
  并释放本地像素数据。

## 实现位置

- `lisp/core/aaron-ui/aaron-ui.el`：Aaron 色板与主题选择。
- `lisp/core/aaron-ui/aaron-ui-starter.el`：文本与图形挂载、原生文本和 Native Canvas 示例。
- `lisp/core/aaron-ui/aaron-ui-float.el`：普通 Buffer 与 Flutter 画布 的浮窗承载。
- `lisp/core/aaron-ui/aaron-ui-docs.el`：通用 Markdown 文档浮窗与个人配置文档入口。
- `lisp/ui/theme/config.el`：包声明、延迟加载入口与 Dashboard `[config]` 动作。
- `lisp/core/config-tools.el`：原生 Config 菜单和文档入口。
- `lisp/tools/agent/config.el`：询问配置的隐藏 ACP 和 minibuffer 入口。

## 已知差距

- **G1** 统一监控与历史使用原生 Buffer，按钮和焦点沿用 Aaron UI 与 Emacs 窗口机制。
- **G2** 当前采用各应用自己的像素资源管理，通用 Native Canvas 生命周期待有实际消费者后验证。

## 待定设计

Yi 的整体实施顺序见 [架构总览](../architecture.md#yi-的应用架构)。Agent Shell 聊天 UI 的渲染与性能要求见
[Agent 管理](agent-management.md#agent-shell-聊天-ui-重写)。

## 语义角色

- `role-critical`：错误和不可逆操作
- `role-popout`：当前焦点和最需要注意的操作
- `role-strong`：正文主信息
- `role-salient`：链接、项目和二级强调
- `role-faded`：元数据与辅助信息
- `role-subtle`：边界、分隔和最低层级信息

Emacs 组件可通过 `aaron-ui-token`、`aaron-ui-color` 使用这些角色。Noema
导入角色 token 供新组件显式选用，但 Elegant adapter 只应用间距、圆角和交互
形态，不改变既有色值。

Noema 文档组件的明确状态由当前 Day 或 Night 主题提供语义前景。指标、时间线、日志、表格、卡片和 Markdown 告警使用同一状态色。可见状态文字使用语义前景，选中面和状态底面按各组件的透明度混色。普通结构线退到次要层，焦点线与图表的轴使用各自的可读颜色。原生 `org-env` 的字体、标记、侧轨与结束记号继续由其现行主题定义。

数学环境 `remark` 的标题、侧轨和结束记号使用主题的次要文字色。Day 为暖灰，Night 为灰蓝。正文仍使用阅读前景，和定义、定理、例子及警告一同出现时，`remark` 承担补充说明的层级。

## Noema token 同步

Noema 使用仓库内已提交的纯 CSS 导出物，因此桌面 App 和发布站点可以独立于
Emacs 构建和运行。

```sh
make ui-tokens
make audit-ui-tokens
make ui-test
```

修改 Aaron UI token 后先重新导出，再运行审计。`make health` 已包含 token
测试与漂移检查。

## 窗口与文件界面

- 无原生顶栏的 GUI frame 不额外预留内部边距。窗口分隔线视觉上保持 1px，
  原生拖拽命中区为 7px，并沿用当前主题自己的背景与分隔色。
- Doom modeline 保留在底部；`C-x w d` 切换窗口 dedicated 状态，
  `C-u C-x w d` 设置强 dedicated，状态栏分别显示 `d` / `D`。
- Dired/Dirvish 和 Ibuffer 使用 Material SVG 文件图标。
- Treemacs 保留远程、Perspective、Projectile、Magit、LSP 行为和现有配色，
  Elegant 层只调整行距。
- TTY 或没有 SVG 支持时自动退回无 SVG 图标界面。
