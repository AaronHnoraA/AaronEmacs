# Aaron Elegant UI

## 范围

本文定义 Yi 在 Emacs 内自建界面的默认构建方式、主题来源和浮窗边界。原生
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

新的 Emacs 自建交互界面默认用 ETAF 的 View、ref 和 Runtime 布局与更新，
用 ETAF UI 的公开 Component 构建按钮、输入、列表、状态和浮层。
应用状态、命令、异步 I/O 和协议由应用模块持有。View 订阅展示所需状态，
通过应用操作修改状态。代码、草稿与可编辑文档由真实 Buffer 持有。
`aaron-ui-etaf` 把 Aaron UI 语义色映射到 ETAF Theme；业务界面不直接依赖
ETAF UI 的内部 `lisp/` 文件或私有函数。现有简单只读报告可继续使用
`aaron-ui-board`，原生 Customize、Transient 和专用原生视图保持各自入口。

`aaron-ui-etaf-show-panel` 通过 `etaf-posframe-show` 打开独立 ETAF View。
应用持有需要跨关闭保存的业务状态。关闭浮窗会释放 Runtime。
`aaron-ui-float` 通过同一个 ETAF 子帧池承载普通 Emacs buffer 或已挂载的
ETAF View，保留原有窗口布局。
调用者用 `:kill-on-close` 决定普通 buffer 是否在关闭时结束；隐藏始终保留
buffer 和会话。ETAF View 的 Runtime 由浮窗承载层挂载和释放。标题栏统一提供
拖动、红黄绿的关闭／隐藏／大小操作，并可增加页面自己的动作。Dashboard 的
`[monitor]` 和 mode line 的皮卡丘共用 Performance Watch：前者打开性能总览，
后者选中“后台任务”页签。图形界面用一个 Aaron UI 浮窗承载同一 ETAF View，
TTY 入口退回普通 buffer。隐藏保留页签与筛选状态，并停止页面自动刷新；关闭
结束共享 buffer。任务页签打开原生管理器时先隐藏浮窗，再在主 frame 显示管理器。

关闭浮窗时先释放 Runtime 和临时预览，再把可复用子帧交回 ETAF。
借用的 Buffer 恢复顶栏及其原有局部变量绑定。父 Frame 或子 Frame 被原生删除时，
浮窗释放持有的展示资源，原生删除流程负责 Frame 本身。借用的编辑 Buffer、
终端和 Agent 会话继续由各自的 owner 管理。

## 渲染后端与公共 API

| 用途 | 默认 API |
| --- | --- |
| 自建列表、按钮、布局 | `etaf-view`、ETAF UI 与 `etaf-mount`。Ebox 与 ECSS 承载布局和样式，普通挂载使用上游默认的文本后端。 |
| 状态与主题 | `etaf-ref`、`etaf-set-value`、`aaron-ui-etaf-provide-theme`。应用持有业务状态，ETAF 接收渲染需要的状态。 |
| 浮窗 | 新 View 用 `aaron-ui-etaf-show-panel`。复用现有 Buffer、会话或并排预览时用 `aaron-ui-float-show`。 |
| 编辑与窗口 | 原生 Buffer、Window、Keymap 和 Minibuffer，保留输入法、选择、撤销、搜索与项目上下文。 |
| 文档和静态图形 | `etaf-doc-markdown-parse`、`etaf-doc-markdown-view-block`、SVG。应用控制解析时机、缓存和链接动作。 |
| 交互矢量图、动画与图形密集的页面 | `aaron-ui-etaf-mount-graphics` 申请 EGFX，在无 GPU 后端时使用 ETAF 文本渲染。ETAF 的 `etaf-canvas` 和 `etaf-chart` 使用 EGFX，图形专属控件由应用提供降级行为。 |
| 外部像素、视频和实时图像 | `aaron-ui-native-canvas-available-p` 按 frame 检查，`create-image` 的 `canvas` 类型与 `canvas-refresh`。刷新时传入实际挂在 Buffer 上的 image spec。按需复用 `etaf-video` 或已有应用。 |
| WebView、Ghostty 和既有 Web 组件 | Portal.el 直接承载，窗口归属与关闭遵守 Emacs 的生命周期。见[窗口生命周期](window-lifecycle.md)。 |
| 应用脚手架 | 同一 View 可用文本与 EGFX 对照，并演示原生编辑和独立像素窗格。[Emacs UI 基础工程](../../templates/emacs-ui/README.md) |

新 UI 按事件更新可见内容，合并突发事件，I/O 走异步。重复打开未变的界面时
复用已有 Runtime，避免重新挂载。滚动、尺寸和主题更新复用已有业务数据，
按可见范围发布。空闲界面不做定时重绘。画布按组件或视口
控制像素大小。EGFX 用于 ETAF 的图形 View，Native Canvas 像素组件用原生
Buffer 的图像显示承载，分别管理合成层与像素资源的生命周期。Cocoa 上的
Canvas 刷新会复制源位图，大面积频繁更新要按
实际显示尺寸验证。接入外部像素时检查分辨率、stride、格式、透明度、
内存生命周期和线程同步。浏览器引擎、Electron、Qt 与 EAF 需要独立的兼容性
或测量依据。开发前查看当前官方 API 和示例。替换已有应用前比较功能和
性能，并验证 macOS Retina、多窗口、中文输入法与长会话。
在 macOS 的 Metal View 中，超过字形纹理宽度的文字按字形边界分段绘制，沿用原有换行和选区坐标。
[ETAF 官网](https://etaf.top/zh-cn/) · [增量更新与发布](https://etaf.top/zh-cn/incremental-updates-and-publication/) · [GPU 画布](https://etaf.top/zh-cn/gpu-surfaces/) · [ETAF Doc](https://etaf.top/packages/etaf-doc/)

ETAF 系列通过 ETAF 官方包归档安装，EGFX 通过 Emacs GFX 包归档安装。
图形端使用匹配架构的预编译 EGFX 原生模块。验收用
`etaf-gpu-info` 检查实际激活的后端，并固定输入和 View 对照性能。
[EGFX 包归档](https://emacs-gfx.github.io/packages/) · [预编译模块](https://etaf.top/native/)

监控、Agent 管理器、队列和聊天等已采用 Metal 的界面显式选择 EGFX。
Aaron ETAF 小面板在自身挂载时申请加速。普通 ETAF 包使用上游默认渲染方式。
macOS 精确滚动事件
以视口像素位移更新 EGFX 内容层，跨整行时同步 Ebox 的滚动位置。
`aaron-ui-etaf-trackpad-scroll-speed` 默认 1.0，普通鼠标滚轮使用 ETAF 的刻度。

## 契约

- **C1** Aaron UI 是 Emacs 自建界面的颜色来源。ETAF UI 组件从
  `aaron-ui-etaf-theme` 接受同一组语义色；切换 Wave、Dragon、Lotus 后，
  已打开的 ETAF View 读到新 Theme。ETAF Doc 通过 `aaron-ui-colors`
  在一次色板合并中解析整组语义色。
- **C2** 新交互界面优先复用 ETAF UI 的公开组件和 ETAF 的生命周期；
  不为相同按钮、输入或浮层再造本地状态模型。`aaron-ui-board` 服务已有或
  简单的只读报告。
- **C3** `aaron-ui-float-show` 展示任何普通 buffer；
  `aaron-ui-float-show-view` 挂载 ETAF View。两者共用标题栏、焦点、隐藏和关闭。
  业务状态由调用方持有；关闭 ETAF View 时释放 Runtime。隐藏保留 buffer；
  需持续运行的应用由调用方显式管理 session。
- **C4** Config 管理直接使用原生 Customize；注册表、校验、应用与存储由
  Config 后端负责，不另建设置界面。
- **C5** ETAF、ETAF UI、ETAF Doc 和 ETAF Posframe 在启动时只登记包与命令，首次打开相关
  页面或浮窗时才加载实现。
- **C6** Markdown 文档浮窗在打开新版本时读取并解析本地文档，使用 ETAF Doc 的
  Markdown 渲染器、目录和滚动容器。鼠标和键盘都可激活网页链接、本页标题
  与跨文档标题链接。页内导航复用浮窗，保留鼠标位置。
  `config-manual-panel` 展示仓库现有的 Config 设计文档，TTY 打开原文件。
- **C7** 启动 Dashboard 的 `[config]` 仍调用原生 `config-board`，设置的
  控件、校验和保存只由 Customize 与 Config 后端负责。
- **C8** `[docs]` 使用 ETAF 文档浮窗打开 `documentation-center.md`，再从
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
  上一页、右键下一页。`C-c C-=` 切换大小。同一 ETAF View 中切换文档，
  保留用户拖动后的位置。
- **C11** `[monitor]`、`+performance/watch` 和皮卡丘的 `+activity/board`
  共用一个 Performance Watch buffer 和一组红黄绿标题栏。任务数据、筛选、行操作
  与原生管理器入口位于“后台任务”页签；Noema 页签显示现有宿主和任务缓存，
  提供 Wiki、Agenda、任务和停止宿主入口。切离后台任务页签或隐藏浮窗时停止任务页自动刷新，
  隐藏浮窗也停止性能采样。长页面在浮窗内部滚动，打开原生管理器不占用 child frame。
  测试：`+activity-and-monitor-share-one-buffer`、
  `+activity-pikachu-opens-monitor-in-shared-float`、
  `+performance-hidden-monitor-stops-both-refresh-timers`、
  `aaron-ui-activity-long-page-scrolls-inside-viewport`。

- RaTeX 的公式编辑预览使用 ETAF Posframe 的被动子窗口。预览锚定公式起点，
  保持当前编辑焦点，并随公式离开而释放 Runtime 和浮窗。原有预览设置接受 `posframe`。

- **C12** 浮窗可通过公共 `aaron-ui-float-preview-buffer` 在原内容旁显示已有 buffer，
  使用 `aaron-ui-float-clear-preview` 撤下临时窗口。预览不复制 buffer，不改变显示
  owner；隐藏、关闭时先释放预览窗口。ETAF resize 按自己的内容窗口重新布局，
  不使用当前选中的预览窗口宽度。

- **C13** 文档浮窗的阅读区居中，至多 112 字符单元。宽度达到 102 单元且有
  目录时，左栏占 26 单元，与正文各自滚动；中间用主题细线区分。更窄时正文
  占满阅读区，工具行的「目录」按钮打开可滚动的目录抽屉，选择标题跳转并收起，
  取消时保留正文位置。两种布局的动作区与阅读区左边缘对齐。
- **C14** 普通 `etaf-mount` 由上游选择默认渲染器。`aaron-ui-etaf-mount-graphics`
  在图形窗口请求 `auto`，TTY 默认使用 `text`，调用方传入的 `:renderer`
  优先。Aaron ETAF Posframe 在自己的挂载期间应用同一策略。
- **C15** 应用模板由 Emacs 命令打开页面和原生编辑 Buffer，编辑内容独立于 View。
  默认使用文本后端，带前缀再次打开可对照 EGFX；同一 View 交互和草稿仍可使用。
- **C16** 文档浮窗在本次阅读历史内复用相同文件版本和 Markdown 方言的解析结果。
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
- `lisp/core/aaron-ui/aaron-ui-etaf.el`：ETAF Theme、图形挂载入口和 Posframe 适配。
- `lisp/core/aaron-ui/aaron-ui-starter.el`：文本与图形挂载、原生文本和 Native Canvas 示例。
- `lisp/core/aaron-ui/aaron-ui-float.el`：普通 buffer 与 ETAF View 的浮窗承载。
- `lisp/core/aaron-ui/aaron-ui-docs.el`：通用 Markdown 文档浮窗与个人配置文档入口。
- `lisp/core/aaron-ui/aaron-ui-activity.el`：后台任务页，使用 ETAF UI 的按钮、状态标签与分区。
- `lisp/ui/theme/config.el`：包声明、延迟加载入口与 Dashboard `[config]` 动作。
- `lisp/core/config-tools.el`：原生 Config 菜单和文档入口。
- `lisp/tools/agent/config.el`：询问配置的隐藏 ACP 和 minibuffer 入口。

## 已知差距

- **G1** 统一监控页的概览和导航仍有手写基础控件，可逐项换用 ETAF UI 公开组件并验收焦点与键盘动作。
- **G2** 当前采用各应用自己的像素资源管理，通用 Native Canvas 生命周期待有实际消费者后验证。
- **G3** ETAF Posframe 的挂载选项尚未公开 `:renderer`。Aaron 面板在适配层传入渲染器，待上游提供接口后迁移。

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
