# ETAF Markdown 源码对照与迁移设计

Noema 的主笔记界面是 Emacs 承载的 WebView。CodeMirror 同时提供原位编辑和视觉排版，Markdown 文件持有内容和身份。向 `etaf-md` 学习每类组件的界面、使用手感、解析和更新方式，并为它支持的每种语法和组件提供 Noema 对应能力。语法优先复用 CommonMark/GFM、Noema 的 `#+begin …` 环境、`@@` 命令和现有属性。字体和通用 `org-env` 外观采用当前 Noema 设计。Emacs 中的 ETAF 页面使用 Aaron 主题与 ETAF 组件。

容器的实现状态见「Noema 对应入口」，语法和交互的验收记录见文末。 [Noema 现行语法](../../noema/design/syntax.md)

## 源码和本机验证

参考 `etaf-md` 0.3.0，固定在 `b4157e5c88a5df32a0bb5d74a77aa805ba62d825`。加载该版本的 Elisp 后枚举 `etaf-md-node-definitions`，有 59 个注册项。其中 53 个有文档可写的 `:name`。`cell`、`code-block`、`list`、`list-item`、`table-block`、`table-row` 是内部节点。在有名字的容器之外，另有 `col`、`stat`、`tab` 等父组件声明的子节点。完整能力清单覆盖三者。 [源码](https://github.com/emacs-taf/etaf-md/tree/b4157e5c88a5df32a0bb5d74a77aa805ba62d825) · [扩展文档](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/docs/extensions.md)

在 macOS 的 Emacs 31.1 上，用临时目录加载 ETAF 0.3.8、ETAF UI 0.3.6、Ebox 3.1.5、ECSS 0.1.2。运行了 `etaf-md` 的 5 项阅读、双栏、跟随和资料权限测试，全部通过。原生模块用 CoreText 编译成功，另两项原生测试通过，覆盖 Mermaid、块公式和临时语法错误时保留旧图。同一组新版依赖下，Aaron 配置的 10 项现有 ETAF 集成测试通过。以上均是批处理测试。实际界面的版心、鼠标可达性和窄窗呈现单独验收。官网 tar 包与源码头均声明 ETAF 0.3.8、ETAF UI 0.3.6，README 里的依赖下限低于软件包元数据。 [包入口](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/etaf-md.el) · [ETAF 验收用例](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/tests/etaf-md-tests.el) · [Aaron 集成测试](../../../test/aaron-ui-etaf-tests.el)

## 可迁移的做法

| 层面 | 在 ETAF Markdown 中的实现 | Noema / Aaron 的迁移点与验收 |
| --- | --- | --- |
| 阅读布局 | `etaf-md--view-document` 把内容限制在可居中的版心内，顶层、正文和脚注各自排版；左右 gutter 给边框和长表留界限 | Aaron 文档浮窗使用有上限的正文栏，按当前视口收缩；目录、正文和动作区之间靠对齐、间距和细线区分。Noema 已有正文宽度，比较组件在列内、窄窗和长内容中的溢出与对齐。 |
| 视觉层级 | `stats` 以数值、标签和趋势构成视线顺序；`table` 用表头、数值对齐与淡分隔线；`timeline` 用色点连接事件；卡片的 `accent` 与 surface 各有职责 | 用现有主题色做主次、统一组件内边界；学术表沿用三线表。指标数值可用位置、对齐和颜色建立层级。现有字族、字号、字重、行高和通用 `org-env` 样式固定。 |
| 操作反馈 | `etaf-md--hover-fill` 和各组件视图区分可操作面、常驻选中态和 hover；表头排序、复制、折叠、返回源码各有明确落点 | 只有可操作控件获得 hover 手势线索，键盘焦点有独立可见状态；按键和鼠标做同一件事。非导航操作保持视口，布局变化时保留焦点和组件交互状态。 |
| 解析 | `etaf-md--parse` 预先识别容器的边界、类型和属性，把容器正文及普通文档交给 `etaf-ui-markdown-parse`。类型注册提供属性校验、子项约束和回退 | 循现有 `#+begin/end`、围栏和行内语法入口，共享组件内容模型供编辑器和 HTML 使用。用样例锁定同名嵌套、代码围栏中的伪边界、不闭合、非法属性和标题 ID。需要跨端消费的语义使用 `shared/` 契约。 |
| 增量更新 | `after-change` 记录旧区间和新区间；合并后用 `etaf-md--splice-parse` 解析变化片段，并复用两侧块。块位置容器持有稳定 slot 和独立的状态 ref | 对照 Noema 的 CM6 `ChangeSet`、范围映射、构件注册和 `orgEnvBlocksField`。当前普通修改可走映射，边界变更无法映射时可能扫描全文。以固定样例验证全量解析与增量结果等价，同时验证未受影响的 widget DOM、展开状态、焦点和滚动。引用定义等全局依赖须纳入失效规则。 |
| 异步排版 | Mermaid/MathJax 的任务键包含类型、源码、主题和后端，成功结果缓存，编辑过程中保留上一张有效图 | Noema 的 Mermaid 实时预览已有保留上一张图和失败反馈。接下来验证快速连续修改时旧任务无法覆盖新结果，检查跨主题、缩放和离屏重挂后的表现。保留现有 Mermaid 和 KaTeX 渲染入口。 |
| 资料与执行 | `etaf-md-assets.el` 在渲染函数之外读取文件、版本或符号信息，并让可执行动作经显式操作与确认进入后端 | Noema 组件消费现有引用、资产、版本和工作区能力，渲染函数只读模型。动态执行沿用已授权的工作区执行入口，发布或导出只消费可发布的快照和源内容。 |

[上游架构与基准](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/docs/architecture.md) · [Noema 编辑器构件](../../noema/design/rendered-constructs.md) · [Noema 滚动归属](../../noema/design/scroll-ownership.md) · [Aaron UI](../../design/elegant-ui.md)

## ETAF 应用与游戏的视觉参考

查看了官网的 Markdown、网易云音乐、微信读书、Desktop，以及四个游戏的界面图。游戏提供明确的主次和状态表达实例，文档与管理界面按各自的信息密度借用。 [ETAF 官网](https://etaf.top/#games)

| 参考 | 图中可观察到的处理 | 适用位置 |
| --- | --- | --- |
| Markdown 阅读视图 | 源和阅读面可对照，长单元格在表内换行，信息按列对齐 | 窄窗让数据留在块内，精确保持从渲染到源码的落点。 |
| 网易云音乐 | 当前播放项、主动作和进度共用一种强调色，歌曲、时长、操作各成一列。`etaf-ncm` 的行变体在紧凑模式优先保留名称 | Aaron 管理页让当前项与键盘焦点各有反馈；表格按信息重要性改变窄窗排布。 [视图源码](https://github.com/emacs-taf/etaf-ncm/blob/0b1eadd04979b4169247645f81048c2b5ffd00ba/lisp/etaf-ncm-views.el) |
| 微信读书 | 小进度条、百分比和时长放在相邻列。`etaf-weread--row-meter` 让未读项保持空白 | 进度组件对齐标签、轨道和数值；表格按字段区分缺失值和有效的零。 [视图源码](https://github.com/emacs-taf/etaf-weread/blob/fce49ea69cdb05c3214325296074e24785426167/lisp/etaf-weread-views.el) |
| Desktop | 聚焦的窗口与任务栏项目有可见状态，窄小播放器仍留主要操作 | 借鉴 Aaron 浮窗的焦点归还、收缩和显示状态。 [运行时源码](https://github.com/emacs-taf/etaf-desktop/blob/008988c26ae592e6fd2a3a0067b1aa1fdb9e265e/lisp/etaf-desktop-runtime.el) |
| Verdant 纸牌 | 弱标签成组排列，数字与操作提示贴近所解释的对象，规则线将两个区域分开 | 指标组、进度和键位说明。 |
| Chu He 象棋 | 棋盘线的明度低于前景，中央带留出视觉停顿 | 表格分隔线、时间轴轨道、目录边界退到辅助层。 |
| Iron Tide 坦克 | 可视网格和实体的边界清楚，地图依材质和符号区分 | 研究有密集离散状态的图表如何标识变化。截图本身不提供局部重绘算法证据。 |
| Salvage Station | 地图、检查器、选项卡分别在明确的面板内，数值在行右侧对齐。源码把选择、地图格与标签状态分别交给组件 | Aaron 的检查器和日志面板，以及 Noema 的轻量标签切换与数值组件。 [视图源码](https://github.com/emacs-taf/etaf-salvage/blob/42612524c3a8e842520b4d03e010833ab7e05e5a/lisp/etaf-salvage-app.el) |

### Gemini 审查

通过 `agy` ACP 用 Gemini 4 Neon (High) 审阅。第一轮提交了项目负责人的原话、WebView 和 Markdown 的角色、保留字体与 `org-env` 等约束及八张公开参考图。收到的设计建议包括窄窗目录转抽屉、弱化结构线、排序区分视图与源、按查找结果打开被隐藏的页签。第一轮在输出末尾超时，已收到的内容用于设计讨论。

第二轮使用同一合成文档的四张实际 Emacs 浮窗截图，Gemini 正常完成回复，结论为通过。宽窗居中、目录细线、窄窗完整正文和抽屉在截图中可见。程序测试另外覆盖跨宽度的布局切换、键盘激活抽屉、跳到标题和焦点归还。Gemini 对抽屉高度、层间对比和当前章节标记的建议为后续可选改进。截图与原始答复存放在本机 `.agent/views/etaf-md/aaron-docs/`。

## 53 个容器的对应入口

| 上游可写名称 | Noema 对应入口 | 组件独立验收点 |
| --- | --- | --- |
| `note`, `tip`, `important`, `warning`, `caution`, `info`, `danger` | 已实现 `[!type]` 默认标题及折叠，原生环境可选择折叠正文 | 标题、语义色、嵌套状态、惰性正文和完整导出。 |
| `columns` | 已扩展原有 `#+begin columns` 和 `#+col`，支持等宽减栏和混合轨宽 | 权重和混合宽度、最小宽度后堆叠、窄窗顺序、导出。 |
| `center`, `justify`, `left`, `right` | 已实现四种普通 Markdown 对齐环境，沿用 Noema 的环境边界 | 段落和列表的对齐、行内及嵌套内容、原位编辑。 |
| `box`, `card`, `panel` | 已实现独立的 `box`、`card`、`panel` 正文，复用已有环境标题 | 面与语义色、状态、主链接和独立正文链接、窄窗尺寸约束。 |
| `steps`、`step` | 已实现 `#+begin steps [title]`，普通有序列表保留起始编号，任务标记提供状态 | 当前项、已完成项和等待项均可读，保留正文和普通列表回退。 |
| `timeline`、`event` | 已实现 `#+begin timeline [title]`，普通列表承载日期、标题、状态与正文 | 独立日期状态行、竖向和横向布局，窄窗纵向按原序阅读。 |
| `stats`、`stat` | 已实现 `#+begin stats [title]`，普通 GFM 表格的一行对应一张指标卡 | 名称、值、趋势、说明、迷你柱图、语义强调；窄窗自动收列。 |
| `progress` | 已实现 `#+begin progress [title]`，正文为带标签的普通 Markdown 无序列表 | 多项、百分比及 `完成量/总量`，数值可读，窄窗无溢出。 |
| `chart` | 已实现 `#+begin chart [title] {type=…}`，用 GFM 表格承载类别、单位及数值 | 条形、堆叠、热图、折线，保留原始数据和文本可访问性。 |
| `table` | 已实现 `#+begin table [title]`，复用 GFM 表格和现有 Markdown 源码编辑 | 可选排序、复制、行列和单元格强调。窄窗局部横移，发布保留原表顺序。 |
| `field`, `form` | 用参数卡和两种列表布局呈现说明、配置和值，匹配当前 ETAF 的文档语义 | 参数类型和状态、默认值、约束、窄窗键值布局、链接和静态导出。 |
| `file-tree`, `code-tree` | 已实现 Markdown 列表目录和围栏代码树，复用文件链接和语法高亮 | 目录折叠、键盘移动、相对文件、选中预览、长行换行、复制及完整导出。 |
| `project-tree` | 已实现工作区目录和有界展开，复用文件树的键盘交互和主题 | 根范围、目录和文件识别、刷新保留选择、静态回退。 |
| `chat` | 已实现用 Markdown 标题分组的消息、作者归属和时间行 | 长代码、时间与作者、键盘链接、完整复制。 |
| `tabs`, `code-tabs`, `tab-panel`, `swiper` | 已实现以同层 Markdown 标题分组的标签、代码和轮播，纯代码组可从围栏推断页名 | 初始页、键盘换页、窄窗导航、编辑别处保留选择。只挂载活动页，按源顺序导出所有页。 |
| `details`, `accordion` | 已实现原生单块折叠和同层 Markdown 标题分组，复用选页的源码与状态模型 | 单开、多开、默认展开、鼠标键盘、闭合卸载正文、打印保留全部内容。 |
| `window`, `demo` | 已实现限高阅读窗与可展开源码的 Markdown 演示 | 独立焦点、窗口局部滚动、逐字符复制、窄窗换行和完整导出。 |
| `diff` | 已实现只读比较，用两份普通 Markdown 围栏，共享字词比较的有界算法 | 并排/统一切换、窄窗自动堆叠、配对行、完整复制和对应行源码。 |
| `pros-cons` | 已实现双栏比较环境，支持自定义栏头、普通 Markdown 和跨栏引用 | 语义各自可读，窄窗按源顺序堆叠，结构有误时保留可读内容。 |
| `keymap`, `breadcrumb` | 已实现键帽速查和文档路径，使用列表、语义化标签和现有链接导航 | 当前项、键位分组、紧凑时的换行、键盘打开链接。 |
| `log`, `statusbar` | 已支持 Markdown 中的级别、时间、模式、快捷键和状态文字 | 与正文共用字体，宽窄窗重排，静态导出保留原文与配置。 |
| `home-box`, `image-card`, `link-card` | 已实现首页卡、图片卡和链接卡，复用文档框体、附件解析与宿主链接入口 | 主动作可键盘到达，卡片保持独立次链接、自然图片比例和普通 Markdown 回退。 |
| `qrcode` | 已实现离线二维码，可用 `text` 属性或普通文本围栏，保留原始值 | 深浅主题下保持黑白编码、安全区与方形比例，容量不足仍显示原文。 |
| `npm-badge`, `npm-to` | 已实现静态包元数据和围栏命令转换，复用标签页 | 保留包名与版本、窄窗工具选项、活动命令复制、复杂脚本原文和静态导出。 |
| `include`, `code-ref`, `symbol` | 已实现本地摘录和 Emacs 符号卡，支持源码定位、帮助、命令签名和键位。行内符号也可以写作者提供的释义和链接 | 转到源行或原生帮助、切换笔记时清除旧结果、发布使用作者回退。 |
| `git-log`, `git-diff` | 已实现 Git 与 Jujutsu 的按路径历史和统一补丁，支持键盘复制对象 ID 和补丁 | 已删除文件、仓库边界、刷新和异常回退、窄窗元数据。 |
| `run` | 已接入原生编译命令输入和项目输出面板，卡片显示状态和有界输出 | 运行由按键触发，Emacs 审核后执行；退出、取消、停止可追踪，导出保留作者命令。 |

父组件记录所有子节点数据：`col`、`step`、`event`、`stat`、`tab`、`collapse`、`before`、`after`、`pro`、`con`、`slide`、`file`。对应的 Noema 源优先使用已有列分隔、标题、列表、表格、围栏或必要的环境嵌套。`list`、`list-item`、`table-block`、`table-row`、`cell`、`code-block` 已由 Markdown 解析节点表达，验证列表、表格和围栏传给组件时保留原来的子内容。

## 内联、源语法和通用交互

| 能力 | 已有基础与需验证的补齐点 |
| --- | --- |
| CommonMark/GFM 与可选方言 | Noema 为笔记使用统一的 CommonMark/GFM 基线，定义列表、缩写等能力随语法启用。编辑器、HTML 和 LaTeX 的对应入口、转义、嵌套和打印语义见下方验证。上游方言开关属于 ETAF 宿主配置，Noema 的笔记采用统一解析契约。 |
| YAML、Wiki、图像与视频 | 复用 Noema metadata、Wiki 符号解析、附件和预览，核对 YAML 中作者、日期、状态等字段，媒体海报、连续浏览、播放/暂停、失效回退及有界缓存。 |
| 脚注、任务框、标题导航 | 已有脚注、TOC 和源码任务框。验证脚注往返、书签/标题跳转、原位写回与撤销、键盘导航。 |
| 高亮、剧透、词汇表、注释 | `@@highlight`、`@@spoiler`、`@@gloss`、`@@annotation` 和 `@@hidden` 保留语义色、可键盘操作的释义和只在源稿显示的说明。 |
| `kbd`、徽章、语义色、符号 | 已实现 Noema 行内命令，键帽沿用 `<kbd>`，徽章和色片使用主题语义。符号卡用作者写的释义或链接。 |
| 告警、折叠和代码 info string | 已实现可选行号和起始号、连续尾行折叠，以及差异、焦点、警告、错误、词级标记、空白和缩进显示。保留代码标题、`{行号}` 与原稿复制。 |
| 块公式、Mermaid、媒体查询 | Noema 复用 `\[…\]` 与 KaTeX、既有 Mermaid 和共享灯箱。作者可用分栏的 `min-width`、轨宽和 `wrap` 声明视口收缩行为。图表、媒体、分栏样例记录了主题、宽窄及导出结果。 |
| 阅读与源交互 | Noema 保留原位编辑及源码入口。两侧各自验证可调版心、目录定位、全文搜索、焦点返回、鼠标和键盘导航。可选阅读视图的跟随应以源锚点验证，并保证拖动选区或历史返回时无意外滚动。 |
| 扩展定义 | 上游允许宿主注册新节点、属性、子项和视图。Noema 用笔记内的 `component` 声明复用有类型的样式和交互。定义随 Markdown 移动，编辑器、HTML 与打印共享对应的原生语义。 |

[使用手册](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/docs/manual.md) · [上游展示文档](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/examples/widgets-showcase.markdown)

## 交付与验收顺序

1. Aaron 文档浮窗。用现有配置手册验证版心、目录和动作；Wave、Dragon、Lotus 均加载，宽窗静止居中，窄窗仍能导航。验证文档历史、标题跳转和主题切换。
2. Noema 组件表现与交互的样板。选截图中能直接对照的进度、指标、排序表与 Diff；输入要能以普通 Markdown 阅读。用 Day/Night、桌面/窄窗、鼠标/键盘和保存前后回读验收。
3. 普通语法、静态组件与多面板交互。共享边界、属性和子项模型，逐批通过文件读回、撤销、HTML/发布和 PDF 回退；完整清单每一项都要有用例。
4. 引用、文件、版本与显式运行。为动态组件建立真实工作区 fixture，覆盖授权目标、错误、过期结果和发布快照。保留现有后端的状态及操作边界。
5. 增量与真实 WebKit。用普通段落编辑和结构编辑检查等价性，记录模块加载后的新笔记挂载、同步输入 p50/p95、两个浏览器帧间隔、DOM 复用和屏幕位置。ETAF 标注的帧预算与 Noema 的 WebKit 延迟分别记录，两边使用不同渲染层。

每批都检查既有 `org-env` 与字体，用现有常用笔记和同一套混合中文、英文、数学、代码、表格样例做前后对照。组件颜色与可用状态对照本主题。将本地 GUI 或 WebKit 检查与结构、源码和行为测试的结果一并记录。

### 首个 Noema 组件的验证

`progress` 复用 `org-env` 的标题、侧线和结束标记，编辑器只将正文列表替换为图形进度和文本值。宽版按标签、轨道、数值三列对齐，窄版用两行保全标签与数值。第二轮 Gemini 验收通过。WebKit 27.2 中用 1060 px 的深浅主题和 425 px 的深色主题验证无组件横向溢出，值与正文的字族、字号、字重和行高相同。Go 预处理加 Pandoc 的 LaTeX 输出保留了标题和列表。截图与审阅在本机 `.agent/views/etaf-md/noema-progress/`。 [当前语法](../../noema/design/syntax.md#progress-rows)

实测中，在笔记前插入文字后，CodeMirror 可保留进度组件的 DOM。点击原来取了旧起点，修复后使用该 DOM 在当前文档中的位置。行为测试覆盖插入后点开源文，以及光标在进度正文、环境标题、结束标记之间切换。另用真实 WebKit 的滚动检查验证点击、离开与惯性滚动期间的稳定性。

在同一台 Mac 的 WebKit 27.2 中，用同一个进度块加合成段落做一次定向测量。编辑（30 次固定宽度替换）的同步 `dispatch` 观测没有计入后续布局与绘制，时间分辨率约 1 ms。9 KB、89 KB、449 KB 的测试文档中，挂载分别为 33、43、68 ms；进度数据编辑的中位数均为 1 ms，p95 分别为 2、4、3 ms。结果提供下批组件的参考，覆盖范围仅为这三个输入和这次运行。

### 指标卡验证

`stats` 从 GFM 表格读取指标和值，支持趋势、补充说明、等间隔迷你柱图和语义色。显示层与进度块共享正文组件生命周期，编辑时仍使用原有表格。WebKit 27.2 实测宽屏双主题三列、425 px 深色单列，组件无横向溢出，检查了点击回源码和正文排版。Gemini 将高饱和趋势色列为第一轮阻断点，改用语义色并减弱图形色后复审通过。Go 预处理加 Pandoc 的 LaTeX 输出保留了标题和源表的值与趋势。样例、截图和审阅在本机 `.agent/views/etaf-md/noema-stats/`。 [当前语法](../../noema/design/syntax.md#metric-cards)

### 图表验证

`chart` 复用 GFM 的解析结果和 `org-env` 的正文渲染生命周期。条形图共用连续零线，构成图提供原值和占比，热图区分空值、零、正数和负数，折线的缺失值断开并保留数据表。宽屏深浅主题及 425 px 的深色窗口验证了字体、字号、字重、行高和原地编辑。Gemini 复审通过了浅色图例、窄窗热图、连续零线和更轻的数据表。Node 与 Go 的 LaTeX 测试共用同一份预处理样例，输出的表格和彩色 WebView 图形读取同一份源数据。 [当前语法](../../noema/design/syntax.md#data-charts)

长文实测暴露了一个高度补偿的时序问题。CodeMirror 在 `requestMeasure` 的写入回调结束后补偿高度映射差量，Noema 此前在回调中也写了滚动位置，焦点处于编辑器时会叠加两次。修正后，Noema 在同帧微任务中按文档锚点校正。浏览器探针覆盖外部光标位置、焦点有无、退出编辑、惯性滚动和紧随点击的滚动；图表、指标卡、进度块三组均通过。样例、截图、审阅和实测记录存于本机 `.agent/views/etaf-md/noema-chart/`。

### 时间线与步骤验证

`timeline` 以普通列表承载内容，日期与状态在同一行，事件标题独立一行。宽视口横排卡片，425 px 窄窗沿轴线按原顺序向下阅读。`steps` 保留 Markdown 有序列表的起始号，使用任务标记标出已完成、当前和等待三种状态。转义过的方括号按文字显示。Gemini 复审通过了宽窄布局、卡片层级及既有排版。实测还检查了滚动、源码回读、行内链接与数学，以及保留编号的 LaTeX 回退。样例与截图存于本机 `.agent/views/etaf-md/noema-sequences/`。 [当前语法](../../noema/design/syntax.md#timelines-and-steps)

### 可排序表格验证

`table` 采用三线表，支持行、列和单元格的语义高亮，激活的列有底色、细线与方向指示。排序保持相同键值的原始顺序，剪贴板保留所见行序、原始对齐、行内标记和引用式链接定义。点击重排后的单元格使用它在原表中的位置。WebKit 的 1060 px 深浅主题与 425 px 深色验证了键盘排序和复制、窄窗横移及原地编辑。Gemini 最后复查通过了窄窗的工具条，验证样例与截图存于本机 `.agent/views/etaf-md/noema-tables/`。 [当前语法](../../noema/design/syntax.md#sortable-document-tables)

### 文档框体和对齐验证

`box`、`card` 与 `panel` 沿用 `org-env` 的标题、侧轨和结束记号，分别提供阅读框、明确的主链接和可见状态。四种对齐环境承载普通 Markdown。复审后默认对齐正文栏，面板状态在宽窗与正文并排，窄窗顺序换行。验证了 WebKit 宽窄与深浅主题、完整窄窗面板、键盘激活卡片链接、原地源码切换和滚动稳定性。引用在 Node 与 Go 的 LaTeX 回退中保留标题、描述、目的地和状态，引号中的逗号和分号有共用回归用例。样例与 Gemini 复审记录存于本机 `.agent/views/etaf-md/noema-frames/`。 [当前语法](../../noema/design/syntax.md#document-frames-and-alignment)

### 日志、导航和双栏比较验证

`log` 在宽窗对齐时间、级别和正文，窄窗将正文放到下一行。`keymap` 共用键帽与说明的对齐线，`breadcrumb` 可用键盘打开链接，`statusbar` 显示由作者提供的模式、键位和说明。`pros-cons` 在窄窗按源顺序展开两栏，允许引用定义跨栏使用。Gemini 阅读实际 WebKit 截图后指出窄窗键位说明拆字，复查时确认了修正后的对齐和换行。通过了 1060 px 深浅主题和 425 px 深色的字体、溢出、原地编辑和滚动检查。Node 与 Go 共用 LaTeX 样例，覆盖有效比较、格式错误的比较和状态文字。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-reading/`。 [当前语法](../../noema/design/syntax.md#reading-and-navigation-blocks)

### 二维码验证

ETAF 使用 `qrencode` 与磁盘 PNG 缓存。Noema 用固定版本的 `uqr` 在本地生成带四格安全区的 SVG，沿用 WebView 渲染缓存。宽窗图文并排，窄窗保留扫描区域和全文。macOS Vision 从 1060 px 深浅主题和 425 px 深色 WebKit 截图各解出了完整的 URL 与多行中文，实测图像为正方形、正文沿用原排版、选入源码或离开组件后文档与滚动稳定。Gemini 通过对齐、留白与文字层级审查。回归测试涵盖注释标记和布局属性的字面值、块引用、围栏缩进、超长回退与导出。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-qrcode/`。 [当前语法](../../noema/design/syntax.md#qr-codes) · [UnJS uqr](https://github.com/unjs/uqr) · [ETAF 二维码实现](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/lisp/etaf-md-qrcode.el)

### 首页卡、链接卡和图片卡验证

三种卡片沿用 Noema 的标题、侧轨和正文排版，主链接用带细框和箭头的动作入口。WebKit 的 1060 px 深浅主题与 425 px 深色实测包含键盘激活、卡片表面点击、相对次链接、嵌套主链接、原地源码和无横向溢出。作者态的正文可原地打开源码，发布页的内外卡片各自命中主链接。图片使用现有附件路径解析，宽窄窗都以完整原比例展示。Go 与 Node 共用导出样例，Markdown 写法保留图片，`src` 写法保留路径和替代文本。Gemini 复审通过主次动作、图片完整性和宽窄对齐。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-cover-cards/`。 [当前语法](../../noema/design/syntax.md#home-link-and-image-cards)

### 标签页与轮播验证

四种分段视图由 Markdown 标题和围栏定义。只在活动页挂正文，实际 WebKit 证实切到图片页前资源请求为零。下一页、上一页和键盘移动保留文档视口，窄窗长标签只滚动标签条。页面选择跟随环境源标记的位置，离屏后在文首插字、Source 往返、折叠及分栏转原位编辑都保留状态。同标题同正文的两个组各自保留原有选择。WebKit 实测确认页内链接、任务框、原地源码、深浅字体和布局，Gemini 通过四种视图的当前项、窄窗方向按钮和代码区边界审查。HTML 与共用 Node/Go LaTeX 样例按原序保留全部内容。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-tabs/`。 [当前语法](../../noema/design/syntax.md#tabbed-documents-and-examples)

### 单块折叠与折叠组验证

`details` 与 `accordion` 复用原生披露控件、Markdown 标题和按源位置保存的阅读状态。关闭正文时卸载其节点。重新打开混合嵌套的内容后，各组标签页和折叠沿用各自的选择。WebKit 宽窄实测核对键盘、鼠标、单开与多开、源码打开、原字体和已发布页面的折叠组互斥。PDF 和浏览器打印显示完整正文，Go 与 Node 的 LaTeX 回退保留各节原文。Gemini 通过箭头、源码控件、展开层级与窄窗换行审查。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-disclosures/`。 [当前语法](../../noema/design/syntax.md#details-and-accordions)

### 只读 Diff 验证

`diff` 对两份 Markdown 围栏做有界的行对齐，配对的变更行显示词级差异。窄窗统一显示同一份对齐结果，保留双列行号和删增符号。独立 WebKit 复核在普通正文、标签页、折叠和分栏中逐行打开正确源码，复制内容逐字符一致。Go 与 Node 的 LaTeX 样例覆盖 raw 格式标签和引用中的 Diff，实际 Pandoc 把两边保留为字面代码。比较超限时保留两段带标签的文本。Gemini 复审通过清除代码框后的行级颜色、词级标记和窄窗字行布局。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-diff/`。 [当前语法](../../noema/design/syntax.md#read-only-comparisons)

### 文件树与代码树验证

`file-tree` 用普通 Markdown 列表定义目录。相对路径交给现有 Emacs 链接入口，显式链接保留原目标。`code-tree` 只高亮选中的文件，宽窗并排显示目录与代码，窄窗沿文档顺序排列。代码预览支持长行换行、局部滚动、原生选区与逐字符复制。目录展开和选中文件按名称及路径记忆，在同块插入文件后仍指向原目标。独立 WebKit 复核覆盖长树键盘导航、中文路径、折叠打印与分栏中的预览。Go 和 Node 共用 LaTeX 样例，实际 Pandoc 验证列表中的 raw 格式示例保留为字面代码。样例、截图和 Gemini 审阅存于本机 `.agent/views/etaf-md/noema-trees/`。 [当前语法](../../noema/design/syntax.md#file-and-code-trees)

### 参数卡与字段列表验证

`field` 参数卡显示签名、状态、正文和约束。字段列表对齐名称和值，`form` 使用 ETAF 文档中的名称在上和值在下的读取布局。两种列表共用 Markdown 解析与链接处理，遵循转义，保留链接标题和代码里的冒号。宽窄 WebKit 实测覆盖正文排版、键盘打开类型链接与原地源码，Gemini 复审通过窄窗状态标签。实际 Pandoc 保留参数名、类型、默认值、约束和字段列表。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-fields/`。 [当前语法](../../noema/design/syntax.md#parameter-cards-and-field-lists)

### 阅读窗与演示块验证

`window` 以既有环境标题标明内容，高度由作者设置，达到上限后显示局部滚动条。`demo` 将效果留在上方，把源码展开与复制放在底栏的独立焦点中。源码区按需挂载，引用和列表中的演示保留原始 Markdown。发布页面显示已批准的演示正文，PDF 与实际 Pandoc 检查覆盖完整阅读窗内容。独立 WebKit 复核验证了分栏内的点击、拖动局部滚动条、引用与列表的精确复制，Gemini 复审通过宽窄布局和控件。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-demos/`。 [当前语法](../../noema/design/syntax.md#document-windows-and-demonstrations)

### 对话验证

`chat` 用同层标题分组，时间居中，作者的答复沿右侧排列。正文沿用 Markdown 和既有字体，窄窗代码跟随消息宽度换行。复制读取原稿，发布页面显示已批准的内容。WebKit 测试覆盖左右归属、长代码、键盘链接、整段复制和原地源码，Gemini 复审通过宽窄布局。实际 Pandoc 检查确认常规对话里的时间、作者及围栏字面代码都保留。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-chat/`。 [当前语法](../../noema/design/syntax.md#conversations)

### 包徽章和命令转换验证

`npm-badge` 显示作者提供的版本和下载文字。`npm-to` 共用一份 shell 分词结果，识别单行命令和引号外的 `&&`。各管理器使用其官方 CLI 写法，保留包范围、版本与引号内参数。复杂脚本保留原文。编辑态只挂载当前工具的面板，发布把配置过的工具一起列出，实际 Pandoc 导出保留原始 npm 命令。WebKit 样例覆盖 425 px 五个标签、键盘切换、原样复制和编辑后的选择记忆，独立复核还覆盖 361 px 双层标签页。Gemini 复审通过宽窄布局。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-packages/`。 [当前语法](../../noema/design/syntax.md#package-metadata-and-commands) · [pnpm CLI](https://pnpm.io/pnpm-cli) · [Yarn CLI](https://yarnpkg.com/cli) · [Bun 安装](https://bun.com/docs/pm/cli/install) · [Deno CLI](https://docs.deno.com/runtime/reference/cli/)

### 提示块验证

Markdown 引用从首行读取语义、默认标题和 `+`、`-` 折叠状态。原生提示保留 Noema 环境标题、侧线和结束符，标题旁的箭头折叠正文。编辑器与发布共用 MarkdownIt 的块边界。列表和标签页里的折叠按原稿位置记忆，正文在展开时挂载，宽窄 WebKit 的实测中收起时图像请求为零。PDF 和实际 Pandoc 保留完整正文，原地源码编辑与滚动复核另有测试。Gemini 用窄屏展开和宽屏收起的实机图确认了调整后的控件位置和排版。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-callouts/`。 [当前语法](../../noema/design/syntax.md#callouts)

### 代码围栏验证

行号、行与词级标记、可选空白符和缩进线沿用代码卡片字号。在 425 px 的 WebKit 截图中，长行的续行保持在源码列。折叠尾部保留首行和源码选择，复制包含注释的完整代码。独立复核覆盖列表、引用、相邻围栏、源头缩进编辑和 5,000 行样例，长块收起时样例仅挂载前三个代码行。发布 HTML 保留可展开尾部，PDF 包含全部行。实际 Pandoc 验证完整代码正文与指定起始行号输出。Gemini 复审通过续行位置、空白符和焦点状态。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-fences/`。 [当前语法](../../noema/design/syntax.md#code-fence-presentation)

### 行内阅读验证

答案原位展开，术语、注解和符号卡可以用键盘开启和关闭。窄窗附注在母句之后留出空间，并对齐正文左边，关闭后恢复间距。WebKit 测试覆盖 425 px 深色与 1060 px 深浅色、Standalone、链接、数学和源码往返。独立复核另覆盖标签页、分栏和原生折叠内的点击。Node、Go、Pandoc 和 HTML 验证展开释义与省略源稿说明的处理，含原生标题、未闭合的附加属性与代码字面内容。Gemini 复审通过附注边界、极窄视口的标点间距和键帽、徽章、色片。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-inline/`。 [当前语法](../../noema/design/syntax.md#inline-reading-controls)

### 工作区摘录验证

`include` 和 `code-ref` 按行、标记、Markdown 章节或定义读源码。服务端用 CommonMark 块定位章节，TypeScript 和 JavaScript 用 Lezer 定位完整定义。WebKit 的真实临时项目验证 CRLF 复制、源行跳转参数、点击刷新、滚到视野后加载，以及错误时恢复作者回退。独立复核覆盖标签页未激活时零请求、同窗切换文件、外链越界拒绝和 Unicode 符号名。导出使用作者回退。Gemini 核对了宽窄截图的路径、行范围、操作区和完整错误图。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-excerpts/`。 [当前语法](../../noema/design/syntax.md#workspace-source-excerpts)

### 工作区目录验证

`project-tree` 从已保存笔记的工作区读取有限深度的目录。它复用文件树的分支和键盘移动，刷新后按同一路径恢复文件夹状态。WebKit 以真实临时项目验证键盘开文件、长文件名、无横向溢出、刷新和源码往返。共享 Node 与 Go 导出验证只保留作者回退。Gemini 复审通过文件与目录图标、窄窗续行和操作区。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-project-tree/`。 [当前语法](../../noema/design/syntax.md#workspace-directory-tree)

### 仓库历史和补丁验证

使用真实 Git 和 Jujutsu 0.45.1 临时仓库验证历史、修订范围、已删除文件以及带方括号、引号或空格的路径。只读操作前后，Git 索引字节和 Jujutsu 操作日志相同。独立复核发现了子目录笔记引用已删除根目录文件，以及空标记错误匹配外层仓库的问题，修正后均纳入回归样例。WebKit 覆盖分栏中的活动页惰性请求、刷新错误回退、键盘复制完整对象 ID 与补丁。发布 HTML、PDF 和 Pandoc 使用作者内容和引用参数。Gemini 第一轮指出窄窗的作者名断词，作者和标题移到整行后复审通过。补丁截图包含真实增删行。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-repository/`。 [当前语法](../../noema/design/syntax.md#repository-history-and-patches)

### Emacs 符号验证

符号卡显示实际 Emacs 会话的命令签名、第一段帮助、键位和 Lisp 文件名，点击可进原生帮助或定义。独立复核覆盖函数、变量、面孔、尚未加载的符号、分栏内的惰性加载及切换笔记时取消旧显示。函数和变量的动态文档属性只留给原生帮助处理，自动查阅只读取现有文档字符串和引用。实际 HTML、PDF 和 Pandoc 保留作者文本和符号名。Gemini 确认 UTF-8 引号、窄窗的完整签名边框及按钮间距，保留原环境和字体设置。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-symbols/`。 [当前语法](../../noema/design/syntax.md#emacs-symbol-cards)

### 文档运行验证

`run` 在用户点击后调用 Emacs 自带的编译命令输入，然后通过项目输出机制执行。原生测试以合成指令验证取消输入与执行审阅后修改的命令。WebKit 经实际 Emacs 网关验证成功、失败退出码、停止及打开原生输出，且原稿保持完整。卡片显示近期输出，状态请求暂时失败时继续重连。独立复核验证了切换标签页后跟踪同一次启动。Pandoc 和 HTML 保留作者命令及说明。Gemini 复审通过完整的窄窗命令换行、状态层次、输出区域以及原生环境和字体。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-run/`。 [当前语法](../../noema/design/syntax.md#commands-in-documents)

### 分栏验证

ETAF-MD 0.3.0 把布局、等宽卡片和分栏统一为 `columns`，按可用字宽计算每行的列数。Noema 在原有分隔符上加入份数、字宽和百分比轨道，并以 WebKit 实际测得的栏宽计算换行。分栏改变时按源顺序调整原有节点。1060、720 和 425 px 的 WebKit 样例分别测得三列、两列和一列，混合轨宽在放不下时堆叠且没有横向溢出。独立复核还验证了旧百分比布局、标签页状态和文末源码往返的字节保真。Standalone 使用同一布局函数，Node 和 Go 的 LaTeX 变换以约 80 字的标称行宽计算印刷比例，Pandoc 经 XeLaTeX 实际生成了包含全部栏的 PDF。Gemini 复审通过随栏宽延伸的原生标题线、同行等高竖线和窄窗堆叠分隔。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-columns/`。 [当前语法](../../noema/design/syntax.md#responsive-columns) · [ETAF 分栏源码](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/lisp/etaf-md-nodes.el#L191)

### 脚注和引用式链接验证

正文、卡片、分栏和标签页共享 Markdown 定义，脚注按定义出现顺序编号。编辑器与独立阅读页各验证了重复引用的精确回跳。独立复核覆盖隐藏标记、嵌套标签页、编辑定义后的回跳、列表边界失效以及 Unicode 锚点。围栏保留字面代码，HTML 评论使用独立锚点。实际 Pandoc 输出保留跨块脚注、缩进续行和紧邻的引用式链接。Pandoc 对导出的评论和重名定义仍采用自身的全篇解析规则。Gemini 用 1060 px 深色编辑器和 425 px 浅色独立阅读页复审通过了脚注层次、末尾回链和两侧留白。样例、截图和审阅存于本机 `.agent/views/etaf-md/noema-references/`。 [当前语法](../../noema/design/syntax.md#document-references)

### 任务框验证

任务框保留原勾选样式，可用鼠标、Space 或 Enter 逐项改变 Markdown 标记。控件在状态转换后保留焦点，每次操作可以单独撤销。发布 HTML 在紧凑和宽松列表中都显示完成状态。真实 WebKit 验证了两次键盘操作、单次撤销、源码变化和焦点复用，Gemini 在 1060 px 和 425 px 的实机图中确认了焦点环、纵向对齐和完成态层次。样例与审阅存于本机 `.agent/views/etaf-md/noema-tasks/`。 [当前语法](../../noema/design/syntax.md#task-lists)

### 媒体验证

图片与 Mermaid 图共用放大对话框。真实 WebKit 验证了键盘开启、关闭后归还焦点、生成图的清晰渲染以及逐字节保留 Markdown。独立 HTML 使用同一查看器打开已内嵌的离线图片。实际 H.264 样例以浏览器原生控件载入，初始暂停，播放与暂停都成功。行内图库的左右切换沿用已有交互。Gemini 通过了宽屏图片与 425 px 图表的比例、关闭按钮和外缘留白。样例与审阅存于本机 `.agent/views/etaf-md/noema-media/`。 [当前语法](../../noema/design/syntax.md#media-previews)

### 独立阅读页验证

工具条提供目录与主题切换，带答案的笔记另有全篇遮罩开关。宽窗的目录靠右定位，窄窗目录在正文前展开，标题仍完整可读。WebKit 实测了焦点进入目录、跳转后聚焦标题、Escape 归还焦点、Shift+S 批量显隐和明暗切换，425 px 无横向溢出。Gemini 通过了宽窗深色与窄窗浅色的布局、焦点和原生环境外观。样例与审阅存于本机 `.agent/views/etaf-md/noema-standalone-reader/`。 [读取方法](../../noema/design/syntax.md#standalone-reading-controls)

### 编辑器阅读快捷键验证

键盘链接预览复用已有链接解析与操作，在光标对侧显示同主题卡片。Escape 归还编辑焦点。全篇答案开关使用文档视图状态，后挂载的标签页读取同一状态，打开另一篇笔记时恢复该笔记的初始显隐。WebKit 验证了两条实际快捷键、重复引用的目标、未访问标签页、单项切换、会话切换以及原稿保真。Gemini 复审通过了两个视口的预览位置、清晰的不透明纸面、单一目标与操作焦点。样例与审阅存于本机 `.agent/views/etaf-md/noema-editor-reading/`。 [快捷键](../../noema/design/syntax.md#editor-reading-shortcuts)

### 行内图标与语义高亮验证

`@@icon` 使用行内矢量笔画，提供可访问名称和文字回退，内置校对、关闭、静音、查找等常见形状。`@@highlight` 给作者的行内 Markdown 添加主题色效果，续行沿用相同内边距。WebKit 验证了原稿显露、独立 HTML 的可访问名称、425 px 续行及原生 NOTE 结束符。Node、Go 和实际 Pandoc 验证图标的文字回退、高亮内的粗体与代码，以及源稿说明的省略。Gemini 复审通过了宽窄、深浅主题中的基线和留白。样例与审阅存于本机 `.agent/views/etaf-md/noema-inline-icons/`。 [当前语法](../../noema/design/syntax.md#inline-reading-controls)

### 定义列表与缩写验证

定义列表识别冒号和波浪号、多个别名共用释义、同词多义与缩进续段。缩写按整词标注，释义跨正文、卡片、折叠和分栏生效。独立 WebKit 复核通过了围栏和注释的隔离、普通环境内定义、`#pragma` 术语、延续段内的强调和链接，以及 emoji 和链接地址的边界。Node、Go 和实际 Pandoc 验证了合并别名、保留多义和打印缩写释义。Gemini 通过了宽窄的术语层次、续段和原生环境外观。样例与审阅存于本机 `.agent/views/etaf-md/noema-definitions/`。 [当前语法](../../noema/design/syntax.md#definition-lists-and-abbreviations) · [MarkdownIt 定义列表](https://github.com/markdown-it/markdown-it-deflist) · [MarkdownIt 缩写](https://github.com/markdown-it/markdown-it-abbr)

### 增量索引与性能验证

ETAF-MD 用显式变更区间寻找可重用块，扩大到相邻安全边界，遇到未闭合围栏和会改变全篇定义的编辑时回到更完整的解析。Noema 的引用与定义列表索引复用两侧为空行的单行纯文字段落。新标记、变动的行数、缩进、远处容器的起始行、链接定义和模板边界继续由完整文档解析。回归验收覆盖切换同一段落的文字、加入定义标记、删除远处列表起始行、更新缩写和复用已挂载卡片。 [ETAF-MD 增量解析源码](https://github.com/emacs-taf/etaf-md/blob/b4157e5c88a5df32a0bb5d74a77aa805ba62d825/lisp/etaf-md-model.el#L1435)

同一台 Mac 的 WebKit 在 1060 × 800 下交替运行基线与改动三次。每次把末尾卡片保在视口，执行 25 次句尾输入，丢掉前 5 次。下表取各次统计量的中位数，单位为毫秒。两帧时钟反映浏览器调度，数据覆盖合成文档和这一类编辑。

| 带引用的文档大小 | 同步输入中位数 基线 → 改动 | 同步输入 p95 基线 → 改动 | 两帧 p95 基线 → 改动 |
| --- | ---: | ---: | ---: |
| 10,314 字节 | 5 → 2 | 8 → 6 | 35 → 34 |
| 101,844 字节 | 5 → 3 | 10 → 7 | 34 → 34 |
| 508,644 字节 | 8 → 4 | 10 → 8 | 35 → 34 |

无引用的对照中，三种大小的同步 p95 分别为 6 → 7、6 → 8、9 → 8 毫秒。引用场景的同步开销下降，两帧样本大致维持现有刷新周期。原始数据、负载、浏览器脚本和回归记录存于本机 `.agent/views/etaf-md/noema-incremental/`。

结构对照使用另一份 101,854 字节笔记。基线 `351c4c1` 与本阶段成品交替运行三次，各场景每次保留 7 个样本。下表是各次统计量的中位数，单位为毫秒。新笔记挂载包含创建编辑器和解析笔记，WebKit 与 JS 模块已加载。

| 操作 | 同步中位数 基线 → 成品 | 同步 p95 基线 → 成品 | 两帧 p95 基线 → 成品 |
| --- | ---: | ---: | ---: |
| 挂载新笔记 | 7 → 8 | 8 → 9 | 38 → 38 |
| 文首插入段落 | 15 → 16 | 18 → 19 | 34 → 34 |
| 分割末尾段落 | 15 → 15 | 16 → 16 | 33 → 34 |
| 删除环境结束行 | 14 → 14 | 15 → 15 | 34 → 33 |
| 删除代码围栏结束标记 | 14 → 14 | 14 → 15 | 33 → 33 |
| 修改链接定义 | 15 → 15 | 15 → 16 | 34 → 26 |

两帧采样窗口里的最大间隔分别为 26 与 25 ms，两边均无窗口超过 50 ms。两个版本均在分割末尾段落时复用卡片 DOM（21/21），在文首插入与修改定义时重挂卡片（各 21/21）。文首插入后的卡片最大屏幕位置差在两边均为 37.1 px，分割或更新引用为 0 px。环境或围栏失去边界后，两边都收起卡片。独立的全局滚动检查仍复现两个已有的左右环绕表格用例。 [滚动检查基线](../../noema/design/scroll-ownership.md)

### 声明式构件验证

笔记可声明一个命名构件，为卡片、阅读框、面板和原生提示统一设置默认样式。实例保留各自的标题、正文和覆盖项。声明放在使用位置之后也有效，代码示例和注释不注册定义。属性受对应构件类型限制，未解析的实例保留可读正文。 [当前语法](../../noema/design/syntax.md#reusable-document-components)

在合成笔记中用 WebKit 验证了默认值修改、分栏、非相关环境 DOM 复用、键盘开合与返回源稿后的展开状态，还比较了独立 HTML 的窄窗顺序和横向边界。Node 和 Go 共用的样例、实际 Pandoc 输出覆盖了继承描述、局部覆盖、打印分栏和纯正文回退。`@@hidden` 标记的源稿文字在 HTML 与 LaTeX 中均省略。Gemini 经 `agy` 复审通过了 1060 px 编辑器与 425 px 独立页。分栏内的新构件标签沿用原生标签样式，作者选择 `divider=off` 时通过留白区分列，原生环境的细侧轨和结尾记号保留。样例、截图与审阅存于本机 `.agent/views/etaf-md/noema-components/`。

## Emacs China 发布帖复审（2026-11-27）

复审固定在 ETAF-MD `397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47`（0.3.10）和 Noema `2b2439b`，读取了首帖及其余 22 条回复。实际加载当前 ETAF-MD 后仍枚举到 59 个注册项，其中 53 个可写名称全部出现在前述 Noema 对照表。首帖列出的容器、子项与工作区组件已有对应入口。扩展层的边界是：ETAF 可由宿主注册任意节点的属性、子项和视图函数，Noema 的 `component` 在单篇笔记内复用受类型约束的现有框体与提示块。 [发布帖](https://emacs-china.org/t/etaf-md-emacs-markdown/32194) · [ETAF-MD 注册契约](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/lisp/etaf-md-node.el) · [Noema 构件契约](../../noema/design/syntax.md#reusable-document-components)

### 三层排版与 300 ms 的边界

| 层 | ETAF 的具体做法 | Noema 对应的检查点 |
| --- | --- | --- |
| 图表几何 | 单个 QuickJS 工作线程用 Pele 决定节点、标签盒和连线路由，MathJax 另把 TeX 转为 SVG。SVG 色值被展开成 `librsvg` 能直接绘制的值。 | WebView 保留现有图表显示和交互。若要做后台矢量导出，可评估无 DOM 的 SVG 入口，并先核对数学标签、字体、尺寸与纸面输出。 [原生桥接](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/native/bridge.js) |
| 实际字形测量 | 用 CoreText 的 `CTLineGetTypographicBounds` 或 Pango 布局的逻辑宽度，测量有字体栈、字号和粗斜样式的整段标签。桥接按这几项与文本缓存测量宽度。可移植 Linux 构建缺少 Pango 时可用估算。 | 编辑画面继续以 WebKit、Canvas 和实际 DOM 为测量依据。单独的原生测量器适合服务器导出一类无 WebView 场景，须验证字体回退、标点、粗斜体、链接和中英混排的宽度差。 [原生测量源码](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/native/etaf_md_typeset.c#L431) · [Pango 逻辑与墨迹边界](https://docs.gtk.org/Pango/method.Layout.get_extents.html) |
| 正文、组件与视口 | ETAF-MD 把行内样式交给 Ebox 的流式排版。EKP 是 Ebox 生态的 Knuth–Plass 实现。新版调整宽度时按需重算表格等依赖宽度的块，普通正文 VDOM 可复用。Ebox 合并重排与发布，目录导航代际可挡掉延迟的旧 resize 对齐。 | Noema 已有混排 Knuth–Plass、字素与标点禁则、Canvas 测量缓存。现在宽度失配时仍会重建带宽度约束的段落条目。可以先测量缩放过程的分词、宽度查询和 DP 分别花多少，再考虑复用与宽度无关的准备结果。标题跳转和尺寸变化相撞时，应以最新动作及其源锚点为准。 [单次重排提交](https://github.com/emacs-taf/etaf-md/commit/27c00b3ef6c41582955092f09a8271f0d0d9f6db) · [目录导航提交](https://github.com/emacs-taf/etaf-md/commit/169975d86052f7e97de66967a952b5ac72c994d6) · [EKP](https://github.com/emacs-taf/ekp) |

在 Apple M2 Max、Emacs 31.1 批处理、源码编译 CoreText 模块的条件下，用新版 `all-syntax.markdown` 做了两组三次独立进程试验。每次使用空盘缓存，两组都实际写出 28 张 Mermaid 和 6 个公式 SVG，无失败。

| 计时区间 | 三次范围 |
| --- | ---: |
| 文档已解析，从加载/排队原生出图到最后一个 SVG 落盘，未挂载阅读页 | 270–274 ms |
| 从创建笔记会话、挂载阅读页到最后一个 SVG 落盘 | 4.05–4.21 s |

第一条接近首帖数字。第二条计入本机批处理挂载阅读页和首次布局，仍以磁盘 SVG 为终点。GUI 首帧、用户可见整页完成，以及 Noema 运行同一图集的耗时都未测。之前 Noema 的 2–4 ms 是普通段落输入时的同步开销，两者度量的是不同操作。 [发布帖计时声明](https://emacs-china.org/t/etaf-md-emacs-markdown/32194/1) · [样例源稿](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/examples/all-syntax.markdown)

### `marmind` 是作者入口，Pele 是可选后端

实跑 ETAF 内置的 Pele 1.13.0 后，Markdown 标题和缩进列表的原文返回 `unsupported-diagram`。同一棵树按 Noema 的归一化方式生成带 `mindmap` 头的 Mermaid 后，Pele 输出包含全部节点的 SVG。Pele 官方以 Mermaid 12.1.0 内置图种为兼容目标，布局和部分配置行为由它自己的实现决定。兼容样例只验证了普通树节点，尚未覆盖 Noema 的数学、宏、配色或导出。 [Pele 兼容说明](https://pele.run/compatibility)

保留 `marmind` 和 `markmind` 有明确的作者侧收益。已有笔记可保留原来的可读缩进、中文和公式，作者可以用熟悉的标题与列表写树，且导出路径已有大纲回退。当前 Noema 会归一化节点并注入所用 KaTeX 宏，再按 Aaron 的静态脑图样式交给 Mermaid.js。通用 `mermaid` 围栏仍是跨工具迁移的常规入口。后端若重新评估，应采用同一份源稿检验节点分组、公式和宏、手动布局、配色、键盘查看和打印。 [Noema 脑图语法](../../noema/design/syntax.md#diagrams-and-figures)

### 配色可以借鉴语义分层

ETAF `auto` 取 Emacs 的 `default`、`shadow`、`link`、`outline-1` 和状态 faces。它从底色混入文字色的 6% 得到面板、8% 得到表头、18% 得到边线，从底色混入语义色的 14% 得到淡状态底色。Pele 的线、节点底、标签和图例系列再映射这套角色。`dark`、`light`、`sepia` 是完整的固定色盘。标题与正文的 1.35:1 区分条件只判断层级差，实际文字对背景的可读性仍需单独验收。 [ETAF 配色源码](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/lisp/etaf-md-theme.el#L214) · [图表角色映射](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/lisp/etaf-md-typeset.el#L436) · [WCAG 文本对比](https://www.w3.org/WAI/WCAG22/Understanding/contrast-minimum.html)

Aaron 的原生 ETAF 应用已有主题 token 桥，Noema WebView 也已有 Night 和暖纸调的 Day。实跑 WebKit 读取预设色值时，Day 面板 `#faf7f1` 上，指标用的 `--aaron-accent-sand` 为 4.79:1，普通告警 token 为 4.36:1，原生 `org-env` 的警告色为 4.83:1。这是颜色配对测量，实际组件是否达到目标取决于字号、合成底色和使用位置。可优先在现有主题内整理共同的状态角色，区分供文字用的状态前景、低饱和底面和装饰线。语义图表可跟随相同角色，保留作者显式指定的颜色。字体、原生环境的侧轨、标签和结束记号是视觉基线。 [Aaron 主题桥](../../../lisp/core/aaron-ui/aaron-ui-etaf.el)

### 帖子后续的工程项

- 方向键逐行滚动、按光标精确回源、窄窗表格单调收缩、TTY 高亮清理、一次宽度变动只发布一次，均可定位到源码。定向 Emacs 测试 16 项通过，覆盖这些机制中的尺寸、回源、真实原生出图和 palette/目录行为。Noema 最值得复测的是大图或宽表与键盘同用、缩放后立即点击目录、结构编辑后的源定位。 [方向键提交](https://github.com/emacs-taf/etaf-md/commit/331cedf13419e1195bb1af9ba38f7b00614d984e) · [回源与表格提交](https://github.com/emacs-taf/etaf-md/commit/e563aa036c03674b3060762b6cfb4cdcfcf55215)
- `etaf-install` 按模块版号、平台和 SHA-256 记录命中缓存。实际下载到的官方 0.3.10 tar 含 `native/manifest.json`，未包含根 Makefile 和 `examples/all-syntax.markdown`，与当前源码 CHANGELOG 的归档描述存在差异。当前源码删除了旧 Mermaid CLI 服务，缺少原生模块时保留围栏源码和可读的公式文本。 [官方包索引](https://etaf.top/packages/archive-contents) · [归档调整提交](https://github.com/emacs-taf/etaf-md/commit/51cf2a9983160229eddbfc1fc85b6b627eb605a6) · [原生渲染架构](https://github.com/emacs-taf/etaf-md/blob/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47/docs/architecture.md#L51)
- `etaf-export` 抓取已挂载页面，分成纸页 SVG，再交给 `rsvg-convert` 出矢量 PDF。Noema 现有学术 PDF 从 Markdown 经 Pandoc 与 LaTeX 配版，图表由页面提供 SVG 后转成矢量插图。ETAF 可借鉴的部分是纸张、边距、亮色打印与页码的即时预览，可单独评估屏幕外观导出。论坛的 Doom/straight 自动加载问题在上游源码已有兼容改动，本轮没有用 Doom 复测。 [ETAF PDF 扩展](https://github.com/emacs-taf/etaf-export/tree/6f67adaeeab50c3cadcc682ac651206d4d73195b) · [自动加载修正](https://github.com/emacs-taf/etaf-md/commit/397cccbbcd0030fa28e0cfe70f1cb1c13ba92d47) · [Noema 学术 PDF](../../noema/design/latex-export-style.md)

下一轮可优先选择两条可验证的主线。交互性能用缩窗、放宽、立刻点目录和长卡片滚动的一整条轨迹测主线程开销、DOM 复用与最终源位置。UI 配色用相同一页的 Day 与 Night 核对文字对比、语义色和弱结构线。后台矢量出图适合另做原型评估，收益应由无页面导出和编辑器帧时间的数据支持。Noema 图表、导出、生命周期与大文档定向测试 53/53 通过。原始计时、测试、计算色值及探针在本机 `.agent/views/etaf-md/forum-audit-2026-11-27/`。

### 窄窗重排与目录回源落实

重排将文本切分与测量结果留在段落缓存，列宽改变后重算断点并按需拆开超长英文串。WebKit 与基线 `2b2439b` 同机交替运行三次，每次切换八次 550–1060 px 的编辑区宽度。各轮记录到 56 次断点求解，遍历的候选边均为 71,064。正文整行字素切分从 56 次降为 0 次，准备阶段累计时间的三轮中位数为 8 ms 到计时分辨率下的 0 ms。Canvas 宽度缓存已热，两边都没有新增测量。最长帧样本在基线为 49–54 ms、改动后为 50–51 ms，本轨迹未建立帧时间收益。

在目录尚未重绘时插入同层标题、缩窗并点击旧目录行，选择从错误的源偏移 4497 改为实际标题位置 4508，标题在视口内。宽表在表内横滚，排序保持页面位置。已处于阅读位置的高卡片在放宽后复用原 DOM，和基线一样，卡片顶在屏幕上的变化约 0.05 px。两边的高卡片和表格组合场景均有一次浏览器 ResizeObserver 通知延迟。独立的滚动回归仍复现已有的左右环绕表格离开时 `scrollTop` 变化。测量样例和日志在本机 `.agent/views/etaf-md/round2-layout/`。 [排版契约](../../noema/design/rendered-constructs.md#正文重排) · [视口契约](../../noema/design/scroll-ownership.md#契约)

### Day 与 Night 的组件状态

指标趋势、时间线状态、面板状态、Markdown 告警标题和日志的警告前景跟随同一个主题角色。表格选中底面、卡片与分隔线保留各自的层级，焦点线和图表轴仍按用途取色。在 WebKit 独立阅读页的 1060 px 和 425 px 两种宽度，五处警告文字的实际对比分别为 Day 4.51–4.79∶1、Night 9.88–12.66∶1。Day 改动前的最低值是 4.10∶1。样例中正文及原生 WARNING 的字体、字号、字重、行高、颜色、侧轨和结束符与基线一致。

通过 `agy` 调用 `gemini-4-argon-medium`，用 Day 425 px 前后对照与 Night 1060 px 截图复审。审阅确认了跨块状态层级、窄窗文字和原生 `org-env` 的视觉身份，结论为通过。审阅另外提到 Markdown 告警侧线在 Day 和 Night 的相对明度不同。样例、浏览器测量、截图和审阅原文在本机 `.agent/views/etaf-md/round2-palette/`。 [主题角色](../../design/elegant-ui.md#语义角色)

### 环绕表格的窄窗阅读

425 px 下左、右环绕表都已经应用堆叠样式，旧版的外层锚点高度却仍为零。WebKit 样例中正文进入表格底部以上约 89 px。锚点交还实际块高后，两侧回归均通过。宽窗逐帧记录也显示，编辑时附近正文随块流重排。浮动编辑原型保住了表格顶边，但样例的 CodeMirror 高度图比实际 DOM 高约 160 px，尚需处理源码行的视口定位。Gemini 通过 425 px Day 实图对照，确认表格、正文和原生提示的阅读顺序恢复。检查日志、原型与截图在本机 `.agent/views/etaf-md/round3-table/`。 [排版契约](../../noema/design/rendered-constructs.md#图元定位环绕与自适应尺寸figure-layout)

浮动表格后的原生环境另有一处测量问题。宽窗样例中浏览器已经清浮动，标题的位置正确，轨道仍从约 67 px 之前开始。轨道现在以已挂载的标题与结束组件位置为准。WebKit 回归和 Night 1060 px 的 Gemini 对照均通过。宽窗退出逐格编辑的两条已知回归仍可复现。 [视口契约](../../noema/design/scroll-ownership.md)
