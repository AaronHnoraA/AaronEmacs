# Emacs UI 技术栈迁移

| 入口 | 宿主与职责 |
| --- | --- |
| 原生缓冲区 | 代码、Org、LaTeX、文本编辑及 Emacs 命令交互。 |
| Web 应用 | EGFX 的原生 WebKit 宿主。使用标准 HTML、CSS 和 JavaScript，复用现有窗口承载和双向消息接口。 |
| 终端 | Portal-Ghostty。沿用 Portal 的 Ghostty 渲染、PTY、视图宿主和输入管理。 |

Elisp 持有会话状态与命令权限。Web 前端通过应用定义的消息调用这些命令，独立浏览器入口应复用同一套页面和消息格式。EGFX 应用按需启动。Flutter-Canvas 的实现和研究作为历史资料保留。

## 默认入口

| 现用入口 | 迁移结果 |
| --- | --- |
| `+portal-create`、`portal-terminal`、弹窗、项目终端、Raycast | 主仓的 Portal-Ghostty 负责原生视图、输入和 PTY。终端定制直接维护在源码里。 |
| URL、搜索、`aaron/open-portal-url`、`portal-open-url`、书签 | EGFX WebKit 按需加载。旧 URL 命令和书签记录仍可打开，普通网站使用 EGFX 的浏览器配置目录。 |
| Noema 与 Jupyter | 通过 WebView Canvas 的应用宿主使用临时数据存储，沿用页面 client、顶栏、键位及 Elisp 通道。 |
| Lean Infoview | 通过同一个应用宿主显示在侧窗，继续使用现有 LSP proxy 与 HTTP/SSE。 |
| `portal-render-html` | EGFX WebKit 打开并复用同一文件或 URL 的预览。 |
| 原 Portal 自带的 Markdown 预览、Excalidraw、Hello / About 和系统启动器 | 随旧包退出配置。已有用户文件保留。 |

外部 Brave 路由与连接器暂缓，现有 URL 和搜索入口保持原有配置。

网页获得键盘时直接接收 `Esc`。`Cmd-.` 把键盘交还 Emacs，
`Cmd` 加方向键由 Emacs 处理。普通 EGFX 网页的 Command 键沿用 Portal 的历史、
刷新、地址、书签、查找、缩放和打印映射。Noema 页面接收 Command 加括号、候选数字、
查找、引用、编辑和导出快捷键，中文输入法的括号形式也可跳转。
站点登录和站点缩放记录需在 EGFX 中重新建立。

简单页面、长页面、真实终端和多窗口场景都应使用相同的输入与窗口尺寸对照。终端先沿用 Portal 的 `benchmark.sh` 记录宿主 RSS、协议回复延迟和 scrollback 负载。显示帧间隔和按键到屏幕更新用 macOS 呈现跟踪单独记录。

### 初步终端实测

macOS arm64 上，两次 GUI 进程均使用 68 × 20 的 Ghostty 网格，运行三轮 scrollback 负载，每轮采样 100 次协议回复。原 Portal 与候选包的 Emacs 峰值 RSS 分别为 261.3 和 269.0 MiB，协议空闲回复的 p95 分别为 0.88 和 0.34 ms。两场运行的后台负载不同，数字仅记录当次观察值。协议回复由终端解析器确认。真实显示帧间隔和按键到屏幕更新仍需呈现跟踪，当前开发工具环境缺少 `xctrace`。
