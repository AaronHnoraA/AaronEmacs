# Emacs UI 技术栈迁移

| 入口 | 宿主与职责 |
| --- | --- |
| 原生缓冲区 | 代码、Org、LaTeX、文本编辑及 Emacs 命令交互。 |
| Web 应用 | EGFX 的原生 WebKit 宿主。使用标准 HTML、CSS 和 JavaScript，复用现有窗口承载和双向消息接口。 |
| 终端 | Portal-Ghostty。沿用 Portal 的 Ghostty 渲染、PTY、视图宿主和输入管理。 |

Elisp 持有会话状态与命令权限。Web 前端通过应用定义的消息调用这些命令，独立浏览器入口应复用同一套页面和消息格式。EGFX 应用按需启动。Flutter-Canvas 的实现和研究作为历史资料保留。

## 实施顺序

- [ ] 使用现有 Agent Shell 页面验证 WebKit 挂载、ACP 实时更新、权限交互、窗口生命周期与原生输入。梳理原 Portal 的 URL、笔记、文件预览和其它 Web 入口，为每处迁移保留原命令和回退路径。
- [x] 从锁定的 Portal 提交构建独立终端包。终端定制直接纳入 `site-lisp/portal-ghostty/` 源码，构建只产出终端宿主及其资源和许可证。Portal 和 Portal-Ghostty 沿用同一套内部 Elisp 符号，使用独立 Emacs 进程对照测试。[构建和测试命令](../../../site-lisp/portal-ghostty/README.md)
- [ ] 用 Portal 与候选实现运行相同负载，记录 Emacs 及渲染子进程 RSS、滚动帧间隔、按键到屏幕更新延迟和单窗／分屏／多 frame 操作。覆盖持续输出、中文输入和远程会话，记录样本数、运行环境以及中位数和高分位数。
- [ ] 等具体 Web 入口与终端的功能、性能和稳定性验收完成后，切换对应默认入口，清理原 Portal 包依赖，并更新现行架构、模板和日常使用文档。

## Portal 入口接续

| 现用入口 | 需要保留的界面与操作 | 迁移状态 |
| --- | --- | --- |
| `+portal-create`、`portal-terminal`、弹窗、项目终端、Raycast | 现有所有键位和命令，缓冲区名称、项目归属、选择器、PTY、尺寸、焦点、中文输入、隐藏后恢复和多 frame | 主仓包含独立终端源码，日常入口等待图形对照验收。 |
| `aaron/open-portal-url`、`portal-open-url`、书签 | 浏览窗格、地址栏、前后导航、查找、缩放、打印／PDF、下载、编辑器焦点、原书签记录与访问入口 | `aaron/open-egfx-url` 提供可选的 EGFX 路径，沿用现有窗格、下载设置与搜索引擎。现有书签可在 EGFX 中打开。需对照 WebKit 持有键盘时的 Command 键转交，验证站点登录状态、缩放等级和下载。 |
| `+noema-portal-open`、Noema 页面和 Jupyter | 页面会话身份、重用、原生键位、初次载入、再连接和 `window.portalBridge.receive` | `+noema-backend` 可选 `egfx`，使用临时 WebKit 存储，复用原页面、客户标识、顶栏和键位。正式切换需补齐主 frame 导航限制，再验收编辑、断线重连、独立幻灯片与 Jupyter 输出切换。 |
| `portal-render-html`、`portal-render-markdown`、Hello / About | 文件预览、相对链接、源码行跳转、样式和回到预览 | 当前仍经 Portal。预览与各自的页面文件随宿主迁移。 |
| `portal-excalidraw` | 画布、Arranger、Markdown 嵌入、保存重开、演讲者视图与独立幻灯片窗口 | 当前仍经 Portal。用现有前端和文件格式验收编辑、保存及弹出窗口的生命周期。 |
| `portal-launcher`、`portal-global-shortcut`、`portal-status-*` | 启动器位置和焦点、系统快捷键、反馈面板、关闭后恢复原应用 | 依赖 AppKit 平台功能。需单独迁移宿主和验证映射。 |

简单页面、长页面、真实终端和多窗口场景都应使用相同的输入与窗口尺寸对照。终端先沿用 Portal 的 `benchmark.sh` 记录宿主 RSS、协议回复延迟和 scrollback 负载。显示帧间隔和按键到屏幕更新用 macOS 呈现跟踪单独记录。

### 初步终端实测

macOS arm64 上，两次 GUI 进程均使用 68 × 20 的 Ghostty 网格，运行三轮 scrollback 负载，每轮采样 100 次协议回复。原 Portal 与候选包的 Emacs 峰值 RSS 分别为 261.3 和 269.0 MiB，协议空闲回复的 p95 分别为 0.88 和 0.34 ms。两场运行的后台负载不同，数字仅记录当次观察值。协议回复由终端解析器确认。真实显示帧间隔和按键到屏幕更新仍需呈现跟踪，当前开发工具环境缺少 `xctrace`。
