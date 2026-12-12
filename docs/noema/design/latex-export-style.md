# Noema LaTeX Export — Style Contract

This is the contract for converting an Noema note (Markdown source) into a
LaTeX **body** for CMD+P export. Noema first applies private-syntax and
semantic preprocessing, then Pandoc converts standard Markdown, and the selected
agent performs gated structural and typographic polish. The polish pass is
**on by default** and can be turned off per export ("Agent polish" in the export
dialog). It is gated on review, fidelity, and compilation; when it does not
pass, the export falls back to the verified Pandoc draft with a warning rather
than failing.

Emacs Config selects Codex with `gpt-5.6-terra` for LaTeX polish and repair.
The separate Antigravity profile selects Gemini 4 Neon at High when that
backend is chosen. An explicit cross-backend export model takes precedence
over the provider model.

## Absolute rules

1. **Never change the prose.** Do not add, remove, reorder, translate, or reword
   any sentence, word, number, symbol, or citation the author wrote. You only
   change *formatting/markup*, never *content*. When unsure, keep the source
   text verbatim.
2. **The output must compile.** The host wraps your body in a template and runs
   the LaTeX compiler. Fix anything that would not compile (unbalanced braces,
   undefined environments, stray Markdown that leaked through), but only by
   correcting markup — not by deleting content.
3. **Do not touch the preamble or macros.** Title, date, author fields, the
   shared `noema-macros.sty`, and `\documentclass` are filled by
   the host. Do not redefine macros or add packages inside the body. Emit body
   content only (what goes between `\begin{document}` … `\end{document}`).
4. **Preserve math verbatim.** Keep inline math `\(...\)` and display math
   `\[...\]` (and `$$...$$` → `\[...\]`) exactly as written. Never escape
   backslashes inside math. Macros such as `\rank`, `\ket`, `\abs` are provided
   globally — use them, never redefine them. Blank lines inside display math
   are the one change: KaTeX draws past them, but they end Pandoc's `$$` block
   and are an error in TeX, so the preparation (Go kernel and JS fallback alike,
   held equal by `shared/latex-transform-fixtures.json`) drops them.
5. **Preserve TikZ verbatim.** A `#+begin tikz` block becomes a real LaTeX
   `tikzpicture`, with TikZ and its `calc` library loaded by the host. Do not
   replace the figure with a web preview or SVG, and do not edit its commands.

## Construct mapping

| Noema / Markdown | LaTeX |
|---|---|
| `# .. ######` | `\section` / `\subsection` / `\subsubsection` / `\paragraph` |
| `- item` / `* item` / `+ item` | `itemize` (indent = nesting) |
| `1. item` / `1) item` / `(a) item` | native `enumerate` with matching labels |
| `---` / `***` / `___` after a blank line | a rule (prepared as `* * *`, so Pandoc never reads text under it as YAML or a table; YAML blocks are off — metadata is `#+begin meta`) |
| `---` directly under a paragraph line | a setext heading, as in the editor |
| `> quote` | `quote` |
| ` ```lang ` fenced code | `verbatim` |
| `**x**` / `__x__` | `\textbf{x}` |
| `*x*` / `_x_` | `\emph{x}` |
| `` `x` `` | `\texttt{x}` |
| `[t](url)` | `\href{url}{t}` |
| `![caption](path){wrap=left width=29%}` | `\includegraphics` in a left `wrapfigure`, sized to 29% of the text width, with a caption |
| tables / footnotes / definitions / task lists / strikeout | Pandoc-native academic LaTeX |
| `@@latexmk(name)` | typed, placement-validated LaTeX mark |
| `@@latexmk(prompt) [instruction]` | an instruction for the polish Agent (`\noemaprompt{…}` in the draft, typeset as nothing); it may override preservation for what it names, and is stripped from the final `.tex` |
| `@@cite(namespace) [key; ...] {locator: ...}` | resolved `\\cite` plus matching bibliography entries; unresolved/partial groups are export errors |
| `@@revision(kind) [original] {advice: "..."; reason: "..."}` | `\\aaronrevision[kind]{original}{advice}{reason}` — the original stays underlined inline, the suggestion goes to the margin |
| `@@todo(...) [title] {...}` / `@@itodo` | `\\aarontodo{title}` — an orange margin note. The planning attribute block is **never** exported |
| `@@comment [text]` | `\\aaroncomment{text}` — inline, pink, prefixed `COMMENT:` |
| `@@scomment [text]` | `\\sidecomment{text}` — a short orange mark in the text with the comment in the right margin; long notes can continue on the next page |
| `@@project` / `@@milestone` / `@@clock` | **dropped** (planning bookkeeping, never exported) |
| `#+begin meta ... #+end meta` | supplies title, author, date, summary and annotation settings to the host |
| `#+begin tikz [id] ... #+end tikz` | native `tikzpicture` in the LaTeX body |

### Review annotations

Todos, comments, side comments, and revisions are **exported by default**. Todos,
side comments, and revisions form an annotation column in the margin. A side
comment has a short orange mark at its source position. When source and note
share a page, a thin elbow line follows the gap below that source line, then
the gutter, to an arrow beside the note. Todos and revisions use matching
elbow lines; the line does not run diagonally across body text. A note moved
to another page keeps its source mark without a cross-page line. Long notes are divided
into page-sized pieces before `marginfix` places them in the margin, allowing
them to continue on later pages without losing text. Each margin box scopes its
own text colour so body text keeps the template's ink. The `marginnotes` option on
`noema-macros` reserves a 52 mm right margin only for documents with side
comments. Each kind is distinguishable by colour and
prefix, so a reviewed PDF can be read without the source:

| Source | Placement | Colour | Prefix |
|---|---|---|---|
| `@@todo` / `@@itodo` | margin | orange | `TODO:` |
| `@@scomment` | right margin, with an inline mark | orange | none |
| `@@comment` | inline | pink | `COMMENT:` |
| `@@revision(suggest)` | margin + inline underline | indigo | `REV:` |
| `@@revision(question)` | margin + inline underline | amber | `Q:` |
| `@@revision(error)` | margin + inline underline | red | `ERR:` |
| `@@revision(ok)` | margin + inline underline | green | `OK:` |
| `@@revision(note)` | margin + inline underline | teal | `NOTE:` |

The pre-kind colour spellings (`indigo`, `yellow`, `red`, `green`, `teal`) are
accepted and normalize to the kind that already carried that hue, so an older
note renders unchanged.

Placement constraints:

- A margin note cannot be typeset in a moving argument or a tabular cell.
  Annotations on a heading or a pipe-table row degrade automatically to an
  inline form (`\\aarontodoinline`, `\\sidecommentinline`,
  `\\aaronrevisioninline`). This is a placement fallback, not an error.
- A side comment in a footnote, minipage, or other box stays inline because a
  margin note cannot be placed there. `@@comment` always remains inline.
- A bracket-less `@@todo some text` takes its title to the **end of the line**
  (this is the planning DSL's grammar, identical to the editor). Mid-sentence,
  prefer the bracketed `@@todo [title]` form so the rest of the sentence is not
  absorbed into the annotation.

To suppress every annotation — for a submission draft, say — add one line to the
note metadata:

```
#+begin meta
annotations: none
#+end meta
```

## Block environments (`#+begin kind ... #+end kind`)

Map `kind` to the theorem-like environment of the same name available in the
active template:

- `theorem`, `lemma`, `proposition`, `corollary`, `definition`/`define`,
  `remark`, `example` → `\begin{<env>}[optional title] ... \end{<env>}`.
- `proof` → `\begin{proof}[Proof (…)] ... \end{proof}`. A `=>` / `<=` title
  becomes `Proof (\(\Rightarrow\))` / `Proof (\(\Leftarrow\))`.
- Comment-like blocks (`comment`, `summary`, `note`, `important`, `warning`,
  `attention`) → `remark` with the kind/title as the label.
- Unknown kinds → `\paragraph{kind}` fallback (never drop the content).

A theorem, proof, or remark title can contain a closing square bracket, including
the endpoint of a mathematical interval. Group such titles inside the LaTeX
optional argument so the full title and its math reach the compiler.

The **assignment** template additionally offers `prob`, `sol`, `ans`, `pf`.
Prefer those there when the source clearly marks problems/solutions, but only if
it does not change any text.

## Escaping (prose only, never math)

Escape `# $ % & _ { } ^ ~` and a literal backslash in ordinary prose. Do **not**
escape inside `\(...\)`, `\[...\]`, or `verbatim`. Keep CJK text as-is (templates
load CJK support).

## Available theorem environments per template

Read the chosen template file (passed to you) to see exactly which
`\newtheorem` environments and macros exist before using them. Do not invent an
environment the template does not define.

## Restrained academic typesetting

The default `noema-article.tex` keeps a white A4 page for printed and
distributed research notes. It uses Libertinus for English, the Noema Markdown
Chinese face (FZ Liu Gong Quan Kai Shu) when installed with Fandol as a
portable fallback, and the original Computer Modern/AMS mathematics. The
title keeps its original case and is centered. The small-cap byline and date
share a centered line beneath it. The byline defaults to Aaron He and a note's
`author` field overrides it.

A nested metadata `summary` block, or a scalar `summary` field, supplies a
centered, slightly narrower measure for the abstract. Its semibold upright
heading sits on a separate centered line. Prose begins at the left inset
and the right edge is ragged. An empty summary
occupies no space. The abstract uses the document's Markdown and math
conversion. One short printer's rule closes the title group. Small-cap section
headings are centered with their numbers at 14.4 pt and reserve room for the
following text. Second-level headings use 12 pt upright semibold; third-level
headings use body-sized italic. The opening Latin paragraph has a two-line initial. These choices draw
on the COMP9444 whitepaper and the early-modern page and incipit studies in
the reference library. Lists, tables, long URLs and code
lines are spaced and wrapped for reading. The text and code faces come from
the Libertinus family when available.
The [visual reference library](aesthetic-reference-library.md) names the
upstream examples and the intended use of each motif. Figure captions use a
compact small-cap label when the optional caption package is available;
statement and definition heads occupy their own line. Names and numbers use
12.25 pt bold upright type and stay together. A half-em space separates the
label from a parenthesized title in regular body-sized type.
Strong text within definitions uses body-sized semibold when the font
provides it, so field labels sit below the definition name. Statements keep
italic bodies and definitions keep upright bodies. Paragraphs within a
definition start at the left edge of its heading. A small vertical gap
separates successive paragraphs, so fields such as Input, Question and
Output line up even when a display equation intervenes. The body remains one column
so long equations and figures fit.

Upload the generated `.tex`, `noema-macros.sty` and exported figures
together on Overleaf. An English article compiles from the same files with
pdfLaTeX (T1 fonts) or XeLaTeX (OpenType). The template branches on the
compiler. XeLaTeX also supports Chinese and uses Fandol when the local CJK
font is unavailable. Missing optional packages
for initials, line-breaking code, URLs, and header truncation degrade to plain
typesetting rather than preventing compilation.

Figure sizes supplied by Markdown or TikZ are ceilings, not permission to run
off the page. Generated figures and images stay within the current line width
and page height. Markdown image placement uses the same attributes as the editor,
including the older `{wrap: right, width: 40%}` spelling. Standalone images are
centered by default. An explicit alignment places the image against that edge.
Left and right wrapping applies next to flowing body text. A picture with no
adjacent paragraph, or in a slide or abstract, uses the requested alignment.
Standalone and explicitly placed images show their alternative text as a caption.

The host resolves local Markdown image paths from the note, including `./` and
URL-escaped filenames. It preserves portable paths inside the note directory, for
example `images/framework/clipboard.png`. The `images/<note>/` directory also holds
generated diagrams and images without a portable source directory. An image
whose name cannot be used directly, whose export path is already occupied by
different bytes, or whose format needs conversion gets a content-derived name
in its export directory. Local SVG is converted to PDF with the same converter
used for rendered diagrams. An unreadable local image is reported with its
original reference before the repair session.

Draft checking and final compilation stage the same directory structure. With
**Keep .tex**, the host publishes the image directories relative to the `.tex` file.
The `.sty` and `.cls` dependencies belong next to the `.tex` file. A PDF-only export
embeds the images and keeps the source bundle temporary. The polish agent is
instructed to preserve explicit image placement, size, and captions.

A plain `marmind` tree without a browser-rendered SVG becomes
a nested outline; a failed draw.io conversion keeps its visible label and a
warning, so neither case turns a missing picture into a broken PDF. PDF wiki
links keep their visible label, not the private `roam://` identity. A saved
template path from the Aaronnote rename resolves to its installed Noema name;
an unavailable template falls back to the default.

This agent is a **format converter and validator, not an author or copy editor**.
Academic polish may change LaTeX markup only. It must never change, add, remove,
translate, summarize, “clarify”, or reorder text, numbers, symbols, formulas, or
citations. If polish conflicts with fidelity, preserve the source and skip the
polish.

Within that hard boundary, aim for a clean short-paper or lecture-note style:

- keep section hierarchy, theorem/proof labels, lists, quotations, and displayed
  mathematics visually consistent;
- remove accidental spacing artifacts and avoid gratuitous manual vertical
  space, repeated hard breaks, decorative headings, boxes, colours, or rules;
- prefer semantic environments over visual hacks, but never invent an
  environment or alter the author's logical structure;
- watch for overfull lines, headings stranded at a page bottom, awkward paragraph
  breaks, and a title that overwhelms or clips its title area; correct these only
  with body-level, template-compatible markup;
- preserve intentional `@@latexmk(newline)` breaks, while treating Markdown blank lines
  as paragraph boundaries rather than requests for extra vertical whitespace.

Do not manufacture an abstract, keywords, numbering, citations, captions,
conclusions, transitions, or any other content absent from the source.

Explicit source title metadata is authoritative. Otherwise synthesize a title
from the semantic intent of the source filename/name, the work type implied by
the template, and exactly one dominant subject from the content. Do not blindly
copy internal slugs such as `assg`, `hw`, or `q1`, and do not replace them with a
multi-topic synopsis. Preserve a source name that is already presentation-ready.
The result is at most 42 characters and normally at most 6 words.

## Typed LaTeX marks

The shared registry drives parser validation, editor widgets, generic completion,
and individual snippets:

| Mark | Intent | Placement |
|---|---|---|
| `newline` | explicit line break | between visible inline content |
| `nbsp` | non-breaking space | between visible inline content |
| `allowbreak` | safe wrap opportunity | between visible inline content |
| `noindent` | suppress paragraph indent | paragraph prefix |
| `newpage` | start a page | alone on a line |
| `clearpage` | flush floats and start a page | alone on a line |
| `nopagebreak` | keep adjacent blocks together | alone on a line |
| `keepnext` | reserve space for the next block | alone on a line |
| `appendix` | switch to appendix numbering | alone, at most once |

Unknown names and invalid placement are export errors; marks are never silently
dropped.

## Citation contract

The full live document supplies meta context even when only a selection or
heading subtree is exported. `bib:` may name a local directory or one concrete
`.bib` file. A short namespace is accepted only when its basename is unique;
otherwise the full namespace is required. Every item in a citation group must
resolve before conversion. Never filter an unknown item out of a mixed group,
invent a placeholder citation, or emit a bibliography entry from code, math,
HTML comments, links, hidden source blocks, or private planning commands.
`prefix`, `locator`/`page`/`pages`, and `suffix` are visible author content and
must survive in order.

## Process output fidelity

C1. Pandoc stdout and stderr are UTF-8 streams. The host must preserve
characters split across process-output chunks, including Chinese text and
multibyte math symbols; decoding must not introduce U+FFFD into valid output
or diagnostics. Regression coverage: `tests/latex-export-pandoc-stream.test.ts`.

## Pipeline reminder

Pandoc and the host verifier come first. The mechanical document is staged and
compiled before any agent is considered. In assisted mode a compiling draft may
receive exactly one gated polish attempt. A timeout, opaque-payload fidelity
failure, or non-compiling result ends the export without replacing the previous
files and is never silently reported as a polished success. Missing or malformed
review evidence is retained as an explicit warning, but does not discard a body
that otherwise preserves critical payloads and compiles. Multiple attempts are
reserved for a concrete mechanical compile failure with compiler feedback. Start
from `draft.tex` and `source.md`, make the **smallest**
justified edit, and write a fresh `review.json`. The host rejects changes to
opaque citation/code/resource payloads. Semantic
list/environment changes, paragraph wrappers, mathematical layout environments,
and justified break opportunities remain available to the agent; their content
constraints live in the prompt/review contract rather than an exact-structure
host comparison. Final `.tex`/PDF/shared
files are committed only after two compiler passes and log linting succeed.
The PDF is always committed; "Keep .tex" in the scope dialog (request field
`keepTex`) decides whether the `.tex` and its shared files are committed beside
it. After a successful export the host remembers the note's last explicit
choices for **Keep .tex**, **Include abstract**, **Table of contents**, and
**Agent polish** in `export-latex.json`. Existing global values seed notes
without cached choices when upgrading. A request that omits `keepTex` keeps
the `.tex`. Initially the abstract is enabled and the contents are disabled.
An empty abstract takes no space. The contents list the exported headings.
Templates can use `{{summary}}` for the abstract text,
`{{hasSummary}}` to guard its surrounding environment, and `{{includeToc}}` to
place their native contents list. Both flags expand to 0 or 1. The Article
contents use an inset column, semibold section names, hanging subsection
titles, light dot leaders on subordinate entries, and right-aligned linked
page numbers. The list can cross a page boundary. Direct calls that omit
`includeToc` retain the originally enabled contents in Report and Assignment. See
`agents/latex-export/AGENTS.md` for the repair contract and the (rare) tool
maintenance workflow.

Templates may declare reusable support files through `sharedFiles` in their
`noema-template` header. The host compares file contents and atomically
copies a dependency beside the exported `.tex` only when it is missing or
outdated. Large classes and shared macro libraries belong there rather than in
`filecontents`; bibliography output deliberately remains in the document body
so citation data cannot drift from the exported note.

The embedded `% noema-template: {...}` header supports `documentRole`,
`sharedFiles`, and typed `vars` with `input`, `options`, `required`,
`placeholder`, `description`, `group`, and `escape`. Invalid engines, duplicate
or reserved variables, unsafe shared paths, missing required values, and unknown
template placeholders fail explicitly.

The bundled templates and headerless-template default compile with XeLaTeX.
Article and Report use `xeCJK` with the TeX Live Fandol fonts for Chinese text;
their page geometry, Latin text styling, headings, colours, and shared macros
remain the same. An explicit engine in a custom template or export request still
takes precedence.

## Git 更新

Git 更新把协作者对仓库内 LaTeX 的改动带回对应的 Noema Markdown。Git 仓库、remote
和 upstream 由现有 checkout 识别，同一套流程适用于不同 Git 托管服务。首次从成功导出的
路径识别已受跟踪的 `.tex`，关联不唯一时由用户在 Emacs 选择。已经确认的关联记录笔记、
仓库和相对路径，独立于可清理的导出参数缓存。项目范围由这些笔记与同一 Git 仓库的关联决定。

### 命令与输入

- `M-x noema-git-update-note` 取一次已配置上游的更新，固定本次使用的 Git 提交，只从该
  提交读取当前笔记相关的 `.tex`、引用的文件和受跟踪的 PDF。读取在临时目录完成。
- `M-x noema-git-update-project` 对同一仓库只取一次更新，以同一提交处理受影响的关联笔记。
  当前笔记排第一，其余在后台依次处理。checkout 干净且能快进时更新本地分支。不能快进时
  报告原因，仍可读取远端快照。没有关联的改动只列出待处理文件。
- `M-x noema-git-merge` 用于已经手动更新仓库的情况。从本地 `HEAD` 读取已提交的 LaTeX
  快照，直接开始比较和 Markdown 导入。默认处理当前笔记，用 `C-u` 调用时处理项目，
  当前笔记仍排第一。Git 只读本地仓库，因此不需要 remote 或 upstream。普通 `.tex` 文件
  可直接使用导出快照与当前文件比较。
- PDF 用于核对版面。仓库没有对应的 PDF 时，尝试从同一提交的项目源码在临时目录编译。
  编译失败时记录诊断，仍可导入可定位的源码差异。

### 导入与审阅

后台任务由 Emacs 现有的 agent-shell ACP 会话执行，使用 Codex 的 `gpt-5.6-terra` 和
`high`。每次成功导出记录实际发布的 TeX 快照。宿主比较这份快照与本次执行版本，同一次导出后的
重复导入从已处理版本继续。没有导出记录时优先使用 Git 中可取得的本地前一版本，没有旧版本时
记录当前快照作为起点。关联源码无差异时直接结束。只有 TeX 差异、匹配的 Markdown 片段与
批注线索交给 Agent。

- 有唯一、明确位置，且 Markdown 对应内容未独立修改的笔误、正文和公式更新，可以直接应用。
- 含义拿不准或两边都改了同一段时生成原位 Ediff。涉及公式时，Ediff 的两边都包含完整公式。
- `\aaroncomment`、老师批注和 `ME：…`、`YUMING: …` 等具名反馈优先作为 Noema 批注导入。
  批注保留说话人名称，公式反馈锚定在相邻正文。无可靠位置时在任务结果提示。纯排版改动
  留在 TeX 侧。

宿主通过现有文档编辑、提案、批注接口写入。提交前核对正在编辑的笔记版本及原文，遇到版本
变化就重新比较或交审。Git 更新和 Git 合并共用 `latex-git/state.json` 中每篇笔记的导入
基线及改动记录，从任一入口重跑时复用已有结果及待审提案。切换来源时，如果目标提交不包含
上次处理的提交，先提供审阅差异。任务结果分别列出已应用、待审、批注、跳过和失败的项目。
复用[文档编辑与提案接口](interaction-plan.md)及[批注接口](comments.md)。

### 进度与编辑

操作从 Emacs 发起。当前笔记的页面在该笔记处理期间显示阶段进度，并暂停对该笔记的输入。
此时小窗不可误关，任务可以从 Emacs 取消。当前笔记的直接改动、Ediff 或批注写入后，
页面就恢复编辑。失败、跳过、取消也解除阻塞。项目中其他笔记的任务不等待用户审阅当前篇，
在原页面留一个可打开任务详情的浮动进度按钮。失败只标记对应笔记，其他笔记继续处理。

### 再导出

每篇笔记缓存上次成功导出的路径、模板、模板字段、是否保留 TeX、摘要、目录及 Agent 润色
选择。清除缓存后使用默认值。已有 Git 关联的输出目标，在其上次生成稿、当前目标和本次生成稿
之间做三方合并，预览并确认后写入本地。保持只存在于 TeX 的协作改动，也检查导出会写入的
依赖文件和 Git 跟踪的 PDF。已有目标缺少基线时在 Emacs 显示完整改动供确认。两边改到
同一处时显示冲突，可以确认保留冲突文件的当前版本，或处理后重新导出。确认后核对目标文件，
目标又有变化时重新发起导出。推送由用户发起。

### 验收

用本地 Git remote 验证更新命令，覆盖单篇读取、项目仅取一次上游、当前篇先解除阻塞、
本地分支无法快进、依赖变化、无 PDF、等待期间笔记改动及远端改动后的再导出。
验证 Git 合并在没有配置 remote 的仓库中也能从本地 `HEAD` 导入单篇或整个项目，
并且更新与合并依次处理同一提交时只导入一次。
用现有 ACP 路径核对模型与级别，用真实写入接口验证 Ediff、批注和页面刷新。
