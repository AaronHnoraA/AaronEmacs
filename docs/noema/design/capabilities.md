# Project Skills and MCP capabilities

Noema resolves project capabilities before it freezes a RunSpec. The resolver
is the single authority used by the host API, the Emacs manager, and agent
startup. UI code does not scan Skill directories or merge configuration.

Emacs-owned Pi consumes the existing Skill/Packs manager, using the operational
packs `noema-emacs`, `noema-project`, `noema-md` and `emacs-noema-dev`. Edit their
members in that manager; Pi has no independent Skill list or selection store.
Project definitions, dependencies, disables and patches remain authoritative. The
`agent:skill:list` API returns pack members and preambles plus Skill descriptors
and sources, limited to those packs, their dependencies, project selections and
explicit requests; `agent:skill:read` returns one effective body, by id, for any
enabled Skill. Both accept a project root or
global scope without creating a Research Project. Pi discloses descriptors
before a requested model turn, never executes Skill instructions on startup,
and reads bodies on demand through the existing Noema API tools.

`@@pack(noema-webview)` selects the embedded WebView interaction and protocol
Skills for one run. The pack documents `noema:api:emacs:webview` and the
Elisp/JavaScript bridge. Access to a running view uses a separate short-lived
permission issued by `M-x +noema-webview-grant` for one application buffer and
origin.

## Sources and precedence

The ordered scopes are:

1. `builtin`: Skills under Noema's `resources/skills/` and the live Noema MCP;
2. explicitly linked native libraries (`external-claude`, `external-codex`,
   `external-opencode`, `external-pi`, etc.), in the global config's `sources` order;
3. `global`: Emacs's `etc/noema/skills/` plus `etc/noema/capabilities.json`;
   the Emacs host supplies the path under `user-emacs-directory`, defaulting
   to `~/.emacs.d/etc/noema/`. Override the config with
   `NOEMA_GLOBAL_CAPABILITIES`; the default Skill library is its sibling
   `skills/` directory (override with `NOEMA_GLOBAL_SKILLS`);
4. each explicitly named shared scope in project `extends`, in listed order;
5. `project`: `.agents/skills/` and `noema-capabilities.json` in the project;
6. a Run's `@@skill(id)` and `@@pack(id)` selections.

Emacs completion uses `company-mode` through CAPF; it is unrelated to scope
precedence. A team can optionally name an explicit shared scope `company`;
that name and source then appear in provenance:

```json
{
  "schema": "noema.capabilities/1",
  "extends": [
    { "scope": "company", "path": "shared/company-capabilities.json" }
  ]
}
```

`.noema` 专用的 Company/CAPF 已移除。Noema 的 Skill 检索、能力管理器与
Agent 输入中的引用草稿继续使用同一解析结果；普通 notebook 的补全与 LSP
保持原有路径。

Every definition has a stable id. A Skill's `name` frontmatter is its id, with
the directory name retained as a reference alias. An MCP uses its `id`.

For a given id, the highest-precedence definition is the base. Lower definitions
are retained as `shadowedDefinitions` for inspection; their patches do not leak
into the replacement. Patches and selections at the base scope and all narrower
scopes are then applied in order. This yields exactly one effective record:

```text
winning definition + ordered patches + ordered selection => effective capability
```

Explicit enable/disable at a narrower scope wins. Listing the same id in both
arrays at one scope is a validation error. `@@skill(id)` selects an otherwise
available Skill for that Run, but cannot bypass an explicit disable; preparation
then fails with a `disabled-capability-requested` diagnostic.

## Project configuration

### Linked native libraries

Only the global config may declare native `sources`. These reference local
symlinks and do not rewrite the clients' files. Example:

```json
{
  "schema": "noema.capabilities/1",
  "sources": [
    { "id": "codex", "format": "codex", "config": "linked/codex/config.toml",
      "skills": ["linked/codex/skills", "linked/codex/skills/.system"] },
    { "id": "pi", "format": "pi", "config": "linked/pi/mcp.json",
      "skills": ["linked/pi/skills"] }
  ]
}
```

Supported native MCP sections: Codex TOML `mcp_servers`, OpenCode JSON/JSONC
`mcp`, Claude JSON `mcpServers`, and Pi extensions using the same `mcpServers`
layout. Pi itself need not have an MCP config. Missing paths are optional and
shown as not created yet. Malformed sources get a diagnostic without echoing
parser messages or credentials. Only explicit Skill roots are scanned, one
directory level deep; plugin marketplaces and caches are not recursively
indexed or executed. Add a plugin's actual `skills/` root explicitly.

Imported MCPs are opt-in in Noema even when enabled in their native client.
Native explicit disables remain inspectable and can be overridden at project
scope. Environment and header maps are normalized; environment references are
resolved from the host environment, never by running a shell. Native cwd,
tool allow/deny lists and explicit OAuth configuration are marked incompatible
instead of being silently discarded. OAuth login stores are not imported.

Use `L` in either manager for the linked-source overview. `f` or a source
button opens the original file: saving that file affects its native client
as well. Normal `e`, `d`, `p`, and `E` operate on the active Noema page's scope,
never on the linked native configuration itself.
`G` edits the global Noema library config and `D` browses its Skill directory.
Changes saved through a symlink invalidate the capability cache; `g` refreshes
after changes made outside Emacs. Reading a native library never writes to it;
what the Agents themselves see is the next section's export.

### Agent libraries

Every Agent should use the system rather than its own habits, whoever started
it. The agent catalog (packs marked `agent_catalog: true`) is therefore one
set for all Agents: Noema discloses it to the sessions it starts, and the
Skill Manager links the same Skills into each native Agent library. Code:
`server/lib/noema-agent-libraries.mjs`; page `noema-skill-agents` (`C-c A` in
the manager, or the Agents toolbar button).

- **A1 Libraries are data.** A global source marked `export: true` is an Agent
  library; its first Skill directory receives the links. No Agent brand is
  named in code: every library holds Agent Skills (a directory with
  `SKILL.md`), so a symlink is the whole installation. Sources without the
  mark (an official extra directory, this repository's own Skills) are read
  only. A library whose directory is missing is created when its parent
  exists, as installing a first Skill would; otherwise it is `absent`.
- **A2 The Agent's own entries are never touched.** Official Skills, ones the
  person installed, and any non-link entry are listed as the library's own and
  left exactly as they are. A catalog Skill the library already holds itself is
  counted as linked. A name taken by a non-link entry is a reported conflict.
- **A3 Only the manager's links change.** Links it made are recorded in
  `var/noema/agent-libraries.json`. An existing link that already points to the
  same Skill is adopted; one pointing elsewhere is a conflict and stays.
- **A4 Leaving the catalog removes only recorded links,** and only while the
  link is still exactly as recorded; anything else is dropped from the ledger.
- **A5 One flag, everywhere at once.** `agents:status` previews, `agents:sync`
  applies (`noema:api:research:capability:global:agents:*`). Toggling a pack's
  `agent_catalog` on the Packs page syncs at once, so the catalog a Noema
  session reads and the one a native Agent reads cannot drift.

Tests: `tests/noema-agent-libraries.test.ts`.

### Project-owned definitions

`noema-capabilities.json` is separate from `.noema` because persistent project
capability definitions are not work-cell execution directives. The minimal file
is:

```json
{
  "schema": "noema.capabilities/1",
  "skills": {},
  "mcp": {}
}
```

A fuller example is:

```json
{
  "schema": "noema.capabilities/1",
  "extends": [
    { "scope": "company", "path": "shared/company-capabilities.json" }
  ],
  "skills": {
    "enabled": ["proof-review"],
    "disabled": ["unsafe-experiment"],
    "patches": {
      "proof-review": {
        "configuration": { "strict": true },
        "content_append": "Require an explicit counterexample search."
      }
    }
  },
  "mcp": {
    "servers": [
      {
        "id": "project-tools",
        "command": "/usr/bin/env",
        "args": ["node", "tools.mjs"],
        "env": [{ "name": "MODE", "value": "project" }]
      },
      {
        "id": "remote-search",
        "type": "http",
        "url": "https://example.invalid/mcp",
        "headers": []
      }
    ],
    "enabled": ["project-tools"],
    "patches": {
      "project-tools": {
        "config": { "args": ["node", "patched-tools.mjs"] }
      }
    }
  }
}
```

`skills.directories` may add Skill directories relative to that configuration
file. A Skill remains a directory containing `SKILL.md`; its frontmatter should
contain `name` and `description`. Noema also reads standard YAML frontmatter
and the optional `noema` mapping:

```yaml
noema:
  domain: research
  requires: [claim-precision]
```

Selecting this Skill for a Run also selects its dependency closure. A missing,
disabled, invalid, or cyclic dependency prevents Run preparation; an explicit
project disable cannot be bypassed by a dependent Skill. The effective Skill
content, including project patches, determines the dependency list that is
frozen for the Run.

MCP definitions use ACP's three shapes:

- stdio: `command`, `args`, `env`;
- HTTP: `type: "http"`, `url`, `headers`;
- SSE: `type: "sse"`, `url`, `headers`.

The definition/configuration and observed runtime state are different fields.
Noema can report its supervised built-in MCP as `available` or `unavailable`.
For stdio MCPs it checks whether the configured executable is currently
available; an enabled missing executable blocks Run preparation. External
process/connection state remains `not-observed` until a runtime integration
supplies live health, so project configuration alone never claims it is running
or connected.

## Skill packs

Skills stay a flat library.  A *pack* is a named link list over it: an id,
optional `title`/`description`, an ordered `members` array of Skill ids, and an
optional `preamble` the pack contributes to a Run or Agent catalog. An optional
boolean `agent_catalog` marks a default Agent catalog pack. A pack never contains a
copy of a Skill; every member keeps its own definition, patches, selection and
dependencies.  Packs live under `packs` in any capabilities document:

```json
{
  "schema": "noema.capabilities/1",
  "packs": {
    "definitions": {
      "math-verification": {
        "description": "Proof planning and audit, Lean, symbolic checks",
        "members": ["proof-plan", "proof-review", "lean4", "sympy"],
        "preamble": "Symbolic computation is evidence, not proof."
      }
    },
    "enabled": [],
    "disabled": [],
    "patches": {
      "math-verification": {
        "members_remove": ["lean4"],
        "members_add": ["claim-precision"],
        "preamble_append": "This project uses Lean only for Section 3."
      }
    }
  }
}
```

Pack resolution follows the Skill rules: the highest-precedence definition is
the base, patches at that scope and every narrower one apply in order, and an
explicit enable/disable at a narrower scope wins.  A pack patch is a JSON Merge
Patch over the definition plus three list operations — `members_remove`,
`members_add` (appended, de-duplicated) and `preamble_append`.  A project
therefore adjusts a global pack without copying it.  Pack patches never change
member content: a Skill has one effective content no matter which pack
selected it, and refining a member is an ordinary Skill patch.

`agent:skill:list` requests packs whose effective `agent_catalog` is true,
after definitions and patches have been merged. A project may set it to false
or remove it with null; explicit disables still win. Explicit `requestedPacks`
replace these defaults. The flag does not enable a pack for research Runs:
that remains `packs.enabled` or an explicit Run request. The catalog includes
these packs' preambles, selected project Skills (including project `extends`),
explicit requests and their dependency closure, with relevant diagnostics.
Globally enabled domain Skills and packs alone do not join it. Skill bodies
are read individually through `agent:skill:read`, with the same patches and
disable rules, even if the Skill is outside the automatic catalog.

An enabled or `@@pack`-requested pack enables each member (recorded in the
member's `selectedBy` as `scope: "pack"`) before the dependency closure is
taken, so members' `noema.requires` are selected exactly as for `@@skill`.
Every member must be an installed, selectable Skill.  A missing, invalid or
explicitly disabled member makes the pack invalid: it is a warning while the
pack is unused and an error that blocks Run preparation once the pack is used,
naming the `members_remove` repair.  An explicit pack disable blocks a
`@@pack` request with `disabled-capability-requested`.

The resolution returns `packs` beside `skills` and `mcps`, each with its
resolved `members` link list (`id`, `state` of `available`, `disabled`,
`invalid` or `missing`) and `active.packs`.  The RunSpec freezes `packs`
(id, members, preamble hash, source and patches), and a non-empty preamble is
delivered as the context item `pack:<id>`, ahead of the member Skills.

The global `marginnote-digitize` pack contains only the OCR Skill, `pdf`,
`noema-authoring-syntax` and `noema-tikz-figures`. Syntax comes from the current
canonical `docs/noema/design/syntax.md`, loaded directly rather than copied
into a Skill: the sync task names its path and the syntax Skill's
source-loading instruction reads it. It is available without being globally
enabled. Its default task is OCR only; organizing, expanding or merging notes
requires an explicit user request. Use `@@pack(marginnote-digitize)` in a work
block, or `M-x noema-marginnote-sync`, which resolves the effective pack
membership, dependencies, preamble and scoped Skill patches and sends source
references to a pinned session of its own. Unlike a research Run, that task
asks the agent to read the source and apply the supplied patch deltas; it does
not create a frozen RunSpec. The pack is managed on the Skill Manager's Packs
page. See [MarginNote](marginnote-agent-bridge.md).

## Upstream versions

`skills.lock.json` beside the global Skill library directory (the parent of
`NOEMA_GLOBAL_SKILLS`; `noema.skill-library-lock/1`) records where each global
Skill came from:
`repository` (`owner/repo` means GitHub; any git URL or path works), tracked
`ref` (default `HEAD`), pinned `commit`, `path` in the repository, `license`,
and `skill_sha256`/`tree_sha256` of the installed files.  The library itself
is a plain tree versioned by the repository that holds it (the vault by
default); the lock is the upstream record.  Skills authored in that repository
are their own source and have no lock entry.  `server/lib/noema-skill-upstream.mjs` owns it:

- install fetches one Skill directory at a ref into a temporary checkout
  (`git fetch --depth 1 --filter=blob:none`, no shell), refuses symlinks and
  an existing directory, adds the repository licence when the Skill directory
  has none, and appends a lock entry;
- status compares installed files with the lock (`clean`, `modified`,
  `missing`) and, only when asked, runs `git ls-remote` per repository/ref to
  report `latest` and `updateAvailable`;
- update and rollback replace the directory atomically with the ref head or a
  given commit, push the previous commit onto a bounded `history`, and refuse a
  locally modified Skill unless forced — local refinements belong in project
  patches.  A dry run returns the SKILL.md diff and added/removed/changed files.

Network access happens only on these explicit requests, never during
resolution, completion or redisplay.  A lock entry's `helpers` (a separate
vendor checkout) is reported but not updated.

## Patch model

Patches are JSON Merge Patch objects applied to the effective definition. A
`null` value removes a field. Skill patches additionally support
`content_append`, which appends instructions without copying `SKILL.md`.

The resolver records every applied patch with `scope`, `scopeId`, `source`, and
the patch value. Reserved identity/provenance fields cannot be patched.
Persistent configuration, the resolved effective value, and transient MCP
runtime state remain distinct.

## 保留的 Run 控制区语法

现有 Run 服务仍解析这些前导指令；`.prompt` 与显式旧数据调用继续使用它们。
Markdown 不会因出现这些字符串而变成可执行工作块：

```text
@@agent(codex)
@@session(continue)
@@ctx(lineage)
@@skill(proof-review)
@@pack(math-verification)

Check the disputed lemma.
```

`@@skill(id)` is parsed only in the leading control region. It becomes a Run
selection, is resolved against the project environment, and is frozen by id,
path, content hash, source scope, effective configuration, and applied patches.
The effective Skill content is a frozen context item, with a small source-path
header so agents can find relative supporting resources. The Skill's source
hash and the delivered context item's wrapper hash are kept distinct. Later `@@skill(...)` text
is prompt data. `@@pack(id)` follows the same rules and selects a pack, which
expands to its members as described above; it is deliberately not spelled
`@@skills`, which a one-letter typo would confuse with `@@skill`. There is
intentionally no `@@mcp` or patch DSL: MCP selection and persistent patching
belong in `noema-capabilities.json`.

## Diagnostics and inspection

Resolution reports unknown ids, malformed configuration, invalid definitions,
same-scope duplicates, conflicting selections, invalid patches, and a disabled
Skill requested by a Run. Diagnostics include capability id/type and source or
scope where available. An enabled invalid capability prevents Run preparation.

Use `M-x noema-capability-manager` anywhere. It always opens the global library
without a project prompt. `C-c 1` selects Global; `C-c 2` selects Project Patch;
`C-c 3` selects Local Skills (only project-owned definitions). `C-c 4` selects
Packs, the global pack library: `RET` on a pack expands its member link list,
and `RET` on a member shows that Skill in the flat Global list; member rows act
on the ordinary Skill record. Project Patch and Local Skills use
the project captured from the opening buffer and are unavailable outside a
project. Queries and writes on Global never discover or initialize a project;
new Skills go to `etc/noema/skills`, and configuration to `etc/noema/capabilities.json`
(or the explicit host environment overrides). Project pages write only their
project configuration, `.agents/skill-patches` and `.agents/skills`. Project
Patch lists only explicit project overrides/selections, not the inherited library.
Switching pages reuses fresh cached
resolutions; global writes invalidate project caches too. The tabulated buffer
shows availability, effective enabled state, winning source/scope, patch count,
validation, and MCP runtime state. Evil stays enabled in normal state. Use
`C-c C-a` for the action menu, or these prefixed keys (bare motions/operators
retain their Evil meanings):

| Key | Action |
|---|---|
| `RET` / `C-c i` | inspect the full effective value and resolver provenance (on Packs, `RET` expands or follows a member link) |
| `C-c e` / `C-c d` | enable or disable at the active page's scope |
| `C-c p` / `C-c P` | create or remove a project patch |
| `C-c y` | independently copy a global Skill and resources to Local |
| `C-c s` | draft an agent-shell micro-refinement request (review before sending) |
| `C-c a` | add a Skill or MCP in the current view |
| `C-c c` | visit the active scope's canonical configuration |
| `C-c g` | re-read files, validate patches and resolve again |
| `C-c N` / `C-c m` | create a global pack / edit its members and preamble |
| `C-c p` on a pack | patch this project's membership (`members_remove`, `members_add`, `preamble_append`) |
| `C-c u` | insert `@@skill(id)` or `@@pack(id)` into the originating work block |
| `C-c U` | upstream versions: `C-c g` check, `RET`/`C-c =` diff, `C-c u` update, `C-c R` pin/rollback, `C-c i` install, `C-c l` VC log |
| `C-c A` | the agent catalog in every native Agent library: `RET` details, `C-c s` sync, `C-c o` open the library; official Skills are listed, never touched |

`M-x noema-skill` opens the input-driven Skill and pack completion prompt for
the opening buffer's project (the global library outside a project). Selecting
a Skill opens its source; selecting a pack shows its details. While that prompt
is active, `Cmd+,` (`M-,`) opens the full Skill manager with the same project
context. In an agent input, selecting a result drafts its reference for review
instead. The old `noema-skill-manager` name redirects to this search prompt;
`M-x noema-mcp-manager` opens its MCP-filtered full view.
In an ETAF Agent Shell composer or a Portal terminal, the full management
commands open read-only lookups for the underlying session. `M-x
noema-capability-lookup` is the explicit name. The lookup resolves the same
host capability model (the opening buffer's project, otherwise global), offers
the filtered candidates with kind, state, scope and description, and drafts one
line naming the selected capability's resolved source at the agent's input.
The Skill lookup offers both flat Skills and Skill packs, labeled `skill:` and
`pack:` so equal ids remain distinct. A pack draft names its member Skill files
and preamble; Skills draft their absolute `SKILL.md` and resource directory,
while MCPs draft the configuration file that owns the server. Lookup enables,
patches, installs and submits nothing; review the draft and send it yourself.

The unified manager also supports:

| Key | Action |
|---|---|
| `C-c /` | filter all / Skill / MCP |
| `C-c a` | add in the current view (MCP uses an Emacs form) |
| `C-c n` / `C-c I` | create / import a Skill in the active scope, including supporting resources |
| `C-c f` / `C-c o` | open file / Dired on the right; keep the manager on the left |
| `C-c u` | insert `@@skill(id)` at the start of the work block that opened the manager |
| `C-c E` | edit an MCP as a definition in the active scope |
| `C-c t` | test MCP initialization and list tools in a temporary session |
| `C-c l` | inspect the last test's tools, input schemas, errors and stderr |
| `C-c ?` | mode help |
| `C-c G` / `C-c D` | global configuration / global Skill directory |
| `C-c L` | linked Claude, Codex, OpenCode and Pi sources |

Skill micro-refinements use `skills.patches[id].patch_file` and `base_sha256`.
Only `.agents/skill-patches/<id>/skill.patch` contains the effective delta;
`PATCH-BASE.md` is an immutable reference snapshot, not a full-text override or
Local Skill. Resolution applies a single-document unified diff using the system
`patch` program in an isolated temporary directory (`-t -N -F 0`, no shell).
Source hashes, path containment, hunk structure and frontmatter are validated;
conflicts fail closed. Inputs/results are limited to 1 MiB, execution to 5 seconds,
and successful results to a bounded 16-entry content cache. Completion never
launches patch processes. The explicit Patch action converts legacy `content_file`
overrides to deltas while retaining old Markdown files. MCP patches remain JSON
merge patches. Only Copy to Local creates an independently editable whole Skill.

Skill creation/import preserves existing directories. New Skills are available
for `@@skill` selection; use `e` to enable them for every project Run.
The MCP form supports stdio, HTTP and SSE, individual arguments, and environment
variables or headers. Advanced JSON editing remains available through
`M-x noema-capability-ui-register-mcp-json` and `p`.

MCP tests run only on explicit `t`, never during completion or refresh. They
use the resolver's current effective configuration without changing selection,
registering tools, or calling tools. The temporary session closes after the
test, with a 20-second deadline and at most 16 KiB of stderr. `Last test` is a
historical observation, separate from an agent session's live `Runtime` state.
OAuth-only endpoints may report an authentication error; the test does not
launch an authorization flow or manage a running agent's connections.

## 编辑器入口与分类

Noema 不为旧 `.noema` 提供专用 Company、Flymake、JuText 或 OutputArea。
普通 notebook、Markdown 和 Agent 输入保持各自的编辑与补全路径。
`noema-skill` 继续检索有效 Skill 与 pack，管理入口继续负责显式配置写入。

| pack | 职责 | 成员 |
| --- | --- | --- |
| `noema-project` | 项目 Agent 方法、上下文、记忆、交接、并行工作和共享资源维护 | `project-agent-management`、`noema-parallel-runs`、`noema-context-memory`、`noema-project-docs`、`noema-project-maintenance` |
| `noema-emacs` | Emacs 中的 Noema 操作与 API | `noema-emacs-workflow`、`noema-elisp-api`、`noema-editor-interaction`、`noema-prompt-document`、`noema-agent-operations` |
| `noema-md` | Markdown 源语法与原位审阅 | `noema-authoring-syntax`、`noema-ediff-review` |
| `emacs-noema-dev` | 修改 Emacs 与 Noema 实现 | `emacs-config`、`noema-development`、`rendered-construct`、`noema-workflow-audit` |

这四个 pack 默认标记 `agent_catalog: true`，Pi 通过同一解析器按需消费。
Skill Manager 的 Packs 页显示 `· agent`；菜单 `a` 切换所选全局 pack 的目录标记，
`m` 编辑成员与 preamble。两种编辑保留定义的其余字段；项目差异使用 pack patch。

前三类按操作目的选择，不自动互相加载。领域写作、验证和可视化保留原有 pack；
pack 仍只列平面的 Skill id。项目指导可直接使用，无需工作文档或服务；机制
实际执行与否以宿主工具和回执为准。

## Agent construction

The Run-wide context selection and budget contract lives in
[agent-context.md](agent-context.md).

`run:prepare` resolves capabilities once. Enabled Skill content is added to the
same frozen context budget as other context. Enabled valid MCP definitions are
copied into `mcp_servers`. A configured Skill whose definition has disappeared
with an external plugin or cache is marked unavailable and skipped with a
warning instead of blocking the whole Run. An explicit `@@skill` request for
that missing Skill remains an error. The active provenance snapshot is stored
in `capability_environment`, together with any unavailable-Skill warnings;
Skill content itself is omitted from this duplicate snapshot because the bytes
already exist in the frozen context item.

The Emacs worker consumes only this frozen `mcp_servers` list and preserves
stdio, HTTP and SSE fields in the ACP configuration. It does not rediscover
project Skills or MCPs.

## Test isolation

Global scope is machine state: whatever the developer has enabled in
`etc/noema/capabilities.json`, including Skills contributed by linked native
libraries, is resolved for every project run. Suites must not inherit it, or
an unrelated host Skill joins the prepared RunSpec's context and any exact
assertion on Skills, context refs or diagnostics fails on that machine only.

`tests/setup/global-capability-scope.ts` runs before every suite and points
`NOEMA_GLOBAL_CAPABILITIES` and `NOEMA_GLOBAL_SKILLS` at an empty temporary
directory, so only what a test installs is visible. A test that needs a
populated global scope stubs those variables itself, and a test that injects a
fake `userHome` must also pass `environment: {}` to the resolver, because the
environment is checked before `userHome`.

Repository Skill contract tests check code-owned files and API references using
checkout paths. Tests never require the user's vault library. Deployment checks
resolve the real pack library separately through `agent:skill:list` and inspect
its diagnostics, rather than reading machine state inside an isolated suite.
