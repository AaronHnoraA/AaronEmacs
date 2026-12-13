# AGENT.md

Guidance for coding agents working in this Emacs configuration.

## Start Here

Before changing behavior, read the closest existing documentation instead of
reconstructing the system from scattered Elisp:

- `docs/README.md` is the documentation map, and `docs/architecture.md` the
  structure map: load order, layers, directory ownership and the Emacs ↔ Noema
  boundary.
- `docs/guide/settings-cookbook.md` answers "where should this change live?"
- `docs/ops/maintenance.md` covers package locks, vendored Elisp, runtime state,
  compile helpers, bootstrap, and recovery.
- `docs/guide/dev-guide.md` covers completion, LSP, projects, TRAMP, terminals,
  browsers, Portal, and AI integrations.
- `docs/design/remote-framework.md` is authoritative for logical `/fs` paths,
  target/pipeline/backend/session routing, routed processes and channels, and
  environment/PATH capsules.
- `docs/design/remote-files.md` covers temporary machines and the rsync file
  manager built on that framework.
- `docs/acceptance/remote-parity.md` defines what “VS Code Remote-level” completion means;
  a registered capability without local, remote, and resilience tests is not
  complete.
- `docs/design/lsp-workflow.md` covers the lsp-mode route model, Hub, Doctor, and how
  to register target-aware language servers.
- `docs/design/jupyter-workflow.md` covers kernel sources (kernelspecs,
  `attach:` connection files, remote Jupyter servers), Remote routing, and the
  Jupyter Board.
- `docs/guide/project-guide.md` and `docs/guide/research-notes-workflow.md` cover their
  respective domains.


If code and documentation disagree, inspect the current implementation and
make the smallest correct change. Update outdated documentation when doing so
falls within the task's scope.

## Project Model

This is a personal Emacs configuration for macOS, currently targeting the
prebuilt Emacs+ 32 GUI. Emacs 31 is the rollback version.
It uses `package.el` and `use-package`; do not introduce `straight.el`,
`elpaca`, or a second package-management stack.

Load order is:

```text
early-init.el -> init.el -> lisp/init-modules.el
```

`lisp/init-modules.el` is the configuration's `aaron!` declaration and the
authoritative module order; the module system that reads it is in
`lisp/core/` (`aaron-lib` macros and hook runners, `aaron-emacs` lifecycle
hooks and incremental loading, `aaron-modules` registry, loader and load
ledger, `aaron-doctor`, `aaron-modules-board`), described in
`docs/design/module-system.md`. Every module is a directory
`lisp/CATEGORY/NAME/` whose files are addressed by their path
(`(require 'tools/lsp/config)`): language modules under `lisp/lang/`, the
Noema/Jupyter bridge under `lisp/noema/`, the Remote library and its modules
under `lisp/remote/`.  Only the core is flat (`lisp/core/aaron-*.el`), as
Doom's is.

Project Agent work uses ordinary Markdown, `AGENTS.md` and `.agent/` records.
The `.noema`-specific JuText editor, Company/CAPF, Flymake, Graph Board,
templates and Work Output adapters are retired. Keep the underlying research
models, RunSpecs, context/memory optimizations, Session records and evidence.
Existing `.noema` and `.noema.ipynb` data remains plain source and must not
enter a Jupyter kernel or its output page. Ordinary `.ipynb` source projection,
Markdown `@@cell`, notebook completion/LSP, Jupyter rich output, generic
Company and RaTeX retain their independent behavior.

A Noema Project is not a Git or `project.el` concept (Noema D-038).
`noema.toml` may declare a Wiki repository (top-level `repository_id`, written
into every vault Git repository) and, independently, a research Project (a
`[project]` table).  The Project root is the nearest manifest with `[project]`
(`noema-project-root`); a repository manifest alone never makes one, so a vault
can hold many Projects.  A Project's agents run in its optional `workspace`
(`noema-project-workspace`), which may be a code repository elsewhere.
Resolve through `noema-project-root` / `noema-project-scope` rather than adding
another fallback chain, and hand the Noema host native paths only
(`noema-project-client-path` projects `/fs:`).  Visiting a file never creates a Project. Explicit operations that need one
use `noema-project-ensure`, offering the file's directory and its ancestors:
a code repository's root is proposed, a vault's is not. Do not add silent
`noema-project-enable` calls to visit paths.  The same project boundary
authorizes an ordinary native `.ipynb` outside the Noema notes root: Jupyter
requests carry `projectRoot`, and only explicit commands (never visit,
refresh, save, or completion) may call `noema-project-ensure` for such a
notebook.

Agent infrastructure belongs to Emacs, under `lisp/tools/agent/`: reusable
provider/session operations, editor context, management views, worktrees,
attention and notification policy. Noema primarily owns Markdown and knowledge
components; Research owns its DAG, frozen RunSpec, results, Proposals and
Findings, and calls/organizes the common agent layer. Read
`docs/design/agent-management.md` before changing either side. Shared
implementations and optional gptel/Magent sources are maintained by Emacs;
Noema context and document review do not depend on gptel. Prompt documents
reuse existing Markdown through the project Pi Skill.
`site-lisp/noema/lisp/noema-agent-acp.el` is the thin Research association
adapter. ECA is a source study, not a
runtime dependency. Preserve Remote, Aaron UI and window lifecycle contracts
when adapting upstream interaction logic. Notifications go through
`tools/agent/notifications` and `aaron-notify`; routine completion is quiet.
Beside a document, `H-t` (`agent-panel`) is the collaboration panel: comments
as tasks, the Project's Pi and the topology (agent-management C75); a send that
names a place of a document becomes a task there (C76), and open comments are
Agenda tasks (C77).
The daily front door is `agent-manager` (`H-A`, `SPC a a`), an Aaron ETAF
float over the shared registry; closing its view must never end execution.
Sessions and Inbox preview the real chat; Usage uses the same selection for
reported metrics without a chat preview. Agent page presentation belongs in
`tools/agent/ui`; it must not add provider queries or polling timers (C54).
Native restart/reconnect goes through `+agent-acp-restart-native`, retaining
the native ID and unsent input without replaying an active request. Research
must finish its owning Run before restart. Input/hide keys are `C-c C-e` /
`C-c C-o` in both the dock and Portal popup. Lifecycle contracts C11-C16 and
C37-C49 and their regression tests live in the agent management design document.
The `agent-shell` command always opens a new session here and is never a toggle;
`C-c a` recalls and returns.  `tools/agent/actions` is the one table of agent
actions: `C-c A`, the session menu and the input's local slash commands are
generated from it, so a new action is a row there, never a new key or menu.  The
chat's own map keeps only view movement and does not take agent-shell's keys.
Only a turn ending in `end_turn` sends the native queue: a stop, failure, client
exit or restart moves it to the Emacs-held part, edited through
`tools/agent/queue`, and an event callback never asks a question.  A client's
exit is reported from its process sentinel; facts about an exited client's
requests come from `+agent-acp-client-exited-p`, not from stale state.
Global Pi dispatches through `tools/agent/api`; `spawn` creates background
agent-shell buffers in the same pool, hidden from ordinary recall and chat tabs
but manually openable. `tools/agent/requests` owns bounded per-task receipts and
one completion notification to an exact parent identity, not another session
registry or queue. See agent-management C60–C61; do not ask the user to relay
worker output or insert a mandatory Project Pi intermediary.

When adding a module:

- Make it a directory module `lisp/CATEGORY/NAME/`: `config.el` ending in
  `(provide 'CATEGORY/NAME/config)`, further files `FILE.el` providing
  `CATEGORY/NAME/FILE`, and as needed `init.el`, `autoload/`, `doctor.el` and
  `README.md`.  Other modules `require` a module file by that path feature
  and name it as the file argument of `declare-function`.
- Declare it in the `aaron!` form in `lisp/init-modules.el` under its Doom
  category (`:core :os :remote :ui :completion :editor :emacs :term
  :checkers :tools :lang :noema :app :config`), with `:optional`, `:after`,
  `:autoload` or `:doctor` instead of hand-written `require`/`autoload`
  calls.  `:core`, `:os` and `:remote` always load first: the Remote
  framework is the layer every other module stands on.
- Declare what the module needs through the `set-…!` interfaces rather than
  by editing another module: popups with `set-popup-rule!`, initial Evil
  states with `set-evil-initial-state!`, language servers with
  `set-language-server!` and its siblings.  They are autoloaded from their
  owning module's `autoload/`, so they work at load time in any order.
- Do not reorder the declaration casually: load order still decides hook
  order and key ownership.  Compare the startup state before and after a
  reorder, and check `M-x module-board` for key conflicts (two modules
  binding one key) before adding a binding.
- Keep `M-x module-doctor` clean for the module you touch: a policy hit
  (`file-remote-p` branching, `"local"` comparisons, `global-set-key`, raw
  `package-vc-install`, legacy `my/` or `my-` names) is either fixed
  or, when the rule itself allows it, marked on its line with
  `aaron-allow: ID`.
- Use `declare-function` for cross-module calls when byte compilation needs it.
- Name things the Doom way (the completed restructuring is recorded in
  `docs/records/audits/doom-template-2026-10.md`).  The core under `lisp/core/` uses
  `aaron-` (`aaron--` private, `aaron/` commands), as Doom's uses `doom-`;
  a module uses `+MODULE-` (`+MODULE--` private, `+MODULE/` commands).  Hook
  functions end in `-h`, advice in `-a`; an Evil operator, motion or text
  object is `+MODULE:NAME` (`+evil:comment`).  Macros keep Doom's `!` names
  (`after!`, `add-hook!`, `setq-hook!`, `defadvice!`, `cmd!`, `letf!`; see
  `lisp/core/aaron-lib.el`); use them instead of a raw
  `with-eval-after-load`, an anonymous hook lambda or an unnamed advice.
  Attach first-use work to `aaron-first-input-hook`, `aaron-first-file-hook`
  or `aaron-first-buffer-hook`, buffer and window changes to
  `aaron-switch-buffer-hook` / `aaron-switch-window-hook`, settings that must
  see file and directory locals to `MODE-local-vars-hook`, and idle
  preloading to `aaron-load-packages-incrementally`.  There are no `my/` or
  `my-` names any more: a non-command `+X` keeps the domain word its name starts
  with (`+noema-roam-root`), a command is `+DOMAIN/ACTION`
  (`+git/board`, `+language-server/doctor`), and the core is `aaron-` /
  `aaron/`.  Renaming a symbol updates every caller in the same change,
  including `etc/config-store.el`, `bin/emacs-app`, the Raycast extension
  and Noema, with no compatibility alias.  Public subsystems keep their own
  namespaces (`remote-*`, `config-*`, `noema-*`).
- For stable user-facing `M-x` entry points other than Transient menus, add a
  short purpose-first alias in the owning module (for example `config-health`
  or `jupyter-board`) while retaining the implementation name for
  existing callers. Do this selectively for top-level commands, not every
  helper or generated command. Define public Transient prefixes directly under
  their searchable names: `defalias` does not carry a prefix's registered menu
  layout to the alias. Keep commands, help text, and daily-use docs aligned.

## Remote-First Core Architecture

The Remote framework is core infrastructure for this repository, not an
optional feature used only by SSH buffers.  Any design involving file or
workspace identity, project roots, processes, executable/tool placement,
environment, file watching, services, terminals, sockets, streams, or port
forwarding — including a design that is likely to need remote support later —
must start from the contracts in `docs/design/remote-framework.md`.

Keep these rules:

- Model the client machine as target `local`.  Local and remote are two inputs
  to the same public API, lifecycle, and consumer code path; they are not two
  implementations for consumers to maintain.
- Consumer modules must not select behavior with `(equal target "local")`,
  `file-remote-p`, a TRAMP method, or a backend ID.  Differences in physical
  placement and capability belong in target, pipeline, backend, or explicit
  client-boundary implementations.  `file-remote-p` is acceptable only at an
  Emacs/TRAMP compatibility boundary, not as product policy.
- Preserve native Emacs compatibility.  Ordinary local buffers may keep native
  file names, while project/workspace/LSP framework boundaries canonicalize
  identity to `/fs:local:`.  Keep file interception scoped to `/fs:` and prefer
  decorating native APIs over globally advising or replacing them.
- If a consumer cannot express a required operation, extend the generic
  `remote-*` contract and implement native plus remote backends.  Do not hide a
  missing framework API behind a language- or package-specific remote branch.
- Connection, pipeline, session, service, watch, and channel ownership belongs
  to the framework.  Consumers register intent and recoverable resources; they
  do not own ad-hoc SSH processes, relay ports, or reconnect loops.
- Per-buffer or per-file consumers (VC, probes, auto-revert, watchers) decide
  from the backend's declared costs — `remote-file-operation-cost` and
  `remote-file-watch-cost` — never from `file-remote-p`.  A new backend must
  declare `:file-operation-cost`, `:file-watch-cost`, `:mtime-compare` and
  `:process-write-cost` (`remote-process-write-cost`).
- An explicit disconnect (Remote board, `tramp-cleanup-connection`,
  `tramp-cleanup-all-connections`) goes through
  `remote-workspace-disconnect-target` and must never be reported as a
  transport failure, which would auto-reconnect.  `file-remote-p`'s CONNECTED
  query on `/fs:` reflects the in-memory session pool; background consumers
  use it to avoid reopening a closed target.  Explicit disconnect closes all
  target-owned file, Dired and process buffers, preserving unsaved edits and
  kill-query vetoes with `remote-buffer-disconnected-p` set.  Deferred consumers
  must respect that flag.  Internal backend session replacement must bypass
  user-level teardown so transport recovery preserves editing buffers.
- A projected environment capsule makes `process-environment` and `exec-path`
  buffer-local.  Capture them before `with-temp-buffer`/`with-current-buffer`
  and rebind inside, or target processes silently fall back to the login PATH.
- Transport recovery replaces a workspace resource's handle, and closing a
  workspace or disconnecting its target releases resources without telling
  their consumers.  A consumer that keeps a resource reads the current value
  from its workspace by a stable key, or asks
  `remote-workspace-resource-live-p` before trusting its own record; it never
  caches the first handle.  A consumer that ends a resource itself also takes
  it off the workspace, which otherwise recovers it on every reconnect.
- A terminal neither waits for nor triggers an environment capsule build, and
  never opens a session to learn its shell: `remote-path-login-shell` asks only
  where the route already has one, otherwise the target execs `$SHELL` inside
  the PTY session.  Hot-path caches count the backends that provide a
  capability, not the backends on a link.
- Client code is loaded with `remote-require-on-client`.  A package required
  from a remote `default-directory` sends its load-time file operations to the
  target; `module-load` alone opens a file session there.
- On a backend that declares `round-trip` file operations, a helper folds its
  bookkeeping into the one command it runs anyway (stderr, PATH search) instead
  of adding file operations around it.  Measure on a high-latency target
  before calling a remote path fast; a LAN host hides every extra round trip.
- A terminal frontend that removes its buffer when the process ends registers
  `:disconnect-function` with `remote-terminal-adopt`, so a lost transport
  keeps the buffer for `remote-terminal-restart`.  Whether an exit can be a
  transport loss is decided by the process being routed, never by target ID
  or frontend name.
- `list-system-processes` and `process-attributes` are file-name-handler
  operations keyed by `default-directory`.  Code that asks about this
  machine's processes, above all from a timer, uses
  `remote-client-list-system-processes` / `remote-client-process-attributes`;
  otherwise a remote current buffer sends the question to the target, into a
  connection that may still be opening.  An automatic start (LSP and the like)
  never asks a minibuffer question; only an explicit command may.
- Failure handling follows the matrix in `docs/design/remote-framework.md`.  A
  connection attempt is synchronous, so nothing may wait on a link that is
  known to be down: one framework connection is one bounded attempt, an
  unreachable link is held for every capability and backend that shares it,
  and waiting for a host to return is done by an asynchronous probe, never by
  dialing in a loop.  A new consumer that walks ancestor directories registers
  its marker names and calls `remote-prefetch-ancestor-markers` first.
- Targets that do not come from `etc/remote.json` register through
  `remote-config-source-functions`, inside the staged load, so a reload keeps
  them and their sessions.  Temporary machines (`remote-machines.el`) are
  runtime state under `var/remote/`, stored passwords included; never move
  them into `etc/` or write a credential anywhere else.
- `remote-canonicalize-file-name` resolves a bare absolute path against the
  current buffer: inside a target's buffer `/Users/x/` names a folder of that
  target.  A command that means this machine resolves the path from a client
  directory (as `remote-files--client-directory` does) and tests it from a
  buffer of another target.
- A client-side bulk tool (rsync) addresses a folder by placement only:
  a plain path when `remote-client-file-name` answers, otherwise the backend's
  `:client-shell`.  Go through `remote-transfer` rather than building an SSH
  command in a consumer.  Such a tool uses a connection of its own, never the
  editing session's control socket, and a backend offering neither is refused,
  not served from the client's disk.  Transfers end with their target and
  are not rerun by transport recovery.
- A feature must not need a change to the operating system: no kernel or
  system extension, no lowered boot security policy, no privileged install.
  Use tools that run as the user, and drop a capability rather than depend on
  one that does not (sshfs/macFUSE mounts were removed for this reason).
- A feature is not complete merely because the local path works or a capability
  symbol exists.  Apply the local/remote/resilience criteria in
  `docs/acceptance/remote-parity.md`, and add parity tests for every new shared contract.

## Runtime Builds (GNU Emacs and Neomacs)

This configuration runs on GNU Emacs 32 and 31 and, in principle, on Neomacs, which
tracks the GNU Emacs 31.1 Lisp layer but not its C/Objective-C runtime.  The
Neomacs 0.0.20 is an optional startup trial through `bin/neomacs-trial` only;
its patches live in `lisp/os/neomacs/trial.el`. GNU Emacs remains the default.
Keep the rules below when touching the boundary so the work stays reusable.

- `lisp/os/neomacs/config.el` is the only module allowed to know which build is
  running.  It exposes `+neomacs-p` and is loaded right after
  `os/macos`.  Consumers must not test `+neomacs-p`, `window-system`,
  `(featurep 'ns)`, or `native-comp-available-p` to pick behaviour; extend the
  compatibility layer instead.  The one accepted exception is a genuinely
  build-specific command such as `+mac-swap-option-and-command`.
- In the opt-in trial, Neomacs builds exposing `neomacs-set-modifier-policy` honour the native
  `mac-*-modifier` aliases and Hyper. Do not double-translate their input.
  Older builds use the compatibility module's `key-translation-map` fallback.
  Keep new keybindings written for the GNU layout (Option as Hyper,
  Command as Meta).
- Neomacs has no native compilation.  Anything that fans out over
  `num-processors` needs a cap that is automatic on interpreted builds and
  inert on natively compiled ones; `+elisp-elsa-worker-limit` is the pattern.
- Changes must stay a no-op on GNU Emacs.  Verify both builds before claiming
  a fix, and record new differences in `docs/design/neomacs-compat.md`.

## Do Not Reinvent Existing Surfaces

This config already has maintenance and workflow entry points. Reuse them:

- LSP: `set-language-server!`,
  `set-language-server-feature!`, `+language-server/manager`, and
  `+language-server/doctor`.
- Jupyter: the Noema bridge under `lisp/noema/jupyter/` —
  `runtime` (kernelspec discovery, target process, connection file, the
  five-channel forward group), `server` (remote Jupyter servers over HTTP(S),
  `+noema-jupyter-servers`), `cell` (the `.cell/` script mode, kernel
  completion and inspection), and `lsp` (kernel-following lsp-mode); plus
  `+jupyter/board` for kernelspec management and Remote Doctor for
  diagnostics.
- Projects: `project-menu`, `+project/switch`,
  `+project/open-workbench`, `+project-search-paths`, Projectile,
  Perspective, Transient, and `show-imenu`.
- Terminals and agents keep their own entry points: `terminal-switcher`,
  `+agent/pool`, `+agent/start` and `agent-manager`. Reuse those owners for
  selection, creation and display; do not add a mixed tool manager.
- Remote files: `remote-files` is a Dired/Dirvish menu over `remote-transfer`,
  not a screen: the other side is picked in a pop-up Dired, and jobs are
  claimed as tasks by `+activity/board` (queue detail in
  `remote-transfer-list`).  `remote-machines` holds hand-entered targets.  Do
  not add another uploader, sync command, host list or progress indicator.  See
  `docs/design/remote-files.md`.
- Tables and data views: a CSV buffer or a note's pipe table is the table, and
  `+csv/grid` / `+markdown/table-grid` (`lisp/lang/filetypes/csv-grid.el`) is
  its view: sort, filter, group, hide and total change only the view, an edit
  is a text edit of the field.  A new tabular source joins that file's source
  dispatch rather than adding another grid.  `#+begin av` views are drawn in
  Emacs by `noema-attribute-view` from the host's answer (the Go kernel stays
  the only evaluator); external databases stay in clutch.  See
  `docs/guide/dev-guide.md` and `docs/works/nocodb/README.md`.
- Command shell: eshell, through `+eshell-run` / `+eshell-run-sync` /
  `+eshell-buffer` (queued, with status and output) and `SPC o s`
  (`+eshell/toggle`); see `docs/design/command-shell.md`.  Code that needs to
  run a shell command and see it, or hand the user a shell, uses this rather
  than its own comint buffer or shell process.  The local C/C++/Go `C-c C-c`
  demo and the LaTeX master build use `+eshell-run-build` and a named Eshell;
  other builds, runs and tests stay on `compile` / `+output`.  Full-screen
  programs go to Portal.
- Compile/maintenance: `+compile/board`, `config-compile-menu`, `make`
  targets documented in `docs/ops/maintenance.md`.
- Performance diagnostics: `+performance/watch`,
  `+performance-report-string`, `+performance-snapshot`,
  `+performance-hook-snapshot`, and `+performance-noema-snapshot`.
  Prefer these APIs over asking for screenshots when investigating runtime or
  Noema performance.  In the watch buffer, `y` copies the full current report.
- macOS boundary: `lisp/os/macos/system.el` is the one layer between Emacs and
  the system (`docs/design/macos-boundary.md`).  Finder opens, quit requests,
  drops, `open`, Finder reveal, Quick Look and the file clipboard go through it.
  Declare what a drop on a mode means with `set-file-drop-handler!`; do not
  call `open` or `osascript` from a consumer.  Tell the user something through
  `aaron-notify` (`lisp/core/aaron-notify.el`): it lands in the echo area or as
  a system notification, and always in the history.
- Background application: `bin/emacs-app` is the single entry point for
  running Emacs as a long-lived background app on macOS (start, restart,
  kill, show, hide, status, state, quit, whitelisted actions, frame list and
  actions, login agent).
  Raycast exposes one command, the existing Emacs favorite. Its first menu
  item opens `/Applications/Emacs.app` through macOS, as Finder does.
  A native app activation restores frames saved by Hide when all are invisible.
  New Terminal and the global skhd shortcuts call `bin/emacs-app terminal`.
  Let the window manager activate and place the frame.
  CLI callers of `act` and `frame` can poll their bounded receipts via `result`.
  `lisp/config/background/config.el` owns visibility, the Dock policy, frame drag
  strips and the action result table; native sources live in
  `tools/macos-background/` and build into `var/macos-background/`.
  Background means invisible frames, not a hidden application.  Only a
  background Emacs leaves the Dock: macOS ties the Dock icon, Cmd-Tab and the
  main menu together, so a visible Emacs stays a regular application.
  `make-frame` resets the policy, so it is reapplied from
  `after-make-frame-functions`.  Closing the only visible frame hides Emacs
  instead of erroring or quitting (narrow advice on `delete-frame` and
  `handle-delete-frame`).  This Emacs is expected to run for weeks and to be
  started, restarted and quit through the launcher.  The server answers before the
  initial frame exists, so anything a launcher asks for at startup must wait
  for `window-setup-hook` (`+background-start-hidden`).  Closing a view,
  a window or a frame never ends a buffer; only ending actions do
  (`docs/design/window-lifecycle.md`).  A long-lived helper that would
  survive a crashed Emacs must watch its owner's pid, as the Noema web host
  does through `NOEMA_HOST_OWNER_PID`; exit hooks alone do not run then.  yabai manages Emacs frames, so a frame never
  sizes or places itself: `New Terminal` and `New Frame` only open one.
- Noema from outside Emacs: the Raycast Emacs menu items Find Note and
  Noema Maintenance read `var/noema/host.json` and use the host's loopback
  API for search, indexing and repository sync. Opening a chosen note passes
  its file to Emacs through macOS's normal Open With operation.
- MarginNote from an agent: the App's own Bridge first, the Noema addon only for
  what it lacks (raw PKDrawing, arbitrary JS).  Devices are named (`mac`, `ipad`
  under `~/.config/mn-bridge/`) and never read as each other; the `marginnote-agent`
  Skill has the capability matrix, `docs/noema/design/marginnote-agent-bridge.md`
  the contracts.
- Comments and document collaboration: select text and comment; the anchor
  `{==text==}{>>#c-ID<<}` sits in the note, highlighted, and the comment lives
  in the folder's hidden `.noema-comments.jsonl` (`docs/noema/design/comments.md`,
  C70, C80). There is no rail: the card pops up above the text on caret or
  hover. The person's selection comment appears in the collaboration panel
  (`H-t`), where it can be handed to an agent to change the file and mark it
  done through the API. `@@comment` and `@@scomment` stay in Markdown source as
  annotations. Do not add
  another comment store or review surface. Agent facts (tool diffs) come from
  `acp.el` events, never from the rendered chat.
- Page search and references: one implementation, the Noema kernel's
  (`site-lisp/noema/kernel/noema/wikisearch`).  `lisp/noema/search/config.el`
  sends the typed text and shows the answer through the completion style
  `+noema-search`, which neither filters nor sorts; do not complete over a
  local page list, and do not put the answer through orderless or flex, which
  drop what the kernel matched fuzzily.  Link text comes from the kernel too
  (`+noema/insert-reference`, `M-r` in a Noema pane).
- Templates: the built-in `auto-insert` template layer in
  `lisp/editor/file-templates/config.el`; do not revive the old Doom/Yasnippet file-template
  path.
- Noema note templates are a separate catalogue in
  `site-lisp/noema/resources/templates/noema/`, exposed to Emacs through
  `templates/noema/`.  The runtime scans the files and creates notes; the
  Emacs Roam workbench reads that catalogue instead of keeping a second list.
  Use `# type: roam` or `# type: regular` to scope a template to graph nodes
  or Markdown documents excluded from the graph; keep the two results distinct.
- LaTeX math preview: RaTeX, configured in `lisp/lang/latex/config.el`, with
  `+latex/preview-doctor` as the diagnostic entry point.  Math macros and TeX
  compatibility rules have one source, `site-lisp/noema/resources/`, which the
  Emacs preview and Noema's KaTeX renderer both read through the relative links
  in `etc/` and `templates/`.  Do not add a second macro table, a second
  preamble, or a fourth parser for that subset — extend the shared files and
  the `shared/katex-macro-fixtures.json` contract instead.  On top of the
  shared files sit three user layers, later winning: a note's meta
  `macros-from:` project files, the user's global
  `~/.config/noema/katex-macros.tex` (managed in Noema's formula palette, also
  read by RaTeX) and the note's `#+begin macros` block.  They reuse the same
  parser; do not add another store for personal macros.  See
  `docs/design/latex-preview.md`.
- Pi: the companion and project Pi run the pinned runtime `make pi-setup`
  installs from `config/pi/runtime/` into `var/agent/pi/runtime/`, with private
  config in the ignored `etc/noema/pi/` and native sessions in `var/noema/pi/`
  (`docs/design/pi-sessions.md` C18). Pi consumes operational packs marked
  `agent_catalog: true` in the effective capability configuration through
  `agent:skill:list` / `agent:skill:read`; it has no Skill list of its own.
  The Skill Manager's Packs page owns that flag; project definitions, patches
  and explicit disables apply before catalog selection. The flag does not
  globally enable a pack for Runs.
  `noema-editor-interaction` is the code-owned editor operations guide. Pi
  uses `emacs:open` with `placement: "other"`; shell Agents prefer
  `emacsopen -o`. Keep the chat visible unless the user requests another
  placement. The API and CLI share `aaron-open-place` and return actual
  window results; renderer state notifications are not query APIs.
- Project resources for Agents: `agent:project:status`,
  `agent:project:maintain` and `agent:memory:search` are the one entry to a
  Project's `.agent/` cache and Hy Memory, and `emacs:agent` `status` reports
  ACP capabilities and usage (`docs/design/agent-management.md` C50–C52).
  Ordinary sessions in a Project receive one hidden pointer to the
  `noema-project-maintenance` Skill, which also tells them that Pi exists and
  who they are to it: an Agent talks to Pi directly through `emacs:pi` `send`
  with `from`, and hears back as a message in its own session
  (`docs/design/pi-sessions.md` C22, the `noema-pi` Skill).  Do not add another cache, memory index
  or status command; a new shared resource is added to that entry and Skill.
- Agent-facing text: prompts, Skills, pack preambles and API descriptions disclose
  what exists and when it helps, and the Agent scales to the task; only safety and
  ownership are hard rules.  A small Markdown change is one call: `agent:document:edit`
  applies what was plainly asked, `agent:document:propose` makes split, bounded review
  cards (C25).  Which tool fits which request has one text, `resources/agent/tools.md`;
  an entry adds only its own facts (C26).  Agent-facing text is data under
  `resources/`, read when used: changing a prompt needs no compile, reload or restart.  What every turn or session carries has a
  budget a test holds (`docs/design/pi-sessions.md` C23); say what actually failed (C24).
- Pi's watches: `agent:pi:watch` is the one way to leave work for later (a
  countdown, a repeat, a hook on a task graph or session fact, a Project
  script), kept in `.agent/pi/` and fired by the Pi plugin while the Project's Pi
  runs; with Pi closed nothing runs (`docs/design/pi-watches.md`).  Infrastructure
  (the Pi plugin, Emacs page and action table rows) executes; the Skill pack is
  protocol and contract only.  A watch always ends and is never replayed after a
  crash.  Do not add another scheduler, a provider-specific hook file or a shell
  tool for Pi.
- Project task graph: `agent:project:graph`, `scripts/project-graph.mjs` and the
  `noema-project-graph` pack keep a Project's tasks in `.agent/tasks/`, as a
  development convention with no running service; `noema-project-graph` (`C-c A g`)
  parses it on request.  One fact has one place: definitions in `<id>.md`, everything
  that happened in the journal, state folded on read.  A rule goes in the engine with
  its advice text, never into a Skill; a Skill keeps only judgement, under a size budget
  a test holds (`docs/noema/design/project-graph.md`).  Do not add a task list, board or
  index beside it, and do not build it on Research Task/Job, Agenda or `.noema`.
- Mathematical work: whether a proof holds is Lean's to decide, through
  `agent:lean:judge` / `scripts/lean-judge.mjs` against the person's frozen
  statement (`theorem … := sorry`), never a model's claim; parallel attacks on one
  problem are explorations (`agent:exploration`, `C-c A M`, page `C-c A V`), whose
  thinking lives in Markdown under the Project's `explorations/<id>/`: one notebook
  per member, journal facts beside it, `summary.md` at the end
  (`docs/noema/design/math-exploration.md`).  How every session keeps a math
  Project — asking Emacs for the root instead of guessing, where notes, plans, logs,
  checks and explorations go, claim status tags, memory layers — is the one
  `noema-math-research` Skill (pack `noema-math`).  Do not add another prover loop,
  proof checker, swarm or memory file beside them.
- Agent Skills: the Noema capability resolver and its manager
  (`noema-skill-manager`).  Global Skills live flat in the vault library
  `+noema-skills-directory` (`NOEMA_GLOBAL_SKILLS`), not in `etc/`;
  Skill packs (`packs` in `etc/noema/capabilities.json`, `@@pack(id)`) are
  link lists over them, patched per project in membership and pack metadata,
  never member content; and
  The agent catalog (`agent_catalog: true` packs) is one set for every Agent:
  Noema discloses it to its sessions and the Skill Manager links the same Skills
  into each native Agent library (sources marked `export: true`; `C-c A`,
  `noema-skill-agents`), never touching an Agent's official or hand-installed
  Skills (`docs/noema/design/capabilities.md`, "Agent libraries").  Make a system
  available to all Agents by adding its Skill to a catalog pack, not by writing
  into one Agent's directory.
  `skills.lock.json` beside that library is the single upstream record, maintained by
  `noema-skill-upstream` (install/check/diff/update/rollback).  Do not copy a
  Skill into a pack, hand-edit a locked Skill in place, or add another
  installer.  See `docs/noema/design/capabilities.md`.
  That library holds knowledge Skills only.  Skills that describe how to
  maintain this configuration or Noema's code live with the code in
  `.agents/skills/` (`emacs-config`, `noema-development`,
  `rendered-construct`, `noema-agent-bridge`); Claude Code reads them through
  the tracked `.claude/skills` link (Noema has the same link), and Noema Runs
  through the `emacs-config` source in `etc/noema/capabilities.json`.  A
  maintenance Skill points to `AGENT.md` and the docs map instead of copying
  rules or path tables, and changes in the same commit as the code or docs it
  describes.
- Config registry: the `config` package in the core (`lisp/core/config*.el`)
  (`config-register`, `config-register-hook`, `config-register-file`,
  `config-get`, `config-set`, `config-reset`, `config-board`). When a setting
  should be user-tunable: register it, put the value in `etc/config-store.el`
  (or a registered `etc/` file), and **remove any scattered `setq` call** — that
  is variable pollution, and `M-x module-doctor` reports it (policy
  `config-setq`: a load-time `setq`/`setq-default`/`setopt` of a registered
  setting).  Do NOT encode values in Lisp code if they are tracked
  here.  See `docs/design/config-management.md`.

Do not add a repo-wide "unified tool" just to make unrelated domains look
consistent. Prefer the existing pattern: keep core behavior in the owning
module, put operational UI in a small `*-tools.el` module when needed, and
document the workflow in `docs/`.

## UI Development

Yi's application layers and implementation order are in
`docs/architecture.md` under “Yi 的应用架构”.
For new Emacs-owned interactive surfaces, use ETAF Views and Runtime state,
ETAF UI's public Components, and the Aaron palette through
`aaron-ui-etaf-provide-theme`. Use `aaron-ui-float-show-view` for small contextual
ETAF panels and `aaron-ui-float-show` for ordinary buffers;
full-page boards remain ordinary buffers or frames unless their own design
calls for a different presentation. Keep native Customize as the editor for
registered Config settings. ETAF document panels may read repository Markdown;
Transient remains the command-menu surface. Existing simple
read-only reports may keep `aaron-ui-board`. The contracts and entry points are
in `docs/design/elegant-ui.md` and `docs/guide/settings-cookbook.md`.

Mount ordinary ETAF Views with `etaf-mount`. Request EGFX where the
application benefits from GPU drawing via `aaron-ui-etaf-mount-graphics`.
Use ETAF Doc or SVG for static content, the Emacs Native Canvas for external
pixel output, and Portal.el for existing Web and native views. Keep domain
state, commands, and async I/O in the owning module. Use real buffers for
editing and keep updates event-driven with bounded viewports.
Start new applications from `templates/emacs-ui/`. Verify the active renderer,
macOS Retina, multiple windows, CJK input, and long sessions before replacing
an existing interface.

## Performance Diagnostics

For runtime or Noema performance work, start from the existing performance
surface:

- Interactive: `M-x +performance/watch` or `SPC h p`.
- Agent/batch: evaluate `(+performance-report-string)` for a full text page,
  or `(+performance-snapshot)` for structured data.
- Keep auto refresh off unless a time series is needed; each refresh samples
  `ps` and can perturb the measurement.
- For Noema issues, check the host CPU/RSS, page and client counts, active
  tasks, queued events/notifications, RaTeX renders, and timers before changing
  hooks or restarting the host.  Sampling must never start the Noema host.

## Keybinding Rules

The keybinding layer is `general.el`, internalised into the core as
`lisp/core/general.el`, under Doom's front door in
`lisp/core/aaron-keybinds.el`: `map!` (`:leader`, `:localleader`, `:map`,
`:mode`, `:after`, `:when`, `:prefix`, `:desc` and the state letters
`:n :v :i ...`), `define-leader-key!` (SPC) and `define-localleader-key!`
(SPC m).  All of them end in `general-define-key`, so the module ledger
records who bound what.  It is a startup dependency, not an optional
experiment.

- Do not add new `global-set-key` calls for normal configuration shortcuts.
- For leader bindings, edit the existing leader definitions in
  `lisp/editor/evil/config.el` for shared prefixes, or the owning module for a domain
  suffix.  Do not bind a suffix already owned by another module: load order
  silently replaces the earlier binding.  Verify the resolved key after full
  startup and update `docs/guide/daily-usage.md` with the same command.
- For localleader bindings, use `define-localleader-key!` or `map!
  :localleader`.
- For new bindings outside the leader, prefer `map!`; `general-define-key`
  remains fine for existing code.  `:desc` gives which-key its label.
- For concrete mode keymap objects that only exist after a package loads, bind
  inside `with-eval-after-load`; `evil-define-key*` is acceptable there.
- Dirvish single keys mirror `~/.config/yazi/keymap.toml` and have one
  source, the table in `lisp/emacs/dirvish/config.el`.  Add or move a Dirvish key
  there, not in `ui/windows/config.el`, and keep `+dirvish-key-hints` (the `?`
  sheet) and the table in `docs/guide/daily-usage.md` in step.
- Domain-neutral route-table helpers live in the core's `general.el` as
  `general-route-*`; concrete policy still belongs in the owning init module
  such as `lisp/core/aaron-open.el`.

When changing user-facing shortcuts, update the relevant docs, usually
`docs/guide/daily-usage.md`, `README.md`, and sometimes `docs/guide/dev-guide.md` or
`docs/guide/settings-cookbook.md`.

## Package Rules

- Ordinary packages belong in the responsible module with `use-package` and
  `:ensure t`.
- VC packages must go through `aaron-package-ensure-vc` or
  `aaron-package-register-vc`; do not scatter raw `package-vc-install` calls.
- Package recovery and lock audit must keep working without loading the whole
  `init.el`; bootstrap logic belongs in `bootstrap.el` and `package-lock.el`.
- Repository-owned Agent Shell lives in `site-lisp/agent-shell`.
  Record upstream provenance in `site-lisp/AGENT-UPSTREAMS.md`.
- System dependencies such as `rg`, `git`, `latexmk`, `dvisvgm`, `hunspell`,
  `gls`, language servers, and local build chains are not Emacs package deps.

After package changes, use the documented lock/install/audit flow from
`docs/ops/maintenance.md` and `docs/ops/migration.md`.

## Runtime State

Runtime and cache data belongs under `var/`. Local private config and secrets
belong under `etc/`.

Do not reintroduce top-level runtime files such as:

- `projects.eld`
- `eln-cache`
- `tree-sitter`
- stray `.elc` files
- local API keys or machine-local query URLs

Existing state backup/restore flows are documented in `docs/ops/maintenance.md`.

## Resource Lifecycle Rules

Prefer bounded, explicit lifetimes for features that allocate Emacs resources:

- Store timer objects returned by `run-at-time`, `run-with-timer`, or
  `run-with-idle-timer`, and cancel them when the owning buffer, mode, process,
  or UI surface is torn down.
- Async process sentinels should resolve outstanding callbacks, cancel request
  timers, clear chunk/read buffers, and avoid mutating a hash table while
  iterating over it.
- Async process startup should clean any temp files, markers, and log buffers if
  `make-process` or the surrounding setup fails.
- `url-retrieve` callbacks should kill their response buffer with
  `unwind-protect` after parsing or handing off the result.
- Global hooks installed for buffer-local features need reference-style cleanup:
  keep them while any buffer still uses the feature, and remove them when the
  last owner goes away.
- Caches keyed by buffers, windows, markers, or other live objects should either
  be bounded/cleared on teardown or use weak hash-table keys where appropriate.
- Markers and overlays created for async work should be released or deleted on
  success, failure, cancellation, and buffer teardown.
- Long-lived shared log buffers should be bounded or explicitly user-managed.

## Domain Policies

LSP:

- `lsp-mode` is the only supported language-server client.  Eglot is built in
  but its commands are intentionally hidden so a second unmanaged client is
  not started accidentally.
- File-backed programming buffers auto-start only when a registered client and
  target-side executable are available.  Manual ensure reports missing tools;
  automatic startup stays quiet.
- Custom clients go through `set-language-server!`; package-owned
  clients such as JDTLS are declared through
  `set-language-server-feature!`.
- LSP is the strictest consumer of the Remote-first rule.  One logical
  workspace root and target context must determine document URIs, server
  process placement, executable lookup, environment/toolchain, file watchers,
  helper services, and network channels.  Never derive any of these from an
  unrelated current buffer or client-side `default-directory`.
- lsp-mode startup must use the shared `language-server` remote
  adapter.  Server placement defaults to the active target/workspace; resolve
  executables from its environment and never embed `/ssh:` or `/rpc:` paths in
  contacts.  Mark only genuine client-side UI helpers as client placement.
- Language modules must not maintain separate local and remote server choices
  or PATH setup.  Express tool availability as target capabilities or
  toolchain preferences and let the selected backend project them.  Any
  unavoidable lsp-mode compatibility workaround stays in the shared adapter
  boundary and must also be tested with target `local`.
- URI conversion must be anchored to the owning lsp-mode workspace.  A
  callback running in another buffer must not change
  the target identity of a document.
- Remote language integrations must preserve local feature parity.  For
  multi-process tools such as Lean, Node, Lake, workers, and helper ports must
  share the target environment; target-side HTTP/TCP helpers reach the client
  through `remote-channel` forwarding.
- Long-lived LSP watchers, helper services, and channels must be registered
  with their `remote-workspace` owner so reconnect can restore or explicitly
  report them.  Do not claim reconnect support until failure-injection tests
  cover it.
- Give each language-helper process instance its own owned discovery/port file;
  never let concurrent reconnects overwrite a project-global endpoint file.
  Validate local owners and clean up only files owned by the exiting process.
- Keep the layer split: `tools/lsp/config.el` for routing/core setup,
  `tools/lsp-ops/config.el` for backend-agnostic commands, `tools/lsp-hub/config.el` for
  Hub/Doctor/dispatch/session knobs, `tools/lsp/runtime.el` for the runtime
  provider layer (kernel-following analyzers etc.), and
  `tools/lsp/toolchain.el` for project-level toolchain profiles.
- LSP document/protocol identity (workspace root, URI, server placement,
  diagnostic keys) is always canonicalized to `/fs:TARGET:/path`. Ordinary
  buffer identity is not: ordinary local buffers keep their native
  `buffer-file-name`, and the two are bridged by Emacs's own buffer-alias
  mechanism (`find-buffer-visiting`'s `get-file-buffer` step, which `/fs:`
  registers as a handler operation), not by rewriting `buffer-file-name`.
  Where lsp-mode's raw diagnostics lookup bypasses that alias, add a narrow
  advice that closes the gap instead of normalizing buffer identity into
  `/fs:` globally — see `+lsp-mode--fix-path-casing-a` in `tools/lsp/config.el`.
- Keep display work bounded: CodeLens, inlay hints, document colors, document
  links, and ranged semantic-token prefetch use visible windows plus
  `+language-server-visible-render-margin`; protocol state and server caches
  may remain workspace-wide.  Do not turn a server refresh notification into
  buffer-global decoration creation.
- When LSP behaves strangely, use `+language-server/doctor` before changing
  code.

Noema/Jupyter/research:

- Noema Agenda task lists use the host's active-scope source service.
  `noema-agenda` is the searchable native entry; `noema-agenda-web` and the
  named hosted views are distinct entries.  Keep keys and menus on these
  names while `+noema-…` functions own their implementations. Current Markdown
  file navigation uses a read-only snapshot of the editor buffer;
  it must not scan the vault or enter another project. Task writes use the
  versioned scoped owner, including protected-buffer and repeat semantics.
  Do not reintroduce regex or one-shot CLI task scans, direct prefix edits,
  temporary Org sources, or fallback writers after an API failure. See
  `docs/noema/guide/agenda.md` for the source lifecycle and editor snapshot contracts.
- Only route a language through Jupyter when it has a working Jupyter kernel or
  a valid existing-kernel connection workflow.
- A kernel comes from one of three connectors, named by the cell's kernel
  string: a kernelspec launched by the Remote broker, `attach:<file>` for a
  running kernel reached through its connection file, or `server:<id>:...` for
  one on a Jupyter server/JupyterHub/gateway over HTTP(S).  Consumers must not
  branch on which; lifecycle differences belong in `kernel-registry.mjs`.
- A Jupyter server owned by a non-`local` target must be reached through
  `remote-channel` forwarding.  A target that cannot provide a channel is an
  error — never a client-side connection, which may silently reach a different
  server listening on that port here.
- Keep Noema notes, Jupytext/notebooks, and reusable `src/` code as separate sources
  of truth as described in `docs/guide/research-notes-workflow.md`.

Noema Markdown panes:

- A Noema Markdown xwidget buffer is an inert placeholder; the CM6 page owns
  the document, selection and history.  An Emacs command that reads or edits
  "the buffer" must either be remapped in `+noema-keys-mode-map` onto a page
  command, or ask the page for its saved range through `noema-md-bridge`
  (`noema-md-bridge-request` → `noema-md-bridge-handle-selection`) and run on
  the note's ordinary source buffer.  Do not implement text features against
  the placeholder, and never wait synchronously on the page in a command.
- Host chords the renderer forwards (`shouldForwardToEmacs` in
  `pages/xwidget-key-guard.ts`, including Cmd+Arrow → windmove) are
  claimed in the capture phase, before CM6's own keymap; keep new forwarded
  chords on that path.  Every Noema page gets the same keyboard contract:
  the editor composes the primitives itself and every other page entry calls
  `installHostKeyboardBridge` (`pages/host-keyboard.ts`); a test fails if
  a page skips it.  Never special-case one page or one buffer kind.
- A key forwarded from a page follows its command's result: the window the
  command opened or changed gets the keyboard
  (`noema--follow-forwarded-command`), including a window shown by a
  process within `noema-forwarded-command-grace` while the pane is still
  selected.  Only when nothing changed does the pane get its keyboard back.
  Bridged actions that show a buffer select it.
- Keys follow the native keyboard focus, never a list of keys.  Whenever
  Emacs takes the keyboard from a pane (`noema--release-xwidget-input-buffer`)
  the page is told (`host-owns-keyboard`) and hands macOS first responder
  back to the Emacs view through Emacs' own `messageHandlers.keyDown` "C-g"
  (`handOffNativeKeyboard`), so later keys reach Emacs natively and in order.
  A page without native focus (`document.hasFocus()` false) is still offered
  Ctrl/Cmd chords and function keys; `installNativeKeyboardYield`, the first
  key listener on every page, stops them before any page handler without
  preventing their default, so Emacs handles them.  Relaying host-owned keys
  (`handleHostOwnedKey`) is only the fallback for hosts without that handler.
  Emacs cannot type into WKWebView on macOS, so a pane entered from the
  keyboard gets its keys through the always-on recovery map (`key` command)
  until it is clicked.  A Portal pane (`portal-web-mode`) has the same rule
  through `+noema-portal-keys-mode`: while Emacs holds the keyboard its plain
  keys and Escape go to the page, never to Portal's browser keys (g reload,
  l/r history) or `special-mode`'s q/b; chords stay with Emacs.  Sandboxed
  output iframes run `FRAME_KEY_RELAY_SOURCE`
  (`src/frame-key-relay.ts`), a mirror of the chord and prefix gates kept
  identical by `tests/frame-key-relay.test.ts`; a new srcdoc frame that can
  take focus must include it.
- Pausing a pane releases its editor focus, and a click inside WebKit does not
  select the Emacs window, so Emacs can believe a pane just clicked is in the
  background.  The page refuses a `pause` while it holds the native keyboard
  and Emacs has not announced taking it (`holdsInputAgainstHostPause`), and
  reports `input-focus` instead.  Take the keyboard from a pane only through
  `noema--release-xwidget-input-buffer`, which makes that announcement.
- The page's Vim layer (`site-lisp/noema/pages/vim-lite.ts`) takes native
  Vim as its reference, checked against results recorded from Neovim
  (`tests/vim-native-parity.test.ts`); `docs/noema/guide/vim.md` lists the
  few deliberate differences.  Change behaviour by re-recording, not from
  memory.  Outside Insert a key an input method has taken is dropped on every
  path, the xwidget guard included: it is neither a command nor text.
- Commands bound to keyboard keys use `(interactive (list last-command-event))`,
  never `(interactive "e")`, which rejects keyboard events.
- Code that visits a file only to read, index or reference it (Treemacs tags,
  `noema-md-bridge`, agents) binds `+programmatic-file-visit` to t.  An
  interactive command otherwise triggers the Markdown→Noema redirect, which
  blanks the visited buffer and reopens the page.
- A Treemacs heading jump runs `+treemacs-tag-visit-functions`; a surface
  that shows the file elsewhere (a Noema pane) moves there instead of letting
  the raw buffer take over the window.

Browser and Portal:

- Closing follows `docs/design/window-lifecycle.md`: `Cmd-W` (`+windows/close-window`)
  closes the current pane, or only its view when it is the sole pane, without
  killing the buffer or frame. `Cmd-Shift-W` keeps Perspective's interactive
  buffer-kill picker; `H-q` ends the current buffer. A buffer's resource owner
  registers `+buffer-end-function` for confirmation and cleanup; a refusal
  never falls through to a generic kill. Display names do not decide lifecycle.
  `+buffer-hide-function` delegates view hiding to its display owner. Agent
  confirmation and close observers also live in native buffer query/kill hooks,
  so Ibuffer and native kills obey the same policy. Generic post-kill window
  repair completes synchronously; physical replacement respects C30.
  Fallback never shows a
  single-instance buffer that is on screen elsewhere.  Window rules ask
  `+buffer-single-instance-p`, never a mode or a package variable; a new
  native-view or xwidget mode joins `+single-instance-modes`.
- `browse-url` defaults to a backend menu whose default choice is xwidget.
- EWW is for text/reading.
- EWW and `xwidget-webkit` route opens should create/show separate browser
  buffers, not replace the current editing buffer or an already visible browser
  buffer.
- `xwidget-webkit` is the default real-webpage backend.
- Portal provides native Ghostty terminal panes on graphical macOS Emacs 31.1+;
  keep Ghostel for remote workspaces.
- macOS `open` is the system handoff for files and URLs.
- Keep browser routing manual; do not add "smart" URL auto-routing unless
  explicitly requested and documented.

Projects/remote/terminal:

- Project workflow is Projectile + Perspective + Transient + Treemacs/show-imenu.
- Treemacs outlines keep semantic button depth but render from a shallow fixed
  visual depth, include an `OUTLINE · FILE` owner row, and use LSP SymbolKind
  icons.  Preserve this separation from filesystem indentation.
- Project behavior belongs mostly in `lisp/tools/project/config.el`; project shortcuts
  live in `lisp/editor/evil/config.el`.
- Treat local files as target `local` and keep framework-owned project/workspace
  identity in canonical `/fs:TARGET:/path` form.  Ordinary local buffers remain
  native until they cross that boundary.  `/ssh:` and `/rpc:` are compatibility
  inputs, not identities for new code.
- New custom file, process, executable, LSP, and environment integrations must
  use the APIs in `docs/design/remote-framework.md`.  Do not infer policy by parsing
  TRAMP method strings and do not expose physical backend paths outside a
  backend or explicit OS boundary.
- Treat SSH, FRP, Tailscale, jump hosts, and forwarding as ordered pipeline
  stages; treat native, TRAMP, and tramp-rpc as execution backends.  Do not
  collapse these two layers back into a single method string.
- Network operations without a file-name argument must use the explicit
  `remote-channel` APIs.  An unsupported remote channel must fail rather than
  silently opening a socket on the client machine.
- Keep `lisp/remote/` framework-only.  Consumers such as direnv, lsp-mode, Lean,
  Noema, terminals, and project tools stay in their owning modules and
  register adapters or environment maintainers.
- PATH must remain target/workspace isolated and ID-addressable.  Model changes
  as inherited maintainer/decorator layers; do not mutate global `exec-path` or
  reuse one remote target's environment for another.
- Prefer `remote-make-process`, `remote-process-file`, `remote-exec`, and
  `remote-executable-find` for custom processes.  Let ordinary Emacs file APIs
  flow through the `/fs` handler.
- SSH/TRAMP remains the compatibility foundation and fallback.  Do not silently
  strip features from remote buffers; route faster adapters such as tramp-rpc
  only when their capability and trust checks pass.

## Documentation Rules

Update docs in the same change when user-visible behavior changes.

Documents are Markdown and sit in one directory by kind (see `docs/README.md`):
`guide/` (how to use), `design/` (how it works now), `acceptance/` (what done
means), `ops/` (maintenance) describe the current state only, with no dates or
change logs; `records/` holds dated audits, incidents, measurements and
retired notes (`topic-YYYY-MM.md`), written once and never authoritative.
`works/<project>/` holds a project in progress: a `README.md` workbench plus
an ignored `upstream/` clone when it studies another codebase; it is never
authoritative, and its settled results move into `design/` and this file.
Never mix the two: a finding worth keeping moves into the structural doc it
changes, and the record keeps the history.  A new document takes its slot in
`docs/README.md` first; adding or moving one is a change to that map.

Behaviour changes go through the owning `design/` document (the loop in
`docs/README.md`, “Changing behaviour through the documents”): a bug is
recorded there as a gap, the person settles the contracts, the code is
changed to satisfy them with tests named after them, and the same commit
closes the gap.  Do not implement behaviour the document does not describe;
record the gap instead.

- Daily workflow and keys: `docs/guide/daily-usage.md`.
- Architecture and backend behavior: the owning `docs/design/` doc, or
  `docs/guide/dev-guide.md` for the overview.
- "Where should I change this?" guidance: `docs/guide/settings-cookbook.md`.
- Bootstrap, locks, recovery, state, vendored Elisp: `docs/ops/maintenance.md` and
  `docs/ops/migration.md`.
- Top-level summary and highlights: `README.md`.

Do not leave docs describing old keybindings, old package flows, old state
paths, or removed routing behavior.

## Verification

For narrow Elisp edits, at minimum run:

```sh
emacs --batch -Q --eval '(with-temp-buffer (insert-file-contents "path/to/file.el") (emacs-lisp-mode) (check-parens))'
git diff --check
```

When the file requires local load paths, include them:

```sh
emacs --batch -Q -L lisp -L lisp/core --eval '...'
```

For behavior wrappers, add a focused batch smoke test when practical. For
package/bootstrap/state work, use the `make` targets documented in
`docs/ops/maintenance.md` and `docs/ops/migration.md`.

**A change that is meant to keep behaviour must prove it.**  Moving,
renaming, restructuring modules, changing load order, the module system,
the core, or swapping one mechanism for an equivalent one: before the first
edit run `make state-baseline` (and, for wide changes, `make
test-baseline`); after the change run `make state-check` (and `make
test-check`).

- `state-check` compares everything a full startup leaves behind: features,
  every hook's functions in order, advice, every keymap binding, every
  customizable variable, pending timers.  It must report 0 lines, or every
  remaining line must be explained in the commit message (for example an
  order change between rules whose predicates cannot both match).  An
  intended rename passes its alist of (OLD . NEW) names as
  `STATE_RENAMES=file`.
- `test-check` runs every test file and compares each file's outcome with
  the baseline; any file whose outcome changed is a regression until shown
  otherwise.  A failure that is already in the baseline is not this
  change's, but say so instead of hiding it.
- A change that is meant to alter behaviour states the intended difference
  and shows `state-check` reports exactly that.


如果开发中有对项目整体性有影响的设计,需要会过来维护这个文档,使得项目可以被长期,统一,持续的维护.

每次任务完成并通过验证后，自动在本地 Git 提交本次任务的改动。工作区中其他任务的改动留给对应任务提交。
