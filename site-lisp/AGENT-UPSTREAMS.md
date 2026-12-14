# Shared agent implementation sources

Emacs owns these source trees. `aaron-package-initialize-once` exposes
Agent Shell to package.el, and `lisp/tools/agent/upstream.el` loads gptel and
Magent. Noema consumes them through the shared agent layer. Keep their
original licenses and preserve upstream tests when updating the sources.

| Directory | Source | Revision |
| --- | --- | --- |
| `gptel/` | https://github.com/karthink/gptel | `ec25a41fb8bebf5ea08341a9d8c70c0ee907ee23` |
| `magent/` | https://github.com/Jamie-Cui/magent | upstream base `412a12cbe9151d11eb66ce3dbdd893324fb36825`, with the existing audited local integration |
| `agent-shell/` | https://github.com/xenodium/agent-shell | upstream base `1cfb5697e8410485f317967c3c67a05d0eb0645f` (0.87.10), with local metadata, autoloads and the Aaron presentation integration |
| `portal-ghostty/` | https://github.com/xiaoxinghu/portal | `78f9c6f7950d28c79ee7ba88cb51c3621e543d0a`, with the local terminal changes integrated into source |

Keep generic Agent Shell fixes in `site-lisp/agent-shell/` when they belong
to its implementation. Keep the Flutter chat and local configuration in the
Emacs integration layer. The local Agent Shell fork keeps its execution
buffer, protocol and transcript primitives. The former viewport renderer
and graphical/text header implementations have been removed. The old
viewport command names now dispatch to the shared presentation.
ACP, shell-maker and agent-shell-fork-tree are
pinned package-vc dependencies. Update Agent Shell's package descriptor
alongside its source header and regenerate its autoloads with
`loaddefs-generate` when changing autoloaded commands.
