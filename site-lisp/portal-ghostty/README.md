# Portal-Ghostty

Portal's macOS terminal, vendored in AaronEmacs. It retains the AppKit host,
Ghostty rendering, PTYs, Rex terminal sessions, input handoff, terminal keys,
session selection and the terminal's native lifecycle.

Build with `make portal-ghostty-build` and verify the standalone module with
`make portal-ghostty-test`. Run `make portal-ghostty-gui-test` from a macOS
desktop session to exercise the real terminal. The build uses CMake, Ninja,
the running Emacs version's module headers and the upstream pinned Swift and
Ghostty dependencies. Runtime artifacts are in `var/portal-ghostty/`.

Open a fresh graphical Emacs with this entry point to try the native package
in isolation. Once loaded before the AaronEmacs configuration, the package
also supplies its regular terminal entry points, including Remote routing.
Use that configuration only in a separate validation process while the daily
configuration still relies on Portal's browser and hosted applications.

```sh
emacs -Q -l "$PWD/site-lisp/portal-ghostty/portal-ghostty.el" -f portal-terminal-new
```

Portal-Ghostty and full Portal share Lisp features, command names and native
symbols. Choose the package when starting the process. The standalone bundle
ships the Portal license, notices for the embedded Ghostty dependencies and
Ghostty's terminfo and shell integration.

The source is based on Portal commit `78f9c6f7950d28c79ee7ba88cb51c3621e543d0a`.
AaronEmacs's window placement, focus, terminal exit, text size, clipboard and
input changes are maintained here directly. The patch to the pinned
libghostty-spm dependency is upstream Portal's Rex terminal replay patch.
