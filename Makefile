EMACS ?= emacs
# lsp-protocol expands its object accessors at package byte-compilation time.
export LSP_USE_PLISTS := 1
# Pinned, prebuilt emacs-plus cask asset for Apple Silicon macOS 26+.
include config/emacs-binary.mk
EMACS_BINARY_URL = https://github.com/d12frosted/homebrew-emacs-plus/releases/download/cask-$(EMACS_BINARY_CHANNEL)-$(EMACS_BINARY_BUILD)/emacs-plus-$(EMACS_BINARY_VERSION)-arm64-26.zip
# libgccjit links subr trampolines against libemutls_w, which lives in gcc's
# versioned target directory.  Emacs.app records that directory at build time
# and the CLI wrapper does not pass it on, so a gcc upgrade leaves every test
# that rebinds a C primitive failing with a native-compiler error.
GCCJIT_LIBRARY_DIR := $(firstword $(dir $(wildcard /opt/homebrew/lib/gcc/current/gcc/*/*/libemutls_w.a /usr/local/lib/gcc/current/gcc/*/*/libemutls_w.a)))
ifneq ($(GCCJIT_LIBRARY_DIR),)
export LIBRARY_PATH := $(patsubst %/,%,$(GCCJIT_LIBRARY_DIR))$(if $(LIBRARY_PATH),:$(LIBRARY_PATH))
endif
NOEMA_DIR = site-lisp/noema
EMACS_BATCH_BASE = $(EMACS) --batch --no-site-file --no-site-lisp --no-splash --init-directory=$(CURDIR) -q
PUBLISH_BATCH = $(EMACS_BATCH_BASE) -L lisp -L lisp/core -l ./lisp/noema/bridge/publish.el
# Load early-init first so native-comp never writes into top-level eln-cache.
BATCH = $(EMACS_BATCH_BASE) -l ./early-init.el -l ./init.el
BOOTSTRAP = $(EMACS_BATCH_BASE) -l ./early-init.el -l ./bootstrap.el
BOOTSTRAP_INSTALL = BOOTSTRAP_MODE=install $(BOOTSTRAP)
BOOTSTRAP_EXPORT = BOOTSTRAP_MODE=export $(BOOTSTRAP)
BOOTSTRAP_AUDIT = BOOTSTRAP_MODE=audit $(BOOTSTRAP)
REMOTE_TEST_BATCH = $(EMACS) --batch -Q --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)") load-prefer-newer t native-comp-enable-subr-trampolines nil)' -L lisp -L lisp/core -L lisp/remote -L lisp/remote/backend
UI_TOKEN_FILE = site-lisp/noema/src/styles/aaron-ui-tokens.css
UI_TOKEN_BATCH = $(EMACS) --batch -Q -L lisp/core/aaron-ui -l lisp/core/aaron-ui/aaron-ui.el

.PHONY: macos-test default help up setup setup-full bootstrap-health install emacs-binary-install emacs-binary-update emacs-binary-verify portal-ghostty-build remote-ikernel-install lock audit-lock doctor build build-force \
        noema-web-build \
        compile compile-byte compile-byte-force compile-native compile-native-force \
        clean clean-build clean-elc clean-eln clean-eln-stale clean-state state-backup state-restore state-baseline state-check test-baseline test-check \
        health health-startup health-byte health-native core-test ui-test activity-test performance-test ui-tokens audit-ui-tokens \
        remote-test remote-source-test remote-transfer-test remote-contract-test remote-conformance-test remote-byte-check remote-check remote-e2e remote-cleanup-live-smoke remote-route-benchmark remote-local-visit-benchmark remote-ssh-visit-benchmark remote-ssh-write-benchmark remote-directory-benchmark \
		lsp-test lsp-protocol-rebuild writing-test latex-preview-test lsp-live-smoke lsp-remote-live-smoke lsp-remote-tty-smoke lsp-remote-gui-smoke lsp-gui-company-popup lsp-key-to-screen lsp-existing-file-live-probe remote-task-live-smoke remote-task-disconnect-smoke remote-terminal-live-smoke \
        jupyter-test research-test agent-delegation-test pi-setup pi-live-smoke pi-idle-benchmark agenda-test agenda-apple-test project-workflow-test \
        jupyter-linux-disconnect-live-smoke \
        noema-help noema-setup noema-build noema-install noema-test noema-kernel-build noema-kernel-install \
        noema-server-config-init noema-server-build noema-server-start noema-server-deploy noema-disk-audit noema-clean \
        publish publish-build publish-deploy publish-clean

default: up

help:
	@printf '%s\n' \
	  'Targets:' \
	  '  make up                   One-click bootstrap; optionally restore SNAPSHOT first' \
	  '  make setup                One-shot restore + startup health check' \
	  '  make setup-full           Restore + full health suite + doctor report' \
	  '  make bootstrap-health     Restore + health + doctor + lock audit' \
	  '  make install              Deterministically restore packages from package-lock.el' \
	  '  make emacs-binary-install Install pinned prebuilt Emacs+ into /Applications' \
	  '  make emacs-binary-update  Update and install the latest official Emacs+ binary' \
	  '  make emacs-binary-verify  Verify installed Emacs and CLI entry points' \
	  '  make portal-ghostty-build Build the in-tree Ghostty terminal' \
	  '  make remote-ikernel-install  Install the vendored remote_ikernel into Anaconda' \
	  '  make lock                 Export the current package set back into package-lock.el' \
	  '  make audit-lock           Compare installed packages against package-lock.el' \
	  '  make ui-tokens            Regenerate Noema CSS tokens from aaron-ui' \
	  '  make audit-ui-tokens      Verify committed Noema CSS tokens are current' \
	  '  make ui-test              Run Aaron UI semantic-token and dashboard ERT tests' \
	  '  make activity-test        Run activity indicator, Noema snapshot, and keyboard regressions' \
	  '  make performance-test     Run the native Performance Watch regression' \
	  '  make jupyter-pending-remote-live-smoke  Test broker cleanup across Emacs sessions on a Linux SSH target (opt-in)' \
	  '  make jupyter-abrupt-exit-live-smoke  Verify broker recovery after SIGKILL of Emacs (opt-in)' \
	  '  make jupyter-linux-kernel-live-smoke  Run a real Linux SSH ipykernel through the broker (opt-in)' \
	  '  make jupyter-linux-disconnect-live-smoke  Cut five forwards during a real Linux kernel execution (opt-in)' \
	  '  make doctor               Open/check the config health doctor report in batch' \
	  '  make state-backup         Snapshot migration-worthy local state into var/backup-snapshots' \
	  '  make state-baseline       Startup-state snapshot before a change (var/state-check)' \
	  '  make state-check          Compare startup state with the baseline; must be empty' \
	  '  make test-baseline        Run every test file and record outcomes (TEST_JOBS=4 for parallel)' \
	  '  make test-check           Compare every test file outcome with the baseline' \
	  '  make state-restore SNAPSHOT=/path/to/archive.tar.gz  Restore a saved state snapshot' \
	  '  make build                Full Elisp compile plus Noema static build' \
	  '  make build-force          Same as build, but reset ELN cache first' \
	  '  make noema-web-build      Build Noema static assets' \
	  '  make compile              btye and native compile'\
	  '  make compile-force        Force btye and native compile'\
	  '  make compile-byte         SByte-compile the local Emacs config' \
	  '  make compile-byte-force   Force byte-compilation for managed files' \
	  '  make compile-native       Queue native compilation for the local config' \
	  '  make compile-native-force Force native compilation after cleaning managed .eln' \
	  '  make clean-build          Remove managed .elc and config-owned .eln' \
	  '  make clean-elc            Remove managed .elc files' \
	  '  make clean-eln            Remove config-owned .eln files and reset ELN cache' \
	  '  make clean-eln-stale      Delete native code left by other Emacs builds' \
	  '  make clean-state          Remove ./var runtime state' \
	  '  make health               Run startup + byte + native smoke checks' \
	  '  make health-startup       Run startup smoke check' \
	  '  make health-byte          Run byte-compile smoke check' \
	  '  make health-native        Run native-compile smoke check' \
	  '  make remote-test          Run isolated remote framework ERT suites' \
	  '  make remote-url-test      Check source URL placement, reuse, recovery and cleanup' \
	  '  make terminal-remote-test Check terminal ownership, client boundaries and environment handoff' \
	  '  make terminal-remote-live Verify comint/Eshell on TERMINAL_REMOTE_TARGET (native by default)' \
	  '  make terminal-remote-gui-live Verify real Portal/Ghostty and Web through the Portal GUI runner' \
	  '  make remote-source-test   Run source helper and workspace lifecycle checks' \
	  '  make remote-transfer-test Run temporary machine, and bulk transfer checks' \
	  '  make remote-contract-test Run remote upgrade/provider contract tests' \
	  '  make remote-conformance-test Compare /fs:local semantics with native APIs' \
	  '  make remote-byte-check    Strictly byte-compile remote code in a temp dir' \
	  '  make remote-check         Run all remote tests and compatibility checks' \
	  '  make remote-cleanup-live-smoke  Check full-init target cleanup with initialized LSP' \
	  '  make lsp-test            Run isolated LSP routing, toolchain, runtime, and UI tests' \
	  '  make lsp-protocol-rebuild  Recompile installed LSP clients for plist objects' \
	  '  make writing-test        Run LanguageTool/Flymake and LaTeX routing tests' \
	  '  make latex-preview-test   Run the vendored RaTeX math-preview ERT suite' \
	  '  make lsp-live-smoke      Start real clangd, Python LS, and JDTLS projects' \
	  '  make lsp-remote-live-smoke  Start real C/Python/Java LSP through TRAMP + Remote' \
	  '  make lsp-remote-tty-smoke  Measure real terminal redisplay during remote LSP editing' \
	  '  make lsp-remote-gui-smoke  Measure GUI LSP editing; set REMOTE_LSP_E2E_PAIRED=1 for native/SSH pairs' \
	  '  make lsp-gui-company-popup  Compare native/SSH GUI Company popups (set REMOTE_GUI_COMPANY_FILE)' \
	  '  make lsp-key-to-screen   Compare native, /fs:local, and SSH key-to-PTY output (set REMOTE_KEY_SCREEN_FILE)' \
	  '  make lsp-existing-file-live-probe  Check Python Company completion on an existing source' \
	  '  make remote-task-live-smoke  Check target tasks, error links, and cancellation' \
	  '  make remote-task-disconnect-smoke  Check task status after RPC transport loss' \
	  '  make remote-terminal-live-smoke  Check routed PTY input/output on a real SSH target' \
	  '  make jupyter-test         Run Noema/Jupyter and notebook ERT suites' \
	  '  make research-test        Run Noema project, Agent and research model ERT suites' \
	  '  make pi-setup             Install the pinned Emacs-owned Pi runtime under var/' \
	  '  make pi-live-smoke        Check native Pi lifecycle without model requests' \
	  '  make pi-idle-benchmark    Measure Pi metadata, redraw and retention work locally' \
	  '  make project-workflow-test Run project run, task, output and local override ERT tests' \
	  '  make agenda-apple-test    Build and check EventKit without requesting access' \
	  '  make noema-help          Show all Noema targets' \
	  '  make noema-setup         Install Noema dependencies and initialize data' \
	  '  make noema-build         Build Noema renderer and kernel' \
	  '  make noema-install       Build and link Noema kernel' \
	  '  make noema-test          Run Noema Node tests' \
	  '  make noema-kernel-build  Build Noema Go kernel' \
	  '  make noema-kernel-install Link Noema kernel on PATH' \
	  '  make noema-server-config-init Create ignored Server mode config' \
	  '  make noema-server-build Build Server mode release' \
	  '  make noema-server-start Start local Server mode' \
	  '  make noema-server-deploy Build, upload, restart and verify remote Server mode MCP' \
	  '  make noema-disk-audit    Report Noema generated disk use' \
	  '  make noema-clean         Remove Noema generated outputs' \
	  '  make remote-e2e           Run opt-in real SSH E2E (REMOTE_E2E_TARGET optional)' \
	  '  make remote-route-benchmark Compare warm physical and /fs file queries (set REMOTE_BENCHMARK_TARGET)' \
	  '  make remote-local-visit-benchmark Compare warm native and /fs:local: source visits' \
	  '  make remote-ssh-visit-benchmark Compare warm SSH TRAMP and /fs source visits (set REMOTE_BENCHMARK_TARGET)' \
	  '  make remote-ssh-write-benchmark Measure repeated SSH saves and attribute probes (set REMOTE_BENCHMARK_TARGET)' \
	  '  make remote-directory-benchmark Compare Dired open and refresh on local and SSH directories' \
	  '' \
	  '  make publish              Compile CV + deploy site (git push + optional NAS rsync)' \
	  '  make publish-build        Compile CV and verify the site is complete' \
	  '  make publish-deploy       Deploy only (git push, optional NAS rsync)' \
	  '  make publish-clean        Remove CV build intermediates'

up:
	@if [ -n "$(SNAPSHOT)" ]; then \
	  $(MAKE) state-restore SNAPSHOT="$(SNAPSHOT)"; \
	fi
	$(MAKE) bootstrap-health

setup: install pi-setup health-startup

setup-full: install pi-setup health doctor

bootstrap-health: install health doctor audit-lock

install:
	$(BOOTSTRAP_INSTALL)

emacs-binary-install:
	EMACS_BINARY_VERSION='$(EMACS_BINARY_VERSION)' EMACS_BINARY_SHA256='$(EMACS_BINARY_SHA256)' EMACS_BINARY_URL='$(EMACS_BINARY_URL)' EMACS_BINARY_ARCHIVE='$(EMACS_BINARY_ARCHIVE)' scripts/install-emacs-binary

emacs-binary-update:
	EMACS_BINARY_CHANNEL='$(EMACS_BINARY_CHANNEL)' scripts/install-emacs-binary --update

emacs-binary-verify:
	EMACS_BINARY_VERSION='$(EMACS_BINARY_VERSION)' scripts/install-emacs-binary --verify

.PHONY: portal-ghostty-build portal-ghostty-test portal-ghostty-gui-test
portal-ghostty-build:
	@EMACS='$(EMACS)' sh site-lisp/portal-ghostty/build.sh

portal-ghostty-test:
	$(EMACS) --batch -Q --module-assertions -L site-lisp/portal-ghostty -l test/portal-ghostty-smoke.el -f ert-run-tests-batch-and-exit
	$(EMACS) --batch -Q -L site-lisp/portal-ghostty -L site-lisp/portal-ghostty/test -l portal-terminal-bindings-tests.el -l portal-terminal-metadata-tests.el -l portal-terminal-choose-tests.el -l portal-terminal-quick-tests.el -f ert-run-tests-batch-and-exit

portal-ghostty-gui-test:
	EMACS='$(EMACS)' sh site-lisp/portal-ghostty/test/gui-ert.sh -l $(CURDIR)/site-lisp/portal-ghostty/test/portal-terminal-tests.el --eval '(portal-gui-ert-start "^portal-terminal-")'
	EMACS='$(EMACS)' sh site-lisp/portal-ghostty/test/gui-ert.sh -l $(CURDIR)/site-lisp/portal-ghostty/test/portal-terminal-quick-tests.el --eval '(portal-gui-ert-start "^portal-quick-one-terminal-per-project-in-every-frame$$")'

remote-ikernel-install:
	bin/install-remote-ikernel install

lock:
	$(BOOTSTRAP_EXPORT)

audit-lock:
	$(BOOTSTRAP_AUDIT)

ui-tokens:
	$(UI_TOKEN_BATCH) --eval '(aaron-ui-export-css-tokens "$(CURDIR)/$(UI_TOKEN_FILE)" '"'"'wave)'

audit-ui-tokens:
	$(UI_TOKEN_BATCH) --eval '(let ((expected (aaron-ui-css-tokens '"'"'wave)) (file "$(CURDIR)/$(UI_TOKEN_FILE)")) (unless (and (file-readable-p file) (with-temp-buffer (insert-file-contents file) (equal (buffer-string) expected))) (error "Aaron UI CSS tokens are stale; run make ui-tokens")))'

core-test:
	$(EMACS) --batch -Q --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)") load-prefer-newer t native-comp-enable-subr-trampolines nil)' -L lisp/core -l test/aaron-lib-tests.el -l test/aaron-emacs-tests.el -l test/aaron-modules-tests.el -l test/aaron-registration-tests.el -l test/aaron-keybinds-tests.el -f ert-run-tests-batch-and-exit

macos-test:
	$(EMACS) --batch -Q --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)") load-prefer-newer t native-comp-enable-subr-trampolines nil)' --eval '(require (quote package))' --eval '(package-initialize)' -L lisp -L lisp/core -L lisp/core/aaron-ui -L lisp/remote --eval '(progn (require (quote aaron-modules)) (aaron-modules-load-standalone-autoloads))' -l test/macos-boundary-tests.el -f ert-run-tests-batch-and-exit

activity-test:
	$(BATCH) -l test/init-activity-tests.el -f ert-run-tests-batch-and-exit

performance-test:
	$(BATCH) -l test/init-performance-tests.el -f ert-run-tests-batch-and-exit

project-workflow-test:
	$(BATCH) -l test/init-project-run-tests.el -l test/init-output-frame-tests.el -l test/init-project-local-tests.el -l test/init-amx-tests.el -f ert-run-tests-batch-and-exit

ui-test:
	$(UI_TOKEN_BATCH) --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)"))' -l test/aaron-ui-tests.el -f ert-run-tests-batch-and-exit
	$(EMACS) --batch -Q --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)") load-prefer-newer t native-comp-enable-subr-trampolines nil)' --eval '(require (quote package))' --eval '(package-initialize)' -L lisp/core -L lisp/core/aaron-ui -l test/aaron-ui-migration-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/noema-icon-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-open-place-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/agent-webview-chat-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-windows-tests.el -l test/init-window-lifecycle-tests.el -l test/init-frame-buffers-tests.el -l test/agent-buffer-management-tests.el -l test/agent-display-audit-tests.el -l test/agent-manager-tests.el -l test/agent-pages-ui-tests.el -l test/agent-lifecycle-e2e.el -l test/agent-acp-tests.el -l test/popup-agent-tests.el -l test/init-output-frame-tests.el -l test/agent-runtime-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-ui-dashboard-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-ui-modeline-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-auto-insert-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-snippets-tests.el -f ert-run-tests-batch-and-exit

doctor:
	$(BATCH) --eval '(prin1 (+health/critical-check))' --eval '(progn (require (quote aaron-doctor)) (terpri) (princ (aaron-doctor-report-string)))'

# Behaviour checks: a baseline before a change, a comparison after it.
# STATE_RENAMES names an alist file of (OLD . NEW) symbols for intended renames.
STATE_DIR = var/state-check
TEST_JOBS ?= 1

# A warm-up startup first, so generated autoloads are current and their
# generator does not show up in the snapshot.
state-baseline:
	$(BATCH) --eval '(kill-emacs 0)' >/dev/null 2>&1
	$(BATCH) -l scripts/state-snapshot.el --eval '(aaron-state-snapshot-write "$(STATE_DIR)/baseline.txt")'

state-check:
	$(BATCH) --eval '(kill-emacs 0)' >/dev/null 2>&1
	$(BATCH) -l scripts/state-snapshot.el --eval '(aaron-state-snapshot-write "$(STATE_DIR)/current.txt")'
	$(EMACS) --batch -Q -l scripts/state-snapshot.el --eval '(aaron-state-compare-and-exit "$(STATE_DIR)/baseline.txt" "$(STATE_DIR)/current.txt" $(if $(STATE_RENAMES),"$(STATE_RENAMES)",nil))'

test-baseline:
	scripts/test-all $(STATE_DIR)/tests-baseline.txt $(TEST_JOBS)

test-check:
	scripts/test-all $(STATE_DIR)/tests-current.txt $(TEST_JOBS)
	diff -u $(STATE_DIR)/tests-baseline.txt $(STATE_DIR)/tests-current.txt && echo "test-check: same outcome for every test file"

state-backup:
	$(BATCH) --eval '(princ (+maintenance/state-snapshot))'

state-restore:
	@test -n "$(SNAPSHOT)" || (echo "SNAPSHOT=/path/to/archive.tar.gz is required" >&2; exit 2)
	$(BATCH) --eval "(princ (+maintenance/state-restore \"$(SNAPSHOT)\"))"

build:
	$(BATCH) --eval '(+compile/build-all)'
	$(MAKE) noema-web-build

build-force:
	$(BATCH) --eval '(+compile/build-all t)'
	$(MAKE) noema-web-build

noema-web-build:
	npm --prefix $(NOEMA_DIR) run build:pages

noema-help noema-setup noema-build noema-install noema-test noema-kernel-build noema-kernel-install \
noema-server-config-init noema-server-build noema-server-start noema-server-deploy noema-disk-audit noema-clean:
	$(MAKE) -C $(NOEMA_DIR) $(@:noema-%=%)

compile: compile-byte  compare-native

compile-force: compile-byte-force  compare-native-force

compile-byte:
	$(BATCH) --eval '(+compile/byte-compile-config)'

compile-byte-force:
	$(BATCH) --eval '(+compile/byte-compile-config t)'

compile-native:
	$(BATCH) --eval '(+compile/native-compile-config)'

compile-native-force:
	$(BATCH) --eval '(+compile/native-compile-config t)'

clean: clean-state

clean-build:
	$(BATCH) --eval '(+compile/clean-all-artifacts)'

clean-elc:
	$(BATCH) --eval '(+compile/clean-byte-artifacts)'

clean-eln:
	$(BATCH) --eval '(+compile/clean-native-artifacts)'
	$(BATCH) --eval '(+native-comp/reset-cache)'

clean-eln-stale:
	$(BATCH) --eval '(+native-comp/purge-stale-versions)'

clean-state:
	rm -rf ./var

health: health-startup health-byte health-native ui-test audit-ui-tokens

health-startup:
	$(BATCH) --eval '(prin1 (+health/startup-check))'

health-byte:
	$(BATCH) --eval '(prin1 (+health/byte-compile-check))'

health-native:
	$(BATCH) --eval '(prin1 (+health/native-compile-check))'

remote-contract-test:
	$(REMOTE_TEST_BATCH) -l test/remote-compat-tests.el -f ert-run-tests-batch-and-exit

remote-conformance-test:
	$(REMOTE_TEST_BATCH) -l test/remote-conformance-tests.el -f ert-run-tests-batch-and-exit

remote-byte-check:
	$(REMOTE_TEST_BATCH) -l test/remote-strict-compile.el --eval '(remote-strict-byte-compile)'
	$(BATCH) -l test/remote-strict-compile.el --eval '(remote-strict-byte-compile t)'

remote-check: remote-byte-check remote-test

remote-source-test:
	node --test test/remote-source-agent.test.cjs
	$(REMOTE_TEST_BATCH) -l test/remote-source-tests.el -f ert-run-tests-batch-and-exit

remote-transfer-test:
	$(BATCH) -l test/remote-transfer-tests.el -f ert-run-tests-batch-and-exit

remote-test: remote-contract-test remote-conformance-test remote-source-test remote-transfer-test agent-remote-test terminal-remote-test remote-url-test
	$(REMOTE_TEST_BATCH) -l test/remote-tests.el -f ert-run-tests-batch-and-exit
	$(REMOTE_TEST_BATCH) -l test/remote-framework-tests.el -f ert-run-tests-batch-and-exit
	$(REMOTE_TEST_BATCH) -l test/remote-task-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/remote-gateway-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-remote-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-toolchain-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-ui-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-copilot-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-project-remote-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-evil-tests.el -f ert-run-tests-batch-and-exit

lsp-test:
	$(BATCH) -l test/init-lsp-remote-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-toolchain-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-runtime-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-ui-tests.el -f ert-run-tests-batch-and-exit

lsp-protocol-rebuild:
	$(BATCH) -l scripts/lsp-protocol-rebuild.el -f aaron-lsp-protocol-rebuild

writing-test:
	$(BATCH) -l test/init-writing-tests.el -f ert-run-tests-batch-and-exit

# Math-fragment preview. Runs isolated (-Q): ratex.el is vendored and must keep
# working without the rest of the configuration loaded.
latex-preview-test:
	$(EMACS) --batch -Q -L site-lisp/ratex.el/lisp \
	  -l site-lisp/ratex.el/test/ratex-tests.el -f ert-run-tests-batch-and-exit

lsp-live-smoke:
	$(BATCH) -l test/lsp-live-smoke.el -f +lsp-live-smoke-batch

lsp-remote-live-smoke:
	REMOTE_LSP_E2E=1 $(BATCH) -l test/lsp-remote-live-smoke.el -f +lsp-remote-live-smoke-batch

lsp-remote-tty-smoke:
	@result_file="$${REMOTE_LSP_E2E_RESULT_FILE:-}"; cleanup=; \
	  if test -z "$$result_file"; then \
	    result_file=$$(mktemp /tmp/emacs-lsp-tty.XXXXXX) || exit 1; cleanup=1; \
	  fi; \
	  REMOTE_LSP_E2E=1 REMOTE_LSP_E2E_REDISPLAY=1 \
	  REMOTE_LSP_E2E_RESULT_FILE="$$result_file" \
	  $(EMACS) -nw --no-site-file --no-site-lisp --no-splash --init-directory=$(CURDIR) -q -l ./early-init.el -l ./init.el -l test/lsp-remote-live-smoke.el --eval '(run-at-time 0 nil (quote +lsp-remote-live-smoke-batch))'; \
	  result_status=$$?; \
	  if test -s "$$result_file"; then cat "$$result_file"; fi; \
	  if test -n "$$cleanup"; then rm -f "$$result_file"; fi; \
	  exit "$$result_status"

lsp-remote-gui-smoke:
	@result_file="$${REMOTE_LSP_E2E_RESULT_FILE:-}"; cleanup=; \
	  if test -z "$$result_file"; then \
	    result_file=$$(mktemp /tmp/emacs-lsp-gui.XXXXXX) || exit 1; cleanup=1; \
	  fi; \
	  REMOTE_LSP_E2E=1 REMOTE_LSP_E2E_REDISPLAY=1 \
	  REMOTE_LSP_E2E_FRAME_COLUMNS="$${REMOTE_LSP_E2E_FRAME_COLUMNS:-120}" \
	  REMOTE_LSP_E2E_FRAME_ROWS="$${REMOTE_LSP_E2E_FRAME_ROWS:-50}" \
	  REMOTE_LSP_E2E_RESULT_FILE="$$result_file" \
	  $(EMACS) -Q --eval '(setq user-emacs-directory (file-name-as-directory "$(CURDIR)"))' \
	    --eval '(condition-case error-data (progn (load-file "$(CURDIR)/early-init.el") (load-file "$(CURDIR)/init.el") (load-file "$(CURDIR)/test/lsp-remote-live-smoke.el") (when (getenv "REMOTE_LSP_E2E_UI_VARIANT") (load-file "$(CURDIR)/test/remote-gui-ui-variant.el")) (when (getenv "REMOTE_TYPING_PROFILE_OUTPUT") (load-file "$(CURDIR)/test/remote-typing-profile.el")) (when (getenv "REMOTE_GUI_CPU_PROFILE_OUTPUT") (load-file "$(CURDIR)/test/remote-gui-cpu-profile.el")) (if (equal (getenv "REMOTE_LSP_E2E_PAIRED") "1") (progn (load-file "$(CURDIR)/test/lsp-gui-paired-benchmark.el") (+lsp-gui-paired-benchmark-run)) (+lsp-remote-live-smoke-batch))) (error (with-temp-file (getenv "REMOTE_LSP_E2E_RESULT_FILE") (prin1 error-data (current-buffer))) (kill-emacs 1)))'; \
	  result_status=$$?; \
	  if test -s "$$result_file"; then cat "$$result_file"; fi; \
	  if test -n "$$cleanup"; then rm -f "$$result_file"; fi; \
	  exit "$$result_status"

lsp-existing-file-live-probe:
	$(BATCH) -l test/lsp-existing-file-live-probe.el

lsp-key-to-screen:
	python3 test/remote-key-to-screen.py

lsp-gui-company-popup:
	python3 test/remote-gui-company-popup.py

remote-debug-live-smoke:
	$(BATCH) -l test/remote-debug-live-smoke.el

remote-task-live-smoke:
	$(BATCH) -l test/remote-task-live-smoke.el

remote-task-disconnect-smoke:
	$(BATCH) -l test/remote-task-disconnect-smoke.el

.PHONY: agent-remote-test agent-remote-live terminal-remote-test terminal-remote-live terminal-remote-gui-live
.PHONY: terminal-ui-regression-live
.PHONY: remote-url-test
remote-url-test:
	$(REMOTE_TEST_BATCH) -l test/remote-url-tests.el --eval '(ert-run-tests-batch-and-exit "^remote-url-")'
	python3 -B -m unittest discover -s test -p 'test_remote_url_http_fixture.py'

terminal-remote-test:
	$(BATCH) -l test/terminal-remote-tests.el --eval '(ert-run-tests-batch-and-exit "^terminal-remote-")'

terminal-remote-live:
	$(BATCH) -l test/terminal-remote-live.el --eval '(ert-run-tests-batch-and-exit "^terminal-remote-live-")'

terminal-remote-gui-live:
	sh site-lisp/portal-ghostty/test/gui-ert.sh --init-directory=$(CURDIR) -l $(CURDIR)/early-init.el -l $(CURDIR)/init.el -l $(CURDIR)/test/terminal-remote-live.el --eval '(portal-gui-ert-start "^terminal-remote-live-native-")'

terminal-ui-regression-live:
	sh site-lisp/portal-ghostty/test/gui-ert.sh --init-directory=$(CURDIR) -l $(CURDIR)/early-init.el -l $(CURDIR)/init.el -l $(CURDIR)/test/terminal-ui-regression-live.el --eval '(portal-gui-ert-start "^terminal-ui-regression-")'

agent-delegation-test:
	$(BATCH) -l test/agent-delegation-tests.el --eval '(ert-run-tests-batch-and-exit "agent-delegation-")'

agent-remote-test:
	$(BATCH) -l test/agent-remote-performance-tests.el -f ert-run-tests-batch-and-exit

agent-remote-live:
	$(BATCH) -l test/agent-lifecycle-remote-live.el --eval '(ert-run-tests-batch-and-exit "agent-remote-live-")'

remote-cleanup-live-smoke:
	REMOTE_E2E=1 $(BATCH) -l test/remote-cleanup-live-tests.el --eval '(ert-run-tests-batch-and-exit "remote-cleanup-live-")'

remote-terminal-live-smoke:
	$(BATCH) -l test/remote-terminal-live-smoke.el

jupyter-test:
	python3 -m unittest discover -s test -p jupyter_connection_cleanup_test.py
	$(REMOTE_TEST_BATCH) -l test/init-jupyter-command-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-jupyter-notebook-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-lsp-runtime-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-jupyter-board-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-jupyter-debug-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-jupyter-files-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-jupyter-project-tests.el -f ert-run-tests-batch-and-exit
	$(REMOTE_TEST_BATCH) -l test/remote-jupyter-tests.el -f ert-run-tests-batch-and-exit

.PHONY: jupyter-live-smoke
jupyter-live-smoke:
	$(BATCH) -l test/jupyter-remote-live-smoke.el

.PHONY: jupyter-pending-remote-live-smoke
jupyter-pending-remote-live-smoke:
	python3 test/jupyter-pending-remote-live-smoke.py

.PHONY: jupyter-abrupt-exit-live-smoke
jupyter-abrupt-exit-live-smoke:
	python3 test/jupyter-abrupt-exit-live-smoke.py

.PHONY: jupyter-linux-kernel-live-smoke
jupyter-linux-kernel-live-smoke:
	$(BATCH) -l test/jupyter-linux-kernel-live-smoke.el

jupyter-linux-disconnect-live-smoke:
	JUPYTER_LINUX_FAULT_INJECTION=1 $(BATCH) -l test/jupyter-linux-kernel-live-smoke.el

.PHONY: jupyter-project-live-smoke
jupyter-project-live-smoke:
	$(BATCH) -l test/jupyter-project-live-smoke.el

.PHONY: jupyter-ssh-project-live-smoke
jupyter-ssh-project-live-smoke:
	$(BATCH) -l test/jupyter-ssh-project-live-smoke.el

.PHONY: jupyter-local-remote-lsp-live-smoke
jupyter-local-remote-lsp-live-smoke:
	$(BATCH) -l test/jupyter-local-remote-lsp-live-smoke.el

.PHONY: jupyter-contents-live-smoke
jupyter-contents-live-smoke:
	$(BATCH) -l test/jupyter-contents-live-smoke.el

.PHONY: jupyter-debug-live-smoke
jupyter-debug-live-smoke:
	$(BATCH) -l test/jupyter-debug-live-smoke.el

.PHONY: jupyter-repl-live-smoke
jupyter-repl-live-smoke:
	$(BATCH) -l test/jupyter-repl-live-smoke.el

.PHONY: jupyter-export-live-smoke
jupyter-export-live-smoke:
	$(BATCH) -l test/jupyter-export-live-smoke.el

agenda-test:
	$(EMACS) --batch -Q -L site-lisp/noema/lisp -L site-lisp/noema/tests/elisp -l noema-agenda-tests -l noema-agenda-attention-tests -l noema-agenda-capture-tests -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/init-noema-agenda-source-tests.el -l test/init-noema-agenda-navigation-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/md-roam-tests.el -f ert-run-tests-batch-and-exit

agenda-apple-test:
	$(MAKE) -C site-lisp/noema agenda-apple-test
	$(BATCH) -l test/init-noema-agenda-apple-tests.el -f ert-run-tests-batch-and-exit

research-test:
	$(BATCH) -l test/noema-startup-tests.el -l test/noema-git-latex-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/popup-agent-tests.el -L site-lisp/noema/tests/elisp -l test/agent-acp-tests.el -l test/agent-api-tests.el -l test/agent-binding-tests.el -l test/agent-collab-tests.el -l test/agent-edit-tests.el -l test/agent-panel-tests.el -l test/agent-board-tests.el -l test/agent-topology-tests.el -l test/agent-render-tests.el -l noema-context-tests.el -l test/init-pi-workflow-tests.el -l test/pi-idle-tests.el -l test/pi-project-tabs-tests.el -l test/pi-owned-tests.el -l test/agent-worktree-tests.el -l test/agent-worktree-board-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -L site-lisp/noema/tests/elisp -l noema-capability-workspace-tests.el -l noema-marginnote-tests.el -l test/noema-manager-layout-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/noema-research-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -l test/agent-interaction-tests.el -l test/agent-interaction-magent-tests.el -f ert-run-tests-batch-and-exit
	$(BATCH) -L site-lisp/noema/lisp -L site-lisp/noema/tests/elisp \
	  -l noema-api-tests.el -l noema-completion-tests.el \
	  -l noema-project-overview-tests.el -l noema-project-graph-tests.el -l noema-agent-inbox-tests.el -l noema-agent-attention-tests.el -l noema-history-search-tests.el -l noema-findings-tests.el -l noema-pi-sessions-tests.el \
	  -f ert-run-tests-batch-and-exit

pi-setup:
	mkdir -p "$(CURDIR)/var/agent/pi/runtime"
	ln -sfn "$(CURDIR)/config/pi/runtime/package.json" "$(CURDIR)/var/agent/pi/runtime/package.json"
	ln -sfn "$(CURDIR)/config/pi/runtime/package-lock.json" "$(CURDIR)/var/agent/pi/runtime/package-lock.json"
	npm --prefix "$(CURDIR)/var/agent/pi/runtime" ci --no-audit --no-fund

pi-live-smoke:
	$(BATCH) -l test/pi-session-live-smoke.el
	$(BATCH) -l test/pi-butler-e2e.el --eval '(ert-run-tests-batch-and-exit "^pi-butler-e2e")'

pi-idle-benchmark:
	$(BATCH) -l test/pi-idle-benchmark.el

remote-e2e:
	REMOTE_E2E=1 $(REMOTE_TEST_BATCH) -l test/remote-e2e-tests.el -f ert-run-tests-batch-and-exit
	# The isolated suite can lack package-vc's tramp-rpc load path.  Run its
	# backend-specific checks with the real init and selected RPC route too.
	REMOTE_E2E=1 $(BATCH) -l test/remote-e2e-tests.el \
	  --eval '(ert-run-tests-batch-and-exit "remote-e2e-\\(attribute-cache-preserves-acl-on-repeated-saves\\|rpc-path-batch-preserves-directory-filter\\|executable-lookup-honors-workspace-path\\|project-search-and-magit-worktree-identity\\|missing-java-runtime-does-not-start-jdtls\\|target-home-and-symlinks-keep-logical-identity\\)")'

remote-route-benchmark:
	@test -n "$(REMOTE_BENCHMARK_TARGET)" || { echo 'Set REMOTE_BENCHMARK_TARGET'; exit 2; }
	$(BATCH) -l test/remote-route-benchmark.el

remote-local-visit-benchmark:
	$(BATCH) -l test/remote-local-visit-benchmark.el

remote-ssh-visit-benchmark:
	@test -n "$(REMOTE_BENCHMARK_TARGET)" || { echo 'Set REMOTE_BENCHMARK_TARGET'; exit 2; }
	$(BATCH) -l test/remote-ssh-visit-benchmark.el

remote-ssh-write-benchmark:
	@test -n "$(REMOTE_BENCHMARK_TARGET)" || { echo 'Set REMOTE_BENCHMARK_TARGET'; exit 2; }
	$(BATCH) -l test/remote-ssh-write-benchmark.el

remote-directory-benchmark:
	@test -n "$(REMOTE_BENCHMARK_TARGET)" || { echo 'Set REMOTE_BENCHMARK_TARGET'; exit 2; }
	$(BATCH) -l test/remote-directory-benchmark.el

# ── Publish ────────────────────────────────────────────────────────────────
publish:
	$(PUBLISH_BATCH) --eval '(+noema-publish-batch)'

publish-build:
	$(PUBLISH_BATCH) --eval '(+noema-publish-build-batch)'

publish-deploy:
	$(PUBLISH_BATCH) --eval '(+noema-publish-deploy-batch)'

publish-clean:
	$(PUBLISH_BATCH) --eval '(+noema-publish-clean-batch)'
