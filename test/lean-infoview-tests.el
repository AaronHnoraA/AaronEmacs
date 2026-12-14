;;; lean-infoview-tests.el --- Lean Infoview lifecycle tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'json)
(require 'lang/lean/config)
(require 'lang/lean/infoview)

(ert-deftest lean-infoview-gateway-bindings-are-instance-isolated ()
  (let ((lean--proxy-gateway-bindings (make-hash-table :test #'equal))
        (sequence 0)
        (root (file-name-as-directory user-emacs-directory)))
    (cl-letf (((symbol-function 'remote-gateway-prepare-client)
               (lambda (&rest _arguments)
                 (list :binding-id (cl-incf sequence)))))
      (let ((first (lean--proxy-allocate-gateway-binding root))
            (second (lean--proxy-allocate-gateway-binding root)))
        (should-not (equal first second))
        (should (equal (lean--proxy-gateway-binding root) second))))))

(ert-deftest lean-infoview-project-root-shares-the-proxy-identity ()
  (let* ((directory (make-temp-file "lean-infoview-root-" t))
         (default-directory (file-name-as-directory directory))
         (buffer-file-name (expand-file-name "Main.lean" directory))
         (toolchain (expand-file-name "lean-toolchain" directory))
         (lean--proxy-gateway-bindings (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (with-temp-file toolchain
            (insert "leanprover/lean4:stable\n"))
          (cl-letf (((symbol-function 'remote-gateway-prepare-client)
                     (lambda (&rest _arguments)
                       '(:binding-id "lean-binding"))))
            (let* ((server-root (lean-project-root))
                   (binding
                    (lean--proxy-allocate-gateway-binding server-root))
                   (infoview-root (lean--iv-project-root)))
              (should (equal infoview-root server-root))
              (should
               (equal (lean--proxy-gateway-binding infoview-root)
                      binding)))))
      (delete-directory directory t))))

(ert-deftest lean-infoview-node-always-resolves-on-the-client ()
  (let ((remote--buffer-base-process-environment '("PATH=/client/bin"))
        (remote--buffer-base-exec-path '("/client/bin"))
        seen-environment
        seen-exec-path)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program &optional _remote)
                 (should (equal program "node"))
                 (setq seen-environment process-environment
                       seen-exec-path exec-path)
                 "/client/bin/node")))
      (should
       (equal (lean--proxy-node-command "/fs:box:/work/")
              '("/client/bin/node")))
      (should (equal seen-environment '("PATH=/client/bin")))
      (should (equal seen-exec-path '("/client/bin"))))))

(ert-deftest lean-infoview-remote-contact-is-local-proxy-over-stdio-bridge ()
  "On another target the infoview proxy runs here and bridges stdio to `lake serve' there."
  (let ((remote-targets (copy-hash-table remote-targets))
        bridge-arguments)
    (remote-register-target "box" :trusted t)
    (remote-register-link "box" "native" "native")
    (cl-letf (((symbol-function 'lean-project-root)
               (lambda () "/fs:box:/work/"))
              ((symbol-function 'lean--locate-root) (lambda (_file) "/fs:box:/work/"))
              ((symbol-function 'lean--proxy-available-p) (lambda () t))
              ((symbol-function 'lean--proxy-script-for-root)
               (lambda (_root) "/client/lean-proxy.mjs"))
              ((symbol-function 'lean--proxy-node-command)
               (lambda (_root) '("/client/node")))
              ((symbol-function 'lean--proxy-allocate-gateway-binding)
               (lambda (_root)
                 '(:websocket-url "ws://127.0.0.1:4242/ws"
                   :binding-id "lean-binding"
                   :client-id "lean-client")))
              ((symbol-function 'remote-client-file-name)
               (lambda (_root &optional _adapter) nil))
              ((symbol-function 'remote-local-bridge-command)
               (lambda (program &rest keys)
                 (setq bridge-arguments (cons program keys))
                 '("/usr/bin/ssh" "-T" "box" "remote-lake-command"))))
      (let* ((default-directory "/fs:box:/work/")
             (buffer-file-name "/fs:box:/work/Main.lean")
             (proxy (lean--proxy-process-command)))
        (should (equal (cdr proxy)
                       (list "/client/node" "/client/lean-proxy.mjs"
                             "--root" temporary-file-directory
                             "--gateway-url" "ws://127.0.0.1:4242/ws"
                             "--gateway-binding" "lean-binding"
                             "--gateway-client-id" "lean-client"
                             "--" "/usr/bin/ssh" "-T" "box" "remote-lake-command")))
        (should
         (equal bridge-arguments
                '("lake" :args ("serve") :context "/fs:box:/work/"
                  :adapter "language-server" :directory "/fs:box:/work/")))))))

(ert-deftest lean-infoview-manual-start-cancels-automatic-timer ()
  "A manual start owns startup: the delayed automatic start must not open a second server."
  (with-temp-buffer
    (let ((buffer-file-name
           (expand-file-name "Main.lean" temporary-file-directory))
          (default-directory temporary-file-directory)
          (lean--lsp-waiting-for-environment nil)
          (starts 0))
      (setq lean--lsp-start-timer (run-at-time 60 nil #'ignore))
      (unwind-protect
          (cl-letf (((symbol-function '+direnv-update-environment-maybe)
                     (lambda (&optional _path _callback) nil))
                    ((symbol-function 'lean--start-lsp-now)
                     (lambda () (cl-incf starts))))
            (lean--ensure-lsp)
            (should (= starts 1))
            (should-not lean--lsp-start-timer))
        (lean--cancel-lsp-start-timer)))))

(ert-deftest lean-lsp-recovers-a-stale-direnv-wait-latch ()
  "An applied direnv layer clears a wait whose callback was lost."
  (with-temp-buffer
    (let ((buffer-file-name
           (expand-file-name "Main.lean" temporary-file-directory))
          (default-directory temporary-file-directory)
          (direnv--active-root "/fs:box:/work/")
          (lean--lsp-waiting-for-environment t)
          (starts 0))
      (cl-letf (((symbol-function '+direnv-update-environment-maybe)
                 (lambda (&optional _path _callback) 'ready))
                ((symbol-function 'lean--start-lsp-now)
                 (lambda () (cl-incf starts))))
        (lean--ensure-lsp)
        (should-not lean--lsp-waiting-for-environment)
        (should (= starts 1))))))

(ert-deftest lean-lsp-direnv-failure-falls-back-to-target-base-environment ()
  "Availability first: a failed direnv layer still starts the server."
  (with-temp-buffer
    (let ((lean--lsp-waiting-for-environment t)
          (starts 0))
      (cl-letf (((symbol-function 'lean--start-lsp-now)
                 (lambda () (cl-incf starts)))
                ((symbol-function 'message) #'ignore))
        (lean--lsp-direnv-ready nil '(remote-file-error "direnv unavailable"))
        (should-not lean--lsp-waiting-for-environment)
        (should (= starts 1))))))

(ert-deftest lean-infoview-reads-port-from-live-gateway-endpoint ()
  (cl-letf (((symbol-function 'lean--proxy-endpoint)
             (lambda (_root)
               '((host . "127.0.0.1") (port . 43123)))))
    (should (= (lean--iv-proxy-port user-emacs-directory) 43123))))

(ert-deftest lean-infoview-rejects-invalid-gateway-endpoint ()
  (cl-letf (((symbol-function 'lean--proxy-endpoint)
             (lambda (_root) '((port . 0)))))
    (should-not (lean--iv-proxy-port user-emacs-directory))))

(ert-deftest lean-infoview-webview-requires-a-graphical-frame ()
  (cl-letf (((symbol-function 'display-graphic-p)
             (lambda (&optional _frame) nil)))
    (should-not (lean-iv-webview-p))))

(ert-deftest lean-infoview-opens-one-application-buffer-and-repoints-its-proxy ()
  (with-temp-buffer
    (let ((source (current-buffer))
          (panel (generate-new-buffer " *Lean runtime fixture*"))
          (lean--iv--webview-buffers (make-hash-table :test #'equal))
          (lean--iv--webview-ports (make-hash-table :test #'equal))
          opens navigations (shown-url "http://127.0.0.1:1234/?theme=test"))
      (unwind-protect
          (cl-letf (((symbol-function 'lean--iv-project-root) (lambda () "/tmp/lean"))
                    ((symbol-function 'lean--iv-theme-query) (lambda () "theme=test"))
                    ((symbol-function 'lean-iv-webview-p) (lambda () t))
                    ((symbol-function 'lean--iv-show-buffer) #'ignore)
                    ((symbol-function 'ewv-open) (lambda (&rest args) (push args opens) 'view))
                    ((symbol-function 'ewv-buffer) (lambda (_view) panel))
                    ((symbol-function 'ewv-current) (lambda () (and (eq (current-buffer) panel) 'view)))
                    ((symbol-function 'ewv-view-url) (lambda (_view) shown-url))
                    ((symbol-function 'ewv-eval-js) #'ignore)
                    ((symbol-function 'ewv-navigate) (lambda (_view url) (push url navigations))))
            (lean-iv-open-infoview source 1234)
            (lean-iv-open-infoview source 1234)
            (setq shown-url "http://127.0.0.1:9090/elsewhere")
            (lean-iv-open-infoview source 1234)
            (lean-iv-open-infoview source 5678)
            (should (= (length opens) 1))
            (should (equal (plist-get (car opens) :url) "http://127.0.0.1:1234/?theme=test"))
            (should (equal navigations '("http://127.0.0.1:5678/?theme=test"
                                         "http://127.0.0.1:1234/?theme=test"))))
        (kill-buffer panel)))))

(ert-deftest lean-infoview-port-wait-follows-a-new-gateway-peer ()
  (let* ((current nil)
         (lean-iv-port-wait-timeout 2)
         result)
    (cl-letf (((symbol-function 'lean--iv-proxy-port)
               (lambda (_root) current)))
      (lean--iv-wait-for-port
       user-emacs-directory
       (lambda (port) (setq result port)))
      (setq current 43124)
      (let ((deadline (+ (float-time) 1.5)))
        (while (and (not result)
                    (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (should (= result 43124))
      (should-not lean--iv--port-wait-timer))))

(ert-deftest lean-infoview-repeated-open-replaces-the-port-wait ()
  (with-temp-buffer
    (let ((lean-iv-port-wait-timeout 60)
          first second)
      (unwind-protect
          (cl-letf (((symbol-function 'lean--iv-proxy-port)
                     (lambda (_root) nil)))
            (lean--iv-wait-for-port user-emacs-directory #'ignore)
            (setq first lean--iv--port-wait-timer)
            (should (timerp first))
            (lean--iv-wait-for-port user-emacs-directory #'ignore)
            (setq second lean--iv--port-wait-timer)
            (should (timerp second))
            (should-not (eq first second))
            (should-not (memq first timer-list)))
        (lean--iv-cancel-port-wait)))))

(ert-deftest lean-infoview-reconnect-restarts-every-workspace-of-the-buffer ()
  "Reconnecting restarts the buffer's language servers, and with them the proxy."
  (let (restarted)
    (cl-letf (((symbol-function 'lsp-workspaces) (lambda () '(first second)))
              ((symbol-function 'lsp-workspace-restart)
               (lambda (workspace) (push workspace restarted))))
      (lean--iv-reconnect-server)
      (should (equal (nreverse restarted) '(first second))))))

(ert-deftest lean-sideline-size-change-reads-the-window-buffer ()
  "The buffer-local hook runs in any buffer; the window names the Lean one."
  (let ((lean-buffer (generate-new-buffer " *lean size*"))
        refreshed)
    (unwind-protect
        (save-window-excursion
          (with-current-buffer lean-buffer (lean-mode))
          (set-window-buffer (selected-window) lean-buffer)
          (cl-letf (((symbol-function 'lean-schedule-sideline-refresh)
                     (lambda () (push (current-buffer) refreshed)))
                    ((symbol-function 'lean--schedule-progress-fringe-refresh)
                     #'ignore)
                    ((symbol-function 'lean--schedule-declaration-fringe-refresh)
                     #'ignore))
            (with-temp-buffer
              (lean-sideline-window-size-h (selected-window)))
            (should (equal refreshed (list lean-buffer)))))
      (kill-buffer lean-buffer))))

(ert-deftest lean-infoview-root-is-walked-once-per-file ()
  "The cursor hook asks for the root on every command."
  (let ((walks 0))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/lean-root-cache/A.lean")
      (cl-letf (((symbol-function 'lean-project-root)
                 (lambda () (cl-incf walks) "/tmp/lean-root-cache/")))
        (should (equal (lean--iv-project-root) "/tmp/lean-root-cache/"))
        (lean--iv-project-root)
        (should (= walks 1))
        (setq buffer-file-name "/tmp/other/B.lean")
        (lean--iv-project-root)
        (should (= walks 2)))
      (setq buffer-file-name nil))))

(ert-deftest lean-infoview-cursor-hook-is-silent-without-an-infoview ()
  "With no infoview the hook converts no position and walks no directory."
  (with-temp-buffer
    (setq major-mode 'lean-mode
          buffer-file-name "/tmp/lean-cursor/A.lean")
    (cl-letf (((symbol-function 'lean--iv-active-p) #'ignore)
              ((symbol-function 'lean--iv-source-uri)
               (lambda () (ert-fail "converted a position for no one"))))
      (lean-iv-sync-cursor-h))
    (setq buffer-file-name nil)))

(provide 'lean-infoview-tests)
;;; lean-infoview-tests.el ends here
