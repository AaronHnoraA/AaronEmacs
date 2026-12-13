;;; +agent-render-tests.el --- Package/render contracts -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'tools/agent/acp)

(ert-deftest +agent-chat-start-uses-our-presentation-by-default ()
  (let ((agent-shell-show-welcome-message t)
        (agent-shell-header-style 'graphical))
    (+agent-chat--start
     (lambda ()
       (should-not agent-shell-show-welcome-message)
       (should-not agent-shell-header-style)))
    (should agent-shell-show-welcome-message)
    (should (eq agent-shell-header-style 'graphical))))

(ert-deftest +agent-chat-header-renders-session-without-editing-the-buffer ()
  (require 'tools/agent/chat-ui)
  (with-temp-buffer
    (insert "保留原生草稿")
    (let* ((end (point))
           (header (+agent-chat--render-header
                    '(:agent "Codex" :workspace "project" :status "Ready")
                    80)))
      (should (string-match-p "Codex" header))
      (should (string-match-p "project" header))
      (should (string-match-p "Ready" header))
      (should (equal (buffer-string) "保留原生草稿"))
      (should (= end (point))))))

(ert-deftest +agent-render-hidden-turns-keep-their-original-namespaces ()
  (with-temp-buffer
    (setq-local +agent-render-policy 'never)
    (let ((state `((:buffer . ,(current-buffer)) (:request-count . 1))) seen)
      (dotimes (_ 2)
        (+agent-render--dispatch
         (lambda (&rest args) (push (plist-get args :namespace-id) seen))
         (list :state state :text "reply"))
        (map-put! state :request-count (1+ (map-elt state :request-count))))
      (+agent-render-flush)
      (should (equal (reverse seen) '(1 2))))))

(ert-deftest +agent-render-uses-unmodified-package-implementations ()
  (dolist (entry '((agent-shell . agent-shell) (acp . acp-make-client) (shell-maker . shell-maker-start)))
    (let* ((package (car entry))
           (source (locate-library (symbol-name package)))
           (directory (if (eq package 'agent-shell)
                          (locate-user-emacs-file "site-lisp/agent-shell/")
                        package-user-dir)))
      (should source)
      (should (file-in-directory-p source directory))
      (should (file-in-directory-p (symbol-file (cdr entry)) directory))))
  (should-not (fboundp 'agent-shell--defer-output-render))
  (should-not (boundp 'agent-shell-output-render-policy)))

(ert-deftest +agent-render-real-upstream-keyword-contract-defers-both-functions ()
  (with-temp-buffer
    (setq-local +agent-render-policy 'never)
    (let ((state `((:buffer . ,(current-buffer)))))
      (agent-shell--update-text :state state :text "plain")
      (agent-shell--update-fragment :state state :text "fragment" :block-id "test"))
    (should (= 2 (length +agent-render--pending)))
    (should (> +agent-render--bytes 0))))

(ert-deftest +agent-render-fifo-is-bounded-and-replay-is-ordered ()
  (with-temp-buffer
    (setq-local +agent-render-policy 'never)
    (let ((state `((:buffer . ,(current-buffer))))
          (+agent-render-cache-max-bytes 130) seen)
      (dotimes (i 4)
        (+agent-render--dispatch (lambda (&rest args) (push (plist-get args :text) seen))
                                      (list :state state :text (number-to-string i))))
      (should (= 2 (length +agent-render--pending)))
      (should (<= +agent-render--bytes +agent-render-cache-max-bytes))
      (+agent-render-flush)
      (should (equal (reverse seen) '("2" "3")))
      (should-not +agent-render--pending)
      (should-not +agent-render--tail)
      (should (= 0 +agent-render--bytes)))))

(ert-deftest +agent-render-always-and-visible-preserve-return-value ()
  (save-window-excursion
    (with-temp-buffer
      (let ((state `((:buffer . ,(current-buffer)))))
        (dolist (policy '(always visible))
          (setq-local +agent-render-policy policy)
          (set-window-buffer (selected-window) (current-buffer))
          (should (equal (+agent-render--dispatch (lambda (&rest _) :rendered) (list :state state)) :rendered))
          (should-not +agent-render--pending))))))

(ert-deftest +agent-render-zero-cache-and-killed-buffer-are-safe ()
  (let ((buffer (generate-new-buffer " *noema-render-dead*")))
    (with-current-buffer buffer
      (setq-local +agent-render-policy 'never)
      (let ((+agent-render-cache-max-bytes 0))
        (+agent-render--dispatch #'ignore (list :state `((:buffer . ,buffer)) :text "x")))
      (should-not +agent-render--pending))
    (kill-buffer buffer)
    (should-not (+agent-render--dispatch #'ignore (list :state `((:buffer . ,buffer)))))))

(ert-deftest +agent-render-disable-flushes-and-removes-advice ()
  (unwind-protect
      (with-temp-buffer
        (setq-local +agent-render-policy 'never)
        (let (rendered)
          (+agent-render--dispatch (lambda (&rest _) (setq rendered t))
                                        (list :state `((:buffer . ,(current-buffer)))))
          (+agent-render-mode -1)
          (should rendered)
          (should-not (advice-member-p #'+agent-render--text 'agent-shell--update-text))))
    (+agent-render-mode 1)))

(ert-deftest noema-agent-packages-pass-revisions-to-package-vc-install ()
  (require 'aaron-packages)
  (require 'package-vc)
  (let ((aaron-package-vc-recipes nil) (package-vc-selected-packages nil) installed)
    (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) nil))
              ((symbol-function 'locate-library) (lambda (&rest _) nil))
              ((symbol-function 'package-vc-install) (lambda (&rest args) (setq installed args))))
      (aaron-package-ensure-vc 'acp "https://github.com/xenodium/acp.el" "audited-revision"))
    (should (equal (cadr installed) "audited-revision"))
    (should (equal (plist-get (cdar installed) :rev) "audited-revision"))
    (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) t))
              ((symbol-function 'package-vc-install) (lambda (&rest _) (ert-fail "Unexpected startup network/install"))))
      (aaron-package-ensure-vc 'acp "https://github.com/xenodium/acp.el" "audited-revision"))))

(ert-deftest +agent-render-window-change-flushes-buffers-shown-on-the-frame ()
  "The global hook passes a frame, so a buffer shown any way at all renders."
  (with-temp-buffer
    (setq-local +agent-render-policy 'visible)
    (let ((state `((:buffer . ,(current-buffer)))) seen)
      (+agent-render--dispatch (lambda (&rest args) (push (plist-get args :text) seen))
                               (list :state state :text "reply"))
      (should +agent-render--pending)
      (let ((buffer (current-buffer)))
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (+agent-render--visible (selected-frame))))
      (should (equal seen '("reply")))
      (should-not +agent-render--pending))))

(provide 'agent-render-tests)
