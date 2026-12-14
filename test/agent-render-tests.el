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

(ert-deftest +agent-render-uses-owned-and-pinned-package-implementations ()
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

(ert-deftest +agent-render-retains-projected-reply-source-and-fragment-state ()
  (with-temp-buffer
    (let ((major-mode 'agent-shell-mode)
          (agent-shell-persistent-prompt-enabled nil)
          (comint-last-output-start (copy-marker (point-min)))
          (state (list (cons :buffer (current-buffer))
                       (cons :request-count 1)))
          (markdown "### Result\n\n[Source](https://example.org/)\n")
          (agent-shell-markdown-render-function #'agent-shell-markdown-replace-markup))
      (setq-local +agent-render--projected-prose t)
      (agent-shell--update-fragment :state state :block-id "1-agent_message_chunk"
                                    :body markdown)
      (goto-char (point-min))
      (should (search-forward markdown nil t))
      (let ((start (match-beginning 0)) (end (match-end 0)))
        (should (eq (get-text-property start 'agent-shell-ui-section) 'body))
        (should (equal (agent-shell-markdown-reconstruct start end) markdown))
        (let ((structured (agent-shell--buffer-markdown-substring start end))
              (rendered (+agent-render--copy-output #'filter-buffer-substring start end)))
          (should (string-match-p "^###### Result" structured))
          (should (string-search "[Source](https://example.org/)" structured))
          (should (string-search "Source" rendered))
          (should-not (string-search "https://example.org/" rendered))
          (should (equal (buffer-substring-no-properties start end) markdown))))
      (agent-shell--update-fragment :state state :block-id "native-control"
                                    :body "[Details](https://example.org/)")
      (should (text-property-any (point-min) (point-max) 'face 'agent-shell-markdown-link)))))

(ert-deftest +agent-render-projected-stream-writes-native-transcript-on-demand ()
  (with-temp-buffer
    (let ((major-mode 'agent-shell-mode)
          (agent-shell-persistent-prompt-enabled nil)
          (agent-shell--stream-render-interval 30)
          (comint-last-output-start (copy-marker (point-min)))
          (reply "逐字保留\n"))
      (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
      (setq-local +agent-render--projected-prose t)
      (dotimes (_ 120)
        (agent-shell--update-streamed-fragment
         :state agent-shell--state :namespace-id "turn" :block-id "1-agent_message_chunk"
         :body reply))
      (unwind-protect
          (progn
            (should-not (map-elt agent-shell--state :stream-render-timer))
            (should (= (point-min) (point-max)))
            (+agent-render-flush)
            (should-not (map-elt agent-shell--state :stream-render-pending))
            (goto-char (point-min))
            (should (search-forward (apply #'concat (make-list 120 reply)) nil t)))
        (agent-shell--cancel-stream-render-timer agent-shell--state)))))

(ert-deftest +agent-render-projected-stream-precedes-later-hidden-fragments ()
  (with-temp-buffer
    (let ((major-mode 'agent-shell-mode)
          (agent-shell-persistent-prompt-enabled nil)
          (agent-shell--stream-render-interval 30)
          (comint-last-output-start (copy-marker (point-min))))
      (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
      (setq-local +agent-render--projected-prose t)
      (setq-local +agent-render-policy 'visible)
      (agent-shell--update-text :state agent-shell--state :text "Earlier prompt\n"
                                :block-id "prompt")
      (agent-shell--update-streamed-fragment
       :state agent-shell--state :namespace-id "turn" :block-id "1-agent_message_chunk"
       :body "Partial reply")
      (unwind-protect
          (progn
            (agent-shell--update-fragment :state agent-shell--state :block-id "later"
                                          :body "Later result")
            (+agent-render-flush)
            (goto-char (point-min))
            (should (search-forward "Earlier prompt" nil t))
            (should (search-forward "Partial reply" nil t))
            (should (search-forward "Later result" nil t)))
        (agent-shell--cancel-stream-render-timer agent-shell--state)))))

(ert-deftest +agent-render-native-split-drains-projected-reply-and-resumes-streaming ()
  (save-window-excursion
    (with-temp-buffer
      (let ((major-mode 'agent-shell-mode)
            (agent-shell-persistent-prompt-enabled nil)
            (agent-shell--stream-render-interval 30)
            (comint-last-output-start (copy-marker (point-min))))
        (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
        (setq-local +agent-render--projected-prose t)
        (agent-shell--update-streamed-fragment
         :state agent-shell--state :block-id "1-agent_message_chunk" :body "Already streamed ")
        (unwind-protect
            (let ((pane (split-window (selected-window) nil 'right)))
              (set-window-buffer pane (current-buffer))
              (+agent-render--visible (window-frame pane))
              (should-not (map-elt agent-shell--state :stream-render-pending))
              (agent-shell--update-streamed-fragment
               :state agent-shell--state :block-id "1-agent_message_chunk" :body "and continued")
              (should (timerp (map-elt agent-shell--state :stream-render-timer)))
              (+agent-render-flush)
              (goto-char (point-min))
              (should (search-forward "Already streamed and continued" nil t)))
          (agent-shell--cancel-stream-render-timer agent-shell--state))))))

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
