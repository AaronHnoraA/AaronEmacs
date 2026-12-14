;;; agent-flow-e2e.el --- Real stdio and native controls -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'tools/agent/manager)
(require 'tools/agent/menu)

(defun agent-flow-e2e--wait (predicate &optional seconds)
  (let ((deadline (+ (float-time) (or seconds 8))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.03))
    (unless (funcall predicate) (error "Timed out waiting for native ACP state"))))

(defun agent-flow-e2e--config (store)
  (let ((fixture (expand-file-name "test/fixtures/agent-flow-acp.mjs" user-emacs-directory)))
    (agent-shell-make-agent-config
     :identifier (if (getenv "AGENT_FLOW_AGY") 'antigravity 'flow-fixture)
     :mode-line-name "Fixture"
     :welcome-function (lambda (_config) "Upstream welcome fixture")
     :buffer-name "Agent Flow" :shell-prompt "Fixture> "
     :shell-prompt-regexp "Fixture> "
     :client-maker (lambda (buffer)
                     (agent-shell--make-acp-client
                      :command (executable-find "node") :command-params (list fixture store)
                      :context-buffer buffer)))))

(defun agent-flow-e2e--send (buffer text)
  (with-current-buffer buffer
    (goto-char (point-max)) (insert text)
    (agent-shell-submit)))

(defun agent-flow-e2e--idle (buffer)
  (agent-flow-e2e--wait (lambda () (not (+agent-acp-busy-p buffer)))))

(ert-deftest agent-flow-e2e-history-hides-shell-maker-control-lines ()
  (with-temp-buffer
    (insert "An earlier tool failed."
            (propertize "\n<shell-maker-failed-command>\n" 'invisible t)
            "The next reply is visible.")
    (let ((markdown (agent-shell--buffer-markdown-substring (point-min) (point-max))))
      (should-not (string-search "<shell-maker-failed-command>" markdown))
      (should (string-search "An earlier tool failed." markdown))
      (should (string-search "The next reply is visible." markdown)))
    (goto-char (point-min))
    (search-forward "<shell-maker")
    (should (string-empty-p
             (agent-shell--buffer-markdown-substring (- (point) 5) (+ (point) 3))))
    (erase-buffer)
    (insert "Literal text: <shell-maker-failed-command>")
    (should (string-search "<shell-maker-failed-command>"
                           (agent-shell--buffer-markdown-substring (point-min) (point-max))))))

(ert-deftest agent-flow-e2e-startup-log-preserves-fragment-body ()
  (with-temp-buffer
    (let ((state (list (cons :buffer (current-buffer)))))
      (agent-shell--update-bootstrapping-fragment :state state :block-id "starting"
                                                 :label-left "Starting" :body "Creating client")
      (agent-shell--update-bootstrapping-fragment :state state :block-id "starting"
                                                 :label-left "Started")
      (agent-shell--update-bootstrapping-fragment :state state :block-id "starting"
                                                 :body "\nReady" :append t)
      (should (equal (alist-get "starting" +agent-chat--startup-log nil nil #'equal)
                     '("Started" . "Creating client\nReady")))
      (agent-shell--update-bootstrapping-fragment :state state :block-id "starting"
                                                 :body (make-string 7000 ?x) :append t)
      (should (= (length (cddr (assoc "starting" +agent-chat--startup-log))) 6000)))))

(defun agent-flow-e2e--text (buffer)
  (+agent-render-flush buffer)
  (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun agent-flow-e2e--control (buffer property predicate)
  "Activate an actual native control by its text identity and local RET map."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let (found)
      (while (and (not found) (< (point) (point-max)))
        (when (funcall predicate (get-text-property (point) property)) (setq found (point)))
        (unless found (goto-char (or (next-single-property-change (point) property) (point-max)))))
      (unless found (error "Native control not rendered: %s" property))
      (goto-char found)
      (let ((command (key-binding (kbd "RET"))))
        (unless (commandp command) (error "Control has no native RET action"))
        (call-interactively command)))))

(ert-deftest agent-flow-e2e-native-transport-requests-queue-cancel-restart-and-crash ()
  (save-window-excursion
    (let* ((directory (file-name-as-directory (make-temp-file "agent-flow-e2e-" t)))
           (store (expand-file-name "sessions.json" directory))
           (agent-shell-confirm-interrupt nil)
           (+agent-acp-notify-function nil)
           (agent-shell-elicitation--experimental-feature-enabled t)
           (buffer (+agent-acp-start :config (agent-flow-e2e--config store)
                                     :directory directory :focus t :origin 'manual))
           (name (buffer-name buffer)) id)
      (unwind-protect
          (progn
            (agent-flow-e2e--wait (lambda () (+agent-acp-state-value buffer '(:init-finished))))
            (setq id (+agent-acp-state-value buffer '(:session :id)))
            (should (+agent-session-capability-p buffer :list))
            (should (+agent-session-capability-p buffer :load))
            ;; C53: the real input map and display preserve draft and transcript.
            (with-current-buffer buffer
              (should-not (string-match-p "Upstream welcome fixture" (buffer-string)))
              (should-not (string-match-p "Starting agent\\|Agent capabilities\\|Available /commands"
                                          (buffer-string)))
              (should +agent-input-mode)
              (should-not (string-match-p "Cmd-RET send" (buffer-string)))
              (goto-char (point-max))
              (insert "draft to remove")
              (call-interactively (key-binding (kbd "C-a")))
              (should (= (point) (agent-shell--prompt-input-start)))
              (kill-line)
              (should-not (agent-shell--prompt-input))
              (insert "first line\nsecond line")
              (call-interactively (key-binding (kbd "C-a")))
              (should (looking-at-p "second line"))
              (agent-shell--clear-prompt-input))
            (agent-flow-e2e--send buffer "hello")
            (agent-flow-e2e--idle buffer)
            (should (string-match-p "Reply: hello" (agent-flow-e2e--text buffer)))
            ;; Native permission buttons, with navigation through our adapter.
            (agent-flow-e2e--send buffer "permission")
            (agent-flow-e2e--wait
             (lambda () (eq (plist-get (+agent-session-snapshot buffer) :attention-kind) 'permission)))
            (+agent-acp-review-request buffer)
            (should (eq (+agent-view-session (window-buffer)) buffer))
            (agent-flow-e2e--control buffer 'agent-shell-permission-button #'identity)
            (agent-flow-e2e--idle buffer)
            (should (string-match-p "APPROVAL_OK" (agent-flow-e2e--text buffer)))
            ;; Native elicitation: submit the provider's default enum value.
            (agent-flow-e2e--send buffer "question")
            (agent-flow-e2e--wait
             (lambda () (eq (plist-get (+agent-session-snapshot buffer) :attention-kind) 'input)))
            (+agent-acp-review-request buffer)
            (agent-flow-e2e--control buffer 'agent-shell-elicitation-control
                                    (lambda (control) (eq (map-elt control :action) 'submit)))
            (agent-flow-e2e--idle buffer)
            (should (string-match-p "ANSWER_accept_focused" (agent-flow-e2e--text buffer)))
            ;; Queue is the upstream queue; cancellation does not submit it.
            (agent-flow-e2e--send buffer "hold")
            (agent-flow-e2e--wait (lambda () (+agent-acp-busy-p buffer)))
            (agent-flow-e2e--send buffer "queued after cancel")
            (should (= (+agent-acp-pending-prompt-count buffer) 1))
            (with-current-buffer buffer
              (let ((hint (+agent-input--hint)))
                (should (string-match-p "Queue 1" hint))
                (should (string-match-p "next: queued after cancel" hint))))
            (+agent-acp-stop buffer)
            (+agent-acp-stop buffer)
            (agent-flow-e2e--idle buffer)
            (should (= (+agent-acp-pending-prompt-count buffer) 1))
            (with-current-buffer buffer
              (should (string-match-p "1 held" (+agent-input--hint))))
            (+agent-queue-resume buffer)
            (agent-flow-e2e--idle buffer)
            (should (string-match-p "Reply: queued after cancel" (agent-flow-e2e--text buffer)))
            ;; Unsaved draft and original session survive a real process restart.
            (agent-shell-insert :text "unsent draft" :submit nil :no-focus t :shell-buffer buffer)
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (+agent-acp-show-buffer buffer)
              (setq buffer (call-interactively #'agent-shell-reload)))
            (should (buffer-live-p buffer))
            (agent-flow-e2e--wait (lambda () (+agent-acp-state-value buffer '(:init-finished))))
            (should (equal id (+agent-acp-state-value buffer '(:session :id))))
            (should (equal "unsent draft" (string-trim (with-current-buffer buffer (agent-shell--prompt-input)))))
            (should (string-match-p "Restored: hello" (agent-flow-e2e--text buffer)))
            ;; Clear the draft deliberately, then lose transport mid-turn.
            (with-current-buffer buffer
              (let ((inhibit-read-only t))
                (delete-region (+agent-acp--input-start buffer) (point-max))))
            (agent-flow-e2e--send buffer "crash")
            (agent-flow-e2e--wait (lambda () (not (+agent-session-live-p buffer))))
            (should (memq (plist-get (+agent-session-snapshot buffer) :process-state) '(dead disconnected)))
            (let* ((events (with-temp-buffer
                             (insert-file-contents (concat store ".events")) (buffer-string))))
              (should (= 1 (cl-count-if (lambda (line) (string-match-p "\"method\":\"session/cancel\"" line))
                                        (split-string events "\n" t))))
              (should (= 1 (cl-count-if (lambda (line) (string-match-p "\"text\":\"queued after cancel\"" line))
                                        (split-string events "\n" t))))))
        (dolist (candidate (delete-dups (list buffer (get-buffer name))))
          (when (buffer-live-p candidate)
            (with-current-buffer candidate
              (let ((kill-buffer-query-functions nil)) (kill-buffer candidate)))))
        (delete-directory directory t)))))

(provide 'agent-flow-e2e)
