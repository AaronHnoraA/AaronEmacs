;;; agent-entry-gui-e2e.el --- The daily path through `agent-shell' -*- lexical-binding: t; -*-

;; The owner enters agents through the `agent-shell' command.  This walks that
;; path with real keys in a real GUI frame against a real ACP client.

(require 'agent-flow-e2e)
(require 'aaron-ui-float)
(require 'tools/agent/queue)

(defun agent-entry-gui-e2e--key (keys)
  (execute-kbd-macro (kbd keys)))

(defun agent-entry-gui-e2e--type (text)
  "Type TEXT at the selected ETAF composer and send it."
  (+agent-gpu-chat-focus 'composer)
  (execute-kbd-macro text)
  (agent-entry-gui-e2e--key "M-RET"))

(defun agent-entry-gui-e2e-run ()
  "Return a report of the daily path, from an isolated GUI frame."
  (unless (display-graphic-p) (error "This probe requires a GUI frame"))
  (let* ((directory (file-name-as-directory (make-temp-file "agent-entry-gui-" t)))
         (store (expand-file-name "sessions.json" directory))
         (config (agent-flow-e2e--config store))
         (agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
         (agent-shell-confirm-interrupt nil)
         (+agent-acp-notify-function nil)
         (source (get-buffer-create "Entry GUI source"))
         chat extra picks result)
    (unwind-protect
        (cl-letf (((symbol-function '+agent-acp-config-for) (lambda (_agent) (copy-tree config)))
                  ((symbol-function '+agent-acp-project-root) (lambda (&rest _) directory))
                  ((symbol-function 'completing-read)
                   (lambda (prompt choices &rest _)
                     ;; Type literal /queue and /agents in this probe. The
                     ;; composer keeps "/" when its completion is canceled.
                     (when (and (functionp choices) (equal prompt "Complete: "))
                       (signal 'quit nil))
                     (push prompt picks)
                     (let ((names (mapcar (lambda (c) (if (consp c) (car c) c)) choices)))
                       (or (seq-find (lambda (n) (string-match-p "New agent" n)) names)
                           (car names))))))
          (set-frame-size nil 150 48)
          (delete-other-windows)
          (switch-to-buffer source)
          (setq default-directory directory)
          (let ((origin (selected-window)))
            ;; `agent-shell' opens a new session here.
            (call-interactively #'agent-shell)
            (setq chat (+agent-view-session (window-buffer (selected-window))))
            (should (etaf-runtime-for-buffer (window-buffer)))
            (should (+agent-acp-agent-buffer-p chat))
            (agent-flow-e2e--wait (lambda () (+agent-acp-state-value chat '(:init-finished))))
            ;; C53: real C-a/C-k keys stop at the editable prompt boundary.
            (should (etaf-text-input-active-p (etaf-runtime-for-buffer (window-buffer))))
            (execute-kbd-macro "draft")
            (agent-entry-gui-e2e--key "C-a")
            (agent-entry-gui-e2e--key "C-k")
            (should (string-empty-p (with-current-buffer chat (+agent-gpu-chat--native-input))))
            ;; C-c a returns from the chat and leaves it running.
            (agent-entry-gui-e2e--key "C-c a")
            (should (eq (window-buffer (selected-window)) source))
            (set-buffer source)
            (should (+agent-session-live-p chat))
            ;; And from the editor it recalls that session, creating nothing.
            (let ((sessions (length (+agent-pool-sessions directory))))
              (agent-entry-gui-e2e--key "C-c a")
              (should (eq (+agent-view-session (window-buffer (selected-window))) chat))
              (should (= sessions (length (+agent-pool-sessions directory)))))
            ;; Local commands at the real input, typed, during a turn.
            (agent-entry-gui-e2e--type "hold")
            (agent-flow-e2e--wait (lambda () (+agent-acp-busy-p chat)))
            (agent-entry-gui-e2e--type "later")
            (should (= 1 (+agent-acp-pending-prompt-count chat)))
            (agent-entry-gui-e2e--type "/queue")
            (let ((panel (aaron-ui-float-panel-for-buffer (get-buffer +agent-queue-buffer-name))))
              (should (aaron-ui-float-visible-p panel))
              (select-window (aaron-ui-float-content-window panel))
              (agent-entry-gui-e2e--key "q")
              (should-not (aaron-ui-float-visible-p panel)))
            (should (eq (+agent-view-session (window-buffer (selected-window))) chat))
            ;; The native interrupt is the one stop, and it holds the queue.
            (agent-entry-gui-e2e--key "C-c C-c")
            (agent-flow-e2e--wait (lambda () (not (+agent-acp-busy-p chat))))
            (should (= 1 (+agent-acp-held-prompt-count chat)))
            ;; `?' types at the input and opens every action elsewhere.
            (+agent-gpu-chat-focus 'composer)
            (agent-entry-gui-e2e--key "?")
            (should (equal (with-current-buffer chat (+agent-gpu-chat--native-input)) "?"))
            (+agent-gpu-chat--set-draft (buffer-local-value '+agent-gpu-chat--session chat) "")
            (etaf-text-input-end 'blur)
            (agent-entry-gui-e2e--key "?")
            (should (eq (transient-scope '+agent-session-menu) chat))
            (should (transient-get-suffix '+agent-session-menu "q"))
            (agent-entry-gui-e2e--key "C-g")
            (let (configured)
              (cl-letf (((symbol-function 'agent-shell-set-session-thought-level)
                         (lambda () (interactive) (setq configured (current-buffer)))))
                (agent-entry-gui-e2e--key "C-c C-t"))
              (should (eq configured chat)))
            ;; /agents reaches the manager; the provider never saw any of this.
            (agent-entry-gui-e2e--type "/agents")
            (let ((panel (aaron-ui-float-panel-for-buffer (get-buffer +agent-manager-buffer-name))))
              (should (aaron-ui-float-visible-p panel))
              (select-window (aaron-ui-float-content-window panel))
              (agent-entry-gui-e2e--key "q"))
            (set-buffer (window-buffer (selected-window)))
            (let ((events (with-temp-buffer (insert-file-contents (concat store ".events"))
                                            (buffer-string))))
              (should-not (string-match-p "/queue\\|/agents" events)))
            ;; C-u C-u offers the pool, new and saved conversations in one list.
            (select-window origin)
            (switch-to-buffer source)
            (let ((current-prefix-arg '(16)) (choices nil))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt candidates &rest _)
                           (setq choices (mapcar #'car candidates))
                           (caar candidates))))
                (call-interactively #'agent-shell))
              (should (eq (+agent-view-session (window-buffer (selected-window))) chat))
              (should (seq-find (lambda (c) (string-match-p "New agent" c)) choices))
              (should (seq-find (lambda (c) (string-match-p "Resume saved" c)) choices)))
            ;; Inside a chat `agent-shell' still opens another, never a toggle.
            (let ((before (length (+agent-pool-sessions directory))))
              (call-interactively #'agent-shell)
              (setq extra (+agent-view-session (window-buffer (selected-window))))
              (should-not (eq extra chat))
              (should (+agent-acp-agent-buffer-p extra))
              (should (= (1+ before) (length (+agent-pool-sessions directory)))))
            (setq result (list :passed t :new-here t :return t :recall t :slash-during-turn t
                               :native-stop t :question-mark t :native-key t :manager t
                               :one-picker t))))
      (when-let* ((buffer (get-buffer +agent-manager-buffer-name))) (kill-buffer buffer))
      (when-let* ((buffer (get-buffer +agent-queue-buffer-name))) (kill-buffer buffer))
      (dolist (buffer (list chat extra))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))
      (kill-buffer source)
      (delete-directory directory t))
    result))

(provide 'agent-entry-gui-e2e)
;;; agent-entry-gui-e2e.el ends here
