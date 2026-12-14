;;; tools/agent/chat-webview.el --- WebView Agent Shell chat -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'face-remap)
(require 'map)
(require 'ring)
(require 'seq)
(require 'subr-x)
(require 'tools/agent/acp)
(require 'aaron-ui)
(require 'mailcap)
(let ((load-path (cons (expand-file-name "site-lisp/webview-canvas/lisp" user-emacs-directory)
                       load-path)))
  (when (locate-library "egfx") (require 'webview-canvas nil t)))
(require 'agent-shell-completion)
(require 'agent-shell-list-edit)

(declare-function webview-canvas-request "webview-canvas" (session method params callback))
(declare-function webview-canvas-session-buffer "webview-canvas" (session))
(declare-function webview-canvas-visible-buffer "webview-canvas" (session))
(declare-function webview-canvas-set-window "webview-canvas" (session window))
(declare-function webview-canvas-session-ready "webview-canvas" (session))
(declare-function webview-canvas-session-visible "webview-canvas" (session))
(declare-function webview-canvas-available-p "webview-canvas" (&optional frame))
(declare-function webview-canvas-open "webview-canvas" (html &rest arguments))
(declare-function webview-canvas-close "webview-canvas" (session))
(declare-function webview-canvas-window-line-height "webview-canvas" (window))
(declare-function webview-canvas-popup-position "webview-canvas" (session x y))
(declare-function webview-canvas-release-focus "webview-canvas" (session))
(declare-function +macos-reveal "os/macos/system" (file))
(declare-function agent-shell-elicitation--read-value "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-elicitation--submit "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-elicitation--set-values "agent-shell-elicitation" (state id pairs))
(declare-function agent-shell-elicitation--clearing "agent-shell-elicitation" (elicitation key value))
(declare-function agent-shell-elicitation--respond "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-openai--codex-ascii-art "agent-shell-openai" ())
(declare-function agent-shell-anthropic--claude-code-ascii-art "agent-shell-anthropic" ())
(defvar evil-state)
(defvar aaron-font-applied-hook)

(cl-defstruct (+agent-webview-chat (:constructor +agent-webview-chat--make))
  buffer (next-id 0) (revision 0) rows active
  (tools (make-hash-table :test #'equal)) permissions
  status views (codex-keys t) history-start (history-epoch 0) timer subscription attachments image-files
  archive evicted)

(cl-defstruct (+agent-webview-chat-view (:constructor +agent-webview-chat--make-view))
  chat transcript editable host revision prose metadata first history-epoch in-flight typography)

(defvar-local +agent-webview-chat--model nil)
(defvar +agent-webview-chat--models nil)
(defvar-local +agent-webview-chat--view nil)
(defvar-local +agent-webview-chat--draft-owner nil)
(defvar-local +agent-webview-chat--composer nil)
(defvar +agent-webview-chat--windows-timer nil)
(defvar +agent-webview-chat--appearance-timer nil)
(defvar-local +agent-webview-chat--recall nil)
(defconst +agent-webview-chat--row-limit 40)
(defconst +agent-webview-chat--body-limit 1024)
(defconst +agent-webview-chat--recent-character-budget (* 128 1024))
(defconst +agent-webview-chat--stream-interval 0.05)

(defun +agent-webview-chat--text (text &optional limit)
  "Return plain TEXT within LIMIT characters."
  (let ((limit (or limit +agent-webview-chat--body-limit)))
    (cond ((not (stringp text)) "")
          ((<= (length text) limit) (substring-no-properties text))
          (t (concat (substring-no-properties text 0 (1- limit)) "…")))))

(defun +agent-webview-chat--insert (chat kind body &optional title status target)
  "Insert a stable transcript cell and mark it changed."
  (let* ((id (cl-incf (+agent-webview-chat-next-id chat)))
         (row (list :id id :kind kind :title (+agent-webview-chat--text title 240)
                    :status status :body (if (stringp body) (substring-no-properties body) "") :target target
                    :streaming nil :chunks nil :tool-kind nil :activity-group nil
                    :revision (1+ (+agent-webview-chat-revision chat)) :detail nil)))
    (push row (+agent-webview-chat-rows chat))
    (when (> (length (+agent-webview-chat-rows chat)) +agent-webview-chat--row-limit)
      (let ((tail (nthcdr (1- +agent-webview-chat--row-limit) (+agent-webview-chat-rows chat))))
        (push (cadr tail) (+agent-webview-chat-evicted chat))
        (setcdr tail nil)))
    row))

(defun +agent-webview-chat--changed (chat row)
  (setf (plist-get row :revision) (1+ (+agent-webview-chat-revision chat))))

(defun +agent-webview-chat--trim-recent (chat)
  "Archive old cells beyond the recent source budget, keeping the newest cell whole."
  (when-let* ((rows (+agent-webview-chat-rows chat)))
    (let ((last rows)
          (size (length (plist-get (car rows) :body))))
      (while (and (cdr last)
                  (<= (cl-incf size (length (plist-get (cadr last) :body)))
                      +agent-webview-chat--recent-character-budget))
        (setq last (cdr last)))
      (when (cdr last)
        (setf (+agent-webview-chat-evicted chat)
              (nconc (cdr last) (+agent-webview-chat-evicted chat)))
        (setcdr last nil)))))

(defun +agent-webview-chat--archive-rows (chat)
  "Batch-save rows evicted from CHAT's recent transcript."
  (when-let* ((rows (+agent-webview-chat-evicted chat)))
    (let ((file (or (+agent-webview-chat-archive chat)
                    (setf (+agent-webview-chat-archive chat) (make-temp-file "agent-chat-history-"))))
          (coding-system-for-write 'utf-8-unix))
      (with-temp-buffer
        (dolist (row (reverse rows))
          (insert (or (pcase (plist-get row :kind)
                        ("user" "### You\n\n")
                        ("thought" "### Thinking\n\n")
                        ("tool" (concat "### " (plist-get row :title) "\n\n"))
                        ("plan" "### Plan\n\n")) "")
                  (plist-get row :body) "\n\n"))
        (write-region (point-min) (point-max) file t 'silent))
      (setf (+agent-webview-chat-evicted chat) nil))))

(defun +agent-webview-chat--archive-page (file end)
  "Read at most one page from FILE before byte offset END."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let* ((floor (max 0 (- end 8192)))
           (start (max 0 (1- floor))))
      (insert-file-contents-literally file nil start end)
      (goto-char (+ (point-min) (- floor start)))
      (when (and (> floor 0) (not (bolp)))
        (let ((line (save-excursion (search-forward "\n" nil t))))
          (if (and line (< line (point-max)))
              (goto-char line)
            ;; A single line may span several pages. Advance to a UTF-8 lead byte.
            (while (and (not (eobp)) (= (logand (char-after) #xc0) #x80))
              (forward-char 1)))))
      (cons (+ start (- (point) (point-min)))
            (decode-coding-string (buffer-substring-no-properties (point) (point-max)) 'utf-8)))))

(defun +agent-webview-chat--finish-prose (chat)
  "Commit CHAT's current prose cell so the page can render final Markdown."
  (when-let* ((row (+agent-webview-chat-active chat)))
    (+agent-webview-chat--materialize-prose row)
    (setf (plist-get row :streaming) nil)
    (+agent-webview-chat--changed chat row)
    (setf (+agent-webview-chat-active chat) nil)))

(defun +agent-webview-chat--materialize-prose (row)
  "Join ROW's pending chunks once per publication or completion."
  (when-let* ((chunks (plist-get row :chunks)))
    (setf (plist-get row :body) (concat (plist-get row :body) (mapconcat #'identity (nreverse chunks) ""))
          (plist-get row :chunks) nil)))

(defun +agent-webview-chat--receive (chat kind text new-message)
  "Append TEXT without splitting the Markdown structure of a message."
  (when (and (stringp text) (not (string-empty-p text)))
    (when (or new-message (not (equal kind (plist-get (+agent-webview-chat-active chat) :kind))))
      (+agent-webview-chat--finish-prose chat))
    (if-let* ((row (+agent-webview-chat-active chat)))
        (progn
          (push (substring-no-properties text) (plist-get row :chunks))
          (+agent-webview-chat--changed chat row))
      (let ((row (+agent-webview-chat--insert chat kind text)))
        (when (member kind '("reply" "thought"))
          (setf (plist-get row :streaming) t
                (+agent-webview-chat-active chat) row))))))

(defun +agent-webview-chat--schedule (chat immediate)
  "Schedule a visible batch, or flush evicted text when all panes are hidden."
  (let* ((visible (seq-some (lambda (view)
                             (when-let* ((host (+agent-webview-chat-view-host view)))
                               (and (webview-canvas-session-ready host)
                                    (webview-canvas-session-visible host))))
                           (+agent-webview-chat-views chat)))
         (delay (cond ((and visible immediate) 0)
                      (visible +agent-webview-chat--stream-interval)
                      ((+agent-webview-chat-evicted chat) 0.25)))
         (timer (+agent-webview-chat-timer chat)))
    (when (and delay (or (not (timerp timer)) (zerop delay)))
      (when (timerp timer) (cancel-timer timer))
      (setf (+agent-webview-chat-timer chat)
            (run-at-time delay nil #'+agent-webview-chat--publish chat)))))

(defun +agent-webview-chat--permission (chat tool-id)
  "Retain TOOL-ID's fenced pending permission, in arrival order."
  (when-let* ((request (+agent-acp-permission-request (+agent-webview-chat-buffer chat) tool-id))
              (id (map-nested-elt request '(:tool-call :permission-request-id))))
    (setf (alist-get id (+agent-webview-chat-permissions chat) nil nil #'equal)
          (cons tool-id request))))

(defun +agent-webview-chat--tool-detail (tool)
  "Capture ACP TOOL details before Agent Shell clears the turn."
  (let ((output (agent-shell--tool-call-update-output-markdown
                 `((content . ,(map-elt tool :content))
                   (rawOutput . ,(map-elt tool :raw-output))))))
    (list :output (unless (string-blank-p output) (+agent-webview-chat--text output 8000))
          :command (when-let* ((command (map-elt tool :command)))
                     (+agent-webview-chat--text command 2000))
          :diffs (seq-take (map-elt tool :diffs) 12)
          :paths (vconcat (seq-take (seq-keep (lambda (location) (map-elt location :path))
                                            (map-elt tool :locations)) 12)))))

(defun +agent-webview-chat--event (chat payload)
  "Apply Agent Shell PAYLOAD and schedule one transcript batch."
  (let ((data (map-elt payload :data))
        (event (map-elt payload :event))
        first-prose)
    (pcase event
      ('init-finished (setf (+agent-webview-chat-status chat) "Ready"))
      ('prompt-ready (+agent-webview-chat--narrow-draft chat))
      ('session-restored (+agent-webview-chat--restore chat))
      ('input-submitted
       (setf (+agent-webview-chat-status chat) "Running")
       (setf (+agent-webview-chat-attachments chat) nil)
       (+agent-webview-chat--receive chat "user"
                                      (string-trim-right (or (map-elt data :prompt) "") "[\r\n]+") t))
      ((or 'agent-message-chunk 'agent-thought-chunk)
       (let ((previous (+agent-webview-chat-active chat)))
         (+agent-webview-chat--receive
          chat (if (eq event 'agent-thought-chunk) "thought" "reply")
          (or (map-elt data :markdown) (map-elt data :text-chunk)) (map-elt data :new-message))
         (setq first-prose (not (eq previous (+agent-webview-chat-active chat))))))
      ('tool-call-update
       (when-let* ((key (map-elt data :tool-call-id)) (tool (map-elt data :tool-call)))
         (let* ((status (map-elt tool :status))
                (title (or (map-elt tool :title) "Tool"))
                (kind (map-elt tool :kind))
                (row (or (gethash key (+agent-webview-chat-tools chat))
                         (progn
                           (+agent-webview-chat--finish-prose chat)
                           (let* ((previous (car (+agent-webview-chat-rows chat)))
                                  (cell (+agent-webview-chat--insert chat "tool" "" title status key)))
                             (when (member kind '("read" "search"))
                               (setf (plist-get cell :activity-group)
                                     (or (plist-get previous :activity-group) (plist-get cell :id))))
                             (puthash key cell (+agent-webview-chat-tools chat))))))
                (detail (+agent-webview-chat--tool-detail tool))
                (previous (plist-get row :detail)))
           (setf (plist-get row :status) status
                 (plist-get row :tool-kind) (or kind (plist-get row :tool-kind))
                 (plist-get row :title) (+agent-webview-chat--text title 240)
                 (plist-get row :detail)
                 (list :output (or (plist-get detail :output) (plist-get previous :output))
                       :command (or (plist-get detail :command) (plist-get previous :command))
                       :diffs (or (plist-get detail :diffs) (plist-get previous :diffs))
                       :paths (if (> (length (plist-get detail :paths)) 0)
                                  (plist-get detail :paths)
                                (or (plist-get previous :paths) []))))
           (+agent-webview-chat--changed chat row))))
      ('plan-updated
       (+agent-webview-chat--finish-prose chat)
       (+agent-webview-chat--insert chat "plan" (agent-shell--format-plan (map-elt data :entries)) "Plan"))
      ('permission-request (+agent-webview-chat--permission chat (map-elt data :tool-call-id)))
      ('permission-response
       (setf (+agent-webview-chat-permissions chat)
             (assoc-delete-all (map-elt data :request-id) (+agent-webview-chat-permissions chat))))
      ('turn-complete
       (+agent-webview-chat--finish-prose chat)
       (setf (+agent-webview-chat-status chat) "Ready")
       (clrhash (+agent-webview-chat-tools chat)))
      ('error
       (+agent-webview-chat--finish-prose chat)
       (setf (+agent-webview-chat-status chat) "Error")
       (+agent-webview-chat--insert chat "error" (map-elt data :message) "Error"))
      ('clean-up (+agent-webview-chat--close chat)))
    (when (+agent-webview-chat-views chat)
      (+agent-webview-chat--schedule
       chat (or first-prose
                (memq event '(input-submitted permission-request permission-response turn-complete error session-restored)))))))

(defun +agent-webview-chat--transcript-end ()
  "Return the end of the native transcript before the live prompt."
  (or (and (markerp (car comint-last-prompt))
           (marker-position (car comint-last-prompt)))
      (point-max)))

(defun +agent-webview-chat--restore (chat)
  "Read recent transcript text from the native backing buffer."
  (with-current-buffer (+agent-webview-chat-buffer chat)
    (+agent-render-flush)
    (let* ((+agent-render--bounded-copy t)
           (end (+agent-webview-chat--transcript-end))
           (start (max (point-min) (- end (* 8 +agent-webview-chat--body-limit)))))
      (when-let* ((file (+agent-webview-chat-archive chat)))
        (ignore-errors (delete-file file)))
      (setf (+agent-webview-chat-archive chat) nil (+agent-webview-chat-evicted chat) nil)
      (setf (+agent-webview-chat-rows chat) nil (+agent-webview-chat-active chat) nil)
      (when (markerp (+agent-webview-chat-history-start chat))
        (set-marker (+agent-webview-chat-history-start chat) nil))
      (setf (+agent-webview-chat-history-start chat) (copy-marker start))
      (cl-incf (+agent-webview-chat-history-epoch chat))
      (when (< start end)
        (let ((text (string-trim (agent-shell--buffer-markdown-substring start end))))
          (unless (string-blank-p text)
            (+agent-webview-chat--receive chat "history" text t)
            (setf (+agent-webview-chat-active chat) nil)))))))

(defun +agent-webview-chat--logo (backend)
  "Return the upstream startup mark for BACKEND when its welcome is enabled."
  (with-current-buffer backend
    (when (or (bound-and-true-p agent-shell-show-welcome-message)
              (bound-and-true-p +agent-chat--welcome-enabled))
      (pcase (map-nested-elt agent-shell--state '(:agent-config :identifier))
        ('codex (when (fboundp 'agent-shell-openai--codex-ascii-art)
                  (+agent-webview-chat--text (agent-shell-openai--codex-ascii-art))))
        ('claude-code (when (fboundp 'agent-shell-anthropic--claude-code-ascii-art)
                        (+agent-webview-chat--text (agent-shell-anthropic--claude-code-ascii-art))))))))

(defun +agent-webview-chat--wire-row (row prose)
  "Encode ROW using PROSE, the view's acknowledged (ID REVISION LENGTH)."
  (let ((id (plist-get row :id))
        (body (plist-get row :body)))
    (append (list :id id :kind (plist-get row :kind) :title (plist-get row :title)
                  :status (plist-get row :status) :revision (plist-get row :revision)
                  :toolKind (plist-get row :tool-kind) :activityGroup (plist-get row :activity-group)
                  :streaming (if (plist-get row :streaming) t :false))
            (if (eql id (car prose))
                (list :baseRevision (cadr prose) :append (substring body (caddr prose)))
              (list :body body)))))

(defun +agent-webview-chat--metadata (chat)
  "Project the session information shared by all views of CHAT."
  (let* ((rows (+agent-webview-chat-rows chat))
         (backend (+agent-webview-chat-buffer chat))
         (usage (and (buffer-local-value 'agent-shell-show-context-usage-indicator backend)
                     (+agent-acp-usage backend))))
    (list :status (or (+agent-webview-chat-status chat) "Connecting")
          :activityStart
          (when (equal (+agent-webview-chat-status chat) "Running")
            (when-let* ((start (buffer-local-value '+agent-acp--turn-started-at backend)))
              (round (* start 1000))))
          :busySubmit (with-current-buffer backend
                        (+agent-input--submission agent-shell-busy-submit-default-function))
          :earlier (if (or (+agent-webview-chat-archive chat)
                           (+agent-webview-chat-evicted chat)
                           (> (or (and (+agent-webview-chat-history-start chat)
                                       (marker-position (+agent-webview-chat-history-start chat))) 1)
                              1))
                       t :false)
          :queued (if (buffer-local-value 'agent-shell--state backend)
                      (+agent-acp-pending-prompt-count backend) 0)
          :permissions
          (vconcat
           (cl-loop for (id _tool-id . request) in (reverse (+agent-webview-chat-permissions chat))
                    collect
                    (list :id id
                          :title (+agent-webview-chat--text (map-nested-elt request '(:tool-call :title)) 640)
                          :options (vconcat
                                    (cl-loop for option in (map-elt request :options)
                                             collect (list :id (map-elt option :option-id)
                                                           :label (+agent-webview-chat--text
                                                                   (map-elt option :name) 160)))))))
          :questions (vconcat
                      (with-current-buffer backend
                        (when (bound-and-true-p agent-shell--state)
                          (cl-loop for (id . form) in (map-pairs (map-elt agent-shell--state :elicitations))
                                   when (eq (map-elt form :status) 'pending)
                                   collect (list :id id :title (+agent-webview-chat--text
                                                               (map-elt form :message) 500))))))
          :logo (unless rows (+agent-webview-chat--logo backend))
          :attachments (vconcat
                        (cl-loop for attachment in (+agent-webview-chat-attachments chat)
                                 collect (list :path (plist-get attachment :path)
                                               :label (plist-get attachment :label))))
          :codexKeys (if (+agent-webview-chat-codex-keys chat) t :false)
          :controls (with-current-buffer backend
                      (let ((state agent-shell--state))
                        (list :model (and (agent-shell--get-available-models state) t)
                              :mode (and (agent-shell--get-available-modes state) t)
                              :effort (and (agent-shell--config-option-by-category state "thought_level") t)
                              :options (and (agent-shell--select-config-options state) t))))
          :colors (aaron-ui-colors '((background . bg-base) (text . fg-main)
                                     (muted . fg-muted) (accent . accent-cyan)
                                     (panel . bg-code) (selection . bg-surface-strong)
                                     (border . border-subtle) (warning . accent-yellow)
                                     (success . accent-green-strong) (error . accent-red-strong)))
          :name (with-current-buffer backend
                  (or (map-nested-elt agent-shell--state '(:agent-config :mode-line-name))
                      (buffer-name)))
          :model (with-current-buffer backend
                   (and agent-shell--state (agent-shell-get-model-name agent-shell--state)))
          :mode (with-current-buffer backend (agent-shell-get-mode-name agent-shell--state))
          :effort (with-current-buffer backend (agent-shell-get-thought-level-name agent-shell--state))
          :context (when (> (or (plist-get usage :context-size) 0) 0)
                     (list :used (plist-get usage :context-used) :size (plist-get usage :context-size)))
          :cost (with-current-buffer backend
                  (when-let* (((derived-mode-p 'agent-shell-mode))
                              (cost (agent-shell--cost-indicator)))
                    (substring-no-properties cost)))
          :sessionId (with-current-buffer backend
                       (and agent-shell-show-session-id (map-nested-elt agent-shell--state '(:session :id))))
          :directory (with-current-buffer backend
                       (let* ((remote (file-remote-p default-directory 'host))
                              (path (or (file-remote-p default-directory 'localname) default-directory))
                              (name (file-name-nondirectory (directory-file-name path))))
                         (if remote (concat remote ":" name) name))))))

(defun +agent-webview-chat--packet (chat &optional since prose metadata)
  "Return CHAT's snapshot or updates since SINCE, reusing METADATA when supplied."
  (+agent-webview-chat--materialize-prose (+agent-webview-chat-active chat))
  (let ((rows (+agent-webview-chat-rows chat)))
    (append (list :revision (+agent-webview-chat-revision chat) :snapshot (if since :false t)
                  :historyEpoch (+agent-webview-chat-history-epoch chat)
                  :first (or (plist-get (car (last rows)) :id) (1+ (+agent-webview-chat-next-id chat)))
                  :rows (vconcat (nreverse (cl-loop for row in rows
                                                   when (or (null since) (> (plist-get row :revision) since))
                                                   collect (+agent-webview-chat--wire-row row prose)))))
            (if (eq metadata 'unchanged)
                '(:retainMetadata t)
              (or metadata (+agent-webview-chat--metadata chat))))))

(defun +agent-webview-chat--can-update-p (view)
  (let ((host (+agent-webview-chat-view-host view)))
    (and host (webview-canvas-session-ready host) (webview-canvas-session-visible host)
         (+agent-webview-chat--mounted-p view)
         (not (+agent-webview-chat-view-in-flight view)))))

(defun +agent-webview-chat--send-view (chat view &optional metadata)
  "Send changes since VIEW's last acknowledgement with shared METADATA if available."
  (let ((host (+agent-webview-chat-view-host view)))
    (when (and (not (timerp (+agent-webview-chat-timer chat)))
               (+agent-webview-chat--can-update-p view))
      (let* ((metadata (or metadata (+agent-webview-chat--metadata chat)))
             (unchanged (and (+agent-webview-chat-view-revision view)
                             (equal metadata (+agent-webview-chat-view-metadata view))))
             (packet (+agent-webview-chat--packet chat
                                                 (+agent-webview-chat-view-revision view)
                                                 (+agent-webview-chat-view-prose view)
                                                 (if unchanged 'unchanged metadata)))
             (revision (plist-get packet :revision))
             (first (plist-get packet :first))
             (epoch (plist-get packet :historyEpoch))
             ;; Only the most recent prose row can receive another append.
             ;; Capture its length before sending because the row remains live.
             (row (seq-find (lambda (row) (member (plist-get row :kind) '("reply" "thought" "history")))
                            (+agent-webview-chat-rows chat)))
             (prose (when row
                      (list (plist-get row :id) (plist-get row :revision)
                            (length (plist-get row :body))))))
        (unless (and unchanged (seq-empty-p (plist-get packet :rows))
                     (eql first (+agent-webview-chat-view-first view))
                     (eql epoch (+agent-webview-chat-view-history-epoch view)))
          (setf (+agent-webview-chat-view-in-flight view) t)
          (condition-case err
              (webview-canvas-request
               host "chat/update" (+agent-webview-chat--packet-for-view packet view)
               (lambda (complete error)
                 (let ((accepted (and (not error) (eq complete t))))
                   (setf (+agent-webview-chat-view-in-flight view) nil
                         (+agent-webview-chat-view-revision view) (when accepted revision)
                         (+agent-webview-chat-view-prose view) (when accepted prose)
                         (+agent-webview-chat-view-metadata view) (when accepted metadata)
                         (+agent-webview-chat-view-first view) (when accepted first)
                         (+agent-webview-chat-view-history-epoch view) (when accepted epoch)))
                 (when (and (not error) (memq view (+agent-webview-chat-views chat))
                            (or (eq complete :false)
                                (< revision (+agent-webview-chat-revision chat))))
                   (+agent-webview-chat--send-view chat view))))
            (error
             (setf (+agent-webview-chat-view-in-flight view) nil)
             (message "WebView chat update: %s" (error-message-string err)))))))))

(defun +agent-webview-chat--publish (chat)
  "Send one bounded update to each active WebView view of CHAT."
  (when (timerp (+agent-webview-chat-timer chat))
    (cancel-timer (+agent-webview-chat-timer chat)))
  (setf (+agent-webview-chat-timer chat) nil)
  (+agent-webview-chat--materialize-prose (+agent-webview-chat-active chat))
  (+agent-webview-chat--trim-recent chat)
  (condition-case err
      (+agent-webview-chat--archive-rows chat)
    (file-error
     ;; Archived rows are a view cache. Agent Shell still owns the transcript.
     (setf (+agent-webview-chat-evicted chat) nil)
     (message "Agent chat history cache: %s" (error-message-string err))))
  (cl-incf (+agent-webview-chat-revision chat))
  (let (metadata)
    (dolist (view (+agent-webview-chat-views chat))
      (when (+agent-webview-chat--can-update-p view)
        (unless metadata (setq metadata (+agent-webview-chat--metadata chat)))
        (+agent-webview-chat--send-view chat view metadata)))))

(defconst +agent-webview-chat--assets
  (expand-file-name "webview" (file-name-directory (or load-file-name buffer-file-name))))

(defun +agent-webview-chat--html ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "chat.html" +agent-webview-chat--assets))
    (goto-char (point-min))
    (search-forward "<!-- WEBVIEW_CANVAS_SCRIPTS -->")
    (delete-region (match-beginning 0) (point))
    (dolist (file '("markdown-it.min.js" "chat.js"))
      (insert "<script>\n")
      (let ((start (point))
            (read (insert-file-contents (expand-file-name file +agent-webview-chat--assets))))
        (goto-char (+ start (cadr read))))
      (insert "\n</script>\n"))
    (buffer-string)))

(defun +agent-webview-chat--font (window face text)
  (font-at 0 window (propertize text 'face face)))

(defun +agent-webview-chat--font-family (font frame face)
  (let ((family (or (and font (font-get font :family)) (face-attribute face :family frame t))))
    (unless (memq family '(nil unspecified)) (format "%s" family))))

(defun +agent-webview-chat--font-size (font window face)
  (let ((size (and font (font-get font :size))))
    (cond ((and (integerp size) (> size 0)) size)
          ((and (floatp size) (> size 0))
           (let ((dpi (font-get font :dpi))) (* size (/ (if (and (numberp dpi) (> dpi 0)) dpi 96) 72.0))))
          (t (window-font-height window face)))))

(defun +agent-webview-chat--appearance (window)
  "Read the realized fonts, colors and row height of WINDOW's Emacs buffer."
  (with-current-buffer (window-buffer window)
    (let* ((frame (window-frame window))
           (body (+agent-webview-chat--font window 'default "M"))
           (code (+agent-webview-chat--font window 'fixed-pitch "M"))
           (weight (or (and body (font-get body :weight)) (face-attribute 'default :weight frame t)))
           (slant (or (and body (font-get body :slant)) (face-attribute 'default :slant frame t)))
           (size (+agent-webview-chat--font-size body window 'default))
           (fallbacks (seq-keep
                       (lambda (glyph)
                         (let ((font (+agent-webview-chat--font window 'default glyph)))
                           (when font (+agent-webview-chat--font-family font frame 'default))))
                       '("中" "あ" "한" "∫" "😀"))))
      (list :fontFamilies (vconcat (delete-dups (delq nil (cons (+agent-webview-chat--font-family body frame 'default)
                                                               (copy-sequence fallbacks)))))
            :codeFamilies (vconcat (delete-dups (delq nil (cons (+agent-webview-chat--font-family code frame 'fixed-pitch)
                                                               fallbacks))))
            :fontSize size :codeSize (+agent-webview-chat--font-size code window 'fixed-pitch)
            :fontWeight (or (alist-get weight '((thin . 100) (ultralight . 200) (extralight . 200)
                                                (light . 300) (medium . 500) (semibold . 600)
                                                (demibold . 600) (bold . 700) (extrabold . 800)
                                                (ultrabold . 800) (black . 900))) 400)
            :fontStyle (if (memq slant '(italic oblique reverse-italic reverse-oblique)) "italic" "normal")
            :lineHeight (webview-canvas-window-line-height window)
            :background (face-background 'default frame t) :foreground (face-foreground 'default frame t)
            :selectionBackground (face-background 'region frame t) :selectionForeground (face-foreground 'region frame t)
            :colorScheme (if (eq (frame-parameter frame 'background-mode) 'light) "light" "dark")))))

(defun +agent-webview-chat--typography (view)
  (let ((metrics (+agent-webview-chat--appearance (+agent-webview-chat-view-transcript view))))
    (unless (equal metrics (+agent-webview-chat-view-typography view))
      (setf (+agent-webview-chat-view-typography view) metrics)
      (webview-canvas-request
       (+agent-webview-chat-view-host view) "chat/appearance" metrics
       (lambda (_ error)
         (when (and error (equal (+agent-webview-chat-view-typography view) metrics))
           (setf (+agent-webview-chat-view-typography view) nil)))))))

(defun +agent-webview-chat--refresh-typography ()
  (setq +agent-webview-chat--appearance-timer nil)
  (dolist (chat +agent-webview-chat--models)
    (dolist (view (+agent-webview-chat-views chat))
      (when-let* ((host (+agent-webview-chat-view-host view))
                  ((webview-canvas-session-ready host))
                  ((webview-canvas-session-visible host)))
        (+agent-webview-chat--typography view)))))

(defun +agent-webview-chat--queue-typography (&rest _)
  "Refresh metrics after the current font and layout changes have settled."
  (unless (timerp +agent-webview-chat--appearance-timer)
    (setq +agent-webview-chat--appearance-timer
          (run-at-time 0 nil #'+agent-webview-chat--refresh-typography))))

(defun +agent-webview-chat--ready (host)
  (with-current-buffer (webview-canvas-session-buffer host)
    (when-let* ((view +agent-webview-chat--view))
      (webview-canvas-request host "chat/visibility" t #'ignore)
      (+agent-webview-chat--typography view)
      (+agent-webview-chat--publish (+agent-webview-chat-view-chat view)))))

(defun +agent-webview-chat--hidden (host)
  (webview-canvas-request host "chat/visibility" :false #'ignore))

(defun +agent-webview-chat--web-focus (host focused)
  "Select HOST's Emacs pane when its WebView takes keyboard focus."
  (when (and focused (not (active-minibuffer-window)) (webview-canvas-session-visible host))
    (with-current-buffer (webview-canvas-session-buffer host)
      (when-let* ((view +agent-webview-chat--view) ((+agent-webview-chat--mounted-p view)))
        (select-window (+agent-webview-chat-view-transcript view))))))

(defun +agent-webview-chat--packet-for-view (packet view)
  (append packet (list :editable (if (+agent-webview-chat-view-editable view) t :false))))

(defun +agent-webview-chat--older (chat _view &optional cursor)
  "Read one history page at CURSOR, or start with the most recent archived text."
  (+agent-webview-chat--archive-rows chat)
  (with-current-buffer (+agent-webview-chat-buffer chat)
    (let* ((archive (+agent-webview-chat-archive chat))
           (size (or (and archive (file-attribute-size (file-attributes archive))) 0))
           (marker (+agent-webview-chat-history-start chat))
           (boundary (or (and marker (marker-position marker)) (point-min)))
           (epoch (+agent-webview-chat-history-epoch chat))
           (end (if cursor (plist-get cursor :archive) size))
           (native (if cursor (plist-get cursor :native) boundary))
           start next-native body)
      (unless (and (or (null cursor) (eql epoch (plist-get cursor :epoch)))
                   (integerp end) (<= 0 end size)
                   (integerp native) (<= (point-min) native boundary))
        (user-error "This transcript page is no longer available"))
      (if (> end 0)
          (progn
            (pcase-setq `(,start . ,body) (+agent-webview-chat--archive-page archive end))
            (setq next-native native))
        (let* ((floor (max (point-min) (- native 8000)))
               (+agent-render--bounded-copy t))
          (setq start 0
                next-native (save-excursion
                              (goto-char floor)
                              (unless (bolp) (forward-line 1))
                              (if (< (point) native) (point) floor))
                body (unless (= native next-native)
                       (agent-shell--buffer-markdown-substring next-native native)))))
      (let ((earlier (or (> start 0) (> next-native (point-min)))))
        (list :body body :earlier (if earlier t :false)
              :cursor (list :archive end :native native :epoch epoch)
              :next (when earlier (list :archive start :native next-native :epoch epoch)))))))

(defun +agent-webview-chat--question (backend id)
  "Read one explicit answer for BACKEND's still-pending question ID."
  (with-current-buffer backend
    (let* ((state agent-shell--state)
           (form (agent-shell-elicitation--get state id)))
      (unless (eq (map-elt form :status) 'pending)
        (user-error "This question is no longer pending"))
      (let ((choice (completing-read (or (map-elt form :message) "Agent question")
                                     '("Answer" "Decline") nil t)))
        (if (equal choice "Decline")
            (agent-shell-elicitation--respond :state state :id id :action 'decline)
          (dolist (field (map-elt form :fields))
            (let* ((key (map-elt field :key))
                   (old-value (map-nested-elt form (list :values key)))
                   (options (mapcar (lambda (entry) (cons (map-elt entry :title) (map-elt entry :value)))
                                    (map-elt field :options)))
                   (prompt (format "%s: " (or (map-elt field :title) key)))
                   (value
                    (pcase (map-elt field :type)
                      ('boolean (equal (completing-read prompt '("Yes" "No") nil t) "Yes"))
                      ('single-select (alist-get (completing-read prompt options nil t) options nil nil #'equal))
                      ('multi-select
                       (mapcar (lambda (label) (alist-get label options nil nil #'equal))
                               (completing-read-multiple prompt options nil t)))
                      (_ (agent-shell-elicitation--read-value :field field :value old-value)))))
              (agent-shell-elicitation--set-values
               state id (agent-shell-elicitation--clearing
                         (agent-shell-elicitation--get state id) key
                         (if (and (eq (map-elt field :type) 'boolean) (not value)) :false value)))))
          (agent-shell-elicitation--submit :state state :id id))))))

(defun +agent-webview-chat--respond (chat id option)
  "Respond to CHAT's pending permission ID with OPTION once."
  (let* ((pending (assoc id (+agent-webview-chat-permissions chat)))
         (backend (+agent-webview-chat-buffer chat))
         (request (and pending (+agent-acp-permission-request backend (cadr pending)))))
    (unless (and request
                 (equal id (map-nested-elt request '(:tool-call :permission-request-id)))
                 (seq-find (lambda (entry) (equal option (map-elt entry :option-id)))
                           (map-elt request :options)))
      (user-error "This approval is no longer available"))
    (setf (+agent-webview-chat-permissions chat)
          (delq pending (+agent-webview-chat-permissions chat)))
    (condition-case err
        (funcall (map-elt request :respond) option)
      (error
       (push pending (+agent-webview-chat-permissions chat))
       (signal (car err) (cdr err))))
    (+agent-webview-chat--publish chat)
    nil))

(defun +agent-webview-chat--popup (view kind position continuation)
  "Open VIEW's native menu for KIND at POSITION and dispatch its selection."
  (let* ((chat (+agent-webview-chat-view-chat view))
         (backend (+agent-webview-chat-buffer chat))
         (host (+agent-webview-chat-view-host view))
         (window (+agent-webview-chat-view-transcript view))
         (refresh (lambda () (when (buffer-live-p backend) (+agent-webview-chat--publish chat))))
         (menu (with-current-buffer backend
                 (pcase kind
                   ("model" (agent-shell--mode-line-model-menu refresh))
                   ("mode" (agent-shell--mode-line-mode-menu refresh))
                   ("effort" (agent-shell--mode-line-thought-level-menu refresh))
                   ("session"
                    (let ((menu (agent-shell--mode-line-combined-menu refresh)))
                      (define-key menu [transcript] '(menu-item "Read transcript" ignore))
                      (define-key menu [queue] '(menu-item "Prompt queue" ignore))
                      (define-key menu [actions] '(menu-item "Session actions…" ignore))
                      (when (map-nested-elt agent-shell--state '(:session :id))
                        (define-key menu [sessionId] '(menu-item "Copy session ID" ignore)))
                      (when (bound-and-true-p +agent-chat--startup-log)
                        (define-key menu [startup] '(menu-item "Startup log" ignore)))
                      (when (agent-shell--select-config-options agent-shell--state)
                        (define-key menu [options] '(menu-item "Agent options…" ignore)))
                      menu))
                   ("directory"
                    (list "Working directory"
                          (append '("Working directory" ("Open in Dired" . "directory"))
                                  (when (and (eq system-type 'darwin) (not (file-remote-p default-directory)))
                                    '(("Show in Finder" . "revealDirectory")))
                                  '(("Copy path" . "copyDirectory")))))
                   ("selection"
                    (list "Selection"
                          (append '("Selection" ("Copy" . "copy"))
                                  (when (+agent-webview-chat-view-editable view)
                                    '(("Quote in prompt" . "quote"))))))
                   ("prompt"
                    '("Prompt" ("Prompt"
                                ("Attach file…" . "attach")
                                ("Paste text or image" . "paste")
                                ("Prompt history…" . "prompts")))))))
         (x (plist-get position :x))
         (y (plist-get position :y))
         (anchor (cond ((not (and (numberp x) (numberp y))) (list '(16 24) window))
                       (host (webview-canvas-popup-position host x y))
                       (t (list (list (round x) (round y)) window))))
         (choice (when menu
                   (when host (webview-canvas-release-focus host))
                   (condition-case nil (x-popup-menu anchor menu) (quit nil)))))
    (pcase choice
      ((or '(transcript) '(queue) '(actions) '(options) '(sessionId) '(startup))
       (funcall continuation (symbol-name (car choice))))
      ((pred stringp) (funcall continuation choice))
      ((and (pred consp) (guard (keymapp menu)))
       (when-let* ((command (lookup-key menu (vconcat choice))) ((commandp command)))
         (with-current-buffer backend
           (when (and (or (equal kind "model") (eq (car choice) 'model))
                      (or (map-elt agent-shell--state :active-requests)
                          (run-hook-with-args-until-success '+agent-acp-busy-functions backend)))
             (user-error "Finish or stop the current turn before changing the model"))
           (call-interactively command)))))))

(defun +agent-webview-chat--action (host params)
  (with-current-buffer (webview-canvas-session-buffer host)
    (let* ((view +agent-webview-chat--view)
           (chat (+agent-webview-chat-view-chat view))
           (backend (+agent-webview-chat-buffer chat)))
      (pcase (plist-get params :action)
        ("focus" (+agent-webview-chat--select-input view) nil)
        ("popup"
         (select-window (+agent-webview-chat-view-transcript view))
         (+agent-webview-chat--popup
          view (plist-get params :name) params
          (lambda (choice)
            (+agent-webview-chat--action
             host (cond ((equal choice "transcript") '(:action "native"))
                        ((equal choice "actions") '(:action "command" :name "menu"))
                        ((member choice '("copy" "quote"))
                         (list :action choice :text (plist-get params :text)))
                        (t (list :action "command" :name choice))))))
         (+agent-webview-chat--publish chat)
         nil)
        ("command"
         (let* ((name (plist-get params :name))
                (configuration
                 (alist-get name '(("model" . agent-shell-set-session-model)
                                   ("mode" . agent-shell-set-session-mode)
                                   ("effort" . agent-shell-set-session-thought-level)
                                   ("options" . agent-shell-set-session-config-option))
                            nil nil #'equal)))
           (select-window (+agent-webview-chat-view-transcript view))
           (cond
            (configuration
             (with-current-buffer backend
               (funcall configuration (lambda (&rest _) (+agent-webview-chat--publish chat)))))
            ((member name '("send" "queuePrompt" "paste" "prompts" "attach"))
             (+agent-webview-chat--select-input view)
             (call-interactively
              (alist-get name '(("send" . +agent-webview-chat-submit)
                                ("queuePrompt" . +agent-webview-chat-submit-queued)
                                ("paste" . +agent-webview-chat-paste)
                                ("prompts" . +agent-webview-chat-search-prompts)
                                ("attach" . +agent-webview-chat-attach-file))
                         nil nil #'equal)))
            ((equal name "menu") (call-interactively #'+agent-session-menu))
            ((equal name "queue") (+agent/queue backend))
            ((equal name "stop") (+agent-acp-stop backend))
            ((equal name "directory") (dired (buffer-local-value 'default-directory backend)))
            ((equal name "copyDirectory") (kill-new (buffer-local-value 'default-directory backend)))
            ((equal name "revealDirectory")
             (let ((directory (buffer-local-value 'default-directory backend)))
               (when (and (eq system-type 'darwin) (not (file-remote-p directory)))
                 (+macos-reveal (directory-file-name directory)))))
            ((equal name "sessionId")
             (with-current-buffer backend (call-interactively #'agent-shell-copy-session-id)))
            ((equal name "startup")
             (let ((entries (buffer-local-value '+agent-chat--startup-log backend)))
               (with-help-window "*Agent Shell startup*"
                 (dolist (entry (reverse entries))
                   (princ (format "%s\n%s\n\n" (cadr entry) (cddr entry)))))))
            (t (user-error "Unknown session option")))
           nil))
        ("copy"
         (when-let* ((text (plist-get params :text)) ((stringp text)) ((not (string-empty-p text))))
           (kill-new text))
         nil)
        ("quote"
         (+agent-webview-chat--select-input view)
         (when-let* ((text (plist-get params :text)) ((stringp text)) ((not (string-blank-p text))))
           (goto-char (point-max))
           (unless (bolp) (insert "\n"))
           (insert (mapconcat (lambda (line) (concat "> " line)) (split-string text "\n") "\n") "\n"))
         nil)
        ("question" (+agent-webview-chat--question backend (plist-get params :id)))
        ("history" (+agent-webview-chat--older chat view (plist-get params :cursor)))
        ("permission"
         (+agent-webview-chat--respond chat (plist-get params :id) (plist-get params :option)))
        ("tool"
         (when-let* ((row (seq-find (lambda (row) (eql (plist-get row :id) (plist-get params :id)))
                                   (+agent-webview-chat-rows chat)))
                     (detail (plist-get row :detail)))
           (list :output (plist-get detail :output) :command (plist-get detail :command)
                 :paths (plist-get detail :paths)
                 :diff (when-let* ((diffs (plist-get detail :diffs)))
                         (with-current-buffer backend
                           (+agent-webview-chat--text (agent-shell--format-diffs-as-text diffs) 8000))))))
        ("image" (+agent-webview-chat--image-data chat (plist-get params :url)))
        ("native"
         ;; Preview the authoritative transcript without routing its buffer
         ;; through the chat presentation controller again.
         (let ((preview (get-buffer-create "*Agent transcript*"))
               (text (with-current-buffer backend
                       (+agent-render-flush)
                       (agent-shell--buffer-markdown-substring
                        (point-min) (+agent-webview-chat--transcript-end)))))
           (with-current-buffer preview
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert text)
               (goto-char (point-max))
               (view-mode 1)))
           (pop-to-buffer preview)
           nil))
        ("link"
         (let ((link (plist-get params :url)))
           (unless (stringp link) (user-error "Invalid transcript link"))
           (if (string-match-p "\\`\\(?:https?\\|mailto\\):" link)
               (browse-url link)
             (with-current-buffer backend (agent-shell-markdown--open-link link)))
           nil))
        (_ (user-error "Unknown chat action"))))))

(defun +agent-webview-chat--state (host _params)
  "Return the current transcript projection to a view resuming live follow."
  (with-current-buffer (webview-canvas-session-buffer host)
    (let* ((view +agent-webview-chat--view)
           (chat (+agent-webview-chat-view-chat view)))
      ;; Seal the snapshot's row revisions before showing them to the page.
      (when (timerp (+agent-webview-chat-timer chat))
        (cl-incf (+agent-webview-chat-revision chat)))
      (+agent-webview-chat--packet-for-view (+agent-webview-chat--packet chat) view))))

(defun +agent-webview-chat--agent-changed (backend)
  "Coalesce usage and header updates already reported for BACKEND."
  (when (buffer-live-p backend)
    (when-let* ((chat (buffer-local-value '+agent-webview-chat--model backend)))
      (+agent-webview-chat--schedule chat nil))))

(defun +agent-webview-chat--attach (backend)
  (with-current-buffer backend
    (or +agent-webview-chat--model
        (let ((chat (+agent-webview-chat--make
                     :buffer backend :status (cond ((+agent-acp-busy-p backend) "Running")
                                                   ((agent-shell-initialized-p) "Ready")
                                                   (t "Connecting")))))
          (+agent-webview-chat--restore chat)
          (setf (+agent-webview-chat-subscription chat)
                (+agent-acp-subscribe :buffer backend
                                      :callback (lambda (event) (+agent-webview-chat--event chat event))))
          (dolist (id (map-keys (map-elt agent-shell--state :tool-calls)))
            (+agent-webview-chat--permission chat id))
          (setq +agent-webview-chat--model chat
                +agent-render--projected-prose t)
          (push chat +agent-webview-chat--models)
          (add-hook '+agent-acp-changed-functions #'+agent-webview-chat--agent-changed)
          (add-hook 'after-load-theme-hook #'+agent-webview-chat--theme)
          (add-hook 'after-setting-font-hook #'+agent-webview-chat--queue-typography)
          (add-hook 'aaron-font-applied-hook #'+agent-webview-chat--queue-typography)
          chat))))

(defun +agent-webview-chat--theme (&rest _)
  "Refresh the palette of open WebView chats."
  (+agent-webview-chat--queue-typography)
  (dolist (chat +agent-webview-chat--models)
    (+agent-webview-chat--publish chat)))

(defvar-keymap +agent-webview-chat-draft-mode-map
  :parent text-mode-map
  "RET" #'+agent-webview-chat-return
  "<return>" #'+agent-webview-chat-return
  "S-<return>" #'agent-shell-list-edit-newline
  "C-j" #'agent-shell-list-edit-newline
  "<tab>" #'+agent-webview-chat-tab
  "<up>" #'+agent-webview-chat-previous-line
  "<down>" #'+agent-webview-chat-next-line
  "M-RET" #'+agent-webview-chat-submit
  "M-<return>" #'+agent-webview-chat-submit
  "M-S-RET" #'+agent-webview-chat-submit-queued
  "M-S-<return>" #'+agent-webview-chat-submit-queued
  "M-p" #'+agent-webview-chat-previous-prompt
  "M-n" #'+agent-webview-chat-next-prompt
  "M-r" #'+agent-webview-chat-search-prompts
  "C-v" #'+agent-webview-chat-paste
  "M-v" #'+agent-webview-chat-paste
  "s-v" #'+agent-webview-chat-paste
  "<paste>" #'+agent-webview-chat-paste
  "C-c C-a" #'+agent-webview-chat-review-request
  "C-c C-c" #'+agent-webview-chat-stop
  "C-c C-k" #'+agent-webview-chat-close-view
  "s-c" #'+agent-webview-chat-copy
  "M-c" #'+agent-webview-chat-copy)

(defvar-keymap +agent-webview-chat-transcript-map
  "?" #'+agent-session-menu
  "q" #'+agent-acp-hide
  "C-c C-a" #'+agent-webview-chat-review-request
  "C-c C-k" #'+agent-webview-chat-close-view
  "C-c C-c" #'+agent-webview-chat-stop
  "s-c" #'+agent-webview-chat-copy
  "M-c" #'+agent-webview-chat-copy)

(defvar +agent-webview-chat--actions-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("C-c C-e" . +agent-acp-focus-input)
                       ("C-c C-o" . +agent-acp-hide)
                       ("C-c C-l" . +agent-acp-session-manager)
                       ("C-c C-z" . +agent-session-menu)
                       ("C-c C-n" . +agent-acp-next-session)
                       ("C-c C-p" . +agent-acp-previous-session)))
      (keymap-set map (car binding) (cdr binding)))
    (dolist (binding '(("C-c C-v" . agent-shell-set-session-model)
                       ("C-c C-m" . agent-shell-set-session-mode)
                       ("C-c C-s" . agent-shell-set-session-config-option)
                       ("C-c C-t" . agent-shell-set-session-thought-level)
                       ("C-<tab>" . agent-shell-cycle-session-mode)))
      (let ((command (cdr binding)))
        (keymap-set map (car binding)
                    (lambda ()
                      (interactive)
                      (with-current-buffer (+agent-acp-command-buffer)
                        (call-interactively command))))))
    map)
  "Agent Shell actions shared by the transcript and the native draft.")

(defun +agent-webview-chat-toggle-keys ()
  "Toggle between Aaron and Codex keys for the current WebView chat."
  (interactive)
  (unless +agent-webview-chat--draft-owner
    (user-error "No WebView chat input in this window"))
  (let* ((chat +agent-webview-chat--draft-owner)
         (codex (not (+agent-webview-chat-codex-keys chat))))
    (setf (+agent-webview-chat-codex-keys chat) codex)
    (+agent-webview-chat--publish chat)
    (message "Agent Shell keys: %s" (if codex "Codex" "Aaron"))))

(defun +agent-webview-chat-return ()
  "Use the active editing profile's Return command."
  (interactive)
  (if (+agent-webview-chat-codex-keys +agent-webview-chat--draft-owner)
      (+agent-webview-chat-submit)
    (agent-shell-list-edit-newline)))

(defun +agent-webview-chat-tab ()
  "Queue from a Codex draft only when a real GUI Tab is available."
  (interactive)
  (if (and (+agent-webview-chat-codex-keys +agent-webview-chat--draft-owner)
           (eq last-command-event 'tab)
           (or (not (bound-and-true-p evil-local-mode)) (eq evil-state 'insert))
           (not (bound-and-true-p completion-in-region-mode))
           (not (save-excursion
                  (let ((at (point))) (back-to-indentation) (<= at (point)))))
           (+agent-acp-busy-p (+agent-webview-chat-buffer +agent-webview-chat--draft-owner)))
      (+agent-webview-chat-submit t)
    (indent-for-tab-command)))

(defun +agent-webview-chat--prompts ()
  "Return the native history for the current draft."
  (with-current-buffer (+agent-webview-chat-buffer +agent-webview-chat--draft-owner)
    (when (ring-p comint-input-ring) (ring-elements comint-input-ring))))

(defun +agent-webview-chat--recall (direction)
  "Move through prompt history by DIRECTION and preserve the unsent draft."
  (let* ((prompts (or (plist-get +agent-webview-chat--recall :prompts)
                      (+agent-webview-chat--prompts)))
         (index (min (1- (length prompts))
                     (max -1 (+ direction (or (plist-get +agent-webview-chat--recall :index) -1)))))
         (draft (or (plist-get +agent-webview-chat--recall :draft) (buffer-string))))
    (when prompts
      (replace-region-contents
       (point-min) (point-max)
       (lambda () (if (< index 0) draft (nth index prompts))))
      (goto-char (point-max))
      (setq +agent-webview-chat--recall (and (>= index 0) (list :index index :prompts prompts :draft draft))))))

(defun +agent-webview-chat-previous-prompt ()
  (interactive)
  (+agent-webview-chat--recall 1))

(defun +agent-webview-chat-next-prompt ()
  (interactive)
  (+agent-webview-chat--recall -1))

(defun +agent-webview-chat--move-line (direction)
  "Move through the draft, or recall history at its edge in Codex mode."
  (if (and (+agent-webview-chat-codex-keys +agent-webview-chat--draft-owner)
           (or (not (bound-and-true-p evil-local-mode)) (eq evil-state 'insert))
           (not (or (use-region-p) (bound-and-true-p completion-in-region-mode)))
           (or (and (< direction 0) (= (point) (point-min)))
               (and +agent-webview-chat--recall (= (point) (point-max)))))
      (+agent-webview-chat--recall (- direction))
    (line-move direction t)))

(defun +agent-webview-chat-previous-line ()
  (interactive)
  (+agent-webview-chat--move-line -1))

(defun +agent-webview-chat-next-line ()
  (interactive)
  (+agent-webview-chat--move-line 1))

(defun +agent-webview-chat-search-prompts ()
  (interactive)
  (let ((prompt (completing-read "Prompt history: " (+agent-webview-chat--prompts) nil t)))
    (unless (string-empty-p prompt)
      (setq +agent-webview-chat--recall nil)
      (replace-region-contents (point-min) (point-max) (lambda () prompt))
      (goto-char (point-max)))))

(defun +agent-webview-chat-paste ()
  "Paste text or the current clipboard image using the native session route."
  (interactive "*")
  (if (eq (+agent-shell--clipboard-kind
           (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))) 'image)
      (+agent-webview-chat--insert-file
       (with-current-buffer (+agent-webview-chat-buffer +agent-webview-chat--draft-owner)
         (agent-shell--save-clipboard-image :destination-dir (agent-shell--dot-subdir "screenshots"))))
    (call-interactively #'clipboard-yank)))

(defun +agent-webview-chat-attach-file (file)
  "Insert FILE as Agent Shell context."
  (interactive (list (read-file-name "Attach file: " nil nil t)))
  (+agent-webview-chat--insert-file file))

(defun +agent-webview-chat--insert-file (file)
  (when file
    (let* ((chat +agent-webview-chat--draft-owner)
           (context (with-current-buffer (+agent-webview-chat-buffer chat)
                      (agent-shell--get-files-context :files (list file)))))
      (insert context)
      (when (image-type-from-file-name file)
        (push (list :path file :label (file-name-nondirectory file) :context context)
              (+agent-webview-chat-attachments chat)))
      (+agent-webview-chat--publish chat))))

(defun +agent-webview-chat--prune-attachments (&rest _)
  "Remove previews whose file references have been deleted from the draft."
  (let* ((chat +agent-webview-chat--draft-owner)
         (previous (+agent-webview-chat-attachments chat)))
    (when previous
      (let* ((draft (buffer-substring-no-properties (point-min) (point-max)))
             (remaining (seq-filter (lambda (item) (string-search (plist-get item :context) draft))
                                    previous)))
        (unless (equal remaining previous)
          (setf (+agent-webview-chat-attachments chat) remaining)
          (+agent-webview-chat--publish chat))))))

(defun +agent-webview-chat--image-file (chat url)
  "Resolve URL in CHAT to a file readable by the local WebView host."
  (when (stringp url)
    (with-current-buffer (+agent-webview-chat-buffer chat)
      (let ((network (string-match-p "\\`https?://" url)))
        (when (or (not network) (bound-and-true-p +agent-shell-fetch-remote-images))
          (when-let* ((file (agent-shell-markdown--resolve-image-url
                            url :allow-bare-relative t
                            :image-cache-directory (and network (agent-shell--dot-subdir "images"))))
                      (file (file-truename file))
                      (attrs (file-attributes file))
                      ((null (file-attribute-type attrs)))
                      ((<= (file-attribute-size attrs) (* 24 1024 1024))))
            (when-let* ((local (if (file-remote-p file)
                                   (or (cdr (assoc file (+agent-webview-chat-image-files chat)))
                                       (when-let* ((copy (file-local-copy file)))
                                         (push (cons file copy) (+agent-webview-chat-image-files chat))
                                         copy))
                                 file)))
              (or (and (string-equal-ignore-case (or (file-name-extension file) "") "svg")
                       (+agent-webview-chat--svg-preview chat file local))
                  local))))))))

(defun +agent-webview-chat--image-data (chat url)
  "Return a raster image resolved by CHAT as a WebView data URL."
  (when-let* ((file (+agent-webview-chat--image-file chat url))
              (mime (or (mailcap-file-name-to-mime-type file)
                        (and (string-equal-ignore-case (or (file-name-extension file) "") "avif")
                             "image/avif")))
              ((member mime '("image/png" "image/jpeg" "image/gif" "image/webp" "image/avif"))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (concat "data:" mime ";base64," (base64-encode-string (buffer-string) t)))))

(defun +agent-webview-chat--svg-preview (chat file local)
  "Rasterize FILE from its LOCAL copy when librsvg is available."
  (let ((key (cons 'svg file)))
    (or (cdr (assoc key (+agent-webview-chat-image-files chat)))
        (when-let* ((converter (executable-find "rsvg-convert")))
          (let ((output (make-temp-file "agent-chat-image-" nil ".png"))
                (default-directory temporary-file-directory)
                success)
            (unwind-protect
                (when (eq 0 (call-process converter nil nil nil
                                          "-a" "-w" "1600" "-h" "1600" "-o" output local))
                  (push (cons key output) (+agent-webview-chat-image-files chat))
                  (setq success t)
                  output)
              (unless success (delete-file output))))))))

(define-derived-mode +agent-webview-chat-draft-mode text-mode "Agent Chat"
  "Edit the native Agent Shell prompt below the WebView transcript."
  (setq-local mode-line-format nil
              header-line-format nil
              font-lock-global-modes nil
              tab-line-format nil
              display-line-numbers nil
              left-margin-width 0
              right-margin-width 0
              left-fringe-width 0
              right-fringe-width 0
              vertical-scroll-bar nil
              horizontal-scroll-bar nil
              line-prefix (propertize " " 'display '(space :width (16)))
              wrap-prefix line-prefix
              truncate-lines nil))

(put '+agent-webview-chat-draft-mode 'tab-line-exclude t)
(put '+agent-webview-chat-draft-mode '+languagetool-inhibit-auto t)

(with-eval-after-load 'evil
  (evil-set-initial-state '+agent-webview-chat-draft-mode 'insert))

(defun +agent-webview-chat--narrow-draft (chat &optional buffer)
  "Restrict each editable presentation of CHAT to the native input.
BUFFER, when supplied, is a composer being initialized."
  (let ((start (with-current-buffer (+agent-webview-chat-buffer chat)
                 (or (agent-shell--prompt-input-start) (point-max)))))
    (let ((buffer (or buffer (buffer-local-value '+agent-webview-chat--composer
                                                (+agent-webview-chat-buffer chat)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (/= (point-min) start)
            (widen)
            (narrow-to-region start (point-max))))))))

(defun +agent-webview-chat--make-composer (chat name)
  "Create CHAT's presentation NAME over the shared native prompt text."
  (let* ((backend (+agent-webview-chat-buffer chat))
         (buffer (make-indirect-buffer backend (generate-new-buffer-name name))))
    (with-current-buffer buffer
      (+agent-webview-chat-draft-mode)
      (use-local-map (make-composed-keymap
                      (list +agent-webview-chat-draft-mode-map
                            +agent-webview-chat--actions-map)))
      (setq-local +agent-webview-chat--draft-owner chat
                  +agent-view-session-buffer backend
                  +buffer-end-function #'+agent-acp-close
                  +buffer-hide-function #'+agent-acp-hide
                  default-directory (buffer-local-value 'default-directory backend)
                  agent-shell-completion--shell-buffer backend)
      (add-hook 'after-change-functions #'+agent-webview-chat--prune-attachments nil t)
      (add-hook 'text-scale-mode-hook #'+agent-webview-chat--queue-typography nil t)
      (add-hook 'window-buffer-change-functions #'+agent-webview-chat--composer-window-changed nil t)
      (agent-shell-completion-mode 1)
      (+agent-webview-chat--narrow-draft chat buffer)
      (goto-char (point-max)))
    buffer))

(defun +agent-webview-chat--composer-for-chat (chat name)
  "Return the editable presentation of CHAT, shared by its Emacs windows."
  (with-current-buffer (+agent-webview-chat-buffer chat)
    (unless (buffer-live-p +agent-webview-chat--composer)
      (setq +agent-webview-chat--composer (+agent-webview-chat--make-composer chat name)))
    (with-current-buffer +agent-webview-chat--composer
      (setq +agent-webview-chat--draft-owner chat)
      (+agent-webview-chat--narrow-draft chat (current-buffer))
      (current-buffer))))

(defun +agent-webview-chat--kill-composer (kill &optional buffer-or-name)
  "End the actual Agent Shell session when KILL targets its presentation."
  (let* ((buffer (get-buffer (or buffer-or-name (current-buffer))))
         (backend (and (buffer-live-p buffer)
                       (buffer-local-value '+agent-view-session-buffer buffer))))
    (if (and (buffer-live-p backend)
             (not (eq backend +agent-acp--killing-buffer))
             (with-current-buffer buffer (derived-mode-p '+agent-webview-chat-draft-mode)))
        (+agent-acp-close backend)
      (funcall kill buffer-or-name))))

(unless (advice-member-p #'+agent-webview-chat--kill-composer 'kill-buffer)
  (advice-add 'kill-buffer :around #'+agent-webview-chat--kill-composer '((depth . -90))))

(defun +agent-webview-chat-review-request ()
  "Choose a pending permission or question for the current WebView chat."
  (interactive)
  (+agent-webview-chat-focus-input)
  (unless +agent-webview-chat--draft-owner
    (user-error "No WebView chat in this window"))
  (let* ((chat +agent-webview-chat--draft-owner)
         (backend (+agent-webview-chat-buffer chat))
         (permissions
          (cl-loop for (id _tool-id . request) in (reverse (+agent-webview-chat-permissions chat))
                   collect (cons (format "Approval %s · %s" id (map-nested-elt request '(:tool-call :title)))
                                 (list id request))))
         (questions
          (with-current-buffer backend
            (cl-loop for (id . form) in (map-pairs (map-elt agent-shell--state :elicitations))
                     when (eq (map-elt form :status) 'pending)
                     collect (cons (format "Question %s · %s" id (or (map-elt form :message) "Input requested"))
                                   (list id)))))
         (choices (append permissions questions)))
    (unless choices (user-error "No pending Agent Shell requests"))
    (let* ((label (completing-read "Agent request: " choices nil t))
           (entry (or (assoc label choices) (user-error "Select an Agent Shell request")))
           (id (cadr entry))
           (request (caddr entry)))
      (if request
          (let* ((options (mapcar (lambda (option)
                                    (cons (map-elt option :name) (map-elt option :option-id)))
                                  (map-elt request :options)))
                 (choice (completing-read "Decision: " options nil t)))
            (+agent-webview-chat--respond chat id (alist-get choice options nil nil #'equal)))
        (+agent-webview-chat--question backend id)))))

(defun +agent-webview-chat-submit (&optional queued)
  "Submit the current native prompt, using the queue chord when QUEUED."
  (interactive)
  (let* ((chat +agent-webview-chat--draft-owner)
         (backend (+agent-webview-chat-buffer chat)))
    (when (and (not queued)
               (or (+agent-webview-chat-permissions chat)
                   (with-current-buffer backend (+agent-acp--pending-elicitation agent-shell--state))))
      (user-error "Review the pending request with C-c C-a"))
    (with-current-buffer backend
      (goto-char (point-max))
      (if queued (agent-shell-submit-override) (agent-shell-submit)))
    (setq +agent-webview-chat--recall nil)
    (+agent-webview-chat--narrow-draft chat)
    (when (+agent-webview-chat-views chat) (+agent-webview-chat--publish chat))))

(defun +agent-webview-chat-submit-queued ()
  (interactive)
  (+agent-webview-chat-submit t))

(defun +agent-webview-chat-stop ()
  (interactive)
  (+agent-acp-stop (+agent-acp-command-buffer)))

(defun +agent-webview-chat--release-view (view)
  "Detach VIEW from its conversation."
  (let* ((chat (+agent-webview-chat-view-chat view))
         (window (+agent-webview-chat-view-transcript view)))
    (when (memq view (+agent-webview-chat-views chat))
      (setf (+agent-webview-chat-views chat) (delq view (+agent-webview-chat-views chat)))
      (when (and (window-live-p window) (eq view (window-parameter window '+agent-webview-chat-view)))
        (set-window-parameter window '+agent-webview-chat-view nil))
      (unless (+agent-webview-chat-views chat)
        (+agent-webview-chat--close chat)))))

(defun +agent-webview-chat-close-view ()
  (interactive)
  (+agent-acp-hide))

(defun +agent-webview-chat-copy ()
  "Copy from the prompt region or the WebView transcript selection."
  (interactive)
  (if (use-region-p)
      (call-interactively #'kill-ring-save)
    (when-let* ((view (+agent-webview-chat--view-in-window (selected-window)))
                (host (+agent-webview-chat-view-host view)))
      (webview-canvas-request host "chat/selection" nil
                             (lambda (value error)
                               (when (and (not error) (stringp value) (not (string-empty-p value)))
                                 (kill-new value)))))))

(defun +agent-webview-chat--mounted-p (view)
  "Return non-nil while VIEW owns its presentation window."
  (let ((window (+agent-webview-chat-view-transcript view))
        (host (+agent-webview-chat-view-host view)))
    (and host (window-live-p window)
         (eq (window-buffer window) (webview-canvas-visible-buffer host)))))

(defun +agent-webview-chat--view-in-window (window)
  (let ((view (window-parameter window '+agent-webview-chat-view)))
    (and view (eq window (+agent-webview-chat-view-transcript view))
         (+agent-webview-chat--mounted-p view) view)))

(defun +agent-webview-chat--presentation-chat (buffer)
  (or (buffer-local-value '+agent-webview-chat--draft-owner buffer)
      (when-let* ((view (buffer-local-value '+agent-webview-chat--view buffer)))
        (+agent-webview-chat-view-chat view))))

(defun +agent-webview-chat--composer-window-changed (window)
  (unless (+agent-webview-chat--view-in-window window)
    (+agent-webview-chat--queue-window-reconciliation)))

(defun +agent-webview-chat--reconcile-windows ()
  "Mount copied presentations before releasing displaced WebView views."
  (setq +agent-webview-chat--windows-timer nil)
  (dolist (frame (frame-list))
    (dolist (window (window-list frame 'nomini))
      (when-let* ((buffer (window-buffer window))
                  (chat (+agent-webview-chat--presentation-chat buffer))
                  ((not (+agent-webview-chat--view-in-window window)))
                  (backend (+agent-webview-chat-buffer chat))
                  ((buffer-live-p backend)))
        (save-selected-window
          (+agent-view--record window buffer (+agent-view-origin-window window))
          (if-let* ((view (seq-find
                           (lambda (candidate)
                             (and (+agent-webview-chat-view-host candidate)
                                  (not (+agent-webview-chat--mounted-p candidate))
                                  (eq (not (window-parameter window 'aaron-ui-preview))
                                      (+agent-webview-chat-view-editable candidate))
                                  (eq buffer (webview-canvas-visible-buffer
                                              (+agent-webview-chat-view-host candidate)))))
                           (+agent-webview-chat-views chat))))
              (let ((previous (+agent-webview-chat-view-transcript view)))
                (when (and (window-live-p previous)
                           (eq view (window-parameter previous '+agent-webview-chat-view)))
                  (set-window-parameter previous '+agent-webview-chat-view nil))
                (setf (+agent-webview-chat-view-transcript view) window)
                (set-window-parameter window '+agent-webview-chat-view view)
                (webview-canvas-set-window (+agent-webview-chat-view-host view) window)
                (+agent-webview-chat--queue-typography))
            (+agent-view-present backend window))))))
  (dolist (chat (copy-sequence +agent-webview-chat--models))
    (dolist (view (copy-sequence (+agent-webview-chat-views chat)))
      (when-let* ((host (+agent-webview-chat-view-host view))
                  ((not (+agent-webview-chat--mounted-p view))))
        (webview-canvas-close host)))))

(defun +agent-webview-chat--windows (frame)
  "Schedule reconciliation when FRAME shows a copied or displaced view."
  (when (or (seq-some (lambda (window)
                       (and (+agent-webview-chat--presentation-chat (window-buffer window))
                            (not (+agent-webview-chat--view-in-window window))))
                     (window-list frame 'nomini))
            (seq-some (lambda (chat)
                       (seq-some (lambda (view)
                                   (and (+agent-webview-chat-view-host view)
                                        (not (+agent-webview-chat--mounted-p view))))
                                 (+agent-webview-chat-views chat)))
                     +agent-webview-chat--models))
    (+agent-webview-chat--queue-window-reconciliation)))

(defun +agent-webview-chat--frame-deleted (frame)
  "Release presentations after FRAME finishes closing."
  (when (seq-some (lambda (window) (window-parameter window '+agent-webview-chat-view))
                  (window-list frame 'nomini))
    (+agent-webview-chat--queue-window-reconciliation)))

(defun +agent-webview-chat--queue-window-reconciliation ()
  (unless +agent-webview-chat--windows-timer
    (setq +agent-webview-chat--windows-timer
          (run-at-time 0 nil #'+agent-webview-chat--reconcile-windows))))

(defun +agent-webview-chat-focus-input ()
  "Focus the composer in the current WebView pane."
  (when-let* ((view (+agent-webview-chat--view-in-window (selected-window)))
              ((+agent-webview-chat-view-editable view)))
    (+agent-webview-chat--select-input view)))

(defun +agent-webview-chat--select-input (view)
  (when (+agent-webview-chat--mounted-p view)
    (if (+agent-webview-chat-view-editable view)
        (progn
          (webview-canvas-release-focus (+agent-webview-chat-view-host view))
          (select-window (+agent-webview-chat-view-transcript view))
          (set-buffer (window-buffer))
          (when (bound-and-true-p evil-local-mode) (evil-insert-state))
          t)
      (let ((backend (+agent-webview-chat-buffer (+agent-webview-chat-view-chat view))))
        (+agent-acp-focus-input backend)))))

(define-derived-mode +agent-webview-chat-transcript-mode special-mode "Agent Transcript")

;;;###autoload
(defun +agent-webview-chat-open (&optional backend window)
  "Open the Cocoa WebView chat for BACKEND in WINDOW."
  (interactive)
  (let* ((backend (+agent-acp-command-buffer backend))
         (window (or window (selected-window)))
         (current (window-parameter window '+agent-webview-chat-view)))
    (unless (and (fboundp 'webview-canvas-available-p)
                 (webview-canvas-available-p (window-frame window)))
      (user-error "The WebView Canvas backend is unavailable"))
    (if (and current (+agent-webview-chat--mounted-p current)
             (eq window (+agent-webview-chat-view-transcript current))
             (eq backend (+agent-webview-chat-buffer (+agent-webview-chat-view-chat current))))
        (webview-canvas-visible-buffer (+agent-webview-chat-view-host current))
      (let* ((editable (not (window-parameter window 'aaron-ui-preview)))
             (record (window-parameter window '+agent-view))
             (previous (window-buffer window))
             (dedicated (window-dedicated-p window))
             (chat (+agent-webview-chat--attach backend))
             (view (+agent-webview-chat--make-view :chat chat :transcript window :editable editable))
             (name (format "*WebView Chat · %s*" (string-trim (buffer-name backend) "\\*" "\\*")))
             (composer (and editable (+agent-webview-chat--composer-for-chat chat name)))
             result)
        (push view (+agent-webview-chat-views chat))
        (unwind-protect
            (let* ((host (webview-canvas-open
                          (+agent-webview-chat--html)
                          :name (if editable (concat " " name) name)
                          :methods '(("chat/action" . +agent-webview-chat--action)
                                     ("chat/state" . +agent-webview-chat--state))
                          :display-function
                          (lambda (buffer)
                            (unless (eq (window-buffer window) (or composer buffer))
                              (set-window-dedicated-p window nil)
                              (set-window-buffer window (or composer buffer)))
                            (with-current-buffer buffer
                              (setq-local +agent-view-session-buffer backend
                                          +agent-webview-chat--view view
                                          default-directory
                                          (buffer-local-value 'default-directory backend))
                              (unless editable
                                (add-hook 'text-scale-mode-hook #'+agent-webview-chat--queue-typography nil t)
                                (use-local-map
                                 (make-composed-keymap
                                  (list +agent-webview-chat-transcript-map
                                        +agent-webview-chat--actions-map)
                                  (current-local-map))))
                              (add-hook 'kill-buffer-hook
                                        (lambda () (+agent-webview-chat--release-view view)) nil t)))
                          :mode #'+agent-webview-chat-transcript-mode
                          :on-ready #'+agent-webview-chat--ready :on-visible #'+agent-webview-chat--ready
                          :on-hidden #'+agent-webview-chat--hidden
                          :on-focus #'+agent-webview-chat--web-focus
                          :on-error
                          (lambda (session status)
                            (message "Agent Shell WebView: %s" status)
                            (let ((window (+agent-webview-chat-view-transcript view)))
                              (when (and (buffer-live-p backend) (window-live-p window)
                                         (eq (window-buffer window) (webview-canvas-visible-buffer session)))
                                (+agent-view--native-chat backend window)))
                            (webview-canvas-close session))
                          :window window :rows (and editable 3) :presentation-buffer composer)))
              (setf (+agent-webview-chat-view-host view) host)
              (set-window-parameter window '+agent-webview-chat-view view)
              (when record
                (set-window-parameter window '+agent-view
                                      (plist-put (copy-sequence record) :buffer (window-buffer window))))
              (add-hook 'window-buffer-change-functions #'+agent-webview-chat--windows)
              (add-hook 'window-state-change-functions #'+agent-webview-chat--windows)
              (add-hook 'delete-frame-functions #'+agent-webview-chat--frame-deleted)
              (setq result (webview-canvas-visible-buffer host))
              (when-let* ((current)
                          ((eq window (+agent-webview-chat-view-transcript current)))
                          (old-host (+agent-webview-chat-view-host current)))
                (if (get-buffer-window (webview-canvas-visible-buffer old-host) t)
                    (+agent-webview-chat--queue-window-reconciliation)
                  (webview-canvas-close old-host))))
          (when (window-live-p window)
            (when (and (not result) (buffer-live-p previous))
              (set-window-buffer window previous))
            (set-window-dedicated-p window dedicated))
          (unless result
            (+agent-webview-chat--release-view view)))
        result))))

(defun +agent-webview-chat--close (chat)
  "Release CHAT's presentation resources."
  (dolist (view (copy-sequence (+agent-webview-chat-views chat)))
    (when-let* ((host (+agent-webview-chat-view-host view)))
      (webview-canvas-close host)))
  (when (timerp (+agent-webview-chat-timer chat))
    (cancel-timer (+agent-webview-chat-timer chat)))
  (setf (+agent-webview-chat-timer chat) nil)
  (when-let* ((start (+agent-webview-chat-history-start chat)))
    (set-marker start nil))
  (when (+agent-webview-chat-subscription chat)
    (+agent-acp-unsubscribe :buffer (+agent-webview-chat-buffer chat)
                            :subscription (+agent-webview-chat-subscription chat))
    (setf (+agent-webview-chat-subscription chat) nil))
  (dolist (entry (+agent-webview-chat-image-files chat))
    (ignore-errors (delete-file (cdr entry))))
  (when-let* ((archive (+agent-webview-chat-archive chat)))
    (ignore-errors (delete-file archive)))
  (setq +agent-webview-chat--models (delq chat +agent-webview-chat--models))
  (unless +agent-webview-chat--models
    (remove-hook '+agent-acp-changed-functions #'+agent-webview-chat--agent-changed)
    (when (timerp +agent-webview-chat--windows-timer)
      (cancel-timer +agent-webview-chat--windows-timer)
      (setq +agent-webview-chat--windows-timer nil))
    (remove-hook 'after-load-theme-hook #'+agent-webview-chat--theme)
    (when (timerp +agent-webview-chat--appearance-timer)
      (cancel-timer +agent-webview-chat--appearance-timer)
      (setq +agent-webview-chat--appearance-timer nil))
    (remove-hook 'after-setting-font-hook #'+agent-webview-chat--queue-typography)
    (remove-hook 'aaron-font-applied-hook #'+agent-webview-chat--queue-typography)
    (remove-hook 'window-buffer-change-functions #'+agent-webview-chat--windows)
    (remove-hook 'window-state-change-functions #'+agent-webview-chat--windows)
    (remove-hook 'delete-frame-functions #'+agent-webview-chat--frame-deleted))
  (when (buffer-live-p (+agent-webview-chat-buffer chat))
    (with-current-buffer (+agent-webview-chat-buffer chat)
      (when (eq +agent-webview-chat--model chat)
        (setq +agent-webview-chat--model nil
              +agent-render--projected-prose nil)
        ;; Closing the final view returns ownership of pending output to the shell.
        (agent-shell--flush-stream-render agent-shell--state)))))

(provide 'tools/agent/chat-webview)
;;; tools/agent/chat-webview.el ends here
