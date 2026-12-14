;;; tools/agent/chat-flutter.el --- Flutter Agent Shell chat -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'map)
(require 'ring)
(require 'seq)
(require 'subr-x)
(require 'tools/agent/acp)
(require 'aaron-ui-flutter)
(require 'agent-shell-completion)
(require 'agent-shell-list-edit)

(declare-function emacs-flutter-deferred "emacs-flutter" (function))
(declare-function emacs-flutter-request "emacs-flutter" (session method params callback &optional timeout))
(declare-function emacs-flutter-session-buffer "emacs-flutter" (session))
(declare-function emacs-flutter-visible-buffer "emacs-flutter" (session))
(declare-function emacs-flutter-set-window "emacs-flutter" (session window))
(declare-function emacs-flutter-session-ready "emacs-flutter" (session))
(declare-function emacs-flutter-close "emacs-flutter" (session))
(declare-function agent-shell-elicitation--read-value "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-elicitation--submit "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-elicitation--set-values "agent-shell-elicitation" (state id pairs))
(declare-function agent-shell-elicitation--clearing "agent-shell-elicitation" (elicitation key value))
(declare-function agent-shell-elicitation--respond "agent-shell-elicitation" (&rest arguments))
(declare-function agent-shell-openai--codex-ascii-art "agent-shell-openai" ())
(declare-function agent-shell-anthropic--claude-code-ascii-art "agent-shell-anthropic" ())
(defvar evil-state)

(cl-defstruct (+agent-flutter-chat (:constructor +agent-flutter-chat--make))
  buffer (next-id 0) (revision 0) rows dirty active
  (tools (make-hash-table :test #'equal)) permissions
  status views codex-keys history-start timer subscription attachments image-files
  archive evicted)

(cl-defstruct (+agent-flutter-chat-view (:constructor +agent-flutter-chat--make-view))
  chat transcript editable host revision in-flight history-cursor archive-cursor)

(defvar-local +agent-flutter-chat--model nil)
(defvar +agent-flutter-chat--models nil)
(defvar-local +agent-flutter-chat--view nil)
(defvar-local +agent-flutter-chat--draft-owner nil)
(defvar-local +agent-flutter-chat--composer nil)
(defvar +agent-flutter-chat--windows-timer nil)
(defvar-local +agent-flutter-chat--recall nil)
(defconst +agent-flutter-chat--row-limit 40)
(defconst +agent-flutter-chat--body-limit 1024)

(defun +agent-flutter-chat--text (text &optional limit)
  "Return plain TEXT within LIMIT characters."
  (let ((text (if (stringp text) (substring-no-properties text) ""))
        (limit (or limit +agent-flutter-chat--body-limit)))
    (if (> (length text) limit)
        (concat (substring text 0 (- limit 1)) "…")
      text)))

(defun +agent-flutter-chat--insert (chat kind body &optional title status target)
  "Insert a stable transcript cell and mark it changed."
  (let* ((id (cl-incf (+agent-flutter-chat-next-id chat)))
         (row (list :id id :kind kind :title (+agent-flutter-chat--text title 240)
                    :status status :body (+agent-flutter-chat--text body) :target target
                    :revision (1+ (+agent-flutter-chat-revision chat)) :detail nil
                    :sent-revision nil :sent-length nil)))
    (push row (+agent-flutter-chat-rows chat))
    (when (> (length (+agent-flutter-chat-rows chat)) +agent-flutter-chat--row-limit)
      (let ((tail (nthcdr (1- +agent-flutter-chat--row-limit) (+agent-flutter-chat-rows chat))))
        (push (cadr tail) (+agent-flutter-chat-evicted chat))
        (setcdr tail nil)))
    (push id (+agent-flutter-chat-dirty chat))
    row))

(defun +agent-flutter-chat--changed (chat row)
  (setf (plist-get row :revision) (1+ (+agent-flutter-chat-revision chat)))
  (cl-pushnew (plist-get row :id) (+agent-flutter-chat-dirty chat) :test #'eql))

(defun +agent-flutter-chat--archive-rows (chat)
  "Batch-save rows evicted from CHAT's recent transcript."
  (when-let* ((rows (+agent-flutter-chat-evicted chat)))
    (let ((file (or (+agent-flutter-chat-archive chat)
                    (setf (+agent-flutter-chat-archive chat) (make-temp-file "agent-chat-history-"))))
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
      (setf (+agent-flutter-chat-evicted chat) nil))))

(defun +agent-flutter-chat--archive-page (file end)
  "Read at most one page from FILE before byte offset END."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((start (max 0 (- end 8192))))
      (insert-file-contents-literally file nil start end)
      (goto-char (point-min))
      (when (> start 0)
        (forward-line 1)
        (cl-incf start (- (point) (point-min))))
      (cons start (decode-coding-string (buffer-substring-no-properties (point) (point-max)) 'utf-8)))))

(defun +agent-flutter-chat--receive (chat kind text new-message)
  "Append a message or thought to CHAT's bounded active cell."
  (when (and (stringp text) (not (string-empty-p text)))
    (let ((row (+agent-flutter-chat-active chat))
          (offset 0))
      (when (or new-message (not (equal kind (plist-get row :kind))))
        (setq row nil))
      (while (< offset (length text))
        (let* ((old (plist-get row :body))
               (room (- +agent-flutter-chat--body-limit (length old)))
               (end (min (length text) (+ offset room))))
          (cond
           ((zerop room) (setq row nil))
           (row
            (setf (plist-get row :body) (concat old (substring text offset end)))
            (+agent-flutter-chat--changed chat row))
           (t (setq row (+agent-flutter-chat--insert chat kind (substring text offset end)))))
          (setq offset end)))
      (setf (+agent-flutter-chat-active chat) row))))

(defun +agent-flutter-chat--permission (chat tool-id)
  "Retain TOOL-ID's fenced pending permission, in arrival order."
  (when-let* ((request (+agent-acp-permission-request (+agent-flutter-chat-buffer chat) tool-id))
              (id (map-nested-elt request '(:tool-call :permission-request-id))))
    (setf (alist-get id (+agent-flutter-chat-permissions chat) nil nil #'equal)
          (cons tool-id request))))

(defun +agent-flutter-chat--tool-detail (tool)
  "Capture ACP TOOL details before Agent Shell clears the turn."
  (let ((output (agent-shell--tool-call-update-output-markdown
                 `((content . ,(map-elt tool :content))
                   (rawOutput . ,(map-elt tool :raw-output))))))
    (list :output (unless (string-blank-p output) (+agent-flutter-chat--text output 8000))
          :command (when-let* ((command (map-elt tool :command)))
                     (+agent-flutter-chat--text command 2000))
          :diffs (seq-take (map-elt tool :diffs) 12)
          :paths (vconcat (seq-take (seq-keep (lambda (location) (map-elt location :path))
                                            (map-elt tool :locations)) 12)))))

(defun +agent-flutter-chat--event (chat payload)
  "Apply Agent Shell PAYLOAD and schedule one transcript batch."
  (let ((data (map-elt payload :data)))
    (pcase (map-elt payload :event)
      ('init-finished (setf (+agent-flutter-chat-status chat) "Ready"))
      ('prompt-ready (+agent-flutter-chat--narrow-draft chat))
      ('session-restored (+agent-flutter-chat--restore chat))
      ('input-submitted
       (setf (+agent-flutter-chat-active chat) nil (+agent-flutter-chat-status chat) "Running")
       (setf (+agent-flutter-chat-attachments chat) nil)
       (+agent-flutter-chat--receive chat "user"
                                      (string-trim-right (or (map-elt data :prompt) "") "[\r\n]+") t))
      ((or 'agent-message-chunk 'agent-thought-chunk)
       (+agent-flutter-chat--receive
        chat (if (eq (map-elt payload :event) 'agent-thought-chunk) "thought" "reply")
        (or (map-elt data :markdown) (map-elt data :text-chunk)) (map-elt data :new-message)))
      ('tool-call-update
       (when-let* ((key (map-elt data :tool-call-id)) (tool (map-elt data :tool-call)))
         (let* ((status (map-elt tool :status))
                (title (or (map-elt tool :title) "Tool"))
                (row (or (gethash key (+agent-flutter-chat-tools chat))
                         (progn
                           (setf (+agent-flutter-chat-active chat) nil)
                           (puthash key (+agent-flutter-chat--insert chat "tool" "" title status key)
                                    (+agent-flutter-chat-tools chat)))))
                (detail (+agent-flutter-chat--tool-detail tool))
                (previous (plist-get row :detail)))
           (setf (plist-get row :status) status
                 (plist-get row :title) (+agent-flutter-chat--text title 240)
                 (plist-get row :detail)
                 (list :output (or (plist-get detail :output) (plist-get previous :output))
                       :command (or (plist-get detail :command) (plist-get previous :command))
                       :diffs (or (plist-get detail :diffs) (plist-get previous :diffs))
                       :paths (if (> (length (plist-get detail :paths)) 0)
                                  (plist-get detail :paths)
                                (or (plist-get previous :paths) []))))
           (+agent-flutter-chat--changed chat row))))
      ('plan-updated
       (setf (+agent-flutter-chat-active chat) nil)
       (+agent-flutter-chat--insert chat "plan" (agent-shell--format-plan (map-elt data :entries)) "Plan"))
      ('permission-request (+agent-flutter-chat--permission chat (map-elt data :tool-call-id)))
      ('permission-response
       (setf (+agent-flutter-chat-permissions chat)
             (assoc-delete-all (map-elt data :request-id) (+agent-flutter-chat-permissions chat))))
      ('turn-complete
       (setf (+agent-flutter-chat-active chat) nil (+agent-flutter-chat-status chat) "Ready")
       (clrhash (+agent-flutter-chat-tools chat)))
      ('error
       (setf (+agent-flutter-chat-active chat) nil (+agent-flutter-chat-status chat) "Error")
       (+agent-flutter-chat--insert chat "error" (map-elt data :message) "Error"))
      ('clean-up (+agent-flutter-chat--close chat))))
  (when (and (+agent-flutter-chat-views chat) (not (timerp (+agent-flutter-chat-timer chat))))
    (setf (+agent-flutter-chat-timer chat)
          (run-at-time 0 nil #'+agent-flutter-chat--publish chat))))

(defun +agent-flutter-chat--transcript-end ()
  "Return the end of the native transcript before the live prompt."
  (or (and (markerp (car comint-last-prompt))
           (marker-position (car comint-last-prompt)))
      (point-max)))

(defun +agent-flutter-chat--restore (chat)
  "Read recent transcript text from the native backing buffer."
  (with-current-buffer (+agent-flutter-chat-buffer chat)
    (+agent-render-flush)
    (let* ((+agent-render--bounded-copy t)
           (end (+agent-flutter-chat--transcript-end))
           (start (max (point-min) (- end (* 8 +agent-flutter-chat--body-limit)))))
      (when-let* ((file (+agent-flutter-chat-archive chat)))
        (ignore-errors (delete-file file)))
      (setf (+agent-flutter-chat-archive chat) nil (+agent-flutter-chat-evicted chat) nil)
      (setf (+agent-flutter-chat-rows chat) nil (+agent-flutter-chat-active chat) nil)
      (when (markerp (+agent-flutter-chat-history-start chat))
        (set-marker (+agent-flutter-chat-history-start chat) nil))
      (setf (+agent-flutter-chat-history-start chat) (copy-marker start))
      (dolist (view (+agent-flutter-chat-views chat))
        (setf (+agent-flutter-chat-view-archive-cursor view) nil)
        (when-let* ((cursor (+agent-flutter-chat-view-history-cursor view)))
          (set-marker cursor start)))
      (when (< start end)
        (let ((text (string-trim (agent-shell--buffer-markdown-substring start end))))
          (unless (string-blank-p text)
            (+agent-flutter-chat--receive chat "history" text t)
            (setf (+agent-flutter-chat-active chat) nil)))))))

(defun +agent-flutter-chat--logo (backend)
  "Return the upstream startup mark for BACKEND when its welcome is enabled."
  (with-current-buffer backend
    (when (or (bound-and-true-p agent-shell-show-welcome-message)
              (bound-and-true-p +agent-chat--welcome-enabled))
      (pcase (map-nested-elt agent-shell--state '(:agent-config :identifier))
        ('codex (when (fboundp 'agent-shell-openai--codex-ascii-art)
                  (+agent-flutter-chat--text (agent-shell-openai--codex-ascii-art))))
        ('claude-code (when (fboundp 'agent-shell-anthropic--claude-code-ascii-art)
                        (+agent-flutter-chat--text (agent-shell-anthropic--claude-code-ascii-art))))))))

(defun +agent-flutter-chat--wire-row (row incremental)
  "Encode ROW, sending an append for an existing prose row when INCREMENTAL."
  (let* ((kind (plist-get row :kind))
         (body (plist-get row :body))
         (revision (plist-get row :revision))
         (base (and incremental (member kind '("reply" "thought" "history"))
                    (plist-get row :sent-revision)))
         (packet (list :id (plist-get row :id) :kind kind :title (plist-get row :title)
                       :status (plist-get row :status) :revision revision)))
    (when incremental
      (setf (plist-get row :sent-revision) revision))
    (prog1
        (append packet (if base (list :baseRevision base
                                     :append (substring body (plist-get row :sent-length)))
                         (list :body body)))
      (when incremental (setf (plist-get row :sent-length) (length body))))))

(defun +agent-flutter-chat--advance (chat)
  "Record CHAT's pending changes without materializing a view update."
  (setf (+agent-flutter-chat-dirty chat) nil)
  (cl-incf (+agent-flutter-chat-revision chat)))

(defun +agent-flutter-chat--drain (chat &optional snapshot since)
  "Return CHAT's new rows, all rows for SNAPSHOT, or rows changed since SINCE."
  (let* ((rows (+agent-flutter-chat-rows chat))
         (changed (+agent-flutter-chat-dirty chat))
         (backend (+agent-flutter-chat-buffer chat)))
    (unless (or snapshot since)
      (+agent-flutter-chat--advance chat))
    (list :revision (+agent-flutter-chat-revision chat) :snapshot (if snapshot t :false)
          :first (or (plist-get (car (last rows)) :id) (1+ (+agent-flutter-chat-next-id chat)))
          :rows (vconcat (nreverse (cl-loop for row in rows
                                            when (or snapshot
                                                     (if since (> (plist-get row :revision) since)
                                                       (memq (plist-get row :id) changed)))
                                            collect (+agent-flutter-chat--wire-row row
                                                                                 (not (or snapshot since))))))
          :status (or (+agent-flutter-chat-status chat) "Connecting")
          :activityStart
          (when (equal (+agent-flutter-chat-status chat) "Running")
            (when-let* ((start (buffer-local-value '+agent-acp--turn-started-at backend)))
              (round (* start 1000))))
          :busySubmit (with-current-buffer backend
                        (+agent-input--submission agent-shell-busy-submit-default-function))
          :earlier (if (or (+agent-flutter-chat-archive chat)
                           (+agent-flutter-chat-evicted chat)
                           (> (or (and (+agent-flutter-chat-history-start chat)
                                       (marker-position (+agent-flutter-chat-history-start chat))) 1)
                              1))
                       t :false)
          :queued (if (buffer-local-value 'agent-shell--state backend)
                      (+agent-acp-pending-prompt-count backend) 0)
          :permissions
          (vconcat
           (cl-loop for (id _tool-id . request) in (reverse (+agent-flutter-chat-permissions chat))
                    collect
                    (list :id id
                          :title (+agent-flutter-chat--text (map-nested-elt request '(:tool-call :title)) 640)
                          :options (vconcat
                                    (cl-loop for option in (map-elt request :options)
                                             collect (list :id (map-elt option :option-id)
                                                           :label (+agent-flutter-chat--text
                                                                   (map-elt option :name) 160)))))))
          :questions (vconcat
                      (with-current-buffer backend
                        (when (bound-and-true-p agent-shell--state)
                          (cl-loop for (id . form) in (map-pairs (map-elt agent-shell--state :elicitations))
                                   when (eq (map-elt form :status) 'pending)
                                   collect (list :id id :title (+agent-flutter-chat--text
                                                               (map-elt form :message) 500))))))
          :logo (unless rows (+agent-flutter-chat--logo backend))
          :attachments (vconcat
                        (cl-loop for attachment in (+agent-flutter-chat-attachments chat)
                                 collect (list :path (plist-get attachment :path)
                                               :label (plist-get attachment :label))))
          :codexKeys (if (+agent-flutter-chat-codex-keys chat) t :false)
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
          :context (with-current-buffer backend
                     (when-let* (((derived-mode-p 'agent-shell-mode))
                                 (usage (agent-shell--context-usage-indicator)))
                       (string-replace "%%" "%" (substring-no-properties usage))))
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

(defun +agent-flutter-chat--can-update-p (view)
  (let ((host (+agent-flutter-chat-view-host view)))
    (and host (emacs-flutter-session-ready host) (emacs-flutter-session-visible host)
         (+agent-flutter-chat--mounted-p view)
         (not (+agent-flutter-chat-view-in-flight view)))))

(defun +agent-flutter-chat--send-view (chat view &optional delta)
  "Send DELTA or a current snapshot to a visible VIEW."
  (let ((host (+agent-flutter-chat-view-host view)))
    (when (+agent-flutter-chat--can-update-p view)
      (let* ((known (+agent-flutter-chat-view-revision view))
             (packet (or delta
                         (if known (+agent-flutter-chat--drain chat nil known)
                           (+agent-flutter-chat--drain chat t))))
             (revision (plist-get packet :revision)))
        (setf (+agent-flutter-chat-view-in-flight view) t)
        (condition-case err
            (emacs-flutter-request
             host "chat/update" (+agent-flutter-chat--packet-for-view packet view)
             (lambda (_value error)
               (setf (+agent-flutter-chat-view-in-flight view) nil
                     (+agent-flutter-chat-view-revision view) (unless error revision))
               (when (and (not error) (memq view (+agent-flutter-chat-views chat))
                          (< revision (+agent-flutter-chat-revision chat)))
                 (+agent-flutter-chat--send-view chat view))))
          (error
           (setf (+agent-flutter-chat-view-in-flight view) nil)
           (message "Flutter chat update: %s" (error-message-string err))))))))

(defun +agent-flutter-chat--publish (chat)
  "Send one bounded update to each active Flutter view of CHAT."
  (when (timerp (+agent-flutter-chat-timer chat))
    (cancel-timer (+agent-flutter-chat-timer chat)))
  (setf (+agent-flutter-chat-timer chat) nil)
  (condition-case err
      (+agent-flutter-chat--archive-rows chat)
    (file-error
     ;; Archived rows are a view cache. Agent Shell still owns the transcript.
     (setf (+agent-flutter-chat-evicted chat) nil)
     (message "Agent chat history cache: %s" (error-message-string err))))
  (if-let* ((views (seq-filter #'+agent-flutter-chat--can-update-p (+agent-flutter-chat-views chat))))
      (let* ((previous (+agent-flutter-chat-revision chat))
             (delta (+agent-flutter-chat--drain chat)))
        (dolist (view views)
          (+agent-flutter-chat--send-view
           chat view (and (eql previous (+agent-flutter-chat-view-revision view)) delta))))
    (+agent-flutter-chat--advance chat)))

(defun +agent-flutter-chat--visibility-changed (_host visible)
  "Catch up the transcript when its Flutter buffer becomes VISIBLE."
  (when-let* ((view +agent-flutter-chat--view)
              (chat (+agent-flutter-chat-view-chat view)))
    (when (and visible
               (not (eql (+agent-flutter-chat-view-revision view)
                         (+agent-flutter-chat-revision chat))))
      (+agent-flutter-chat--send-view chat view))))

(defun +agent-flutter-chat--state (host _params)
  (with-current-buffer (emacs-flutter-session-buffer host)
    (let* ((view +agent-flutter-chat--view)
           (result (+agent-flutter-chat--packet-for-view
                    (+agent-flutter-chat--drain (+agent-flutter-chat-view-chat view) t) view)))
      (setf (+agent-flutter-chat-view-revision view) (plist-get result :revision))
      result)))

(defun +agent-flutter-chat--packet-for-view (packet view)
  (append packet (list :editable (if (+agent-flutter-chat-view-editable view) t :false))))

(defun +agent-flutter-chat--older (chat view)
  "Read one older page for VIEW without revisiting CHAT's rendered tail."
  (+agent-flutter-chat--archive-rows chat)
  (with-current-buffer (+agent-flutter-chat-buffer chat)
    (let* ((native (or (+agent-flutter-chat-view-history-cursor view)
                       (setf (+agent-flutter-chat-view-history-cursor view)
                             (copy-marker (+agent-flutter-chat-history-start chat)))))
           (archive (+agent-flutter-chat-archive chat))
           (end (or (+agent-flutter-chat-view-archive-cursor view)
                    (and archive (file-attribute-size (file-attributes archive)))
                    0)))
      (if (and archive (> end 0))
          (pcase-let ((`(,start . ,body) (+agent-flutter-chat--archive-page archive end)))
            (setf (+agent-flutter-chat-view-archive-cursor view) start)
            (list :body body :earlier (if (or (> start 0) (> native (point-min))) t :false)))
        (let* ((end (marker-position native))
               (floor (max (point-min) (- end 8000)))
               (start (save-excursion
                        (goto-char floor)
                        (when (> (point) (point-min)) (forward-line 1))
                        (if (< (point) end) (point) floor)))
               (+agent-render--bounded-copy t)
               (body (unless (= end start) (agent-shell--buffer-markdown-substring start end))))
          (set-marker native start)
          (list :body body :earlier (if (and (< start end) (> start (point-min))) t :false)))))))

(defun +agent-flutter-chat--question (backend id)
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

(defun +agent-flutter-chat--respond (chat id option)
  "Respond to CHAT's pending permission ID with OPTION once."
  (let* ((pending (assoc id (+agent-flutter-chat-permissions chat)))
         (backend (+agent-flutter-chat-buffer chat))
         (request (and pending (+agent-acp-permission-request backend (cadr pending)))))
    (unless (and request
                 (equal id (map-nested-elt request '(:tool-call :permission-request-id)))
                 (seq-find (lambda (entry) (equal option (map-elt entry :option-id)))
                           (map-elt request :options)))
      (user-error "This approval is no longer available"))
    (setf (+agent-flutter-chat-permissions chat)
          (delq pending (+agent-flutter-chat-permissions chat)))
    (condition-case err
        (funcall (map-elt request :respond) option)
      (error
       (push pending (+agent-flutter-chat-permissions chat))
       (signal (car err) (cdr err))))
    (+agent-flutter-chat--publish chat)
    nil))

(defun +agent-flutter-chat--popup (view kind continuation)
  "Open a native menu for KIND and pass a top-level action to CONTINUATION."
  (let* ((backend (+agent-flutter-chat-buffer (+agent-flutter-chat-view-chat view)))
         (window (+agent-flutter-chat-view-transcript view))
         (menu (with-current-buffer backend
                 (pcase kind
                   ("model" (agent-shell--mode-line-model-menu))
                   ("mode" (agent-shell--mode-line-mode-menu))
                   ("effort" (agent-shell--mode-line-thought-level-menu))
                   ("session"
                    (let ((menu (agent-shell--mode-line-combined-menu)))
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
                   ("prompt"
                    '("Prompt" ("Prompt"
                                ("Attach file…" . "attach")
                                ("Paste text or image" . "paste")
                                ("Prompt history…" . "prompts")))))))
         (choice (and menu
                      (x-popup-menu (if (eq (car (mouse-pixel-position)) (window-frame window))
                                        t
                                      (list '(16 24) window))
                                    menu))))
    (pcase choice
      ((or '(transcript) '(queue) '(actions) '(options) '(sessionId) '(startup))
       (funcall continuation (symbol-name (car choice))))
      ((pred stringp) (funcall continuation choice))
      ((and (pred consp) (guard (keymapp menu)))
       (when-let* ((command (lookup-key menu (vconcat choice))) ((commandp command)))
         (call-interactively command))))))

(defun +agent-flutter-chat--action (host params)
  (emacs-flutter-deferred
   (lambda ()
     (with-current-buffer (emacs-flutter-session-buffer host)
       (let* ((view +agent-flutter-chat--view)
              (chat (+agent-flutter-chat-view-chat view))
              (backend (+agent-flutter-chat-buffer chat)))
         (pcase (plist-get params :action)
           ("focus" (+agent-flutter-chat--select-input view) nil)
           ("popup"
            (select-window (+agent-flutter-chat-view-transcript view))
            (+agent-flutter-chat--popup
             view (plist-get params :name)
             (lambda (choice)
               (funcall
                (emacs-flutter--deferred-run
                 (+agent-flutter-chat--action
                  host (cond ((equal choice "transcript") '(:action "native"))
                             ((equal choice "actions") '(:action "command" :name "menu"))
                             (t (list :action "command" :name choice))))))))
            (+agent-flutter-chat--publish chat)
            nil)
           ("command"
            (let* ((name (plist-get params :name))
                   (configuration
                    (alist-get name '(("model" . agent-shell-set-session-model)
                                      ("mode" . agent-shell-set-session-mode)
                                      ("effort" . agent-shell-set-session-thought-level)
                                      ("options" . agent-shell-set-session-config-option))
                               nil nil #'equal)))
              (select-window (+agent-flutter-chat-view-transcript view))
              (cond
               (configuration
                (with-current-buffer backend
                  (funcall configuration (lambda (&rest _) (+agent-flutter-chat--publish chat)))))
               ((member name '("send" "paste" "prompts" "attach"))
                (+agent-flutter-chat--select-input view)
                (call-interactively
                 (alist-get name '(("send" . +agent-flutter-chat-submit)
                                   ("paste" . +agent-flutter-chat-paste)
                                   ("prompts" . +agent-flutter-chat-search-prompts)
                                   ("attach" . +agent-flutter-chat-attach-file))
                            nil nil #'equal)))
               ((equal name "menu") (call-interactively #'+agent-session-menu))
               ((equal name "queue") (+agent/queue backend))
               ((equal name "stop") (+agent-acp-stop backend))
               ((equal name "directory") (dired (buffer-local-value 'default-directory backend)))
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
            (+agent-flutter-chat--select-input view)
            (when-let* ((text (plist-get params :text)) ((stringp text)) ((not (string-blank-p text))))
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (insert (mapconcat (lambda (line) (concat "> " line)) (split-string text "\n") "\n") "\n"))
            nil)
           ("question" (+agent-flutter-chat--question backend (plist-get params :id)))
           ("history" (+agent-flutter-chat--older chat view))
           ("permission"
            (+agent-flutter-chat--respond chat (plist-get params :id) (plist-get params :option)))
           ("tool"
            (when-let* ((row (seq-find (lambda (row) (eql (plist-get row :id) (plist-get params :id)))
                                      (+agent-flutter-chat-rows chat)))
                        (detail (plist-get row :detail)))
              (list :output (plist-get detail :output) :command (plist-get detail :command)
                    :paths (plist-get detail :paths)
                    :diff (when-let* ((diffs (plist-get detail :diffs)))
                            (with-current-buffer backend
                              (+agent-flutter-chat--text (agent-shell--format-diffs-as-text diffs) 8000))))))
           ("image" (+agent-flutter-chat--image-file chat (plist-get params :url)))
           ("native"
            ;; Preview the authoritative transcript without routing its buffer
            ;; through the chat presentation controller again.
            (let ((preview (get-buffer-create "*Agent transcript*"))
                  (text (with-current-buffer backend
                          (+agent-render-flush)
                          (agent-shell--buffer-markdown-substring
                           (point-min) (+agent-flutter-chat--transcript-end)))))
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
           (_ (user-error "Unknown chat action"))))))))

(defun +agent-flutter-chat--attach (backend)
  (with-current-buffer backend
    (or +agent-flutter-chat--model
        (let ((chat (+agent-flutter-chat--make
                     :buffer backend :status (cond ((+agent-acp-busy-p backend) "Running")
                                                   ((agent-shell-initialized-p) "Ready")
                                                   (t "Connecting")))))
          (+agent-flutter-chat--restore chat)
          (setf (+agent-flutter-chat-subscription chat)
                (+agent-acp-subscribe :buffer backend
                                      :callback (lambda (event) (+agent-flutter-chat--event chat event))))
          (dolist (id (map-keys (map-elt agent-shell--state :tool-calls)))
            (+agent-flutter-chat--permission chat id))
          (setq +agent-flutter-chat--model chat
                +agent-render--projected-prose t)
          (push chat +agent-flutter-chat--models)
          (add-hook 'after-load-theme-hook #'+agent-flutter-chat--theme)
          chat))))

(defun +agent-flutter-chat--theme (&rest _)
  "Refresh the palette of open Flutter chats."
  (dolist (chat +agent-flutter-chat--models)
    (+agent-flutter-chat--publish chat)))

(defvar-keymap +agent-flutter-chat-draft-mode-map
  :parent text-mode-map
  "RET" #'+agent-flutter-chat-return
  "<return>" #'+agent-flutter-chat-return
  "S-<return>" #'agent-shell-list-edit-newline
  "C-j" #'agent-shell-list-edit-newline
  "<tab>" #'+agent-flutter-chat-tab
  "M-RET" #'+agent-flutter-chat-submit
  "M-<return>" #'+agent-flutter-chat-submit
  "M-S-RET" #'+agent-flutter-chat-submit-queued
  "M-S-<return>" #'+agent-flutter-chat-submit-queued
  "M-p" #'+agent-flutter-chat-previous-prompt
  "M-n" #'+agent-flutter-chat-next-prompt
  "M-r" #'+agent-flutter-chat-search-prompts
  "C-v" #'+agent-flutter-chat-paste
  "M-v" #'+agent-flutter-chat-paste
  "s-v" #'+agent-flutter-chat-paste
  "<paste>" #'+agent-flutter-chat-paste
  "C-c C-a" #'+agent-flutter-chat-review-request
  "C-c C-c" #'+agent-flutter-chat-stop
  "C-c C-k" #'+agent-flutter-chat-close-view
  "s-c" #'+agent-flutter-chat-copy
  "M-c" #'+agent-flutter-chat-copy)

(defvar-keymap +agent-flutter-chat-transcript-map
  "?" #'+agent-session-menu
  "q" #'+agent-acp-hide
  "C-c C-a" #'+agent-flutter-chat-review-request
  "C-c C-k" #'+agent-flutter-chat-close-view
  "C-c C-c" #'+agent-flutter-chat-stop
  "s-c" #'+agent-flutter-chat-copy
  "M-c" #'+agent-flutter-chat-copy)

(defvar +agent-flutter-chat--actions-map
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

(defun +agent-flutter-chat-toggle-keys ()
  "Toggle between Aaron and Codex keys for the current Flutter chat."
  (interactive)
  (unless +agent-flutter-chat--draft-owner
    (user-error "No Flutter chat input in this window"))
  (let* ((chat +agent-flutter-chat--draft-owner)
         (codex (not (+agent-flutter-chat-codex-keys chat))))
    (setf (+agent-flutter-chat-codex-keys chat) codex)
    (+agent-flutter-chat--publish chat)
    (message "Agent Shell keys: %s" (if codex "Codex" "Aaron"))))

(defun +agent-flutter-chat-return ()
  "Use the active editing profile's Return command."
  (interactive)
  (if (+agent-flutter-chat-codex-keys +agent-flutter-chat--draft-owner)
      (+agent-flutter-chat-submit)
    (agent-shell-list-edit-newline)))

(defun +agent-flutter-chat-tab ()
  "Queue from a Codex draft only when a real GUI Tab is available."
  (interactive)
  (if (and (+agent-flutter-chat-codex-keys +agent-flutter-chat--draft-owner)
           (eq last-command-event 'tab)
           (or (not (bound-and-true-p evil-local-mode)) (eq evil-state 'insert))
           (not (bound-and-true-p completion-in-region-mode))
           (not (save-excursion
                  (let ((at (point))) (back-to-indentation) (<= at (point)))))
           (+agent-acp-busy-p (+agent-flutter-chat-buffer +agent-flutter-chat--draft-owner)))
      (+agent-flutter-chat-submit t)
    (indent-for-tab-command)))

(defun +agent-flutter-chat--prompts ()
  "Return the native history for the current draft."
  (with-current-buffer (+agent-flutter-chat-buffer +agent-flutter-chat--draft-owner)
    (when (ring-p comint-input-ring) (ring-elements comint-input-ring))))

(defun +agent-flutter-chat--recall (direction)
  "Move through prompt history by DIRECTION and preserve the unsent draft."
  (let* ((prompts (or (plist-get +agent-flutter-chat--recall :prompts)
                      (+agent-flutter-chat--prompts)))
         (index (min (1- (length prompts))
                     (max -1 (+ direction (or (plist-get +agent-flutter-chat--recall :index) -1)))))
         (draft (or (plist-get +agent-flutter-chat--recall :draft) (buffer-string))))
    (when prompts
      (replace-region-contents
       (point-min) (point-max)
       (lambda () (if (< index 0) draft (nth index prompts))))
      (goto-char (point-max))
      (setq +agent-flutter-chat--recall (and (>= index 0) (list :index index :prompts prompts :draft draft))))))

(defun +agent-flutter-chat-previous-prompt ()
  (interactive)
  (+agent-flutter-chat--recall 1))

(defun +agent-flutter-chat-next-prompt ()
  (interactive)
  (+agent-flutter-chat--recall -1))

(defun +agent-flutter-chat-search-prompts ()
  (interactive)
  (let ((prompt (completing-read "Prompt history: " (+agent-flutter-chat--prompts) nil t)))
    (unless (string-empty-p prompt)
      (setq +agent-flutter-chat--recall nil)
      (replace-region-contents (point-min) (point-max) (lambda () prompt))
      (goto-char (point-max)))))

(defun +agent-flutter-chat-paste ()
  "Paste text or the current clipboard image using the native session route."
  (interactive "*")
  (if (eq (+agent-shell--clipboard-kind
           (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS))) 'image)
      (+agent-flutter-chat--insert-file
       (with-current-buffer (+agent-flutter-chat-buffer +agent-flutter-chat--draft-owner)
         (agent-shell--save-clipboard-image :destination-dir (agent-shell--dot-subdir "screenshots"))))
    (call-interactively #'clipboard-yank)))

(defun +agent-flutter-chat-attach-file (file)
  "Insert FILE as Agent Shell context."
  (interactive (list (read-file-name "Attach file: " nil nil t)))
  (+agent-flutter-chat--insert-file file))

(defun +agent-flutter-chat--insert-file (file)
  (when file
    (let* ((chat +agent-flutter-chat--draft-owner)
           (context (with-current-buffer (+agent-flutter-chat-buffer chat)
                      (agent-shell--get-files-context :files (list file)))))
      (insert context)
      (when (image-type-from-file-name file)
        (push (list :path file :label (file-name-nondirectory file) :context context)
              (+agent-flutter-chat-attachments chat)))
      (+agent-flutter-chat--publish chat))))

(defun +agent-flutter-chat--prune-attachments (&rest _)
  "Remove previews whose file references have been deleted from the draft."
  (let* ((chat +agent-flutter-chat--draft-owner)
         (previous (+agent-flutter-chat-attachments chat)))
    (when previous
      (let* ((draft (buffer-substring-no-properties (point-min) (point-max)))
             (remaining (seq-filter (lambda (item) (string-search (plist-get item :context) draft))
                                    previous)))
        (unless (equal remaining previous)
          (setf (+agent-flutter-chat-attachments chat) remaining)
          (+agent-flutter-chat--publish chat))))))

(defun +agent-flutter-chat--image-file (chat url)
  "Resolve URL in CHAT to a file readable by the local Flutter host."
  (when (stringp url)
    (with-current-buffer (+agent-flutter-chat-buffer chat)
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
                                   (or (cdr (assoc file (+agent-flutter-chat-image-files chat)))
                                       (when-let* ((copy (file-local-copy file)))
                                         (push (cons file copy) (+agent-flutter-chat-image-files chat))
                                         copy))
                                 file)))
              (or (and (string-equal-ignore-case (or (file-name-extension file) "") "svg")
                       (+agent-flutter-chat--svg-preview chat file local))
                  local))))))))

(defun +agent-flutter-chat--svg-preview (chat file local)
  "Rasterize FILE from its LOCAL copy when librsvg is available."
  (let ((key (cons 'svg file)))
    (or (cdr (assoc key (+agent-flutter-chat-image-files chat)))
        (when-let* ((converter (executable-find "rsvg-convert")))
          (let ((output (make-temp-file "agent-chat-image-" nil ".png"))
                (default-directory temporary-file-directory)
                success)
            (unwind-protect
                (when (eq 0 (call-process converter nil nil nil
                                          "-a" "-w" "1600" "-h" "1600" "-o" output local))
                  (push (cons key output) (+agent-flutter-chat-image-files chat))
                  (setq success t)
                  output)
              (unless success (delete-file output))))))))

(define-derived-mode +agent-flutter-chat-draft-mode text-mode "Agent Chat"
  "Edit the native Agent Shell prompt below the Flutter transcript."
  (setq-local mode-line-format nil
              header-line-format nil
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

(put '+agent-flutter-chat-draft-mode 'tab-line-exclude t)

(with-eval-after-load 'evil
  (evil-set-initial-state '+agent-flutter-chat-draft-mode 'insert))

(defun +agent-flutter-chat--narrow-draft (chat &optional buffer)
  "Restrict each editable presentation of CHAT to the native input.
BUFFER, when supplied, is a composer being initialized."
  (let ((start (with-current-buffer (+agent-flutter-chat-buffer chat)
                 (or (agent-shell--prompt-input-start) (point-max)))))
    (let ((buffer (or buffer (buffer-local-value '+agent-flutter-chat--composer
                                                (+agent-flutter-chat-buffer chat)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (/= (point-min) start)
            (widen)
            (narrow-to-region start (point-max))))))))

(defun +agent-flutter-chat--make-composer (chat name)
  "Create CHAT's presentation NAME over the shared native prompt text."
  (let* ((backend (+agent-flutter-chat-buffer chat))
         (buffer (make-indirect-buffer backend (generate-new-buffer-name name))))
    (with-current-buffer buffer
      (+agent-flutter-chat-draft-mode)
      (use-local-map (make-composed-keymap
                      (list +agent-flutter-chat-draft-mode-map
                            +agent-flutter-chat--actions-map)))
      (setq-local +agent-flutter-chat--draft-owner chat
                  +agent-view-session-buffer backend
                  +buffer-end-function #'+agent-acp-close
                  +buffer-hide-function #'+agent-acp-hide
                  default-directory (buffer-local-value 'default-directory backend)
                  agent-shell-completion--shell-buffer backend)
      (add-hook 'after-change-functions #'+agent-flutter-chat--prune-attachments nil t)
      (add-hook 'window-buffer-change-functions #'+agent-flutter-chat--composer-window-changed nil t)
      (agent-shell-completion-mode 1)
      (+agent-flutter-chat--narrow-draft chat buffer)
      (goto-char (point-max)))
    buffer))

(defun +agent-flutter-chat--composer-for-chat (chat name)
  "Return the editable presentation of CHAT, shared by its Emacs windows."
  (with-current-buffer (+agent-flutter-chat-buffer chat)
    (unless (buffer-live-p +agent-flutter-chat--composer)
      (setq +agent-flutter-chat--composer (+agent-flutter-chat--make-composer chat name)))
    (with-current-buffer +agent-flutter-chat--composer
      (setq +agent-flutter-chat--draft-owner chat)
      (+agent-flutter-chat--narrow-draft chat (current-buffer))
      (current-buffer))))

(defun +agent-flutter-chat--kill-composer (kill &optional buffer-or-name)
  "End the actual Agent Shell session when KILL targets its presentation."
  (let* ((buffer (get-buffer (or buffer-or-name (current-buffer))))
         (backend (and (buffer-live-p buffer)
                       (buffer-local-value '+agent-view-session-buffer buffer))))
    (if (and (buffer-live-p backend)
             (not (eq backend +agent-acp--killing-buffer))
             (with-current-buffer buffer (derived-mode-p '+agent-flutter-chat-draft-mode)))
        (+agent-acp-close backend)
      (funcall kill buffer-or-name))))

(unless (advice-member-p #'+agent-flutter-chat--kill-composer 'kill-buffer)
  (advice-add 'kill-buffer :around #'+agent-flutter-chat--kill-composer '((depth . -90))))

(defun +agent-flutter-chat-review-request ()
  "Choose a pending permission or question for the current Flutter chat."
  (interactive)
  (+agent-flutter-chat-focus-input)
  (unless +agent-flutter-chat--draft-owner
    (user-error "No Flutter chat in this window"))
  (let* ((chat +agent-flutter-chat--draft-owner)
         (backend (+agent-flutter-chat-buffer chat))
         (permissions
          (cl-loop for (id _tool-id . request) in (reverse (+agent-flutter-chat-permissions chat))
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
            (+agent-flutter-chat--respond chat id (alist-get choice options nil nil #'equal)))
        (+agent-flutter-chat--question backend id)))))

(defun +agent-flutter-chat-submit (&optional queued)
  "Submit the current native prompt, using the queue chord when QUEUED."
  (interactive)
  (let* ((chat +agent-flutter-chat--draft-owner)
         (backend (+agent-flutter-chat-buffer chat)))
    (when (and (not queued)
               (or (+agent-flutter-chat-permissions chat)
                   (with-current-buffer backend (+agent-acp--pending-elicitation agent-shell--state))))
      (user-error "Review the pending request with C-c C-a"))
    (with-current-buffer backend
      (goto-char (point-max))
      (if queued (agent-shell-submit-override) (agent-shell-submit)))
    (setq +agent-flutter-chat--recall nil)
    (+agent-flutter-chat--narrow-draft chat)
    (when (+agent-flutter-chat-views chat) (+agent-flutter-chat--publish chat))))

(defun +agent-flutter-chat-submit-queued ()
  (interactive)
  (+agent-flutter-chat-submit t))

(defun +agent-flutter-chat-stop ()
  (interactive)
  (+agent-acp-stop (+agent-acp-command-buffer)))

(defun +agent-flutter-chat--release-view (view)
  "Detach VIEW from its conversation."
  (let* ((chat (+agent-flutter-chat-view-chat view))
         (window (+agent-flutter-chat-view-transcript view)))
    (when (memq view (+agent-flutter-chat-views chat))
      (when-let* ((cursor (+agent-flutter-chat-view-history-cursor view)))
        (set-marker cursor nil))
      (setf (+agent-flutter-chat-views chat) (delq view (+agent-flutter-chat-views chat)))
      (when (and (window-live-p window) (eq view (window-parameter window '+agent-flutter-chat-view)))
        (set-window-parameter window '+agent-flutter-chat-view nil))
      (unless (+agent-flutter-chat-views chat)
        (+agent-flutter-chat--close chat)))))

(defun +agent-flutter-chat-close-view ()
  (interactive)
  (+agent-acp-hide))

(defun +agent-flutter-chat-copy ()
  "Copy from the prompt region or the Flutter transcript selection."
  (interactive)
  (if (use-region-p)
      (call-interactively #'kill-ring-save)
    (when-let* ((view (+agent-flutter-chat--view-in-window (selected-window)))
                (host (+agent-flutter-chat-view-host view)))
      (emacs-flutter-request host "chat/selection" nil
                             (lambda (value error)
                               (when (and (not error) (stringp value) (not (string-empty-p value)))
                                 (kill-new value)))))))

(defun +agent-flutter-chat--mounted-p (view)
  "Return non-nil while VIEW owns its presentation window."
  (let ((window (+agent-flutter-chat-view-transcript view))
        (host (+agent-flutter-chat-view-host view)))
    (and host (window-live-p window)
         (eq (window-buffer window) (emacs-flutter-visible-buffer host)))))

(defun +agent-flutter-chat--view-in-window (window)
  (let ((view (window-parameter window '+agent-flutter-chat-view)))
    (and view (eq window (+agent-flutter-chat-view-transcript view))
         (+agent-flutter-chat--mounted-p view) view)))

(defun +agent-flutter-chat--presentation-chat (buffer)
  (or (buffer-local-value '+agent-flutter-chat--draft-owner buffer)
      (when-let* ((view (buffer-local-value '+agent-flutter-chat--view buffer)))
        (+agent-flutter-chat-view-chat view))))

(defun +agent-flutter-chat--composer-window-changed (window)
  (unless (+agent-flutter-chat--view-in-window window)
    (+agent-flutter-chat--queue-window-reconciliation)))

(defun +agent-flutter-chat--reconcile-windows ()
  "Mount copied presentations before releasing displaced Flutter views."
  (setq +agent-flutter-chat--windows-timer nil)
  (dolist (frame (frame-list))
    (dolist (window (window-list frame 'nomini))
      (when-let* ((buffer (window-buffer window))
                  (chat (+agent-flutter-chat--presentation-chat buffer))
                  ((not (+agent-flutter-chat--view-in-window window)))
                  (backend (+agent-flutter-chat-buffer chat))
                  ((buffer-live-p backend)))
        (save-selected-window
          (+agent-view--record window buffer (+agent-view-origin-window window))
          (if-let* ((view (seq-find
                           (lambda (candidate)
                             (and (+agent-flutter-chat-view-host candidate)
                                  (not (+agent-flutter-chat--mounted-p candidate))
                                  (eq (not (window-parameter window 'aaron-ui-preview))
                                      (+agent-flutter-chat-view-editable candidate))
                                  (eq buffer (emacs-flutter-visible-buffer
                                              (+agent-flutter-chat-view-host candidate)))))
                           (+agent-flutter-chat-views chat))))
              (let ((previous (+agent-flutter-chat-view-transcript view)))
                (when (and (window-live-p previous)
                           (eq view (window-parameter previous '+agent-flutter-chat-view)))
                  (set-window-parameter previous '+agent-flutter-chat-view nil))
                (setf (+agent-flutter-chat-view-transcript view) window)
                (set-window-parameter window '+agent-flutter-chat-view view)
                (emacs-flutter-set-window (+agent-flutter-chat-view-host view) window))
            (+agent-view-present backend window))))))
  (dolist (chat (copy-sequence +agent-flutter-chat--models))
    (dolist (view (copy-sequence (+agent-flutter-chat-views chat)))
      (when-let* ((host (+agent-flutter-chat-view-host view))
                  ((not (+agent-flutter-chat--mounted-p view))))
        (emacs-flutter-close host)))))

(defun +agent-flutter-chat--windows (frame)
  "Schedule reconciliation when FRAME shows a copied or displaced view."
  (when (or (seq-some (lambda (window)
                       (and (+agent-flutter-chat--presentation-chat (window-buffer window))
                            (not (+agent-flutter-chat--view-in-window window))))
                     (window-list frame 'nomini))
            (seq-some (lambda (chat)
                       (seq-some (lambda (view)
                                   (and (+agent-flutter-chat-view-host view)
                                        (not (+agent-flutter-chat--mounted-p view))))
                                 (+agent-flutter-chat-views chat)))
                     +agent-flutter-chat--models))
    (+agent-flutter-chat--queue-window-reconciliation)))

(defun +agent-flutter-chat--frame-deleted (frame)
  "Release presentations after FRAME finishes closing."
  (when (seq-some (lambda (window) (window-parameter window '+agent-flutter-chat-view))
                  (window-list frame 'nomini))
    (+agent-flutter-chat--queue-window-reconciliation)))

(defun +agent-flutter-chat--queue-window-reconciliation ()
  (unless +agent-flutter-chat--windows-timer
    (setq +agent-flutter-chat--windows-timer
          (run-at-time 0 nil #'+agent-flutter-chat--reconcile-windows))))

(defun +agent-flutter-chat-focus-input ()
  "Focus the composer in the current Flutter pane."
  (when-let* ((view (+agent-flutter-chat--view-in-window (selected-window)))
              ((+agent-flutter-chat-view-editable view)))
    (+agent-flutter-chat--select-input view)))

(defun +agent-flutter-chat--select-input (view)
  (when (+agent-flutter-chat--mounted-p view)
    (if (+agent-flutter-chat-view-editable view)
        (progn
          (select-window (+agent-flutter-chat-view-transcript view))
          (set-buffer (window-buffer))
          (when (bound-and-true-p evil-local-mode) (evil-insert-state))
          t)
      (let ((backend (+agent-flutter-chat-buffer (+agent-flutter-chat-view-chat view))))
        (+agent-acp-focus-input backend)))))

;;;###autoload
(defun +agent-flutter-chat-open (&optional backend window)
  "Open the Cocoa Flutter chat for BACKEND in WINDOW."
  (interactive)
  (let* ((backend (+agent-acp-command-buffer backend))
         (window (or window (selected-window)))
         (current (window-parameter window '+agent-flutter-chat-view)))
    (unless (with-selected-window window (aaron-ui-flutter-available-p))
      (user-error "The Flutter Canvas backend is unavailable"))
    (if (and current (+agent-flutter-chat--mounted-p current)
             (eq window (+agent-flutter-chat-view-transcript current))
             (eq backend (+agent-flutter-chat-buffer (+agent-flutter-chat-view-chat current))))
        (emacs-flutter-visible-buffer (+agent-flutter-chat-view-host current))
      (let* ((editable (not (window-parameter window 'aaron-ui-preview)))
             (record (window-parameter window '+agent-view))
             (previous (window-buffer window))
             (dedicated (window-dedicated-p window))
             (chat (+agent-flutter-chat--attach backend))
             (view (+agent-flutter-chat--make-view :chat chat :transcript window :editable editable))
             (name (format "*Flutter Chat · %s*" (string-trim (buffer-name backend) "\\*" "\\*")))
             (composer (and editable (+agent-flutter-chat--composer-for-chat chat name)))
             result)
        (push view (+agent-flutter-chat-views chat))
        (unwind-protect
            (let* ((host (aaron-ui-flutter-open
                          (if editable (concat " " name) name)
                          '(("chat/state" . +agent-flutter-chat--state)
                            ("chat/action" . +agent-flutter-chat--action))
                          (lambda (buffer)
                            (unless (eq (window-buffer window) (or composer buffer))
                              (set-window-dedicated-p window nil)
                              (set-window-buffer window (or composer buffer)))
                            (with-current-buffer buffer
                              (setq-local +agent-view-session-buffer backend
                                          +agent-flutter-chat--view view
                                          default-directory
                                          (buffer-local-value 'default-directory backend))
                              (unless editable
                                (use-local-map
                                 (make-composed-keymap
                                  (list +agent-flutter-chat-transcript-map
                                        +agent-flutter-chat--actions-map)
                                  (current-local-map))))
                              (add-hook 'emacs-flutter-visibility-change-functions
                                        #'+agent-flutter-chat--visibility-changed nil t)
                              (add-hook 'kill-buffer-hook
                                        (lambda () (+agent-flutter-chat--release-view view)) nil t)))
                          (lambda (session _status)
                            (let ((window (+agent-flutter-chat-view-transcript view)))
                              (when (and (buffer-live-p backend) (window-live-p window)
                                         (eq (window-buffer window) (emacs-flutter-visible-buffer session)))
                                (+agent-view--native-chat backend window)))
                            nil)
                          composer
                          :window window :fixed-window t :header-rows (and editable 3)
                          :presentation-buffer composer)))
              (setf (+agent-flutter-chat-view-host view) host)
              (set-window-parameter window '+agent-flutter-chat-view view)
              (when record
                (set-window-parameter window '+agent-view
                                      (plist-put (copy-sequence record) :buffer (window-buffer window))))
              (add-hook 'window-buffer-change-functions #'+agent-flutter-chat--windows)
              (add-hook 'window-state-change-functions #'+agent-flutter-chat--windows)
              (add-hook 'delete-frame-functions #'+agent-flutter-chat--frame-deleted)
              (setq result (emacs-flutter-visible-buffer host))
              (when-let* ((current)
                          ((eq window (+agent-flutter-chat-view-transcript current)))
                          (old-host (+agent-flutter-chat-view-host current)))
                (if (get-buffer-window (emacs-flutter-visible-buffer old-host) t)
                    (+agent-flutter-chat--queue-window-reconciliation)
                  (emacs-flutter-close old-host))))
          (when (window-live-p window)
            (when (and (not result) (buffer-live-p previous))
              (set-window-buffer window previous))
            (set-window-dedicated-p window dedicated))
          (unless result
            (+agent-flutter-chat--release-view view)))
        result))))

(defun +agent-flutter-chat--close (chat)
  "Release CHAT's presentation resources."
  (dolist (view (copy-sequence (+agent-flutter-chat-views chat)))
    (when-let* ((host (+agent-flutter-chat-view-host view)))
      (emacs-flutter-close host)))
  (when (timerp (+agent-flutter-chat-timer chat))
    (cancel-timer (+agent-flutter-chat-timer chat)))
  (setf (+agent-flutter-chat-timer chat) nil)
  (when-let* ((start (+agent-flutter-chat-history-start chat)))
    (set-marker start nil))
  (when (+agent-flutter-chat-subscription chat)
    (+agent-acp-unsubscribe :buffer (+agent-flutter-chat-buffer chat)
                            :subscription (+agent-flutter-chat-subscription chat))
    (setf (+agent-flutter-chat-subscription chat) nil))
  (dolist (entry (+agent-flutter-chat-image-files chat))
    (ignore-errors (delete-file (cdr entry))))
  (when-let* ((archive (+agent-flutter-chat-archive chat)))
    (ignore-errors (delete-file archive)))
  (setq +agent-flutter-chat--models (delq chat +agent-flutter-chat--models))
  (unless +agent-flutter-chat--models
    (when (timerp +agent-flutter-chat--windows-timer)
      (cancel-timer +agent-flutter-chat--windows-timer)
      (setq +agent-flutter-chat--windows-timer nil))
    (remove-hook 'after-load-theme-hook #'+agent-flutter-chat--theme)
    (remove-hook 'window-buffer-change-functions #'+agent-flutter-chat--windows)
    (remove-hook 'window-state-change-functions #'+agent-flutter-chat--windows)
    (remove-hook 'delete-frame-functions #'+agent-flutter-chat--frame-deleted))
  (when (buffer-live-p (+agent-flutter-chat-buffer chat))
    (with-current-buffer (+agent-flutter-chat-buffer chat)
      (when (eq +agent-flutter-chat--model chat)
        (setq +agent-flutter-chat--model nil
              +agent-render--projected-prose nil)))))

(provide 'tools/agent/chat-flutter)
;;; tools/agent/chat-flutter.el ends here
