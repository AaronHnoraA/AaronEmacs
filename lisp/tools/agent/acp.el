;;; tools/agent/acp.el --- Shared boundary for package-managed agent-shell/ACP -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The unmodified package-managed agent-shell and acp.el implementations own physical
;; agent sessions.  Callers own durable business identity.  All coupling to
;; agent-shell implementation details is isolated here so document workers do
;; not serialize agent-shell buffers or private state as canonical data.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'json)
(require 'project)
(require 'ring)
(require 'seq)
(require 'simple)
(require 'tab-line)
(require 'aaron-lib)
(require 'agent-shell)
(require 'acp)
(require 'tools/agent/actions)
(require 'tools/agent/render)
(require 'tools/agent/views)
(+agent-render-mode 1)

(defvar +agent-project-root-functions nil "Queries receiving a directory and returning an optional domain project root.")
(defvar +agent-workspace-functions nil "Queries receiving a root and returning its execution workspace.")
(defvar +agent-session-adopt-functions nil "Called with BUFFER, NAME and ROOT after local session registration.")
(defvar +agent-session-forget-functions nil "Called with BUFFER when it gives up a local session name.")
(defvar +agent-session-id-functions nil "Queries receiving BUFFER and returning an optional domain session id.")
(defvar +agent-session-group-functions nil
  "Read-only queries receiving BUFFER and returning (:key ID :label LABEL).
Adapters use already available associations; they must not start a host or
query disk/network while the shared registry renders.")
(defvar +agent-session-close-functions nil "Called with BUFFER before its process and frontend are ended.")
(defvar +agent-session-operation-functions nil "Predicates receiving OPERATION and BUFFER; non-nil reports a domain capability.")
(defvar +agent-session-action-functions nil "Functions receiving OPERATION, BUFFER and arguments; non-nil handles it.")
(defvar +agent-session-attention-functions nil "Queries receiving BUFFER and returning its domain attention reason.")
(defvar +agent-session-private-functions nil
  "Snapshot predicates; non-nil excludes a session from ordinary selection.")
(defvar +agent-session-private-buffer-functions nil
  "Read-only predicates receiving BUFFER; non-nil makes its session private.
Use registered buffer facts only, without disk or network queries.  Prefer
this hook when a full snapshot is unnecessary for the privacy decision.")
(defvar +agent-acp-previewing nil "Non-nil while a reversible session preview is active.")
(defvar +buffer-end-function)
(defvar +buffer-hide-function)
(defvar +window-buffer-replacement)
(defun +agent-workspace (root)
  "Return ROOT's execution workspace without enabling a domain project."
  (or (run-hook-with-args-until-success '+agent-workspace-functions root) root))
(autoload '+agent-session-restart "tools/agent/sessions")
(autoload '+agent-session-rename "tools/agent/sessions")
(autoload '+agent-session-fork "tools/agent/sessions")
(autoload '+agent-session-side-chat "tools/agent/sessions")
(autoload '+agent-session-jump "tools/agent/sessions")
(autoload '+agent-session-archive "tools/agent/sessions")
(autoload '+agent/pool-switch "tools/agent/sessions" nil t)
(autoload '+agent-session-list "tools/agent/sessions")
(autoload '+agent/changes "tools/agent/sessions" nil t)
(autoload '+agent/queue "tools/agent/queue" nil t)
(autoload '+agent-queue-resume "tools/agent/queue" nil t)


(declare-function magent-start "magent-agent-shell" ())
(declare-function remote-client-file-name "remote" (file &optional context))
(declare-function remote-resolve-emacs-file-name "remote-fs" (file-name &optional directory))
(declare-function remote-prefetch-ancestor-markers "remote-fs" (directory))
(declare-function agent-shell-insert "agent-shell" (&rest args))
(declare-function +agent-webview-chat-focus-input "tools/agent/chat-webview" ())
(declare-function shell-maker-finish-output "shell-maker" (&rest args))
(declare-function evil-define-minor-mode-key "evil-core" (state mode key def &rest bindings))
(declare-function evil-insert-state "evil-states" (&optional arg))
;; Session registry commands for the Agent window live in `tools/agent/sessions',
;; which depends on this boundary.
(declare-function +agent-session-restart "tools/agent/sessions" (&optional buffer))
(declare-function +agent-session-rename "tools/agent/sessions" (&optional buffer new-name))
(declare-function +agent-session-fork "tools/agent/sessions" (&optional buffer child))
(declare-function +agent-session-side-chat "tools/agent/sessions" (&optional buffer))
(declare-function +agent-session-archive "tools/agent/sessions" (&optional buffer))
(declare-function +agent-session-jump "tools/agent/sessions" (&optional buffer))
(declare-function +agent-session-list "tools/agent/sessions" (&optional buffer))
(defvar shell-maker--busy)
(defvar agent-shell-confirm-interrupt)
(defvar shell-maker--config)
(defvar comint-last-prompt)
(defvar +agent-render--pending)
(declare-function agent-shell--live-input-prompt-p "agent-shell" (prompt))

(defun +agent-acp--state (&optional buffer)
  "Return embedded agent-shell state for BUFFER or the current buffer."
  (with-current-buffer (or buffer (current-buffer))
    agent-shell--state))

(defun +agent-acp-state-value (buffer path &optional default)
  "Read PATH from BUFFER's agent-shell state, returning DEFAULT if absent."
  (or (map-nested-elt (+agent-acp--state buffer) path) default))

(defvar-local +agent-acp-strict-restore nil
  "When non-nil, a failed native restore must not create another conversation.")
(put '+agent-acp-strict-restore 'permanent-local t)

(defvar +agent-acp-restore-failed-functions nil
  "Called with (BUFFER SESSION-ID) when BUFFER could not restore SESSION-ID.
The conversation history continues it from its transcript (C63).")

(defun +agent-acp--restore-failed (buffer session-id)
  "Keep failed SESSION-ID visible without manufacturing a new conversation.
A function of `+agent-acp-restore-failed-functions' may continue it instead."
  (with-current-buffer buffer
    (setq-local +agent-acp-last-error (format "Could not restore native session %s" session-id)
                +agent-acp-attention 'failed)
    (agent-shell--update-bootstrapping-fragment
     :state (agent-shell--state) :block-id "restore_failed"
     :body (concat +agent-acp-last-error ". The reference and history were preserved. Choose an existing session or explicitly create a new one."))
    (+agent-acp--changed))
  (run-hook-with-args-until-success '+agent-acp-restore-failed-functions buffer session-id))

(defun +agent-acp--strict-restore-arguments (arguments)
  "Use upstream's failure callback instead of its new-session fallback."
  (let ((buffer (or (plist-get arguments :shell-buffer) (current-buffer))))
    (if (and (buffer-live-p buffer)
             (buffer-local-value '+agent-acp-strict-restore buffer))
        (let ((id (plist-get arguments :session-id)))
          (plist-put (copy-sequence arguments) :on-failure
                     (lambda () (+agent-acp--restore-failed buffer id))))
      arguments)))
(advice-add 'agent-shell--initiate-session-resume-by-id :filter-args
            #'+agent-acp--strict-restore-arguments)

(defvar-local +agent-acp--choose-saved nil
  "Non-nil makes this starting client ask which saved conversation to restore.")

(defun +agent-acp--session-open-p (id)
  "Return non-nil when a live agent buffer already shows native session ID."
  (seq-some (lambda (buffer)
              (and (+agent-acp-agent-buffer-p buffer)
                   (equal id (+agent-acp-state-value buffer '(:session :id)))
                   (not (+agent-acp-client-exited-p buffer))))
            (buffer-list)))

(defun +agent-acp-saved-session-choices (sessions &optional exclude)
  "Return (LABEL . ID) for provider-listed SESSIONS, newest first, except EXCLUDE.
A label reads TITLE · WHEN · short ID, then ● open when another session shows
it, then the name of the folder it belongs to when that is not this one."
  (mapcar (lambda (session)
            (let ((id (map-elt session 'sessionId)))
              (cons (format "%s  ·  %s  ·  %s%s%s"
                            (agent-shell--session-title session)
                            (agent-shell--format-session-date
                             (or (map-elt session 'updatedAt)
                                 (map-elt session 'createdAt) ""))
                            (substring id 0 (min 8 (length id)))
                            (if (+agent-acp--session-open-p id) "  ● open" "")
                            (if-let* ((home (map-elt session '+agent-acp-home)))
                                (format "  ·  %s/" (file-name-nondirectory
                                                    (directory-file-name home)))
                              ""))
                    id)))
          (seq-filter (lambda (session)
                        (let ((id (map-elt session 'sessionId)))
                          (and (stringp id) (not (equal id exclude)))))
                      (agent-shell--sort-sessions-by-recency sessions))))

(defun +agent-acp--outer-project (directory)
  "Return the project folder enclosing DIRECTORY's own repository, or nil.
A repository nested in another shares that folder's conversations."
  (remote-prefetch-ancestor-markers directory)
  (when-let* ((own (locate-dominating-file directory ".git")))
    (locate-dominating-file
     (file-name-directory (directory-file-name (expand-file-name own))) ".git")))

(defun +agent-acp--saved-homes (directory buffer)
  "Return the folders besides DIRECTORY whose conversations BUFFER may resume.
They are BUFFER's project root, which a session started in a vault or a
workspace below it does not share, and the project enclosing DIRECTORY's own
repository; each once, and never DIRECTORY itself."
  (let* ((own (file-name-as-directory (expand-file-name directory)))
         (root (and (buffer-live-p buffer)
                    (buffer-local-value '+agent-acp-session-root buffer)))
         (outer (+agent-acp--outer-project directory))
         homes)
    (dolist (home (list root outer))
      (when (stringp home)
        (let ((home (file-name-as-directory (expand-file-name home))))
          (unless (or (equal home own) (member home homes))
            (push home homes)))))
    (nreverse homes)))

(defun +agent-acp-list-saved (state directory buffer on-success on-failure)
  "List saved conversations in DIRECTORY and its enclosing projects (C55).
Query the provider's session/list for DIRECTORY, BUFFER's project root,
and the project enclosing DIRECTORY's repository.  See
`+agent-acp--saved-homes'.
A conversation from one of those carries `+agent-acp-home', where it must be
resumed.  ON-SUCCESS gets the list; ON-FAILURE gets (ERROR RAW) when
DIRECTORY's own listing fails.  A failed extra listing only omits its rows."
  (let ((homes (+agent-acp--saved-homes directory buffer)))
    (agent-shell--list-sessions
     :state state :cwd (agent-shell--resolve-path directory) :buffer buffer
     :on-failure on-failure
     :on-success
     (lambda (own)
       (cl-labels ((next (rows remaining)
                     (if (null remaining)
                         (funcall on-success rows)
                       (let ((home (car remaining)))
                         (agent-shell--list-sessions
                          :state state :cwd (agent-shell--resolve-path home) :buffer buffer
                          :on-failure (lambda (_error _raw) (next rows (cdr remaining)))
                          :on-success
                          (lambda (sessions)
                            (next (+agent-acp--merge-saved rows sessions home)
                                  (cdr remaining))))))))
         (next own homes))))))

(defun +agent-acp--merge-saved (own sessions outer)
  "Return OWN followed by those of SESSIONS it lacks, marked as living in OUTER."
  (let ((known (mapcar (lambda (session) (map-elt session 'sessionId)) own)))
    (append own
            (mapcar (lambda (session) (cons (cons '+agent-acp-home outer) session))
                    (seq-remove (lambda (session)
                                  (member (map-elt session 'sessionId) known))
                                sessions)))))

(defun +agent-acp-read-saved (prompt choices)
  "Read one of CHOICES with PROMPT, keeping their newest-first order.
Without this a completion UI sorts them by length and history."
  (let ((completion-extra-properties '(:display-sort-function identity
                                       :cycle-sort-function identity)))
    (cdr (assoc (completing-read prompt choices nil t nil nil (caar choices)) choices))))

(defun +agent-acp-saved-home (sessions id)
  "Return the directory conversation ID of SESSIONS must resume in, or nil."
  (when-let* ((session (seq-find (lambda (row) (equal (map-elt row 'sessionId) id)) sessions)))
    (map-elt session '+agent-acp-home)))

(defun +agent-acp-move-to-saved-home (buffer home)
  "Make BUFFER resume in HOME, the folder its conversation belongs to."
  (with-current-buffer buffer
    (setq default-directory (file-name-as-directory home))
    (setq-local +agent-acp-session-root default-directory)))

(defun +agent-acp--abandon-saved (buffer reason)
  "End client BUFFER, which never opened a conversation, reporting REASON."
  (when (+agent-acp-agent-buffer-p buffer) (+agent-acp-kill buffer))
  (message "%s" reason))

(defun +agent-acp--live-session (id directory)
  "Return the buffer already serving native session ID in DIRECTORY, or nil."
  (seq-find (lambda (buffer)
              (and (+agent-acp-agent-buffer-p buffer)
                   (equal id (+agent-acp-state-value buffer '(:session :id)))
                   (equal directory (buffer-local-value 'default-directory buffer))
                   (not (+agent-acp-client-exited-p buffer))))
            (buffer-list)))

(defun +agent-acp--pick-saved (buffer sessions continue)
  "Ask which of SESSIONS BUFFER restores, then call CONTINUE with its identity."
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer
      (let* ((choices (+agent-acp-saved-session-choices sessions))
             (id (condition-case nil
                     (and choices
                          (+agent-acp-read-saved "Resume conversation: " choices))
                   (quit nil)))
             (home (and id (+agent-acp-saved-home sessions id)))
             (live (and id (+agent-acp--live-session id (or home default-directory)))))
        (cond ((null choices)
               (+agent-acp--abandon-saved
                buffer (format "No saved conversations in %s"
                               (mapconcat #'abbreviate-file-name
                                          (cons default-directory
                                                (+agent-acp--saved-homes default-directory buffer))
                                          ", "))))
              ((null id) (+agent-acp--abandon-saved buffer "Resume cancelled"))
              (live (+agent-acp--abandon-saved buffer "That conversation is already open")
                    (+agent-acp-show-buffer live))
              (t (when home (+agent-acp-move-to-saved-home buffer home))
                 (map-put! agent-shell--state :resume-session-id id)
                 (funcall continue)))))))

(defun +agent-acp--choose-saved-session (buffer state continue)
  "List BUFFER's saved conversations, leaving the choice to a clean command loop.
The list arrives in a process callback, which must not read the minibuffer."
  (with-current-buffer buffer (setq +agent-acp--choose-saved nil))
  (if (not (and (map-elt state :supports-session-list)
                (or (map-elt state :supports-session-load)
                    (map-elt state :supports-session-resume))))
      (+agent-acp--abandon-saved buffer "This agent does not list saved conversations")
    (with-current-buffer buffer
      (+agent-acp-list-saved
       state default-directory buffer
       (lambda (sessions)
         (run-at-time 0 nil #'+agent-acp--pick-saved buffer sessions continue))
       (lambda (_error _raw)
         (run-at-time 0 nil #'+agent-acp--abandon-saved buffer
                      "Could not list saved conversations"))))))

(defun +agent-acp--strict-initiate-session (original &rest arguments)
  "Reject an unsupported requested restore before upstream can create anew."
  (let* ((buffer (or (plist-get arguments :shell-buffer) (current-buffer)))
         (state (+agent-acp--state buffer))
         (id (map-elt state :resume-session-id)))
    (cond
     ((buffer-local-value '+agent-acp--choose-saved buffer)
      (+agent-acp--choose-saved-session
       buffer state (lambda () (apply #'+agent-acp--strict-initiate-session
                                      original arguments))))
     ((and id (buffer-local-value '+agent-acp-strict-restore buffer)
           (not (or (map-elt state :supports-session-load)
                    (map-elt state :supports-session-resume))))
      (+agent-acp--restore-failed buffer id))
     (t (apply original arguments)))))
(advice-add 'agent-shell--initiate-session :around #'+agent-acp--strict-initiate-session)

(defun +agent-acp-list-native-sessions (buffer callback &optional page-limit)
  "Read provider-owned native history, then call CALLBACK (ROWS ERROR).
This is a control request, not a model prompt. The adapter owns pagination."
  (let ((state (+agent-acp--state buffer)))
    (if (not (map-elt state :supports-session-list))
        (funcall callback nil "Native session listing is unavailable")
      (with-current-buffer buffer
        (agent-shell--list-sessions
         :state state :cwd (agent-shell--resolve-path default-directory)
         :buffer buffer :page-limit (or page-limit agent-shell-session-list-page-limit)
         :on-success (lambda (rows)
                       (when (and (buffer-live-p buffer) (eq state (+agent-acp--state buffer)))
                         (funcall callback rows nil)))
         :on-failure (lambda (error-object _raw)
                       (when (and (buffer-live-p buffer) (eq state (+agent-acp--state buffer)))
                         (funcall callback nil error-object))))))))

(defvar-local +agent-acp--title-query nil
  "The one in-flight title query for this physical session, or nil.")

(defun +agent-acp--title-query-live-p (query)
  "Whether QUERY still names the current buffer's live execution context."
  (let ((state (plist-get query :state))
        (client (plist-get query :client))
        (process (plist-get query :process)))
    (and (eq state agent-shell--state)
         (eq client (map-elt state :client))
         (eq process (map-elt client :process))
         (processp process) (process-live-p process)
         (not (bound-and-true-p remote-buffer-disconnected-p))
         (equal (plist-get query :session-id) (map-nested-elt state '(:session :id)))
         (equal (plist-get query :directory) default-directory))))

(defun +agent-acp--finish-title-query (buffer query response)
  "Apply title RESPONSE only to BUFFER's current QUERY, then release it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq query +agent-acp--title-query)
        (let ((current (+agent-acp--title-query-live-p query))
              (dirty (plist-get query :dirty)))
          (setq +agent-acp--title-query nil)
          (when (and current response (not dirty)
                     ;; A notification or a new prompt may have supplied a
                     ;; newer title while this read was crossing the link.
                     (equal (plist-get query :title)
                            (map-nested-elt agent-shell--state '(:session :title))))
            (when-let* ((row (seq-find
                             (lambda (row)
                               (equal (map-elt row 'sessionId)
                                      (plist-get query :session-id)))
                             (append (map-elt response 'sessions) nil))))
              (agent-shell--set-session-title (map-elt row 'title))))
          ;; A newer turn needs a fresh answer, but duplicate events for
          ;; the same turn never queue another read or create a timer.
          (when (and current dirty (+agent-acp--title-query-live-p query))
            (+agent-acp--refresh-session-title-a #'ignore)))))))

(defun +agent-acp--refresh-session-title-a (_original &optional _event)
  "Coalesce native title refreshes without starting or resurrecting a client.
Keep upstream's one-page fallback for providers without title notifications."
  (let* ((state agent-shell--state)
         (client (map-elt state :client))
         (process (map-elt client :process))
         (id (map-nested-elt state '(:session :id)))
         (turn (map-elt state :request-count)))
    (when (and (map-elt state :supports-session-list) id
               (processp process) (process-live-p process)
               (not (bound-and-true-p remote-buffer-disconnected-p)))
      (if (and +agent-acp--title-query
               (+agent-acp--title-query-live-p +agent-acp--title-query))
          (unless (equal turn (plist-get +agent-acp--title-query :turn))
            (setf (plist-get +agent-acp--title-query :dirty) t))
        (let* ((buffer (current-buffer))
               (query (list :state state :client client :process process
                            :session-id id :directory default-directory
                            :turn turn :title (map-nested-elt state '(:session :title))
                            :dirty nil)))
          (setq +agent-acp--title-query query)
          (condition-case err
              (acp-send-request
               :client client
               :request (acp-make-session-list-request
                         :cwd (agent-shell--resolve-path default-directory))
               :buffer buffer
               :on-success (lambda (response)
                             (+agent-acp--finish-title-query buffer query response))
               :on-failure (lambda (_error _raw)
                             (+agent-acp--finish-title-query buffer query nil)))
            (error
             (when (eq query +agent-acp--title-query)
               (setq +agent-acp--title-query nil))
             (signal (car err) (cdr err)))))))))

(advice-add 'agent-shell--refresh-session-title :around
            #'+agent-acp--refresh-session-title-a)

(defun +agent-acp--context-field (item key &optional default)
  "Read KEY from a frozen Noema context ITEM."
  (or (map-elt item key) (map-elt item (intern key)) default))

(defun +agent-acp-context-blocks (buffer prompt items)
  "Build ACP content for PROMPT and frozen ITEMS in BUFFER.
Use the same resource block and text fallback contract for research Runs
and private LaTeX exports."
  (let ((embedded (+agent-acp-state-value buffer
                                                '(:prompt-capabilities :embedded-context))))
    (if (and embedded (not (memq embedded '(:false :null))))
        (append
         (list `((type . "text") (text . ,prompt)))
         (mapcar (lambda (item)
                   `((type . "resource")
                     (resource . ((uri . ,(+agent-acp--context-field item "resolvedUri"))
                                  (text . ,(decode-coding-string
                                            (base64-decode-string
                                             (+agent-acp--context-field item "contentBase64"))
                                            'utf-8))
                                  (mimeType . ,(+agent-acp--context-field
                                                item "mediaType" "text/plain; charset=utf-8"))))))
                 items))
      (let ((fallback prompt))
        (dolist (item items)
          (setq fallback
                (concat fallback "\n\n[Noema context: "
                        (+agent-acp--context-field item "ref") "]\n"
                        (decode-coding-string
                         (base64-decode-string
                          (+agent-acp--context-field item "contentBase64"))
                         'utf-8))))
        (list `((type . "text") (text . ,fallback)))))))

(defvar +agent-acp-model-preferences-file
  (locate-user-emacs-file "var/agent/models.json")
  "Local, non-project storage for the last successfully selected model per agent.")

(defconst +agent-acp-task-origins '(subagent probe marginnote latex-export)
  "Task-owned sessions: no interactive preference writeback or durable adoption.")
(defvar +agent-acp-ephemeral-origins)

(defun +agent-acp-temporary-origin-p (origin)
  "Whether ORIGIN owns a temporary task or an explicitly ephemeral side chat."
  (or (memq origin +agent-acp-task-origins)
      (memq origin +agent-acp-ephemeral-origins)))

(defun +agent-acp--read-models ()
  "Read model preferences as data, never as executable Lisp."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents +agent-acp-model-preferences-file)
        (let ((models (json-parse-buffer :object-type 'hash-table)))
          (if (hash-table-p models) models (make-hash-table :test #'equal))))
    (error (make-hash-table :test #'equal))))

(defun +agent-acp--remember-model (identifier model)
  "Remember a successfully selected MODEL for agent IDENTIFIER."
  (when (and identifier (stringp model) (not (string-empty-p model)))
    (condition-case err
        (let ((models (+agent-acp--read-models)))
          (puthash (format "%s" identifier) model models)
          (make-directory (file-name-directory +agent-acp-model-preferences-file) t)
          (with-temp-file +agent-acp-model-preferences-file
            (insert (json-serialize models))))
      (error (message "Could not save agent model preference: %s" (error-message-string err))))))

(defun +agent-acp--remember-interactive-model (identifier model)
  "Remember MODEL for IDENTIFIER only outside session-local task configurations."
  (unless (or (+agent-acp-temporary-origin-p (bound-and-true-p +agent-acp-session-origin))
              (map-nested-elt (agent-shell--state)
                              '(:agent-config :agent-session-local))
              (map-nested-elt (agent-shell--state)
                              '(:agent-config :agent-pinned-model)))
    (+agent-acp--remember-model identifier model)))

(defun +agent-acp--model-config (args)
  "Apply remembered defaults through upstream's normal startup pipeline in ARGS."
  (let* ((config (copy-tree (plist-get args :config)))
         (identifier (map-elt config :identifier))
         (saved (gethash (format "%s" identifier) (+agent-acp--read-models)))
         (fallback (map-elt config :default-model-id)))
    (when (and config (stringp saved)
               (not (map-elt config :agent-pinned-model)))
      (setf (alist-get :default-model-id config)
            (lambda ()
              ;; Providers may remove a model. Do not block startup on a stale ID.
              (if (seq-some (lambda (model) (equal (map-elt model :model-id) saved))
                            (agent-shell--get-available-models (agent-shell--state)))
                  saved
                (when (functionp fallback) (funcall fallback)))))
      (setq args (plist-put (copy-sequence args) :config config)))
    args))

(defun +agent-acp--select-model (original &optional on-success)
  "Remember interactive model selection after ORIGINAL succeeds; reject busy edits."
  (when (or (map-elt (agent-shell--state) :active-requests)
            (run-hook-with-args-until-success '+agent-acp-busy-functions (current-buffer)))
    (user-error "Agent is starting or running; finish/cancel the current turn before changing model"))
  (let ((buffer (current-buffer))
        (identifier (map-nested-elt (agent-shell--state) '(:agent-config :identifier))))
    (funcall original
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (+agent-acp--remember-interactive-model identifier (agent-shell--current-model-id (agent-shell--state)))))
               (when on-success (funcall on-success))))))

(advice-add 'agent-shell--start :filter-args #'+agent-acp--model-config)
(advice-add 'agent-shell-set-session-model :around #'+agent-acp--select-model)

(defun +agent-acp--set-model (original &rest args)
  "Remember successful model changes from upstream's keyboard and mouse UI."
  (let ((buffer (current-buffer))
        (identifier (map-nested-elt (agent-shell--state) '(:agent-config :identifier)))
        (success (plist-get args :on-success)))
    (apply original
           (plist-put (copy-sequence args) :on-success
                      (lambda ()
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (+agent-acp--remember-interactive-model
                             identifier (agent-shell--current-model-id (agent-shell--state)))))
                        (when success (funcall success)))))))

(advice-add 'agent-shell--config-option-set-model-id :around #'+agent-acp--set-model)

(defun +agent-acp-available-model-ids (&optional buffer)
  "Return model IDs advertised by the ACP session in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (mapcar (lambda (model) (map-elt model :model-id))
            (agent-shell--get-available-models (agent-shell--state)))))

(defun +agent-acp-current-model-id (&optional buffer)
  "Return the selected ACP model ID in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (agent-shell--current-model-id (agent-shell--state))))

(defun +agent-acp-export-model-id (model-id &optional buffer)
  "Resolve export MODEL-ID against models advertised in BUFFER.
Claude's Sonnet alias may be advertised with a versioned model ID."
  (let ((available (+agent-acp-available-model-ids buffer)))
    (or (and (member model-id available) model-id)
        (and (equal model-id "sonnet")
             (seq-find (lambda (id)
                         (and (stringp id)
                              (string-match-p "sonnet" (downcase id))))
                       available)))))

(defun +agent-acp-pinned-config (config model-id effort)
  "Return a copy of CONFIG pinned to MODEL-ID at reasoning EFFORT.
EFFORT may be a string or a function returning the current configured level.
A task that owns its session (LaTeX export, MarginNote sync) chooses its own
model; the pin keeps that choice out of the remembered interactive model."
  (let* ((copy (copy-tree config))
         (effort-key (pcase (map-elt copy :identifier)
                       ('codex "reasoning_effort")
                       ('claude-code "effort")
                       ('antigravity "thought_level")
                       ('pi "thinkingLevel")))
         (pin-model (and (stringp model-id) (not (string-empty-p model-id))))
         (pin-effort (and effort-key
                          (or (functionp effort)
                              (and (stringp effort) (not (string-empty-p effort))))))
         (default-options (map-elt copy :default-config-options)))
    ;; Effort-only task configurations need the same writeback fence as models.
    (setf (alist-get :agent-session-local copy) t)
    (when pin-model
      (setf (alist-get :agent-pinned-model copy) model-id
            (alist-get :default-model-id copy)
            (lambda () (+agent-acp-export-model-id model-id))))
    (when (or pin-model pin-effort)
      (setf (alist-get :default-config-options copy)
            (lambda ()
              (let* ((options (if (functionp default-options)
                                  (funcall default-options)
                                default-options))
                     (state (and (derived-mode-p 'agent-shell-mode) agent-shell--state))
                     ;; Defaults accept advertised IDs and ACP category aliases.
                     ;; Remove both spellings of anything the task owns.
                     (kept (seq-remove
                            (lambda (entry)
                              (let* ((key (car-safe entry))
                                     (category (map-elt (agent-shell--resolve-config-option state key)
                                                        :category)))
                                (or (and pin-model (or (equal key "model") (equal category "model")))
                                    (and pin-effort (or (equal key effort-key)
                                                        (equal key "thought_level")
                                                        (equal category "thought_level"))))))
                            options)))
                (if pin-effort
                    ;; A retained model/mode can change which efforts exist.
                    (append kept (list (cons effort-key (if (functionp effort) (funcall effort) effort))))
                  kept)))))
    copy))



(defvar-local +agent-acp--task-options-verified-state nil
  "Physical ACP state whose initial task options have been verified.")

(defun +agent-acp-verify-task-options ()
  "Verify explicit task options before the first tracked prompt is sent.
Unavailable or rejected options must not silently fall back to another model
or effort.  Later intentional changes within this session remain possible."
  (let* ((state (agent-shell--state))
         (options (map-nested-elt state '(:agent-config :agent-task-options))))
    (when (and options (not (eq state +agent-acp--task-options-verified-state)))
      (when-let* ((model (plist-get options :model)))
        (let ((resolved (+agent-acp-export-model-id model)))
          (unless (and resolved (equal resolved (+agent-acp-current-model-id)))
            (user-error "Task model %s was not selected (actual: %s)"
                        model (+agent-acp-current-model-id)))))
      (when-let* ((effort (plist-get options :effort)))
        (unless (equal effort (agent-shell--current-thought-level-id state))
          (user-error "Task effort %s was not selected (actual: %s)"
                      effort (agent-shell--current-thought-level-id state))))
      (setq +agent-acp--task-options-verified-state state))))

(defun +agent-acp-set-model (model-id &optional buffer)
  "Select MODEL-ID in BUFFER through ACP after checking session state."
  (with-current-buffer (or buffer (current-buffer))
    (unless (map-nested-elt (agent-shell--state) '(:session :id))
      (user-error "No active agent session"))
    (when (or (map-elt (agent-shell--state) :active-requests)
              (run-hook-with-args-until-success '+agent-acp-busy-functions (current-buffer)))
      (user-error "Agent is starting or running; finish/cancel the current turn before changing model"))
    (unless (member model-id (+agent-acp-available-model-ids))
      (user-error "Model is not available in this session: %s" model-id))
    (unless (equal model-id (+agent-acp-current-model-id))
      (agent-shell--config-option-set-model-id :model-id model-id))))

(defun +agent-acp-agent-buffer-p (buffer)
  "Return non-nil when BUFFER is an embedded agent-shell session."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer (derived-mode-p 'agent-shell-mode))))

(defvar-local +agent-acp-session-name nil
  "D-031 session name served by this agent-shell buffer, or nil.")
(put '+agent-acp-session-name 'permanent-local t)

(defvar-local +agent-acp-retired nil
  "Non-nil after a newer physical generation takes this session's name.")
(put '+agent-acp-retired 'permanent-local t)

(defvar-local +agent-acp-session-agent nil
  "Agent id of the session served by this agent-shell buffer.")
(put '+agent-acp-session-agent 'permanent-local t)

(defvar-local +agent-acp-session-root nil
  "Project root of the session served by this agent-shell buffer.")
(put '+agent-acp-session-root 'permanent-local t)

(defvar-local +agent-acp--session-token nil
  "Opaque identity this session's Agent process carries (C66), or nil until used.")
(put '+agent-acp--session-token 'permanent-local t)

(defun +agent-acp-session-token (buffer)
  "Return agent BUFFER's session token, creating it on first use.
It survives client restarts, so a restarted process keeps its identity."
  (with-current-buffer buffer
    (or +agent-acp--session-token
        (setq-local +agent-acp--session-token
                    (format "%s-%08x" (format-time-string "%s") (random #xffffffff))))))

(defun +agent-acp-session-buffer-for-token (token)
  "Return the live agent buffer whose session token is TOKEN, or nil."
  (and (stringp token) (not (string-empty-p token))
       (seq-find (lambda (buffer)
                   (and (+agent-acp-agent-buffer-p buffer)
                        (equal (buffer-local-value '+agent-acp--session-token buffer) token)))
                 (buffer-list))))

(defun +agent-acp--session-environment-a (args)
  "Give the ACP client of an agent buffer NOEMA_AGENT_SESSION, its session token.
ARGS are `acp-make-client' keyword arguments.  The Noema API client sends the
token with document writes, so a proposal names its author (C66) without the
model passing anything; the Agent's own logic is unchanged."
  (let ((buffer (plist-get args :context-buffer)))
    (if (not (+agent-acp-agent-buffer-p buffer))
        args
      (let ((copy (copy-sequence args)))
        (plist-put copy :environment-variables
                   (append (plist-get args :environment-variables)
                           (list (concat "NOEMA_AGENT_SESSION="
                                         (+agent-acp-session-token buffer)))))))))

(advice-add 'acp-make-client :filter-args #'+agent-acp--session-environment-a)

(defvar-local +agent-acp-session-file nil
  "Primary document file of this collaborator, or nil at project level (C65).
Set through `+agent-binding-set'; see tools/agent/binding.")
(put '+agent-acp-session-file 'permanent-local t)

(defvar-local +agent-acp-session-origin nil
  "How this agent-shell buffer was started.
One of `run', `popup', `manual', `foreign', `pi', `takeover', `probe',
`marginnote' (a MarginNote sync task), `latex-export' or `side' (an
ephemeral side chat, see `+agent-acp-ephemeral-origins').
Every entry point records it through `+agent-acp-adopt' so one project
view can list and manage sessions whatever opened them.")
(put '+agent-acp-session-origin 'permanent-local t)

(defvar-local +agent-acp-display-buffer-function nil
  "Optional explicit domain display or preferred popup surface.
The function receives the live agent buffer.  Conventional placement and
return belong to windows; obsolete manual/popup window closures are ignored.")
(put '+agent-acp-display-buffer-function 'permanent-local t)

(defvar-local +agent-acp--origin-window nil
  "Obsolete buffer-level source, retained for compatibility.
New views store their return point on the window through tools/agent/views.")
(put '+agent-acp--origin-window 'permanent-local t)

(defvar-local +agent-acp-last-used-at nil
  "Time this Noema-owned physical Session was last used or displayed.")
(put '+agent-acp-last-used-at 'permanent-local t)

(defvar-local +agent-acp-context-warning-level 0
  "Highest Noema context pressure warning emitted for this physical Session.")
(put '+agent-acp-context-warning-level 'permanent-local t)

;; D-033: every physical agent-shell buffer stays out of the global tab-line
;; and tab-bar.  A project's sessions are tabs of one bottom-right Agent
;; window; each tab is the session's own interactive agent-shell buffer.

(autoload '+agent-session-menu "tools/agent/menu" nil t)
(declare-function +agent-binding-set "tools/agent/binding" (buffer file))

(defvar +agent-prefix-map)
(defvar +agent-acp-tabs-mode-map (make-sparse-keymap)
  "Keymap for managing sessions inside the Agent window.")

;; Bound at top level, not in the `defvar' initial value: reloading this file
;; must update the keymap that live Agent buffers already use.  Only what moves
;; between views lives here; agent-shell keeps its own keys, and every other
;; action is in `+agent-actions' (`?', `C-c C-z', `C-c A', or a slash command).
(dolist (binding '(("C-c C-n" . +agent-acp-next-session)
                   ("C-c C-p" . +agent-acp-previous-session)
                   ("C-c C-e" . +agent-acp-focus-input)
                   ("C-c C-o" . +agent-acp-hide)
                   ("C-c C-l" . +agent-acp-session-manager)
                   ("C-c C-z" . +agent-session-menu)
                   ([remap agent-shell-interrupt] . +agent-acp-stop)
                   ("?" . +agent-acp-help-or-insert)))
  (define-key +agent-acp-tabs-mode-map
              (if (stringp (car binding)) (kbd (car binding)) (car binding))
              (cdr binding)))
;; A reload must also drop keys an older load bound.
(dolist (key '("C-c C-a" "C-c C-v" "C-c C-x" "C-c C-r" "C-c C-k" "C-c M-k" "C-c C-w"
               "C-c C-f" "C-c C-t" "C-c C-q" "C-c C-d" "C-c C-j" "C-c ?"))
  (define-key +agent-acp-tabs-mode-map (kbd key) nil t))

(define-minor-mode +agent-acp-tabs-mode
  "Keep native Agent Shell command bindings for execution buffers.

\\{+agent-acp-tabs-mode-map}"
  :lighter nil :keymap +agent-acp-tabs-mode-map)

(with-eval-after-load 'evil
  ;; Normal state owns `?' for search; in an Agent window it is help.
  (when (fboundp 'evil-define-minor-mode-key)
    (evil-define-minor-mode-key 'normal '+agent-acp-tabs-mode
      (kbd "?") #'+agent-acp-help-or-insert)
    (dolist (state '(normal insert visual motion))
      (evil-define-minor-mode-key state '+agent-acp-tabs-mode
        (kbd "C-c C-e") #'+agent-acp-focus-input))))

(defun +agent-acp--sync-shell-buffer-name (buffer)
  "Keep shell-maker's native input/output target attached to BUFFER.
The registry gives sessions stable display names.  Shell-maker resolves its
process through this buffer-local name, so it must follow every rename."
  (with-current-buffer buffer
    (setq-local shell-maker--buffer-name-override (buffer-name))))

(defun +agent-acp--make-buffer-visible (buffer)
  "Migrate managed agent BUFFER out of Emacs's internal-buffer namespace."
  (when (and (+agent-acp-agent-buffer-p buffer)
             (string-prefix-p " *Agent · " (buffer-name buffer)))
    (with-current-buffer buffer
      (rename-buffer (substring (buffer-name) 1) t)
      (+agent-acp--sync-shell-buffer-name buffer))))

(defun +agent-acp--workspace-root (root)
  "Normalize ROOT with Remote's client projection when available."
  (let ((root (or root default-directory)))
    (if (and (fboundp 'remote-canonicalize-emacs-file-name)
             (fboundp 'remote-client-file-name))
        (let ((logical (remote-canonicalize-emacs-file-name root)))
          (file-name-as-directory (or (remote-client-file-name logical) logical)))
      (file-name-as-directory (expand-file-name root)))))

(defun +agent-acp--tab-key (buffer)
  "Return agent BUFFER's stable tab key: named, then retired."
  (let ((name (buffer-local-value '+agent-acp-session-name buffer)))
    (cons (if name 0 1)
          (or name (buffer-name buffer)))))

(defun +agent-session-kind (session)
  "Return the management kind of a SESSION snapshot or physical buffer.
Pi's managed roles are independent of the provider used by ordinary agents."
  (let ((origin (if (bufferp session)
                    (and (buffer-live-p session) (buffer-local-value '+agent-acp-session-origin session))
                  (or (plist-get session :origin)
                      (when-let* ((buffer (plist-get session :buffer)) ((buffer-live-p buffer)))
                        (buffer-local-value '+agent-acp-session-origin buffer))))))
    (if (memq origin '(pi pi-emacs pi-project)) 'pi 'agent)))

(defun +agent-acp--management-domain (buffer)
  "Read BUFFER's logical management role, independently of its provider."
  (if (eq (+agent-session-kind buffer) 'agent) 'agent
    (if (eq (buffer-local-value '+agent-acp-session-origin buffer) 'pi-emacs) 'pi-emacs 'pi-project)))

(defun +agent-acp-session-manager ()
  "Open the current chat's management owner."
  (interactive)
  (unless (run-hook-with-args-until-success '+agent-session-action-functions 'manage (current-buffer))
    (if (eq (+agent-session-kind (current-buffer)) 'pi)
        (user-error "Pi's session owner is not attached")
      (call-interactively #'+agent/manager))))

(defun +agent-pool-key (session)
  "Stable project-pool identity of shared SESSION; no host discovery or I/O."
  (list (or (plist-get session :target) "local")
        (+agent-acp--workspace-root (or (plist-get session :root)
                                       (plist-get session :workspace)))))

(defun +agent-acp--buffer-pool-key (buffer &optional root)
  "Return BUFFER's pool identity using already registered state."
  (with-current-buffer buffer
    (+agent-pool-key (list :root (or root +agent-acp-session-root)
                           :target (and (fboundp 'remote-file-name-target)
                                        (remote-file-name-target default-directory))))))

(defun +agent-acp--tab-buffers (&optional root)
  "Query the current chat's management domain, including retired generations."
  (let* ((kind (+agent-session-kind (current-buffer)))
         (main (eq +agent-acp-session-origin 'pi-emacs))
         (buffers (+agent-pool-buffers (or root +agent-acp-session-root) nil kind)))
    (if (eq kind 'agent)
        (seq-remove (lambda (buffer) (buffer-local-value '+agent-acp-background buffer)) buffers)
      (seq-filter (lambda (buffer)
                    (eq main (eq (buffer-local-value '+agent-acp-session-origin buffer) 'pi-emacs)))
                  buffers))))

(defun +agent-acp--project-buffers (&optional root)
  "Return the current management domain's user-facing tabs in order."
  (sort
   (seq-filter (lambda (buffer)
                 (or (not (+agent-acp-retired-p buffer))
                     (+agent-acp-busy-p buffer)
                     (> (+agent-acp-pending-prompt-count buffer) 0)
                     (+agent-acp--unsent-input-p buffer)))
               (+agent-acp--tab-buffers root))
   (lambda (left right)
     (let ((left (+agent-acp--tab-key left)) (right (+agent-acp--tab-key right)))
       (if (= (car left) (car right)) (string-lessp (cdr left) (cdr right))
         (< (car left) (car right)))))))

(defun +agent-acp--tab-label (buffer)
  "Return the tab label of agent BUFFER."
  (with-current-buffer buffer
    (cond
     (+agent-acp-session-name
      (format "%s · %s" +agent-acp-session-name
              (or +agent-acp-session-agent "agent")))
     ;; A retired buffer gave its name to a newer physical session.
     ((string-match "\\*\\(?:Noema \\)?Agent · \\(.+\\) @ [^*]*\\*" (buffer-name))
      (format "%s (retired)" (match-string 1 (buffer-name))))
     (t (string-trim (buffer-name))))))

(defun +agent-acp-retired-p (buffer)
  "Whether BUFFER relinquished its name to a new physical generation."
  (and (buffer-live-p buffer)
       (or (buffer-local-value '+agent-acp-retired buffer)
           (string-match-p " (retired)\\(?:<[0-9]+>\\)?\\'" (buffer-name buffer)))
       (not (buffer-local-value '+agent-acp-session-name buffer))))

(defun +agent-session-group (buffer)
  "Return BUFFER's source group without imposing a second execution owner."
  (or (and (+agent-acp-retired-p buffer) '(:key retired :label "Previous generations"))
      (run-hook-with-args-until-success '+agent-session-group-functions buffer)
      (pcase (buffer-local-value '+agent-acp-session-origin buffer)
        ('popup '(:key popup :label "Portal"))
        ('side '(:key side :label "Side conversations"))
        ('worktree '(:key worktree :label "Worktrees"))
        (_ '(:key interactive :label "Interactive")))))

(defun +agent-acp--install-workspace-tabs (buffer)
  "Register agent BUFFER with its project view and command bindings."
  (+agent-acp--make-buffer-visible buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (+agent-acp-agent-buffer-p buffer)
        (setq-local +buffer-end-function #'+agent-acp-close
                    +buffer-hide-function #'+agent-acp-hide)
        (+agent-acp--install-close-hooks-h))
      (+agent-acp--sync-shell-buffer-name buffer)
      (setq-local tab-line-exclude t)
      ;; Hooks installed by the transcript-copy workspace of an older load.
      (remove-hook 'after-change-functions '+agent-acp--workspace-source-changed t)
      (remove-hook 'kill-buffer-hook '+agent-acp--workspace-source-killed t)
      (unless +agent-acp-tabs-mode
        (+agent-acp-tabs-mode 1)))))

(defun +agent-acp-switch-session ()
  "Show another live agent session of this project in the Agent window."
  (interactive)
  (call-interactively (if (eq (+agent-session-kind (current-buffer)) 'pi)
                         #'+agent-acp-session-manager #'+agent/pool-switch)))

(defun +agent-acp-next-session (&optional count)
  "Show the COUNTth next session tab of this project in the Agent window."
  (interactive "p")
  (let* ((buffer (+agent-acp-command-buffer))
         (root (buffer-local-value '+agent-acp-session-root buffer))
         (buffers (with-current-buffer buffer (+agent-acp--project-buffers root)))
         (index (seq-position buffers buffer)))
    (unless buffers
      (user-error "No live agent session in this project"))
    (+agent-acp-show-buffer
     (nth (mod (+ (or index 0) (or count 1)) (length buffers)) buffers))))

(defun +agent-acp-previous-session (&optional count)
  "Show the COUNTth previous session tab of this project in the Agent window."
  (interactive "p")
  (+agent-acp-next-session (- (or count 1))))

(defvar +agent-acp-busy-functions nil
  "Abnormal hook called with an agent buffer; non-nil while a Run uses it.")

(defvar +agent-acp-stop-functions nil
  "Abnormal hook called with an agent buffer; non-nil after one stopped its Run.")

(defvar-local +agent-acp--prompt-owed nil
  "Non-nil when a Noema-driven turn ended without a live input prompt yet.")

(defun +agent-acp--default-buffer ()
  "Return the agent buffer a command should act on from the current context."
  (or (and (+agent-acp-agent-buffer-p (current-buffer)) (current-buffer))
      (when-let* ((window (+agent-acp--workspace-window)))
        (+agent-view-session (window-buffer window)))
      (let ((directory (expand-file-name default-directory)))
        (seq-find (lambda (buffer)
                    (and (+agent-acp-agent-buffer-p buffer)
                         (when-let* ((root (buffer-local-value '+agent-acp-session-root buffer)))
                           (string-prefix-p root directory))))
                  (buffer-list)))))

(defun +agent-acp-command-buffer (&optional buffer)
  "Return BUFFER or the agent buffer of the current context, or signal."
  (let ((candidate (or (and buffer (+agent-view-session buffer))
                       (and +agent-view-session-buffer
                            (+agent-view-session (current-buffer)))
                       (and (not (+agent-acp-agent-buffer-p (current-buffer)))
                            (buffer-local-value '+agent-view-session-buffer (window-buffer)))
                       (+agent-acp--default-buffer))))
    (unless (+agent-acp-agent-buffer-p candidate)
      (user-error "No agent session here"))
    candidate))

(declare-function agent-shell-fork-tree "agent-shell-fork-tree" ())
(defvar agent-shell-fork-tree--source)

(defun +agent-acp-conversation-tree (&optional buffer)
  "Browse BUFFER's native ACP conversation tree in the Noema workflow.
The tree is an in-memory view of native sessions in the agent's workspace;
Noema's named Sessions list and WorkNode DAG retain their own meanings."
  (interactive)
  (let ((source (+agent-acp-command-buffer buffer)))
    (unless (and (+agent-session-capability-p source :list)
                 (+agent-session-capability-p source :load))
      (user-error "This agent needs ACP session/list and session/load for a conversation tree"))
    (unless (require 'agent-shell-fork-tree nil t)
      (user-error "agent-shell-fork-tree is not installed; restore packages from package-lock.el"))
    (with-current-buffer source
      ;; Upstream resolves the ACP cwd to a target-native path, then calls
      ;; `file-truename' on it.  On a remote target that would inspect this
      ;; machine's filesystem.  The Noema process directory is already the
      ;; canonical ACP cwd, so keep that native path verbatim for tree lookup.
      (cl-letf (((symbol-function 'file-truename) #'identity))
        (agent-shell-fork-tree)))))

(defun +agent-acp--conversation-tree-visit-a (original &rest args)
  "Bring an upstream tree continuation or fork into Noema's Agent workspace."
  (let* ((source agent-shell-fork-tree--source)
         (root (and (buffer-live-p source)
                    (buffer-local-value '+agent-acp-session-root source)))
         (agent (and (buffer-live-p source)
                     (+agent-acp-state-value source '(:agent-config :identifier))))
         (directory (and (buffer-live-p source)
                         (expand-file-name (buffer-local-value 'default-directory source))))
         (all-shells (symbol-function 'agent-shell-buffers))
         ;; Upstream's endpoint reuse checks the native ID alone.  IDs are
         ;; scoped to an agent and execution directory in Noema, including
         ;; remote targets, so narrow that lookup during this action.
         (window (cl-letf (((symbol-function 'agent-shell-buffers)
                            (lambda ()
                              (seq-filter
                               (lambda (buffer)
                                 (and (equal agent (+agent-acp-state-value
                                                    buffer '(:agent-config :identifier)))
                                      (equal directory
                                             (expand-file-name
                                              (buffer-local-value 'default-directory buffer)))))
                               (funcall all-shells)))))
                   (apply original args)))
         (target (and (window-live-p window) (window-buffer window))))
    (when (+agent-acp-agent-buffer-p target)
      ;; The upstream tree starts a native ACP session.  Give a newly created
      ;; branch a Noema name, so Sessions and context handoff can find it.
      (unless (buffer-local-value '+agent-acp-session-name target)
        (+agent-acp-adopt target :origin 'tree :root root))
      (+agent-acp-show-buffer target)
      (when (and (window-live-p window)
                 (not (window-parameter window 'agent-workspace))
                 (eq (window-buffer window) target))
        (quit-window nil window)))
    window))

(with-eval-after-load 'agent-shell-fork-tree
  (advice-add 'agent-shell-fork-tree--visit :around
              #'+agent-acp--conversation-tree-visit-a))

(defun +agent-acp-client-exited-p (buffer)
  "Whether BUFFER's ACP client process existed and has ended.
Nothing that process owed can still arrive, so its requests are history."
  (let ((process (+agent-acp-state-value buffer '(:client :process))))
    (and (processp process) (not (process-live-p process)))))

(defun +agent-acp--permission-request (state)
  "Return the tool call in STATE awaiting a permission answer, or nil."
  (cdr (seq-find (lambda (entry) (map-elt (cdr entry) :permission-request-id))
                 (map-elt state :tool-calls))))

(defun +agent-acp--pending-elicitation (state)
  "Return the form in STATE awaiting an answer, or nil."
  (cdr (seq-find (lambda (entry) (eq (map-elt (cdr entry) :status) 'pending))
                 (map-elt state :elicitations))))

(defun +agent-acp--working-requests-p (state)
  "Whether STATE has work beyond a read-only native-history query.
Unknown requests remain protected; pending RPCs still exclude auto-retention."
  (cl-some (lambda (request)
             (not (and (listp request) (equal (map-elt request :method) "session/list"))))
           (map-elt state :active-requests)))

(defun +agent-acp-request-active-p (buffer)
  "Whether protocol requests or a domain execution still own BUFFER."
  (when (and (+agent-acp-agent-buffer-p buffer)
             (not (buffer-local-value 'remote-buffer-disconnected-p buffer)))
    (or (and (not (+agent-acp-client-exited-p buffer))
             (let ((state (+agent-acp--state buffer)))
               (or (+agent-acp--working-requests-p state)
                   (+agent-acp--permission-request state)
                   (+agent-acp--pending-elicitation state))))
        (run-hook-with-args-until-success '+agent-acp-busy-functions buffer))))

(defun +agent-acp-busy-p (buffer)
  "Return non-nil while agent BUFFER answers a prompt or serves a Noema Run."
  (and (+agent-acp-agent-buffer-p buffer)
       (not (buffer-local-value 'remote-buffer-disconnected-p buffer))
       (or (and (buffer-local-value 'shell-maker--busy buffer)
                (not (+agent-acp-client-exited-p buffer)))
           (+agent-acp-request-active-p buffer))))

(defvar-local +agent-acp--held-prompts nil
  "Queued prompts a stop or failure took out of automatic delivery.
agent-shell sends `:pending-prompts' after any later turn that ends normally,
so a queue the person stopped must not stay there.  See C37.")
(put '+agent-acp--held-prompts 'permanent-local t)

(defun +agent-acp-held-prompt-count (buffer)
  "Return how many of BUFFER's queued prompts wait for an explicit resume."
  (if (buffer-live-p buffer)
      (length (buffer-local-value '+agent-acp--held-prompts buffer))
    0))

(defun +agent-acp-pending-prompt-count (buffer)
  "Return how many prompts the person queued in agent BUFFER, held ones included.
agent-shell owns delivery of its native queue; `tools/agent/queue' edits both
parts, and lists read this count to show queued intent."
  (if (buffer-live-p buffer)
      (+ (+agent-acp-held-prompt-count buffer)
         (length (ignore-errors
                   (map-elt (buffer-local-value 'agent-shell--state buffer) :pending-prompts))))
    0))

(defun +agent-acp--hold-queue ()
  "Move the current buffer's native queue out of automatic delivery.
Upstream asks with `y-or-n-p' from the ACP response callback when a cancelled
turn leaves prompts queued.  Emptying the queue from the turn event, which runs
just before that question, keeps every prompt and asks nothing."
  (when-let* ((pending (map-elt agent-shell--state :pending-prompts)))
    (setq +agent-acp--held-prompts (append +agent-acp--held-prompts pending))
    (map-put! agent-shell--state :pending-prompts nil)
    (condition-case nil
        (agent-shell--update-fragment
         :state agent-shell--state
         :block-id (format "%s-queue-held" (map-elt agent-shell--state :request-count))
         :label-left "Queue held"
         :body (format "%d queued prompt%s held. Review, edit or resume them with C-c A q."
                       (length +agent-acp--held-prompts)
                       (if (cdr +agent-acp--held-prompts) "s" ""))
         :create-new t :navigation 'never
         :above-last-prompt (not (shell-maker-busy)))
      (error nil))
    t))

;;;; A declined steer keeps its prompt (C37)

(defvar +agent-acp--steer-prompt nil
  "The text of the steer being sent, while its request is built.")

(defvar +agent-acp--steer-interrupted nil
  "A cons while a steering answer runs; its car turns t if that answer interrupts.")

(defun +agent-acp--steer-prompt-a (original &rest args)
  "Remember the text ORIGINAL steers, for its request to keep."
  (let ((+agent-acp--steer-prompt (plist-get args :prompt)))
    (apply original args)))

(defun +agent-acp--note-steer-interrupt-a (&rest _)
  "Note that a steering answer interrupted its turn."
  (when (consp +agent-acp--steer-interrupted)
    (setcar +agent-acp--steer-interrupted t)))

(defun +agent-acp--hold-declined-steer (buffer prompt)
  "Put PROMPT, a steer BUFFER's agent declined, first in the held queue.
The input was cleared when it was sent and agent-shell keeps no copy, so
without this the text is gone.  It was meant for now, so it goes before
whatever was queued; the person resumes or edits it (C37, C39)."
  (when (and (buffer-live-p buffer) (stringp prompt)
             (not (string-empty-p (string-trim prompt))))
    (with-current-buffer buffer
      (push prompt +agent-acp--held-prompts)
      (condition-case nil
          (agent-shell--update-fragment
           :state agent-shell--state
           :block-id (format "%s-steer-held" (map-elt agent-shell--state :request-count))
           :label-left "Steer held"
           :body "The declined prompt is held. Review, edit or resume it with C-c A q."
           :create-new t :navigation 'never
           :above-last-prompt (not (shell-maker-busy)))
        (error nil))
      (+agent-acp--changed))))

(defun +agent-acp--keep-declined-steer-a (original &rest args)
  "Send ORIGINAL's request; when it is a steer that gets declined, hold its text.
agent-shell answers a declined steer, by error or by outcome, by
interrupting the turn from the response callback, and never otherwise; so
an interrupt during the callback is the decline, without repeating
agent-shell's reading of each agent's outcomes."
  (let ((prompt +agent-acp--steer-prompt)
        (request (plist-get args :request)))
    (when (and prompt (equal (map-elt request :method) "_session/steering"))
      (let ((buffer (or (plist-get args :buffer)
                        (map-elt (plist-get args :state) :buffer))))
        (dolist (key '(:on-success :on-failure))
          (when-let* ((callback (plist-get args key)))
            ;; `dolist' reuses KEY's binding; each asynchronous callback must
            ;; remember whether it is the failure path after the loop ends.
            (let ((failure-p (eq key :on-failure)))
              (setq args
                    (plist-put args key
                               (lambda (&rest callback-args)
                                 (let ((+agent-acp--steer-interrupted (list nil)))
                                   (apply callback callback-args)
                                   (when (or failure-p
                                             (car +agent-acp--steer-interrupted))
                                     (+agent-acp--hold-declined-steer buffer prompt)))))))))))
    (apply original args)))

(advice-add 'agent-shell-experimental--send-steering :around #'+agent-acp--steer-prompt-a)
(advice-add 'agent-shell--send-request :around #'+agent-acp--keep-declined-steer-a)
(advice-add 'agent-shell-interrupt :before #'+agent-acp--note-steer-interrupt-a)

;;;; Antigravity steers with another session/prompt

(cl-defstruct (+agent-acp--agy-turn (:constructor +agent-acp--agy-turn-create))
  (pending 0) (sequence 0) (response-sequence -1) response failure on-success on-failure)

(defvar-local +agent-acp--agy-turn nil
  "Completion state shared by a prompt and its in-flight Antigravity steers.")

(defun +agent-acp--agy-steering-p (state)
  "Whether STATE uses the configured Antigravity CLI's native prompt steering."
  (and (eq (map-nested-elt state '(:agent-config :identifier)) 'antigravity)
       (not (map-elt state :supports-steering))))

(defun +agent-acp--agy-settle-request (turn)
  "Release one pending request and notify TURN's owner once the last settles."
  (when (and (eq turn +agent-acp--agy-turn)
             (zerop (cl-decf (+agent-acp--agy-turn-pending turn))))
    (setq +agent-acp--agy-turn nil)
    (if-let* ((failure (+agent-acp--agy-turn-failure turn)))
        (when-let* ((callback (+agent-acp--agy-turn-on-failure turn)))
          (apply callback failure))
      (when-let* ((callback (+agent-acp--agy-turn-on-success turn)))
        (funcall callback (+agent-acp--agy-turn-response turn))))))

(defun +agent-acp--agy-prompt-finished (turn sequence text response failure)
  "Record a reply in TURN, keeping the result of its latest accepted prompt."
  (when (eq turn +agent-acp--agy-turn)
    (unwind-protect
        (cond
         ((and failure text)
          (when (or remote-buffer-disconnected-p (+agent-acp-client-exited-p (current-buffer)))
            (setf (+agent-acp--agy-turn-failure turn) failure))
          (+agent-acp--hold-queue)
          (+agent-acp--hold-declined-steer (current-buffer) text))
         (failure (setf (+agent-acp--agy-turn-failure turn) failure))
         ((> sequence (+agent-acp--agy-turn-response-sequence turn))
          (setf (+agent-acp--agy-turn-response-sequence turn) sequence
                (+agent-acp--agy-turn-response turn) response)))
      (+agent-acp--agy-settle-request turn))))

(cl-defun +agent-acp--agy-track-prompt-a
    (original &rest args &key state request buffer on-success on-failure sync &allow-other-keys)
  "Keep ORIGINAL's Antigravity prompt open through any steering requests."
  (let ((buffer (or buffer (map-elt state :buffer))))
    (if (and (equal (map-elt request :method) "session/prompt")
             (+agent-acp--agy-steering-p state) (not sync) (buffer-live-p buffer))
        (with-current-buffer buffer
          (let* ((text (map-elt request :agy-steer-text))
                 (turn (if text +agent-acp--agy-turn
                         (+agent-acp--agy-turn-create :on-success on-success :on-failure on-failure)))
                 (sequence (cl-incf (+agent-acp--agy-turn-sequence turn)))
                 settled)
            (setq +agent-acp--agy-turn turn)
            (cl-incf (+agent-acp--agy-turn-pending turn))
            ;; agent-shell removes requests by equality. Distinguish two
            ;; identical prompts locally; acp.el sends only method and params.
            (push (cons :agy-prompt-sequence sequence) request)
            (setf (plist-get args :request) request
                  (plist-get args :buffer) buffer
                  (plist-get args :on-success)
                  (lambda (response)
                    (unless settled
                      (setq settled t)
                      (+agent-acp--agy-prompt-finished turn sequence text response nil)))
                  (plist-get args :on-failure)
                  (lambda (error raw)
                    (unless settled
                      (setq settled t)
                      (+agent-acp--agy-prompt-finished turn sequence text nil (list error raw)))))
            (condition-case err
                (apply original args)
              (error
               (unless settled
                 (setq settled t)
                 (map-put! state :active-requests (delq request (map-elt state :active-requests)))
                 ;; The original response can arrive while Emacs writes the
                 ;; steer. Settle it even if this write fails. The caller
                 ;; still owns the unsubmitted draft.
                 (if text
                     (+agent-acp--agy-settle-request turn)
                   (setq +agent-acp--agy-turn nil)))
               (signal (car err) (cdr err))))))
      (apply original args))))

(advice-add 'agent-shell--send-request :around #'+agent-acp--agy-track-prompt-a)

(defun +agent-acp-can-steer-p (&optional buffer)
  "Whether BUFFER's running turn accepts steering now."
  (with-current-buffer (or buffer (current-buffer))
    (and (not remote-buffer-disconnected-p)
         (not (+agent-acp-client-exited-p (current-buffer)))
         (not (+agent-acp-input-frozen-p (current-buffer)))
         (or (agent-shell-steering-supported-p)
             (and +agent-acp--agy-turn
                  (not (or (bound-and-true-p +agent-acp--stop-token)
                           (bound-and-true-p +agent-acp--stop-unconfirmed))))))))

(defun +agent-acp-steer (prompt)
  "Send PROMPT into the current buffer's active turn."
  (unless (+agent-acp-can-steer-p)
    (user-error "This turn cannot take steering"))
  (if (agent-shell-steering-supported-p)
      (agent-shell-busy-submit-steer prompt)
    (let* ((text (agent-shell--expand-truncated-regions prompt))
           (content (agent-shell--prompt-content-blocks text))
           (request (acp-make-session-prompt-request
                     :session-id (map-nested-elt agent-shell--state '(:session :id))
                     :prompt content)))
      (agent-shell--send-request
       :state agent-shell--state :client (map-elt agent-shell--state :client)
       :request (cons (cons :agy-steer-text text) request)
       :buffer (current-buffer))
      (condition-case err
          (progn
            ;; The native renderer inserts a prompt delimiter directly.
            ;; Keep that delimiter with its text even in a hidden buffer.
            (+agent-render-flush)
            (let ((+agent-render--replaying t))
              (agent-shell-experimental--render-steered-prompt :state agent-shell--state :prompt text)))
        (error (message "Antigravity steer display: %s" (error-message-string err)))))))

(declare-function agent-shell-get-model-name "agent-shell" (state))

(defvar-local +agent-acp--context-last 0
  "Context tokens this session's agent reported last.")
(put '+agent-acp--context-last 'permanent-local t)

(defvar-local +agent-acp--usage-report-seq 0
  "Count token or context usage reports received for this ACP buffer.")
(put '+agent-acp--usage-report-seq 'permanent-local t)

(defvar-local +agent-acp--context-peak 0
  "Most context tokens this session's agent has reported.")
(put '+agent-acp--context-peak 'permanent-local t)

(defvar-local +agent-acp--compactions 0
  "Context compactions seen in this session, see `+agent-acp--note-context'.")
(put '+agent-acp--compactions 'permanent-local t)

(defconst +agent-acp--compaction-ratio 0.7
  "A context report below this share of the previous one counts as a compaction.")

(defconst +agent-acp--compaction-floor 10000
  "Context below this many tokens is too small for a drop to mean compaction.")

(defvar +agent-acp-rate-limits-file
  (locate-user-emacs-file "var/agent/rate-limits.json")
  "Last subscription rate limits the agents reported, kept across restarts.")

(defvar +agent-acp--rate-limits nil
  "Table \"AGENT/WINDOW\" -> plist, loaded from the file on first use.")

(defun +agent-acp-rate-limits ()
  "Return the latest subscription rate limit per agent and window.
A table from \"AGENT/WINDOW\" to a plist with :agent, :window, :utilization
\(0.0-1.0 or nil), :status, :resets-at (epoch seconds or nil) and
:updated-at.  Filled from the `_claude/rateLimit' metadata claude-agent-acp
attaches to `usage_update', and kept in `+agent-acp-rate-limits-file'
so the last value survives a restart; :updated-at shows its age."
  (or +agent-acp--rate-limits
      (setq +agent-acp--rate-limits
            (let ((table (make-hash-table :test #'equal)))
              (dolist (limit (condition-case nil
                                 (with-temp-buffer
                                   (insert-file-contents +agent-acp-rate-limits-file)
                                   (json-parse-buffer :object-type 'plist :array-type 'list
                                                      :null-object nil))
                               (error nil)))
                (when (and (plist-get limit :agent) (plist-get limit :window))
                  (puthash (format "%s/%s" (plist-get limit :agent) (plist-get limit :window))
                           limit table)))
              table))))

(defun +agent-acp--save-rate-limits ()
  "Write the rate-limit table as data."
  (condition-case err
      (let (limits)
        (maphash (lambda (_key limit)
                   (push (cl-loop for (key value) on limit by #'cddr
                                  when value append (list key value))
                         limits))
                 (+agent-acp-rate-limits))
        (make-directory (file-name-directory +agent-acp-rate-limits-file) t)
        (with-temp-file +agent-acp-rate-limits-file
          (insert (json-serialize (vconcat limits)))))
    (error (message "Could not save agent rate limits: %s" (error-message-string err)))))

(defvar +agent-acp-changed-functions nil
  "Abnormal hook run with an agent buffer after its visible state changed.
It runs after agent-shell stores reported usage, after every full header
update (session start, model or mode change, turn start and end) -- not
after the busy animation's cached ticks -- and when the buffer is killed.
Listeners should coalesce; several changes arrive together.")

(defun +agent-acp--changed ()
  "Tell `+agent-acp-changed-functions' the current agent buffer changed."
  (run-hook-with-args '+agent-acp-changed-functions (current-buffer)))

(defun +agent-acp--header-updated-a (&rest args)
  "Report a full agent-shell header update; ARGS are its keyword arguments."
  (unless (plist-get args :cache-enabled)
    (+agent-acp--changed)))

;;;; ── Attention of sessions no Run owns ────────────────────────────────────
;;
;; A Run's permission requests and results are recorded by the host, which
;; derives the Session's attention and the worker notifies.  A session the
;; person started by hand -- `C-c A n', a worktree session, the popup pool, a
;; resumed conversation -- has no Run, so it would finish or stop on a
;; permission request without telling anyone.  This is its Emacs-side
;; counterpart: it lives only in this Emacs and is cleared by looking.
;; Adopted from Agent Fleet's blocked/done attention loop.

(defcustom +agent-acp-notify-function #'+agent-acp-notify-default
  "Function called with TITLE and BODY when a session without a Run needs you.
It fires only while no Emacs frame has focus, when such a session asks for a
permission or finishes a turn.  nil turns these notifications off.  Runs
notify through `noema-agent-worker-notify-function' instead."
  :type '(choice (const :tag "Off" nil) function)
  :group '+agent-session)

(defvar +agent-acp-run-owned-functions nil
  "Abnormal hook run with an agent buffer; non-nil means a Run owns it now.
While one does, its attention comes from the host, so the Emacs-side
attention below stands aside rather than report the same event twice.")

(defvar-local +agent-acp-last-error nil
  "Last reported execution error; viewing clears unread attention, not this fact.")

(defvar-local +agent-acp-attention nil
  "Why this session needs the person: `permission', `done' or nil.
Set when the agent asks for a permission or finishes a turn while its buffer
is not on screen, and cleared when the buffer is shown.")

(defvar-local +agent-acp--attention-watched nil
  "Non-nil once this buffer's permission and turn events are watched.")

(defvar +agent-acp-turn-complete-functions nil
  "Abnormal hook called with agent BUFFER and EVENT after an ACP turn ends.
Consumers should defer filesystem work outside the event callback.")
(defvar +agent-acp-client-ended-functions nil
  "Functions called with BUFFER when its physical client ends, including shutdown.
Release owned callbacks/timers here; keep conversation and view identity.")
(defvar-local +agent-acp--reported-turn nil)

(defun +agent-acp--report-turn-complete (buffer event)
  "Publish one terminal fact per exact physical native turn."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((key (list (+agent-acp-state-value buffer '(:client))
                       (+agent-acp-state-value buffer '(:session :id))
                       (+agent-acp-state-value buffer '(:request-count)))))
        (unless (equal key +agent-acp--reported-turn)
          (setq +agent-acp--reported-turn key)
          (run-hook-wrapped
           '+agent-acp-turn-complete-functions
           (lambda (function source payload)
             (condition-case err (funcall function source payload)
               (error (display-warning '+agent-acp (error-message-string err) :warning)))
             nil)
           buffer event))))))

(defvar +agent-acp-notification-functions nil
  "Functions called with BUFFER and attention REASON, even in the foreground.
A non-nil result owns delivery and suppresses the legacy notification.  The
Emacs host uses this to apply shared notification policy outside Noema.")

(defun +agent-acp-notify-default (title body)
  "Send TITLE and BODY through the host's `notify-send', when it has one."
  (when (fboundp 'notify-send)
    (funcall 'notify-send :title title :body body)))

(defun +agent-acp-attention-mark (buffer)
  "Return BUFFER's Emacs-side attention as a list mark, or nil."
  (when (buffer-live-p buffer)
    (pcase (buffer-local-value '+agent-acp-attention buffer)
      ('permission "!approve")
      ('input "!input")
      ('failed "!failed")
      ('done "done"))))

(defun +agent-acp-clear-attention (buffer)
  "Forget BUFFER's Emacs-side attention, telling listeners when it had one."
  (when (and (buffer-live-p buffer)
             (buffer-local-value '+agent-acp-attention buffer))
    (with-current-buffer buffer
      (setq-local +agent-acp-attention nil)
      (+agent-acp--changed))))

(defun +agent-acp--note-attention (buffer reason)
  "Record that BUFFER's agent needs the person for REASON."
  (when (and (buffer-live-p buffer)
             (not (buffer-local-value 'remote-buffer-disconnected-p buffer))
             (not (memq (buffer-local-value '+agent-acp-session-origin buffer)
                        (cons 'probe +agent-acp-ephemeral-origins)))
             (not (run-hook-with-args-until-success
                   '+agent-acp-run-owned-functions buffer)))
    (let ((focused (seq-some (lambda (frame) (eq (frame-focus-state frame) t))
                             (frame-list))))
      ;; A buffer on screen is seen once Emacs has focus again; a mark on it
      ;; would never be cleared by showing it.
      (unless (seq-some (lambda (window)
                          (and (eq (frame-visible-p (window-frame window)) t)
                               (not (window-parameter window 'aaron-ui-preview))))
                        (+agent-view-windows buffer))
        (with-current-buffer buffer
          (setq-local +agent-acp-attention reason)
          (+agent-acp--changed)))
      (when (and (not (condition-case nil
                          (run-hook-with-args-until-success
                           '+agent-acp-notification-functions buffer reason)
                        (error nil)))
                 +agent-acp-notify-function (not focused))
        (condition-case nil
            (funcall +agent-acp-notify-function "Agent"
                     (format "%s %s"
                             (or (buffer-local-value '+agent-acp-session-name buffer)
                                 (buffer-name buffer))
                             (pcase reason
                               ('permission "is waiting for your permission")
                               ('input "is waiting for your answer")
                               ('failed "failed")
                               (_ "finished its turn"))))
          (error nil))))))

(defun +agent-acp--attention-shown (window)
  "Clear the current agent buffer's attention now that a window shows it."
  (unless (or +agent-acp-previewing (window-parameter window 'aaron-ui-preview))
    (+agent-acp-clear-attention (current-buffer))))

(defcustom +agent-acp-changes-limit 200
  "Most distinct files one session remembers having changed."
  :type 'natnum :group '+agent-session)

(defvar-local +agent-acp--changes nil
  "Files this client reported changing, newest first, as (FILE . PLIST).
PLIST holds :count and :at.  It is an event record of this client, not Git
state, and it ends with the client.  See C44.")

(defvar-local +agent-acp--counted-changes nil
  "Tool call and file pairs already counted in the running turn.")

(defun +agent-acp--note-change (file)
  "Record that the current session changed FILE, as the agent named it."
  (when (and (stringp file) (not (string-empty-p file)))
    (let ((count (or (plist-get (cdr (assoc file +agent-acp--changes)) :count) 0)))
      (setq +agent-acp--changes
            (seq-take (cons (cons file (list :count (1+ count) :at (float-time)))
                            (assoc-delete-all file +agent-acp--changes))
                      +agent-acp-changes-limit)))))

(defcustom +agent-acp-direct-edits-limit 200
  "Most changes one session remembers having applied itself (C68)."
  :type 'natnum :group '+agent-session)

(defvar-local +agent-acp--direct-edits nil
  "Changes this client applied with its own tools, newest first (C68).
Each is (:file FILE :old TEXT :new TEXT :at TIME) as its ACP tool call
reported it; it ends with the client, like the C44 record.")

(defun +agent-acp--note-tool-change (id tool-call)
  "Record the diffs of TOOL-CALL with ID once, when it has completed.
A tool call is reported many times; only a finished one changed anything."
  (when (equal (map-elt tool-call :status) "completed")
    (dolist (diff (map-elt tool-call :diffs))
      (let* ((file (map-elt diff :file)) (key (cons id file)))
        (unless (member key +agent-acp--counted-changes)
          (push key +agent-acp--counted-changes)
          (+agent-acp--note-change file)
          (when (and (stringp file) (stringp (map-elt diff :new)))
            (setq +agent-acp--direct-edits
                  (seq-take (cons (list :file file :old (or (map-elt diff :old) "")
                                        :new (map-elt diff :new) :at (float-time))
                                  +agent-acp--direct-edits)
                            +agent-acp-direct-edits-limit))))))))

(defvar-local +agent-acp--stop-reason nil
  "How the last turn ended, as the agent reported it; nil while one runs.")

(defvar-local +agent-acp--turn-started-at nil
  "When the running turn began, or nil.")

(defvar-local +agent-acp--exit-interrupted nil
  "Non-nil when the client exited with a turn open, so its outcome is unknown.")

(defun +agent-acp--turn-began ()
  "Record that a turn is running in the current buffer."
  (unless +agent-acp--turn-started-at
    (setq +agent-acp--turn-started-at (float-time)))
  (setq +agent-acp--stop-reason nil))

(defun +agent-acp--turn-ended (reason)
  "Record that the current buffer's turn ended with stop REASON."
  (setq +agent-acp--turn-started-at nil
        +agent-acp--stop-reason reason
        +agent-acp--counted-changes nil)
  (when (or remote-buffer-disconnected-p (not (member reason '("end_turn" ""))))
    (+agent-acp--hold-queue))
  (unless (or remote-buffer-disconnected-p (member reason '("end_turn" "cancelled" "")))
    (setq-local +agent-acp-last-error (format "Turn ended: %s" reason))))

(defun +agent-acp--subscribe-attention (buffer)
  "Watch BUFFER's permission requests and finished turns, once."
  (unless (buffer-local-value '+agent-acp--attention-watched buffer)
    (with-current-buffer buffer
      (setq-local +agent-acp--attention-watched t)
      (add-hook 'window-buffer-change-functions
                #'+agent-acp--attention-shown nil t))
    (+agent-acp-subscribe
     :buffer buffer :event 'permission-request
     :callback (lambda (_event) (+agent-acp--note-attention buffer 'permission)))
    (+agent-acp-subscribe
     :buffer buffer :event 'elicitation-request
     :callback (lambda (_event) (+agent-acp--note-attention buffer 'input)))
    (+agent-acp-subscribe
     :buffer buffer :event 'error
     :callback (lambda (event)
                 (when (and (buffer-live-p buffer)
                            (not (buffer-local-value 'remote-buffer-disconnected-p buffer)))
                   (with-current-buffer buffer
                     (setq +agent-acp-last-error (or (map-elt event :data) t)
                           +agent-acp--turn-started-at nil)
                     (+agent-acp--hold-queue))
                   (+agent-acp--note-attention buffer 'failed))))
    (+agent-acp-subscribe
     :buffer buffer :event 'input-submitted
     :callback (lambda (_event)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (+agent-acp--clear-stop)
                     (+agent-acp--turn-began)
                     (setq +agent-acp-last-error nil))
                   (+agent-acp-clear-attention buffer))))
    (+agent-acp-subscribe
     :buffer buffer :event 'tool-call-update
     :callback (lambda (event)
                 (let ((data (map-elt event :data)))
                   (+agent-acp--note-tool-change (map-elt data :tool-call-id)
                                                 (map-elt data :tool-call)))))
    (+agent-acp-subscribe
     :buffer buffer :event 'file-write
     :callback (lambda (event)
                 (+agent-acp--note-change (map-elt (map-elt event :data) :path))))
    (+agent-acp-subscribe
     :buffer buffer :event 'turn-complete
     :callback (lambda (event)
                 (let ((reason (format "%s" (or (map-elt (map-elt event :data)
                                                         :stop-reason)
                                                ""))))
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (+agent-acp--clear-stop)
                       (+agent-acp--turn-ended reason)
                       (+agent-acp--changed)))
                   (+agent-acp--report-turn-complete buffer event)
                   (pcase reason
                     ;; An interrupt is the person's own act and is not news.
                     ("cancelled" nil)
                     ((or "end_turn" "") (+agent-acp--note-attention buffer 'done))
                     (_ (+agent-acp--note-attention buffer 'failed))))))))

(defun +agent-acp--watch-attention (buffer)
  "Watch agent-shell BUFFER for attention; other buffers have no events."
  (when (and (buffer-live-p buffer)
             (with-current-buffer buffer (derived-mode-p 'agent-shell-mode)))
    (+agent-acp--subscribe-attention buffer)))

(defun +agent-acp--watch-attention-h ()
  "Subscribe the current agent-shell buffer to ACP attention events."
  (+agent-acp--watch-attention (current-buffer)))

;; The turn-complete hook must also reach bare agent-shell sessions (including
;; Claude) when session adoption is disabled or has not finished yet.
(add-hook 'agent-shell-mode-hook #'+agent-acp--watch-attention-h)
(dolist (buffer (buffer-list))
  (+agent-acp--watch-attention buffer))

(advice-add 'agent-shell--update-header-and-mode-line :after
            #'+agent-acp--header-updated-a)

(defun +agent-acp--note-context (used)
  "Record the context size USED just reported by the current agent buffer.
The agent computes USED itself, so a sharp drop from a sizeable context is a
compaction or a cleared conversation rather than cache variance (abtop
additionally checks cache reads because it derives context from them)."
  (when (and (numberp used) (> used 0))
    (when (and (>= +agent-acp--context-last +agent-acp--compaction-floor)
               (< used (* +agent-acp--compaction-ratio +agent-acp--context-last)))
      (cl-incf +agent-acp--compactions))
    (setq +agent-acp--context-last used
          +agent-acp--context-peak (max +agent-acp--context-peak used))))

(defvar +agent-acp--rate-limits-saved-at 0
  "When the rate-limit file was last written.")

(defconst +agent-acp--rate-limits-save-interval 300
  "Seconds after which an unchanged rate limit is rewritten, to keep its age.")

(defun +agent-acp-put-rate-limit (agent window utilization &rest properties)
  "Record that AGENT's WINDOW is UTILIZATION used, a fraction 0.0-1.0 or nil.
PROPERTIES may give :status and :resets-at (epoch seconds).  The file is
written only when a value changed, or after
`+agent-acp--rate-limits-save-interval' to keep its age true."
  (let* ((key (format "%s/%s" agent window))
         (utilization (and (numberp utilization) utilization))
         (limit (list :agent agent :window window :utilization utilization
                      :status (plist-get properties :status)
                      :resets-at (let ((value (plist-get properties :resets-at)))
                                   (and (numberp value) value))
                      :updated-at (float-time)))
         (old (gethash key (+agent-acp-rate-limits))))
    (puthash key limit (+agent-acp-rate-limits))
    (when (or (not (equal (plist-get old :utilization) utilization))
              (not (equal (plist-get old :resets-at) (plist-get limit :resets-at)))
              (not (equal (plist-get old :status) (plist-get limit :status)))
              (> (- (float-time) +agent-acp--rate-limits-saved-at)
                 +agent-acp--rate-limits-save-interval))
      (setq +agent-acp--rate-limits-saved-at (float-time))
      (+agent-acp--save-rate-limits))))

(defun +agent-acp--note-rate-limit (agent info)
  "Record claude-agent-acp rate-limit INFO reported by AGENT.
INFO names the window it concerns; newer Claude Code versions also attach
`unifiedWindows' with every window's utilization at once."
  (when-let* ((window (map-elt info 'rateLimitType)))
    (+agent-acp-put-rate-limit agent window (map-elt info 'utilization)
                                    :status (map-elt info 'status)
                                    :resets-at (map-elt info 'resetsAt)))
  (pcase-dolist (`(,window . ,value) (map-elt info 'unifiedWindows))
    (when (consp value)
      (+agent-acp-put-rate-limit agent (symbol-name window) (map-elt value 'utilization)
                                      :resets-at (map-elt value 'resetsAt)))))

(defun +agent-acp--usage-updated-a (&rest args)
  "After agent-shell stores reported usage, record what Noema tracks with it.
ARGS are agent-shell's keyword arguments; the notification form carries the
context size and, from claude-agent-acp, rate-limit metadata."
  (let* ((state (plist-get args :state))
         (buffer (map-elt state :buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (or (seq-some (lambda (key) (map-elt (plist-get args :acp-update) key))
                            '(used size))
                  (seq-some (lambda (key) (map-elt (plist-get args :acp-usage) key))
                            '(totalTokens inputTokens outputTokens thoughtTokens
                              cachedReadTokens cachedWriteTokens)))
          (setq-local +agent-acp--usage-report-seq
                      (1+ +agent-acp--usage-report-seq)))
        (when-let* ((update (plist-get args :acp-update)))
          (+agent-acp--note-context (map-elt update 'used))
          (when-let* ((info (map-nested-elt update '(_meta _claude/rateLimit))))
            (+agent-acp--note-rate-limit
             (or +agent-acp-session-agent "agent") info))))
      (with-current-buffer buffer (+agent-acp--changed)))))

(advice-add 'agent-shell--update-usage-from-notification :after
            #'+agent-acp--usage-updated-a)
(advice-add 'agent-shell--save-usage :after #'+agent-acp--usage-updated-a)

(defun +agent-acp-usage (buffer)
  "Return what agent BUFFER's ACP connection reported about its usage.
A plist with :model, :model-id, :context-used, :context-size, :context-peak,
:compactions, :input, :output, :thought, :cached-read, :cached-write, :total,
:cost, :currency, :turns and :report-seq. Counts are non-negative integers,
zero when never reported; :cost is nil until the agent reports one.

agent-shell already records these from `usage_update' notifications and
PromptResponse usage, so this only reads that state: no process scan, no
request, no timer.  It is the one place Noema reads agent-shell's usage."
  (when (+agent-acp-agent-buffer-p buffer)
    (let* ((state (buffer-local-value 'agent-shell--state buffer))
           (usage (map-elt state :usage))
           (count (lambda (key)
                    (let ((value (map-elt usage key)))
                      (if (numberp value) (max 0 (truncate value)) 0)))))
      (list :model (ignore-errors (agent-shell-get-model-name state))
            :model-id (map-nested-elt state '(:session :model-id))
			:report-seq (buffer-local-value '+agent-acp--usage-report-seq buffer)
            :context-used (funcall count :context-used)
            :context-size (funcall count :context-size)
            :context-peak (buffer-local-value '+agent-acp--context-peak buffer)
            :compactions (buffer-local-value '+agent-acp--compactions buffer)
            :input (funcall count :input-tokens)
            :output (funcall count :output-tokens)
            :thought (funcall count :thought-tokens)
            :cached-read (funcall count :cached-read-tokens)
            :cached-write (funcall count :cached-write-tokens)
            :total (funcall count :total-tokens)
            ;; agent-shell starts every session at 0, so zero means unreported.
            :cost (let ((amount (map-elt usage :cost-amount)))
                    (and (numberp amount) (> amount 0) amount))
            :currency (map-elt usage :cost-currency)
            :turns (let ((turns (map-elt state :request-count)))
                     (if (natnump turns) turns 0))))))

(defcustom +agent-acp-ephemeral-origins '(side latex-export)
  "Additional session origins that never enter a project's durable registry.
Origins in `+agent-acp-task-origins' always have that property.
A side chat asks a quick question beside a session without becoming one of
the project's conversations; it is listed while it lives and then goes.
Adopted from Pisper's temporary side chat."
  :type '(repeat symbol)
  :group '+agent-session)

(defvar-local +agent-acp-side-parent nil
  "Name of the session this ephemeral side chat was opened beside.")
(put '+agent-acp-side-parent 'permanent-local t)

(defvar-local +agent-acp-background nil
  "Non-nil for an execution buffer opened only by an explicit show action.")
(put '+agent-acp-background 'permanent-local t)
(defvar-local +agent-acp-parent-session nil
  "Identity of the Agent that delegated this background session, if supplied.")
(put '+agent-acp-parent-session 'permanent-local t)

(defcustom +agent-acp-auto-stop-origins '(run probe pi side latex-export)
  "Session origins whose idle, hidden agents may be stopped automatically.
Automatic stops are the periodic warm-buffer sweep and closing a project when
its last `.noema' document goes.  Sessions a person opened -- `manual',
`takeover', `foreign' (a bare `M-x agent-shell') -- are never stopped behind
their back; close them with \\[+agent-acp-close] instead."
  :type '(repeat symbol)
  :group '+agent-session)



(defun +agent-acp-note-activity (&rest _)
  "Record that the current agent buffer changed: input, output or a prompt.
Idle time is measured from real activity, not from when the session was
last shown, so a conversation typed directly into the buffer stays warm."
  (setq +agent-acp-last-used-at (float-time)))

(defun +agent-acp--track-activity-h ()
  "Measure this agent buffer's idle time and report when it goes."
  (+agent-acp--install-close-hooks-h)
  (add-hook 'after-change-functions #'+agent-acp-note-activity nil t)
  (add-hook 'kill-buffer-hook #'+agent-acp--changed nil t)
  (add-hook 'kill-buffer-hook #'+agent-acp--clear-stop nil t)
  (add-hook 'kill-buffer-hook #'+agent-acp--clear-deferred-h nil t)
  (unless +agent-acp-last-used-at
    (+agent-acp-note-activity)))

(add-hook 'agent-shell-mode-hook #'+agent-acp--track-activity-h)
(dolist (buffer (buffer-list))
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer (+agent-acp--track-activity-h))))

(defun +agent-acp-auto-stoppable-p (buffer)
  "Return non-nil when an automatic lifecycle may stop agent BUFFER.
It must be idle, hold no queued prompt, shown in no window of any frame, and
started by an origin in
`+agent-acp-auto-stop-origins'.  Every automatic stop path asks this."
  (and (+agent-acp-agent-buffer-p buffer)
       (+agent-acp--retention-origin-p buffer)
       ;; Handshake/RPC work can precede shell-maker's turn flag.
       (eq (+agent-acp-state-value buffer '(:init-finished)) t)
       (not (+agent-acp-state-value buffer '(:client :pending-requests)))
       (not (+agent-acp-busy-p buffer))
       ;; Queued prompts are the person's intent still waiting to be sent.
       (zerop (+agent-acp-pending-prompt-count buffer))
       (not (+agent-acp--unsent-input-p buffer))
       (not (+agent-view-visible-p buffer))))

(defun +agent-acp--unsent-input-p (buffer)
  "Whether BUFFER contains a nonempty draft after its native input prompt."
  (when-let* ((start (+agent-acp--input-start buffer)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char start)
        (re-search-forward "[^ \t\n\r]" nil t)))))

(defun +agent-acp-confirm-stop (buffer action)
  "Return non-nil when ACTION may stop agent BUFFER, asking while it is busy."
  (or (not (or (+agent-acp-busy-p buffer)
               (> (+agent-acp-pending-prompt-count buffer) 0)
               (+agent-acp--unsent-input-p buffer)))
      (yes-or-no-p (format "%s has work or unsent input; %s it anyway? "
                           (+agent-acp--tab-label buffer) action))))

(defcustom +agent-acp-stop-timeout 5
  "Seconds to await cancellation before reporting an unconfirmed stop.
A timeout never declares success, replays a request, or kills another turn."
  :type 'number :group '+agent-session)

(defvar-local +agent-acp--stop-token nil)
(defvar-local +agent-acp--stop-timer nil)
(defvar-local +agent-acp--stop-unconfirmed nil)

(defun +agent-acp--clear-stop ()
  "Release this buffer's cancellation observer."
  (when (timerp +agent-acp--stop-timer) (cancel-timer +agent-acp--stop-timer))
  (setq +agent-acp--stop-timer nil +agent-acp--stop-token nil
        +agent-acp--stop-unconfirmed nil))

(defun +agent-acp--stop-expired (buffer state token)
  "Report missing acknowledgement only for the exact stopped execution."
  (when (and (+agent-acp-agent-buffer-p buffer)
             (eq state (+agent-acp--state buffer))
             (eq token (buffer-local-value '+agent-acp--stop-token buffer)))
    (with-current-buffer buffer
      (when (timerp +agent-acp--stop-timer) (cancel-timer +agent-acp--stop-timer))
      (setq +agent-acp--stop-timer nil)
      (cond
       ((not (and (eq (nth 0 token) (map-elt state :client))
                  (eq (nth 1 token) (map-nested-elt state '(:client :process)))
                  (equal (nth 2 token) (map-elt state :request-count))
                  (equal (nth 3 token) (map-nested-elt state '(:session :id)))))
        (+agent-acp--clear-stop))
       ((+agent-acp-busy-p buffer) (setq +agent-acp--stop-unconfirmed t))
       (t (+agent-acp--clear-stop)))
      (+agent-acp--changed))))

(defun +agent-acp-stop (&optional buffer)
  "Stop agent BUFFER's work: cancel its Noema Run, else interrupt the turn."
  (interactive)
  (let ((buffer (+agent-acp-command-buffer buffer)))
    (unless (run-hook-with-args-until-success '+agent-acp-stop-functions buffer)
      (when (+agent-acp-client-exited-p buffer)
        (user-error "The agent process has ended; nothing is running to stop"))
      (unless (+agent-acp-busy-p buffer)
        (user-error "This session has no running turn"))
      (with-current-buffer buffer
        (unless +agent-acp--stop-token
          (let* ((state agent-shell--state)
                 (token (list (map-elt state :client)
                              (map-nested-elt state '(:client :process))
                              (map-elt state :request-count)
                              (map-nested-elt state '(:session :id)))))
            (setq +agent-acp--stop-token token)
            (condition-case err
                (progn
                  (+agent-acp-interrupt buffer t)
                  (when (eq +agent-acp--stop-token token)
                    (setq +agent-acp--stop-timer
                          (run-at-time +agent-acp-stop-timeout nil
                                       #'+agent-acp--stop-expired buffer state token)))
                  (+agent-acp--changed))
              (error (+agent-acp--clear-stop) (signal (car err) (cdr err))))))))))



(defun +agent-acp--query-kill-h ()
  "Protect work through every native buffer-ending entry point."
  (or (eq (current-buffer) +window-buffer-replacement)
      (+agent-acp-confirm-stop (current-buffer) "close")))

(defun +agent-acp--install-close-hooks-h ()
  "Keep native kill queries and cleanup consistent with the Agent menu."
  ;; Our queries also protect the native queue, plus active work and drafts.
  (remove-hook 'kill-buffer-query-functions
               #'agent-shell--prompt-queue-confirm-kill-buffer t)
  (remove-hook 'kill-emacs-query-functions
               #'agent-shell--prompt-queue-confirm-kill-emacs)
  (add-hook 'kill-emacs-query-functions #'+agent-acp--query-kill-emacs-h)
  (add-hook 'kill-buffer-query-functions #'+agent-acp--query-kill-h nil t)
  (add-hook 'kill-buffer-hook #'+agent-acp--before-kill-h -50 t)
  (add-hook 'kill-buffer-hook #'+agent-acp--settle-prompt-h -40 t))

(defun +agent-acp--settle-prompt-h ()
  "Fail this buffer's pending structured turn: closing ends it unanswered.
The client's shutdown drops its pending requests without calling them, so a
caller waiting on the turn (a Run, a LaTeX export) would otherwise wait for
its own timeout.  A physical replacement keeps the turn's owner informed by
its own restart path instead."
  (let ((receipt (bound-and-true-p +agent-acp--prompt-receipt)))
    (when (and (eq (plist-get receipt :status) 'pending)
               (functionp (plist-get receipt :fail))
               (not (eq (current-buffer) +window-buffer-replacement)))
      (condition-case err
          (funcall (plist-get receipt :fail)
                   "Agent session closed before the turn finished"
                   '((code . -32603)
                     (message . "Agent session closed before the turn finished")))
        (error (message "Agent close: settling the pending turn failed: %s"
                        (error-message-string err)))))))

(defvar +agent-acp--killing-buffer nil
  "The buffer `kill-buffer' is ending, bound only for the call's extent.")

(defadvice! +agent-acp--note-killing-buffer-a (function &optional buffer-or-name)
  "Bind the buffer that FUNCTION, `kill-buffer', ends with BUFFER-OR-NAME.
Kill hooks run one after another in whatever buffer is current, and a foreign
hook may change it: deleting a frame selects another one and makes its buffer
current.  The per-session cleanup below then still knows its own buffer.  The
binding is dynamic, so an aborted kill leaves nothing behind and a nested kill
binds its own buffer."
  :around #'kill-buffer
  (let ((+agent-acp--killing-buffer
         (or (get-buffer (or buffer-or-name (current-buffer)))
             +agent-acp--killing-buffer)))
    (funcall function buffer-or-name)))

(defun +agent-acp--in-killed-buffer-a (function &rest arguments)
  "Run per-session kill cleanup FUNCTION with ARGUMENTS in the ending buffer.
These functions act on the current buffer's own client, overlay or claim; run
in another session they would end that one's client instead (C28)."
  (let ((owner +agent-acp--killing-buffer))
    (if (and (buffer-live-p owner)
             (not (eq owner (current-buffer)))
             (with-current-buffer owner (derived-mode-p 'agent-shell-mode)))
        (progn
          (message "Agent close: cleanup of %s ran in %s; restored its own buffer"
                   (buffer-name owner) (buffer-name))
          (with-current-buffer owner (apply function arguments)))
      (apply function arguments))))

;; Only functions that run solely from kill and mode-change hooks: anything
;; also called for another buffer during a kill must not be redirected.
(dolist (function '(agent-shell--clean-up +agent-shell--forget-session
                    +agent-acp--clear-deferred-h
                    +agent-notify--killed-h +agent-acp--settle-prompt-h))
  (advice-add function :around #'+agent-acp--in-killed-buffer-a))

(defun +agent-acp--unfinished-sessions ()
  "Return buffers of sessions that exiting Emacs would cost something.
Temporary sessions keep no conversation worth a question."
  (seq-filter
   (lambda (buffer)
     (and (+agent-acp-agent-buffer-p buffer)
          (not (memq (buffer-local-value '+agent-acp-session-origin buffer)
                     (cons 'probe +agent-acp-ephemeral-origins)))
          (or (+agent-acp-busy-p buffer)
              (> (+agent-acp-pending-prompt-count buffer) 0)
              (+agent-acp--unsent-input-p buffer))))
   (buffer-list)))

(defun +agent-acp--query-kill-emacs-h ()
  "Ask once before exiting Emacs ends sessions that still hold work."
  (let ((sessions (and (not noninteractive) (+agent-acp--unfinished-sessions))))
    (or (null sessions)
        (y-or-n-p (format "%d agent session%s still working or holding unsent input (%s); quit anyway? "
                          (length sessions) (if (cdr sessions) "s" "")
                          (mapconcat #'+agent-acp--tab-label sessions ", "))))))

(defun +agent-acp--before-kill-h ()
  "Notify owners and settle views after all queries accepted this kill.
The package's own cleanup still owns the physical client and protocol."
  (unless (eq (current-buffer) +window-buffer-replacement)
    (let* ((buffer (current-buffer))
           (next (car (delq buffer (+agent-acp--project-buffers +agent-acp-session-root)))))
      (+agent-acp--clear-stop)
      (dolist (function +agent-session-close-functions)
	(condition-case err (funcall function buffer)
          (error (message "Agent close observer: %s" (error-message-string err)))))
      (dolist (window (+agent-view-windows buffer))
        (when (and (window-live-p window)
                   (eq (+agent-view-session (window-buffer window)) buffer)
                   (not (window-parameter window 'aaron-ui-preview)))
          (if next
              (+agent-view-present next window)
            ;; Each view restores its own editor; never fall through native
            ;; buffer history to another agent.  Closing from a manager or a
            ;; background frame must not move the person's keyboard focus.
            (save-selected-window
              (with-selected-window window (+agent-view-hide buffer)))))))))

(defun +agent-acp-kill (buffer)
  "End BUFFER after its caller has authorized teardown, retaining history."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (+agent-acp--install-close-hooks-h)
      (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))

(defun +agent-acp-close (&optional buffer)
  "Close agent BUFFER's tab.  Its process stops; its name and history remain."
  (interactive)
  (let ((buffer (+agent-acp-command-buffer buffer)))
    (with-current-buffer buffer
      (+agent-acp--install-close-hooks-h)
      (kill-buffer buffer))))

(defun +agent-acp--close-where (buffer predicate)
  "Close the tabs of BUFFER's project whose buffer satisfies PREDICATE."
  (dolist (other (with-current-buffer buffer
                  (+agent-acp--tab-buffers +agent-acp-session-root)))
    (when (and (funcall predicate other)
               (+agent-acp-confirm-stop other "close"))
      (+agent-acp-kill other))))

(defun +agent-acp-close-others (&optional buffer)
  "Close every other session tab of agent BUFFER's project."
  (interactive)
  (let ((buffer (+agent-acp-command-buffer buffer)))
    (+agent-acp--close-where buffer (lambda (other) (not (eq other buffer))))
    (+agent-acp-show-buffer buffer)))

(defun +agent-acp-close-retired (&optional buffer)
  "Close the retired session tabs of agent BUFFER's project."
  (interactive)
  (let ((buffer (+agent-acp-command-buffer buffer)))
    (+agent-acp--close-where
     buffer (lambda (other)
              (null (buffer-local-value '+agent-acp-session-name other))))))

(defun +agent-acp--input-start (buffer)
  "Return where the input after BUFFER's last prompt begins, or nil."
  (with-current-buffer buffer
    (when-let* ((prompt (bound-and-true-p comint-last-prompt))
                ((markerp (cdr prompt))))
      (marker-position (cdr prompt)))))

(defun +agent-acp-read-transcript (buffer offset limit)
  "Read at most LIMIT characters from BUFFER's output at OFFSET.
Flush pending rendering, exclude the editable draft and leave focus and unread
state alone.  Offsets address the currently available native transcript."
  (unless (and (integerp offset) (>= offset 0)
               (integerp limit) (<= 1 limit 32000))
    (user-error "offset must be >= 0 and limit must be 1..32000"))
  (+agent-render-flush buffer)
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (let* ((end (or (+agent-acp--input-start buffer) (point-min)))
             (total (- end (point-min)))
             (start (+ (point-min) (min offset total)))
             (finish (min end (+ start limit))))
        `((text . ,(buffer-substring-no-properties start finish))
          (total . ,total)
          (nextOffset . ,(when (< finish end) (- finish (point-min)))))))))

(defun +agent-acp--live-input-p ()
  "Return non-nil when the last native prompt still owns editable input.
Plain agent-shell replies carry `agent-shell-ui-state' and `read-only',
but can lack `field=output' after a programmatic Noema submission."
  (and comint-last-prompt
       (agent-shell--live-input-prompt-p comint-last-prompt)
       (not (text-property-not-all
             (cdr comint-last-prompt) (point-max) 'agent-shell-ui-state nil))))

(defun +agent-acp--settle-prompt (buffer)
  "Write BUFFER's owed input prompt once its turn output is on screen.
Return non-nil when a prompt was written."
  (with-current-buffer buffer
    (+agent-acp--sync-shell-buffer-name buffer)
    (when (and +agent-acp--prompt-owed
               ;; A hidden buffer defers its output (render policy `visible');
               ;; the prompt must follow that output, not precede it.
               (not +agent-render--pending)
               (not (+agent-acp--working-requests-p agent-shell--state))
               (bound-and-true-p shell-maker--config))
      (agent-shell-heartbeat-stop :heartbeat (map-elt agent-shell--state :heartbeat))
      (agent-shell--collapse-expanded-activity-group agent-shell--state)
      (let ((written
             (unless (+agent-acp--live-input-p)
               (shell-maker-finish-output :config shell-maker--config :success t)
               t)))
        ;; Keep the retry flag if native prompt creation failed.  Never leave
        ;; a stale busy flag after a confirmed terminal response.
        (setq shell-maker--busy nil
              +agent-acp--prompt-owed nil)
        written))))

(defun +agent-acp-restore-prompt (buffer)
  "Give agent BUFFER a live input prompt after a Noema-driven turn.
Noema prompts through the ACP request API, bypassing shell-maker's input
flow, so nothing writes the next prompt when that turn ends.  Write it the
way agent-shell ends its own turns.  When the turn's output is still deferred
because the buffer is hidden, the prompt is written right after that output
renders.  Return non-nil when a prompt was written now."
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer
      (unless (+agent-acp--working-requests-p agent-shell--state)
        (agent-shell-heartbeat-stop :heartbeat (map-elt agent-shell--state :heartbeat))
        (setq shell-maker--busy nil))
      (setq-local +agent-acp--prompt-owed t))
    (+agent-acp--settle-prompt buffer)))

(defun +agent-acp--settle-after-flush-a (&optional buffer)
  "Write the prompt owed by BUFFER after its deferred output rendered."
  (let ((buffer (or buffer (current-buffer))))
    (when (and (buffer-live-p buffer)
               (buffer-local-value '+agent-acp--prompt-owed buffer))
      (+agent-acp--settle-prompt buffer))))

(unless (advice-member-p #'+agent-acp--settle-after-flush-a
                         '+agent-render-flush)
  (advice-add '+agent-render-flush :after
              #'+agent-acp--settle-after-flush-a))

;;;###autoload
(defun +agent-acp-focus-input (&optional buffer)
  "Show agent BUFFER in the Agent window with point at its input prompt."
  (interactive)
  (let ((buffer (+agent-acp-command-buffer buffer)))
    ;; Showing renders deferred output first; the owed prompt follows it.
    (+agent-acp-show-buffer buffer)
    (with-current-buffer buffer
      ;; Also repair sessions that completed before this code was loaded.
      ;; The native persistent prompt supports input during generation.
      (unless (+agent-acp-request-active-p buffer) (+agent-acp-restore-prompt buffer)))
    (+agent-view-focus-input)
    buffer))

(defun +agent-acp-help ()
  "Describe how to work in the Agent window."
  (interactive)
  (with-help-window "*Agent Help*"
    (princ
     (substitute-command-keys
      (concat
       "Agent window

Each tab is one live agent session of this project.  The buffer is the real
agent-shell: type at its prompt and press Cmd-RET to send, also during a turn.

M-x agent-shell\topen a new session in this window
  with C-u C-u\tpick a session, a new one or a saved conversation
C-c a\trecall this project's latest session, or return from it

\\<+agent-acp-tabs-mode-map>In the chat
  \\[+agent-acp-focus-input]\tjump to the input
  \\[+agent-acp-hide]\thide this view; the agent keeps working
  \\[+agent-acp-next-session] / \\[+agent-acp-previous-session]\tnext / previous tab
  \\[agent-shell-interrupt]\tstop the current turn or Run; queued prompts are held
  \\[+agent/manager]\tAgent Manager
  \\[+agent-session-menu], or ? outside the input\tevery action

At the input, type
"
       (mapconcat (lambda (entry) (format "  /%s\t%s\n" (car entry) (cddr entry)))
                  (+agent-actions-slash-commands) "")
       "
C-c A plus a letter runs the same action from anywhere; c leads to sending
context.  Mouse: mouse-1 shows a tab, mouse-3 opens its actions.")))))

(defun +agent-acp-help-or-insert ()
  "Insert `?' in the prompt input; elsewhere open session actions."
  (interactive)
  (let ((start (+agent-acp--input-start (current-buffer))))
    (if (and start (>= (point) start))
        (call-interactively #'self-insert-command)
      (call-interactively #'+agent-session-menu))))

(defun +agent-acp--workspace-window (&optional frame)
  "Return FRAME's one Agent window, if it is live."
  (seq-find (lambda (window)
              (and (window-parameter window 'agent-workspace)
                   (+agent-acp-agent-buffer-p (+agent-view-session (window-buffer window)))))
            (window-list (or frame (selected-frame)) 'nomini)))

(defun +agent-acp--display-workspace-buffer (buffer)
  "Display BUFFER through the window-owned Agent view controller."
  (+agent-view-show buffer))

(defun +agent-acp--retire-transcript-workspace ()
  "Replace transcript-copy Agent Workspace buffers left by an older load.
Every live agent buffer becomes a tab, and each window that showed an old
workspace shows a real agent buffer of the same project instead."
  (dolist (buffer (buffer-list))
    (when (+agent-acp-agent-buffer-p buffer)
      (+agent-acp--install-workspace-tabs buffer)))
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "*Noema Agent Workspace · " (buffer-name buffer))
      (let* ((root (ignore-errors
                     (buffer-local-value '+agent-acp-workspace-root buffer)))
             (timer (ignore-errors
                      (buffer-local-value '+agent-acp-workspace-refresh-timer buffer)))
             (agent (car (+agent-acp--project-buffers root))))
        (when (timerp timer)
          (cancel-timer timer))
        (with-current-buffer buffer
          (remove-hook 'kill-buffer-hook '+agent-acp--workspace-killed t))
        (dolist (window (get-buffer-window-list buffer nil t))
          (if agent
              (+agent-view-present agent window)
            (ignore-errors (delete-window window))))
        (kill-buffer buffer)))))

(defun +agent-acp-touch (buffer)
  "Record recent use of Noema agent BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local +agent-acp-last-used-at (float-time)))))

(defun +agent-acp-trim-buffer (buffer max-bytes)
  "Trim durable old output in BUFFER to approximately MAX-BYTES.

Call this only after the corresponding Run output is durable.  The current
input prompt and its editable tail are retained, and point stays with its
text, so a hidden session is not reopened at the top of what remains."
  (when (and (buffer-live-p buffer) (> max-bytes 0))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-shell-mode)
        (let ((excess (- (position-bytes (point-max)) (position-bytes (point-min))
                         max-bytes)))
          (when (> excess 0)
            (save-excursion
              (goto-char (byte-to-position (+ (position-bytes (point-min)) excess)))
              (forward-line 1)
              (let ((inhibit-read-only t)
                    (buffer-undo-list t)
                    (prompt (car-safe (bound-and-true-p comint-last-prompt))))
                (delete-region (point-min)
                               (if (markerp prompt)
                                   (min (point) (marker-position prompt))
                                 (point)))))))))))

(defun +agent-acp-mark-session-buffer (buffer name agent directory)
  "Register the original agent-shell BUFFER as NAME in DIRECTORY.
The manager, dock and domain callers all reuse this same frontend and native
transcript.  A previous physical generation relinquishes NAME so lookup stays
unambiguous; its work, draft and queued prompts retain their own lifetime."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (+agent-acp--install-workspace-tabs buffer)
      (+agent-acp-touch buffer)
      (+agent-acp-hide-client-stderr buffer)
      (+agent-acp--watch-attention buffer)
      (when directory
        (setq-local +agent-acp-session-root
                    (file-name-as-directory (expand-file-name directory))))
      (when (and (stringp name) (not (string-empty-p name)))
        (let ((key (+agent-acp--buffer-pool-key buffer)))
          (dolist (other (buffer-list))
            (when (and (not (eq other buffer))
                       (+agent-acp-agent-buffer-p other)
                       (eq (+agent-acp--management-domain buffer) (+agent-acp--management-domain other))
                       (equal (buffer-local-value '+agent-acp-session-name other) name)
                       (equal (+agent-acp--buffer-pool-key other) key))
              (with-current-buffer other
                (setq-local +agent-acp-session-name nil +agent-acp-retired t)
                (run-hook-with-args '+agent-session-forget-functions other)
                (unless (string-suffix-p " (retired)" (buffer-name))
                  (rename-buffer (concat (buffer-name) " (retired)") t))
                (+agent-acp--sync-shell-buffer-name other))
              ;; An idle retired buffer only duplicates a tab; its conversation
              ;; stays in the Run history.  A busy one stays until it finishes.
              (+agent-acp--schedule-retired other))))
        (setq-local +agent-acp-session-name name +agent-acp-retired nil
                    +agent-acp-session-agent agent)
        (let ((wanted (format "*Agent · %s · %s @ %s*"
                              name (or agent "agent")
                              (file-name-nondirectory
                               (directory-file-name (or +agent-acp-session-root
                                                        default-directory))))))
          (unless (string-prefix-p wanted (buffer-name))
            (rename-buffer wanted t)))
        (+agent-acp--sync-shell-buffer-name buffer)))
    buffer))

(defun +agent-acp-session-buffer (name root &optional context)
  "Find execution session NAME in ROOT, or CONTEXT's explicit management domain."
  (let ((key (and root (+agent-acp--buffer-pool-key (or context (current-buffer)) root))))
    (seq-find (lambda (buffer)
                (and (+agent-acp-agent-buffer-p buffer)
                     (eq (+agent-acp--management-domain buffer)
                         (if context (+agent-acp--management-domain context) 'agent))
                     (equal (buffer-local-value '+agent-acp-session-name buffer) name)
                     (or (null key) (equal (+agent-acp--buffer-pool-key buffer) key))))
              (buffer-list))))


;;; ── One project-wide registry of live agent sessions ──────────────────────
;;
;; A `.noema' Run, the popup pool, `+agent/start' and a bare
;; `M-x agent-shell' all produce the same kind of resource, so they are all
;; registered the same way: one project root, one session name, one origin.
;; Buffer-local identity stays the source of truth — this adds the single
;; entry point and the merged view over it.  Registration only ever reads the
;; project: opening an agent never creates a `noema.toml'.

(defgroup +agent-session nil
  "Shared project-wide registry of live agent sessions."
  :group 'applications)

(defcustom +agent-acp-adopt-foreign-sessions t
  "Whether agent-shell buffers Noema did not start join its session registry.
When non-nil, a bare `M-x agent-shell' session is given a project root and a
session name like every other session, so one view lists them all.  Set this
to nil to leave such buffers exactly as upstream created them."
  :type 'boolean
  :group '+agent-session)

(declare-function projectile-project-root "projectile" (&optional directory))


(defun +agent-acp-project-root (&optional directory)
  "Query the registered project scope of DIRECTORY, without creating one."
  (let ((directory
         (file-name-as-directory
          (if (fboundp 'remote-resolve-emacs-file-name)
              (remote-resolve-emacs-file-name (or directory default-directory))
            (expand-file-name (or directory default-directory))))))
    (+agent-acp--workspace-root
     (or (run-hook-with-args-until-success '+agent-project-root-functions directory)
         (and (fboundp 'projectile-project-root) (ignore-errors (projectile-project-root directory)))
         (when-let* ((project (project-current nil directory))) (project-root project))
         directory))))

(defun +agent-acp--claimed-names (root)
  "Return the session names live agent buffers of ROOT already hold."
  (delq nil (mapcar (lambda (buffer)
                      (and (+agent-acp-agent-buffer-p buffer)
                           (equal (buffer-local-value '+agent-acp-session-root buffer)
                                  root)
                           (eq (+agent-session-kind buffer) 'agent)
                           (buffer-local-value '+agent-acp-session-name buffer)))
                    (buffer-list))))

(defun +agent-acp--unique-name (base root)
  "Return BASE, or BASE plus a counter, unclaimed by an execution session."
  (let ((taken (+agent-acp--claimed-names root))
        (candidate base)
        (index 1))
    (while (member candidate taken)
      (setq index (1+ index)
            candidate (format "%s-%d" base index)))
    candidate))

(defun +agent-acp--buffer-agent-id (buffer)
  "Return the agent id agent-shell configured BUFFER with, as a string."
  (let ((identifier (+agent-acp-state-value buffer '(:agent-config :identifier))))
    (cond ((stringp identifier) identifier)
          ((and identifier (symbolp identifier)) (symbol-name identifier)))))



(cl-defun +agent-acp-adopt (buffer &key agent origin name root file)
  "Register agent BUFFER as a named session of its project, and return it.
ORIGIN records which entry point started it.  NAME defaults to a unique local
name built from ORIGIN and the agent id; ROOT defaults to
`+agent-acp-project-root' of the buffer's own directory.  FILE, when given,
binds the session to that primary document file (C65).

Optional domain adapters associate their business identity after registration;
the runtime does not start a document host or create a business project."
  (when (+agent-acp-agent-buffer-p buffer)
    (let* ((origin (or origin
                       (buffer-local-value '+agent-acp-session-origin buffer)
                       'manual))
           (root (+agent-acp--workspace-root
                  (or root
                      (+agent-acp-project-root
                       (or (buffer-local-value '+agent-acp-session-root buffer)
                           (buffer-local-value 'default-directory buffer))))))
           (agent (or (and agent (format "%s" agent))
                      (buffer-local-value '+agent-acp-session-agent buffer)
                      (+agent-acp--buffer-agent-id buffer)
                      "agent"))
           (name (or name
                     (buffer-local-value '+agent-acp-session-name buffer)
                     (+agent-acp--unique-name (format "%s/%s" origin agent) root))))
      (with-current-buffer buffer
        (setq-local +agent-acp-session-origin origin))
      (+agent-acp-mark-session-buffer buffer name agent root)
      (when file (+agent-binding-set buffer file))
      (unless (+agent-acp-temporary-origin-p origin)
        (run-hook-with-args '+agent-session-adopt-functions buffer name root))
      buffer)))

(defun +agent-acp-sessions (&optional root)
  "Return the shared snapshots of every agent buffer, optionally under ROOT."
  (let ((root (and root (+agent-acp--workspace-root root))))
    (delq nil
          (mapcar (lambda (buffer)
                    (when (and (+agent-acp-agent-buffer-p buffer)
                               (or (not root) (equal root (buffer-local-value '+agent-acp-session-root buffer))))
                      (+agent-session-snapshot buffer)))
                  (buffer-list)))))

(defun +agent-acp--pool-candidates (&optional root target kind)
  "Read ROOT's physical pool members before applying privacy predicates.
KIND defaults to agent; pi queries managed Pi roles, all includes both.
TARGET defaults to the invoking execution context.  Nil ROOT includes all
projects; an explicit TARGET still limits them.  With neither ROOT nor TARGET,
include all targets.  Query the physical registry without snapshots."
  (let* ((target (or target (and root (fboundp 'remote-file-name-target)
                                (remote-file-name-target default-directory))))
         (key (and root (+agent-pool-key (list :root root :target target))))
         buffers)
    (dolist (buffer (buffer-list) (nreverse buffers))
      ;; Identity is cheap and comes from the physical registry.  Do not
      ;; build another project's prompt/usage/request snapshot just to
      ;; discover that its target or project root differs from this pool.
      (when (and (+agent-acp-agent-buffer-p buffer)
                 (or (eq kind 'all)
                     (eq (or kind 'agent) (+agent-session-kind buffer)))
                 (or (not target)
                     (equal target
                            (or (and (fboundp 'remote-file-name-target)
                                     (remote-file-name-target
                                      (remote-canonicalize-emacs-file-name
                                       (buffer-local-value 'default-directory buffer))))
                                "local")))
                 (or (not key)
                     (equal key (+agent-acp--buffer-pool-key buffer))))
        (push buffer buffers)))))

(defun +agent-session-private-p (session)
  "Whether SESSION, a physical buffer or full snapshot, is private.
Buffer predicates run first.  Legacy predicates always receive a full
snapshot, built only when SESSION is a buffer and that hook is configured."
  (let ((buffer (if (bufferp session) session (plist-get session :buffer))))
    (or (and (buffer-live-p buffer)
             (run-hook-with-args-until-success '+agent-session-private-buffer-functions buffer))
        (and +agent-session-private-functions
             (run-hook-with-args-until-success
              '+agent-session-private-functions
              (if (bufferp session) (+agent-session-snapshot session) session))))))

(defun +agent-pool-buffers (&optional root target kind)
  "Read ROOT's public pool buffers without constructing display snapshots.
Scope and privacy match `+agent-pool-sessions'.  Legacy snapshot privacy
predicates still receive full candidate snapshots when configured."
  (seq-remove #'+agent-session-private-p (+agent-acp--pool-candidates root target kind)))

(defun +agent-pool-sessions (&optional root target kind)
  "Read ROOT's public execution pool, or every execution pool when ROOT is nil.
KIND defaults to agent; pi queries managed Pi roles, all includes both.
With ROOT, TARGET defaults to the invoking execution context.  Without ROOT,
an explicit TARGET limits all projects; nil includes all targets.
This queries one registry."
  (let (sessions)
    (dolist (buffer (+agent-acp--pool-candidates root target kind) (nreverse sessions))
      (when-let* ((session (+agent-session-snapshot buffer)))
        (unless (+agent-session-private-p session)
          (push session sessions))))))

(defun +agent-acp--last-prompt ()
  "Return the first line of the current buffer's latest submitted prompt."
  (when (and (bound-and-true-p comint-input-ring)
             (not (ring-empty-p comint-input-ring)))
    (car (split-string (substring-no-properties (ring-ref comint-input-ring 0))
                       "\n" t "[ \t]+"))))

(defun +agent-session-snapshot (buffer)
  "Describe one real agent BUFFER without a domain service or disk scan."
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer
      (let* ((state (+agent-acp--state buffer))
             (process (map-nested-elt state '(:client :process)))
             (directory default-directory)
             (live (and (not remote-buffer-disconnected-p) (not (+agent-acp-client-exited-p buffer))))
             (permission (+agent-acp--permission-request state))
             (elicitation (+agent-acp--pending-elicitation state))
             (attention (or (run-hook-with-args-until-success '+agent-session-attention-functions buffer)
                            (and live permission 'permission)
                            (and live elicitation 'input)
                            (and +agent-acp-last-error 'failed))))
        (list :buffer buffer :name +agent-acp-session-name :agent +agent-acp-session-agent
              :provider (map-nested-elt state '(:agent-config :identifier))
              :origin +agent-acp-session-origin :root +agent-acp-session-root
              :file +agent-acp-session-file
              :background +agent-acp-background :parent +agent-acp-parent-session
              :group (+agent-session-group buffer) :retired (+agent-acp-retired-p buffer)
              :target (and (fboundp 'remote-file-name-target) (remote-file-name-target directory))
              :workspace (if (fboundp 'remote-canonicalize-emacs-file-name)
                             (remote-canonicalize-emacs-file-name directory) directory)
              :native-session-id (map-nested-elt state '(:session :id))
              :session-id (run-hook-with-args-until-success '+agent-session-id-functions buffer)
              :process-state (cond (remote-buffer-disconnected-p 'disconnected)
                                   ((and (not process) (map-nested-elt state '(:session :id))) 'disconnected)
                                   ((not process) 'starting)
                                   ((and (processp process) (process-live-p process)) 'live)
                                   (t 'dead))
              :turn-state (cond ((not live) (if +agent-acp--exit-interrupted 'interrupted 'idle))
                                (+agent-acp--stop-unconfirmed 'stop-unconfirmed)
                                (+agent-acp--stop-token 'stopping)
                                ((not (eq (map-elt state :init-finished) t)) 'starting)
                                ((+agent-acp-busy-p buffer) 'running)
                                (t 'idle))
              :busy (and (+agent-acp-busy-p buffer) t)
              :attention-kind attention :unread-kind +agent-acp-attention :last-error +agent-acp-last-error :usage (+agent-acp-usage buffer)
              :title (map-nested-elt state '(:session :title))
              :last-prompt (+agent-acp--last-prompt)
              :request (and live (or (map-elt permission :title)
                                     (map-elt elicitation :message)))
              :turn-started-at +agent-acp--turn-started-at
              :stop-reason +agent-acp--stop-reason
              :queued (+agent-acp-pending-prompt-count buffer)
              :queue-held (+agent-acp-held-prompt-count buffer)
              :changes (length +agent-acp--changes)
              :capabilities (list :list (map-elt state :supports-session-list)
                                  :load (map-elt state :supports-session-load)
                                  :resume (map-elt state :supports-session-resume)
                                  :fork (map-elt state :supports-session-fork)
                                  :steer (or (map-elt state :supports-steering)
                                             (+agent-acp--agy-steering-p state)))
              :last-used +agent-acp-last-used-at)))))

(defun +agent-session-capability-p (buffer capability)
  "Whether BUFFER positively reports CAPABILITY in its snapshot."
  (let ((value (plist-get (plist-get (+agent-session-snapshot buffer) :capabilities) capability)))
    (and (not (memq value '(nil :false :null))) t)))

(defun +agent-session-operation-supported-p (operation buffer)
  "Whether native or domain capabilities explicitly support OPERATION."
  (or (and (eq operation 'fork) (+agent-session-capability-p buffer :fork))
      (run-hook-with-args-until-success '+agent-session-operation-functions operation buffer)))

(defun +agent-acp--adopt-foreign-h ()
  "Register an agent-shell session Noema itself did not start.
Every Noema entry point sets `+agent-acp-session-origin' as it starts the
buffer, so a buffer without one came from upstream.  The work waits one
command, because upstream returns the buffer before its caller can name it."
  (when +agent-acp-adopt-foreign-sessions
    (let ((buffer (current-buffer)))
      (when (timerp +agent-acp--adopt-timer) (cancel-timer +agent-acp--adopt-timer))
      (setq +agent-acp--adopt-timer
       (run-at-time
       0 nil
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (setq +agent-acp--adopt-timer nil)))
         (when (and (buffer-live-p buffer)
                    (+agent-acp-agent-buffer-p buffer)
                    (not (buffer-local-value '+agent-acp-session-origin buffer))
                    (not (buffer-local-value '+agent-acp-session-name buffer)))
           (condition-case error-object
               (+agent-acp-adopt buffer :origin 'foreign)
             (error (message "Noema could not register this agent session: %s"
                             (error-message-string error-object)))))))))))

(defvar-local +agent-acp--adopt-timer nil)
(defvar-local +agent-acp--retire-timer nil)

(defun +agent-acp--clear-deferred-h ()
  "Release this physical buffer's registration and retirement callbacks."
  (dolist (timer (list +agent-acp--adopt-timer +agent-acp--retire-timer))
    (when (timerp timer) (cancel-timer timer)))
  (setq +agent-acp--adopt-timer nil +agent-acp--retire-timer nil))

(defun +agent-acp--schedule-retired (buffer)
  "Recheck retirement when BUFFER is still idle, hidden and unnamed."
  (with-current-buffer buffer
    (when (timerp +agent-acp--retire-timer) (cancel-timer +agent-acp--retire-timer))
    (setq +agent-acp--retire-timer
          (run-at-time
           0 nil
           (lambda ()
             (when (+agent-acp-agent-buffer-p buffer)
               (with-current-buffer buffer
                 (setq +agent-acp--retire-timer nil)
                 (when (and (not +agent-acp-session-name)
                            (eq (+agent-acp-state-value buffer '(:init-finished)) t)
                            (+agent-acp-resumable-p buffer)
                            (not (+agent-acp-busy-p buffer))
                            (zerop (+agent-acp-pending-prompt-count buffer))
                            (not (+agent-acp--unsent-input-p buffer))
                            (not (+agent-view-visible-p buffer)))
                   (+agent-acp-kill buffer)))))))))

(defcustom +agent-acp-warm-buffer-limit 8
  "Maximum idle resumable background clients retained per target/workspace."
  :type 'natnum :group '+agent-session)

(defcustom +agent-acp-warm-idle-seconds (* 30 60)
  "Seconds an unused resumable background client remains warm."
  :type 'natnum :group '+agent-session)

(defvar +agent-acp--warm-sweep-timer nil)

(defun +agent-acp-resumable-p (buffer)
  "Whether BUFFER has a native identity and positively reports restoration."
  (let ((id (+agent-acp-state-value buffer '(:session :id))))
    (and (stringp id) (not (string-empty-p id))
         (cl-some (lambda (path)
                    (not (memq (+agent-acp-state-value buffer path) '(nil :null :false))))
                  '((:supports-session-load) (:supports-session-resume))))))

(defun +agent-acp--retention-origin-p (buffer)
  "Whether BUFFER's origin permits automatic warm retention."
  (and (buffer-live-p buffer)
       (not (buffer-local-value 'remote-buffer-disconnected-p buffer))
       (let ((origin (buffer-local-value '+agent-acp-session-origin buffer)))
         (and (not (memq origin '(pi pi-emacs pi-project)))
              (or (memq origin +agent-acp-task-origins)
                  (memq origin +agent-acp-auto-stop-origins))))))

(defun +agent-acp-sweep-warm-buffers (&optional limit idle-seconds)
  "Hibernate unused recoverable background clients through their shared owner.
+agent-acp-auto-stoppable-p protects work, drafts, queues and visible clients.
LIMIT and IDLE-SECONDS default to the shared settings.  No history is removed."
  (interactive)
  (let ((groups (make-hash-table :test #'equal)) (now (float-time)))
    (dolist (buffer (buffer-list))
      (when (and (+agent-acp-agent-buffer-p buffer)
                 (not (eq (buffer-local-value '+agent-acp-session-origin buffer) 'pi))
                 (+agent-acp-resumable-p buffer) (+agent-acp-auto-stoppable-p buffer))
        (push buffer (gethash (+agent-acp--buffer-pool-key buffer) groups))))
    (maphash
     (lambda (_group buffers)
       (let ((ordered (sort buffers (lambda (a b)
                                     (> (or (buffer-local-value '+agent-acp-last-used-at a) 0)
                                        (or (buffer-local-value '+agent-acp-last-used-at b) 0))))))
         (cl-loop for buffer in ordered for index from 0
                  for last = (or (buffer-local-value '+agent-acp-last-used-at buffer) 0)
                  when (and (or (>= index (or limit +agent-acp-warm-buffer-limit))
                                (> (- now last) (or idle-seconds +agent-acp-warm-idle-seconds)))
                            ;; A prior shutdown may run native event callbacks.
                            (+agent-acp-auto-stoppable-p buffer) (+agent-acp-resumable-p buffer))
                  do (+agent-acp-kill buffer))))
     groups)))

(defun +agent-acp--cancel-warm-sweep ()
  (when (timerp +agent-acp--warm-sweep-timer) (cancel-timer +agent-acp--warm-sweep-timer))
  (setq +agent-acp--warm-sweep-timer nil))

(defun +agent-acp--sync-warm-sweep (&optional source exclude)
  "Schedule one sweep only while a background physical client exists."
  (cond
   ;; A Pi or personal-session update cannot create or remove an eligible
   ;; client.  In particular, never scan all editor buffers for those events.
   ((and source (not exclude) (not (+agent-acp--retention-origin-p source))) nil)
   ((or (and source (not exclude)
             (let ((process (+agent-acp-state-value source '(:client :process))))
               (and (processp process) (process-live-p process))))
        (seq-some
            (lambda (buffer)
              (and (not (eq buffer exclude)) (+agent-acp--retention-origin-p buffer)
                   (+agent-acp-agent-buffer-p buffer)
                   (let ((process (+agent-acp-state-value buffer '(:client :process))))
                     (and (processp process) (process-live-p process)))))
            (buffer-list)))
    (unless (timerp +agent-acp--warm-sweep-timer)
      (setq +agent-acp--warm-sweep-timer
            (run-at-time 300 nil #'+agent-acp--warm-sweep-tick))))
   (t (+agent-acp--cancel-warm-sweep))))

(defun +agent-acp--warm-sweep-tick ()
  (setq +agent-acp--warm-sweep-timer nil)
  (unwind-protect (+agent-acp-sweep-warm-buffers) (+agent-acp--sync-warm-sweep)))

(defun +agent-acp--retention-killed-h ()
  (+agent-acp--sync-warm-sweep nil (current-buffer)))

(defun +agent-acp--install-retention-h ()
  (add-hook 'kill-buffer-hook #'+agent-acp--retention-killed-h 100 t))

(add-hook '+agent-acp-changed-functions #'+agent-acp--sync-warm-sweep)
(add-hook 'agent-shell-mode-hook #'+agent-acp--install-retention-h)
(add-hook 'kill-emacs-hook #'+agent-acp--cancel-warm-sweep)
(dolist (buffer (buffer-list))
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer (+agent-acp--install-retention-h))))
(+agent-acp--sync-warm-sweep)

(add-hook 'agent-shell-mode-hook #'+agent-acp--adopt-foreign-h)

(defun +agent-acp-resolve-config (identifier)
  "Resolve embedded agent-shell configuration IDENTIFIER."
  (copy-tree (agent-shell--resolve-config-designator identifier)))

(defun +agent-acp-config-for (agent)
  "Resolve Noema AGENT id to an agent-shell configuration, or nil."
  (let ((identifier (pcase (downcase (format "%s" (or agent "codex")))
                      ((or "claude" "claude-code") 'claude-code)
                      ((or "open-code" "opencode") 'opencode)
                      ("agy" 'antigravity)
                      (name (intern name)))))
    (ignore-errors (+agent-acp-resolve-config identifier))))

(defvar agent-shell-pi-environment)
(defvar agent-shell-pi-acp-command)
(declare-function agent-shell-pi-make-client "agent-shell-pi" (&rest args))

(defun +agent-acp--pi-node-environment (environment)
  "Use the host CA bundle for Pi's Node without overriding explicit trust.
Hy Memory uses this same Node convention. Certificate verification stays on."
  (if (or (getenv "NODE_EXTRA_CA_CERTS")
          (seq-some (lambda (entry) (string-prefix-p "NODE_EXTRA_CA_CERTS=" entry)) environment)
          (not (file-readable-p "/etc/ssl/cert.pem")))
      environment
    (cons "NODE_EXTRA_CA_CERTS=/etc/ssl/cert.pem" environment)))

(defun +agent-acp-pi-config (environment &optional command)
  "Return a Pi agent-shell configuration whose client runs with ENVIRONMENT.
ENVIRONMENT is a list of \"NAME=VALUE\" strings.  They are added every time
agent-shell builds the client, so a restart or resume keeps them (D-035).
Optional COMMAND pins that client's executable and arguments across restart.
Return nil when Pi is not available."
  (require 'agent-shell-pi nil t)
  (when-let* ((config (+agent-acp-config-for "pi"))
              ((fboundp 'agent-shell-pi-make-client)))
    (let ((command (copy-sequence (or command agent-shell-pi-acp-command))))
      (setf (alist-get :client-maker config)
            (lambda (buffer)
              (let ((agent-shell-pi-acp-command command)
                    (agent-shell-pi-environment
                     (+agent-acp--pi-node-environment
                      (append environment (bound-and-true-p agent-shell-pi-environment)))))
                (agent-shell-pi-make-client :buffer buffer)))))
    config))

(defun +agent-acp-known-agents ()
  "Return agent ids for work-directive completion.
Resolution remains inside this adapter so JuText never depends on
agent-shell's private configuration representation."
  (let ((candidates '(("codex" . codex)
                      ("claude" . claude-code)
                      ("opencode" . open-code)
                      ("agy" . antigravity)
                      ("pi" . pi)))
        available)
    (dolist (candidate candidates (or (nreverse available)
                                      (mapcar #'car candidates)))
      (when (ignore-errors
              (+agent-acp-resolve-config (cdr candidate)))
        (push (car candidate) available)))))

(defun +agent-acp-hide-client-stderr (buffer)
  "Hide the stderr buffer of agent BUFFER's ACP client process.
acp.el names it `acp-client-stderr(...)' without a leading space, so it
would appear in buffer lists beside the hidden D-033 agent buffers.  Emacs
attaches that buffer to a pipe process named after the client process.
Renaming keeps acp.el's cleanup working, since it holds the buffer object.
Return the stderr buffer when it was renamed."
  (when-let* (((+agent-acp-agent-buffer-p buffer))
              (process (map-elt (map-elt (+agent-acp--state buffer) :client) :process))
              ((processp process))
              (pipe (get-process (concat (process-name process) " stderr")))
              (stderr (process-buffer pipe))
              ((buffer-live-p stderr))
              ((not (string-prefix-p " " (buffer-name stderr)))))
    (with-current-buffer stderr
      (rename-buffer (concat " " (buffer-name)) t))
    stderr))

(defvar +agent-acp-process-directory-function nil
  "Function mapping a session directory to its agent process directory.
It receives an expanded directory and returns the directory the agent process
starts in, or nil when no process can run there.  A host with its own file
routing, such as a logical /fs: layer, sets this so Noema and a bare
`agent-shell' agree on placement.  nil uses Emacs's own file handlers.")

(defun +agent-acp--default-process-directory (directory)
  "Return DIRECTORY for an agent process through Emacs file handlers.
A logical /fs: name becomes its client-accessible spelling when there is one;
a remote name stays, and `make-process' routes the agent to that host."
  (let ((client (and (string-prefix-p "/fs:" directory)
                     (fboundp 'remote-client-file-name)
                     (remote-client-file-name directory))))
    (cond (client client)
          ((file-remote-p directory) directory) ; aaron-allow: file-remote-p — standalone Emacs handler fallback
          ((not (string-prefix-p "/fs:" directory)) directory))))

(defvar +agent-acp-agent-file-function nil
  "Function mapping (FILE SESSION) to the path the SESSION's agent opens.
FILE is an expanded Emacs file name; SESSION is an agent buffer or nil for an
agent on this machine.  Return nil when that agent's machine cannot reach
FILE.  A host with its own file routing sets this alongside
`+agent-acp-process-directory-function'.  nil uses Emacs's own handlers.")

(defun +agent-acp--default-agent-file (file session)
  "Return FILE as SESSION's agent sees it, through Emacs file handlers."
  (let ((agent-host (and session
                         (file-remote-p ; aaron-allow: file-remote-p — standalone Emacs handler fallback
                          (buffer-local-value 'default-directory session))))
        (client (if (string-prefix-p "/fs:" file)
                    (and (fboundp 'remote-client-file-name)
                         (remote-client-file-name file))
                  file)))
    (cond ((and agent-host (equal agent-host (file-remote-p file))) ; aaron-allow: file-remote-p — standalone Emacs handler fallback
           (file-local-name file))
          ((and (not agent-host) client (not (file-remote-p client)) ; aaron-allow: file-remote-p — standalone Emacs handler fallback
                (not (string-prefix-p "/fs:" client)))
           client))))

(defun +agent-acp-agent-file (file &optional session)
  "Return FILE as the path the agent of SESSION opens, or nil.
SESSION nil means an agent running on this machine.  nil means the agent's
machine cannot reach FILE, such as a local file for an agent on a server."
  (funcall (or +agent-acp-agent-file-function
               #'+agent-acp--default-agent-file)
           (expand-file-name file) session))

(defun +agent-acp--client-directory (directory)
  "Return the directory an agent process for DIRECTORY starts in.
Never hand an unresolved identity to a process: signal when neither this
machine nor a routed host can run the agent there."
  (let* ((expanded (expand-file-name directory))
         (process (funcall (or +agent-acp-process-directory-function
                               #'+agent-acp--default-process-directory)
                           expanded)))
    (unless process
      (user-error "No machine can run an agent in: %s" directory))
    (unless (condition-case error-object
                (file-directory-p process)
              (error (user-error "Agent directory is unreachable: %s (%s)"
                                 process (error-message-string error-object))))
      (user-error "Agent directory does not exist: %s" process))
    (file-name-as-directory process)))

(defun +agent-acp-restart-native (buffer &optional requested-session-id fresh)
  "Restart BUFFER's client while retaining unsent intent.
Resume REQUESTED-SESSION-ID or the current session unless FRESH is non-nil.
Use upstream restart and its native kill queries.  Active requests are never
replayed.  A failed start retains unsent text in an explicit recovery buffer."
  (+agent-view-exit-preview)
  (let* ((+window-buffer-replacement buffer)
         (+agent-view-replacement-windows
          (seq-remove (lambda (window) (window-parameter window 'aaron-ui-preview))
                      (+agent-view-windows buffer)))
         ;; Native kill normally restores a popup by deleting its side window.
         ;; A physical replacement owns that window through the whole swap.
         (kill-buffer-quit-windows nil)
         (window-deletable-functions (cons #'+agent-view--replacement-deletable-p
                                            window-deletable-functions))
         (+agent-view-request (+agent-view-capture buffer))
         (views (mapcar (lambda (window)
                          (with-selected-window window (+agent-view-capture buffer)))
                        +agent-view-replacement-windows))
         (name (buffer-name buffer))
         (session-id (unless fresh
                       (or requested-session-id (+agent-acp-state-value buffer '(:session :id)))))
         (origin (buffer-local-value '+agent-acp-session-origin buffer))
         (background (buffer-local-value '+agent-acp-background buffer))
         (parent (buffer-local-value '+agent-acp-parent-session buffer))
         (session-name (buffer-local-value '+agent-acp-session-name buffer))
         (agent (buffer-local-value '+agent-acp-session-agent buffer))
         (root (buffer-local-value '+agent-acp-session-root buffer))
         (display (buffer-local-value '+agent-acp-display-buffer-function buffer))
         (popup-properties
          (when (and (boundp '+portal-popup-instance-p)
                     (buffer-local-value '+portal-popup-instance-p buffer))
            (mapcar (lambda (variable) (cons variable (buffer-local-value variable buffer)))
                    '(+portal-popup-workspace-id +portal-popup-title +portal-popup-kind +portal-popup-fixed))))
         (origin-window (buffer-local-value '+agent-acp--origin-window buffer))
         (policy (buffer-local-value '+agent-render-policy buffer))
         (strict-restore (buffer-local-value '+agent-acp-strict-restore buffer))
         (process-environment (copy-sequence (buffer-local-value 'process-environment buffer)))
         (exec-path (copy-sequence (buffer-local-value 'exec-path buffer)))
         (draft (with-current-buffer buffer (ignore-errors (agent-shell--prompt-input))))
         ;; A restart is not a go-ahead: everything queued waits for one (C37).
         (pending (append (buffer-local-value '+agent-acp--held-prompts buffer)
                          (copy-tree (+agent-acp-state-value buffer '(:pending-prompts))))))
    (condition-case err
        (progn
          (with-current-buffer buffer
            ;; Exited clients may retain a request which never received a
            ;; response.  Preserve its unknown outcome; do not replay it.
            (let ((process (+agent-acp-state-value buffer '(:client :process))))
              (unless (and (processp process) (process-live-p process))
                (setf (map-elt agent-shell--state :active-requests) nil)))
            (agent-shell-restart :session-id session-id))
          (when-let* ((replacement (get-buffer name)))
            (with-current-buffer replacement
              (dolist (property popup-properties)
                (set (make-local-variable (car property)) (cdr property)))
              (setq-local +agent-acp-session-origin origin
                          +agent-acp-background background
                          +agent-acp-parent-session parent
                          +agent-acp-display-buffer-function display
                          +agent-acp--origin-window origin-window
                          +agent-render-policy policy
                          +agent-acp-strict-restore strict-restore)
              ;; No active request is copied; the queue resumes explicitly.
              (setq +agent-acp--held-prompts pending))
            (when session-name
              (+agent-acp-adopt replacement :origin origin :name session-name :agent agent :root root))
            (when (and (stringp draft) (not (string-empty-p draft)))
              (agent-shell-insert :text draft :submit nil :no-focus t :shell-buffer replacement))
            ;; Upstream replaces surviving windows directly.  Restore their
            ;; return records too, and recreate a popup deleted by its native
            ;; kill hook.  Presentation requests expire with this command.
            (dolist (view views)
              (when (frame-live-p (plist-get view :frame))
                (let ((+agent-view-request view))
                  (save-selected-window (+agent-acp-show-buffer replacement)))))
            (+agent-acp-show-buffer replacement)
            (with-current-buffer replacement (+agent-acp--changed))
            replacement))
      (error
       (unless (buffer-live-p buffer)
         (dolist (view views) (+agent-view-abandon view buffer))
         (when-let* ((origin (plist-get +agent-view-request :origin))
                     ((window-live-p origin)))
           (select-window origin))
         (when (or (and (stringp draft) (not (string-empty-p draft))) pending)
           (with-current-buffer (get-buffer-create "*Agent recovery*")
             (goto-char (point-max))
             (insert (format "\n%s · %s\nUnsent draft:\n%s\nQueued prompts:\n%s\n"
                             (or session-name name) (or root "") (or draft "")
                             (mapconcat (lambda (prompt) (format "%s" prompt)) pending "\n\n")))
             (display-buffer (current-buffer)))))
       (signal (car err) (cdr err))))))

(cl-defun +agent-acp-start (&key config directory session-id fork-session-id focus background
                                      (origin 'manual) (render-policy 'visible)
                                      display-function strict-restore choose-saved)
  "Start CONFIG in DIRECTORY, optionally resuming or forking a native session.
The buffer is displayed only when FOCUS is non-nil (D-033): a document Run
never pops its agent buffer; the person opens it on purpose.

ORIGIN records which entry point owns the session, so the project-wide
registry can list it and `+agent-acp--adopt-foreign-h' leaves it alone.
CHOOSE-SAVED asks which provider-listed conversation to restore instead of
opening a new one; cancelling ends the client.

Noema disables agent-shell's duplicate Markdown transcript and defaults to a
visible-only render policy.  Neither setting affects ACP transport or events."
  (let* ((config (if (+agent-acp-temporary-origin-p origin)
                     (+agent-acp-pinned-config config nil nil)
                   config))
        (directory (+agent-acp--client-directory directory))
        (default-directory directory)
        ;; Project discovery can return a logical /fs: root again. Pin the
        ;; actual process directory through the asynchronous ACP handshake.
        (agent-shell-cwd-function (lambda () directory))
        (agent-shell-transcript-file-path-function nil)
        (+agent-render-policy render-policy))
    ;; An ACP session already executing in this Emacs is an attachment, not
    ;; another client to initialize or subscribe.  The shared lookup includes
    ;; both the agent and execution target/workspace.
    (if-let* ((existing (and session-id
                             (eq (map-elt config :identifier) 'codex)
                             (fboundp '+agent-shell--find-execution)
                             (+agent-shell--find-execution
                              session-id config directory))))
        (progn
          (when focus (+agent-acp-show-buffer existing))
          existing)
      (let ((buffer
             (agent-shell--start :config config :no-focus t :new-session t
                                 :cwd directory
                                 :session-strategy 'new :session-id session-id
                                 :fork-session-id fork-session-id)))
        (with-current-buffer buffer
          (setq-local agent-shell-transcript-file-path-function nil
                      agent-shell-cwd-function (lambda () directory)
                      agent-shell--transcript-file nil
                      ;; Interrupting a Noema session stops at once; the Run
                      ;; record and the conversation both survive it.
                      agent-shell-confirm-interrupt nil
                      +agent-render-policy render-policy
                      +agent-acp-strict-restore (or strict-restore choose-saved)
                      +agent-acp--choose-saved choose-saved
                      +agent-acp-session-origin origin
                      +agent-acp-background background
                      +agent-acp-display-buffer-function display-function
                      +agent-acp-session-root
                      (file-name-as-directory (expand-file-name directory)))
          (unless display-function
            (+agent-acp--install-workspace-tabs buffer)))
        ;; acp.el starts the client process for the asynchronous handshake.
        (+agent-acp-subscribe
         :buffer buffer :event 'init-handshake
         :callback (lambda (_event) (+agent-acp-hide-client-stderr buffer)))
        (+agent-acp-hide-client-stderr buffer)
        (when focus
          (+agent-acp-show-buffer buffer))
        buffer))))

(cl-defun +agent-acp-subscribe (&key buffer event callback)
  "Subscribe CALLBACK to EVENT for this exact physical BUFFER state."
  (let ((state (+agent-acp--state buffer)))
    (agent-shell-subscribe-to
     :shell-buffer buffer :event event
     :on-event (lambda (payload)
                 (when (and (buffer-live-p buffer) (eq state (+agent-acp--state buffer)))
                   (with-current-buffer buffer (funcall callback payload)))))))

(cl-defun +agent-acp-unsubscribe (&key buffer subscription)
  "Remove SUBSCRIPTION from agent-shell BUFFER when both are still live."
  (when (and subscription (buffer-live-p buffer))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-shell-mode)
        (agent-shell-unsubscribe :subscription subscription)))))

(defvar +agent-acp--shutting-down nil
  "Non-nil while this Emacs itself shuts a client down; that is no failure.")

(defun +agent-acp--shutdown-a (original &rest args)
  "Mark ORIGINAL's process exit as deliberate.
`delete-process' can run the sentinel before upstream forgets the client."
  (let ((+agent-acp--shutting-down t) (buffer (current-buffer)))
    (setq +agent-acp--title-query nil
          +agent-acp--agy-turn nil)
    (unwind-protect (apply original args)
      (when (buffer-live-p buffer)
        (run-hook-with-args '+agent-acp-client-ended-functions buffer)
        (+agent-acp--sync-warm-sweep buffer)))))
(advice-add 'agent-shell--shutdown :around #'+agent-acp--shutdown-a)

(defun +agent-acp--client-exited (buffer state process event interrupted)
  "Report that PROCESS, the client of STATE in BUFFER, ended with EVENT.
Nothing else tells a person: a hidden, idle session otherwise stays listed as
ready until the next prompt fails.  See C38."
  (when (and (not +agent-acp--shutting-down)
             (not (process-live-p process))
             (+agent-acp-agent-buffer-p buffer)
             (eq state (+agent-acp--state buffer))
             (eq process (map-nested-elt state '(:client :process))))
    (with-current-buffer buffer
      (unless remote-buffer-disconnected-p
        (setq-local +agent-acp-last-error
                    (format "Agent process ended: %s" (string-trim (or event "")))
                    +agent-acp--exit-interrupted interrupted
                    +agent-acp--turn-started-at nil))
      (+agent-acp--clear-stop)
      (+agent-acp--hold-queue)
      (run-hook-with-args '+agent-acp-client-ended-functions buffer)
      (if remote-buffer-disconnected-p
          (progn
            ;; A final response may have rearmed these after the disconnect
            ;; hook ran, before the transport delivered its exit sentinel.
            (agent-shell--cancel-idle-timer)
            (agent-shell-heartbeat-stop :heartbeat (map-elt state :heartbeat)))
        (condition-case nil
            (agent-shell--update-fragment
             :state state :block-id "client-exited"
             :label-left "Agent process ended"
             :body (concat (if interrupted
                               "A turn was running, so its result is unknown and it will not be replayed. "
                             "")
                           "Submit input or use C-c C-r to reconnect this conversation.")
             :create-new t :navigation 'never
             :above-last-prompt (not (shell-maker-busy)))
          (error nil)))
      (+agent-acp--changed))
    (+agent-acp--note-attention buffer 'failed)))

(defvar-local +agent-acp--watched-process nil)

(defun +agent-acp--watch-process ()
  "Watch the current buffer's ACP client process for exit, once per process.
acp.el starts it at the first request, so every session event checks."
  (let ((process (map-nested-elt agent-shell--state '(:client :process))))
    (when (and (processp process)
               (not (eq process +agent-acp--watched-process))
               (process-live-p process))
      (setq +agent-acp--watched-process process)
      (let ((buffer (current-buffer)) (state agent-shell--state))
        (add-function
         :around (process-sentinel process)
         (lambda (original exited event)
           ;; acp.el fails pending requests here; read what was open first.
           (let ((interrupted (and (buffer-live-p buffer)
                                   (or (map-elt state :active-requests)
                                       (buffer-local-value 'shell-maker--busy buffer)))))
             (funcall original exited event)
             (+agent-acp--client-exited buffer state exited event
                                        (and interrupted t)))))))))

(defvar-local +agent-acp--lifecycle-state nil)
(defvar-local +agent-acp--lifecycle-subscription nil)

(defun +agent-acp--disconnect-h ()
  "Fence pending work before Remote closes this buffer's client."
  (setq +agent-acp--exit-interrupted
        (or +agent-acp--exit-interrupted
            (and (or shell-maker--busy (+agent-acp--working-requests-p agent-shell--state)) t))
        +agent-acp--turn-started-at nil
        +agent-acp--title-query nil)
  (+agent-acp--clear-stop)
  (+agent-acp--hold-queue)
  (agent-shell--cancel-idle-timer)
  (agent-shell-heartbeat-stop :heartbeat (map-elt agent-shell--state :heartbeat))
  (+agent-acp--sync-warm-sweep nil (current-buffer))
  (+agent-acp--changed))

(defun +agent-acp--watch-lifecycle-h ()
  "Keep one state-scoped lifecycle subscription, including after a reload."
  (add-hook 'remote-buffer-disconnect-hook #'+agent-acp--disconnect-h nil t)
  (unless (eq +agent-acp--lifecycle-state agent-shell--state)
    (setq +agent-acp--title-query nil)
    (when (and +agent-acp--lifecycle-state +agent-acp--lifecycle-subscription)
      (setf (map-elt +agent-acp--lifecycle-state :event-subscriptions)
            (seq-remove
             (lambda (sub) (equal (map-elt sub :token) +agent-acp--lifecycle-subscription))
             (map-elt +agent-acp--lifecycle-state :event-subscriptions))))
    (setq +agent-acp--lifecycle-state agent-shell--state
          +agent-acp--lifecycle-subscription
          (+agent-acp-subscribe
           :buffer (current-buffer)
           :callback
           (lambda (event)
             (+agent-acp--watch-process)
             (when (memq (map-elt event :event) '(input-submitted turn-complete clean-up))
               (+agent-acp--clear-stop)
               (+agent-acp--changed)))))))

(add-hook 'agent-shell-mode-hook #'+agent-acp--watch-lifecycle-h)
(dolist (buffer (buffer-list))
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer (+agent-acp--watch-lifecycle-h))))


(defun +agent-acp-show-buffer (buffer)
  "Show agent BUFFER in its project Agent window and hydrate deferred output."
  (unless (+agent-acp-agent-buffer-p buffer)
    (user-error "No live agent buffer"))
  (+agent-acp--install-workspace-tabs buffer)
  (+agent-render-flush buffer)
  (+agent-view-show buffer)
  (+agent-acp-touch buffer)
  (+agent-acp-clear-attention buffer)
  buffer)

(defun +agent-acp-hide (&optional buffer)
  "Hide the current agent view and return through its window-owned source."
  (interactive)
  (+agent-view-hide (+agent-acp-command-buffer buffer)))

(defun +agent-acp-review-request (&optional buffer)
  "Open BUFFER at its approval controls or unanswered form."
  (interactive)
  (let* ((buffer (+agent-acp-command-buffer buffer))
         (attention (plist-get (+agent-session-snapshot buffer) :attention-kind)))
    (unless (memq attention '(permission input))
      (user-error "This session has no pending approval or question"))
    (+agent-acp-show-buffer buffer)
    (cond ((and (fboundp '+agent-webview-chat-focus-input)
                (+agent-webview-chat-focus-input)))
          ((eq (window-buffer) buffer)
           (if (eq attention 'input)
               (agent-shell-elicitation-jump-to-latest-form)
             (agent-shell-jump-to-latest-permission-button-row)))
          (t (user-error "The session is not visible in its presentation window")))))

(defun +agent-acp--display-buffer-a (orig buffer &rest args)
  "Route every interactive agent-shell display through the shared workspace.

The Noema worker path already calls `+agent-acp-show-buffer', but direct
Codex/Claude/OpenCode/Pi and Magent entry points call upstream
`agent-shell--display-buffer' themselves.  Without this narrow advice those
entry points recreate the per-agent visible buffers that the project
workspace is meant to replace."
  (if (+agent-acp-agent-buffer-p buffer)
      (progn
        (with-current-buffer buffer
          (unless +agent-acp-session-root
            (setq-local +agent-acp-session-root
                        (file-name-as-directory (expand-file-name default-directory))))
          (unless +agent-acp-session-agent
            (setq-local +agent-acp-session-agent
                        (format "%s"
                                (or (map-nested-elt agent-shell--state
                                                      '(:agent-config :identifier))
                                    "agent"))))
          (unless +agent-acp-display-buffer-function
            (+agent-acp--install-workspace-tabs buffer)))
        (+agent-acp-show-buffer buffer))
    (apply orig buffer args)))

(unless (advice-member-p #'+agent-acp--display-buffer-a
                         'agent-shell--display-buffer)
  (advice-add 'agent-shell--display-buffer :around
              #'+agent-acp--display-buffer-a))

(defun +agent-acp--presentation-shell-a (original &optional view)
  "Resolve the execution buffer represented by VIEW or the current buffer."
  (let* ((view (or view (current-buffer)))
         (shell (+agent-view-session view)))
    (if (eq shell view) (funcall original view) shell)))

(defun +agent-acp--current-shell-a (original)
  "Resolve the current presentation before asking ORIGINAL for a shell."
  (or (buffer-local-value '+agent-view-session-buffer (current-buffer))
      (funcall original)))

(defun +agent-acp--command-from-presentation-a (original &rest arguments)
  "Run the session command ORIGINAL from the execution buffer, if projected."
  (if +agent-view-session-buffer
      (with-current-buffer +agent-view-session-buffer (apply original arguments))
    (apply original arguments)))

(defun +agent-acp--restart-from-presentation-a (original &rest arguments)
  "Preserve the draft, queue and windows when restarting a displayed session."
  (let ((buffer (or +agent-view-session-buffer
                    (and (derived-mode-p 'agent-shell-mode) (current-buffer)))))
    (if (and buffer (not (bound-and-true-p +window-buffer-replacement)))
        (let ((session-id (plist-get arguments :session-id)))
          (+agent-acp-restart-native buffer session-id (not session-id)))
      (apply original arguments))))

(defun +agent-acp--viewport-show (&rest arguments)
  "Present the upstream viewport request ARGUMENTS in the shared conversation."
  (let* ((buffer (or (plist-get arguments :shell-buffer) (agent-shell--shell-buffer)))
         (override (plist-get arguments :override))
         (append (or (plist-get arguments :append)
                     (unless override (agent-shell--context :shell-buffer buffer))))
         (submit (plist-get arguments :submit))
         (no-focus (plist-get arguments :no-focus))
         result)
    (when (and override (plist-get arguments :append))
      (user-error "Use either :append or :override"))
    (when override
      (with-current-buffer buffer
        (if-let* ((start (agent-shell--prompt-input-start))
                  ((or (= start (point-max)) (y-or-n-p "Replace the current draft?"))))
            (progn
              (save-excursion
                (replace-region-contents start (point-max) (lambda () override)))
              (setq result (list (cons :buffer buffer) (cons :start start) (cons :end (point-max))))
              (when (and submit (not (string-blank-p override)))
                (goto-char (point-max))
                (agent-shell-submit)))
          (setq append override))))
    (when (and append (not (string-blank-p append)))
      (setq result (agent-shell--insert-to-shell-buffer :text append :shell-buffer buffer
                                                       :submit submit :no-focus t)))
    (unless no-focus
      (+agent-acp-focus-input buffer))
    (or result (list (cons :buffer buffer)))))

(defun +agent-acp--viewport-compose ()
  "Open the Agent Shell input in the shared view."
  (agent-shell--display-viewport-when-ready :shell-buffer (agent-shell--shell-buffer) :edit t))

(defun +agent-acp--viewport-action (action &rest arguments)
  "Dispatch a legacy viewport ACTION through the current conversation."
  (let ((backend (or (+agent-view--legacy-shell (current-buffer))
                     (+agent-acp-command-buffer))))
    (unless (eq (+agent-view-session (window-buffer)) backend)
      (+agent-acp-show-buffer backend))
    (pcase action
      ((or 'latest 'toggle-reading 'page 'item)
       (if-let* ((view (window-parameter (selected-window) '+agent-webview-chat-view))
                 (host (+agent-webview-chat-view-host view)))
           (webview-canvas-request host "chat/scroll"
                                  (pcase action
                                    ('page (list :page (car arguments)))
                                    ('item (list :item (car arguments))))
                                  #'ignore)
         (when (eq (window-buffer) backend)
           (pcase action
             ((or 'latest 'toggle-reading) (goto-char (point-max)))
             ('page (scroll-up-command (car arguments)))
             ('item (forward-line (car arguments)))))))
      ('actions (call-interactively #'+agent-session-menu))
      ('reply
       (agent-shell--insert-to-shell-buffer :text (car arguments) :shell-buffer backend
                                            :no-focus t)
       (+agent-acp-focus-input backend))
      ('quote
       (let ((text (and (use-region-p) (buffer-substring-no-properties
                                       (region-beginning) (region-end)))))
         (when (or (car arguments) (not text))
           (let (kill-ring kill-ring-yank-pointer interprogram-cut-function)
             (with-current-buffer backend (agent-shell-copy-last-output))
             (setq text (car kill-ring))))
         (when text
           (agent-shell--insert-to-shell-buffer
            :text (concat (mapconcat (lambda (line) (concat "> " line))
                                     (split-string text "\n") "\n") "\n\n")
            :shell-buffer backend :no-focus t))
         (+agent-acp-focus-input backend)))
      ((or 'prompt-history 'search-prompts)
       (+agent-acp-focus-input backend)
       (if (derived-mode-p '+agent-webview-chat-draft-mode)
           (if (eq action 'search-prompts)
               (+agent-webview-chat-search-prompts)
             (+agent-webview-chat--recall (car arguments)))
         (if (eq action 'search-prompts)
             (let ((prompt (completing-read "Prompt history: "
                                            (ring-elements comint-input-ring) nil t)))
               (unless (string-empty-p prompt)
                 (replace-region-contents (agent-shell--prompt-input-start) (point-max)
                                          (lambda () prompt))))
           (comint-previous-input (car arguments)))))
      ('send
       (+agent-acp-focus-input backend)
       (if (derived-mode-p '+agent-webview-chat-draft-mode)
           (+agent-webview-chat-submit (car arguments))
         (with-current-buffer backend
           (goto-char (point-max))
           (if (car arguments) (agent-shell-submit-override) (agent-shell-submit))))
       (when (cadr arguments) (+agent-acp-hide backend)))
      ('cancel
       (with-current-buffer backend
         (when-let* ((start (agent-shell--prompt-input-start))
                     ((or (= start (point-max)) (y-or-n-p "Discard composed prompt? "))))
           (delete-region start (point-max))
           (when agent-shell-viewport-dismiss-on-send (+agent-acp-hide backend))))))))

(defun +agent-acp--shell-toggle ()
  "Toggle the existing Agent Shell conversation in the current frame."
  (let* ((selected (+agent-view-session (window-buffer)))
         (buffer (or (and (+agent-acp-agent-buffer-p selected) selected)
                     (agent-shell--current-shell)
                     (car (agent-shell-project-buffers))
                     (car (agent-shell-buffers)))))
    (unless buffer (user-error "No agent shell buffers available for current project"))
    (if (+agent-view--window-for-session buffer (selected-frame))
        (+agent-acp-hide buffer)
      (+agent-acp-show-buffer buffer))))

(advice-add 'agent-shell-viewport--shell-buffer :around #'+agent-acp--presentation-shell-a)
(advice-add 'agent-shell--current-shell :around #'+agent-acp--current-shell-a)
(advice-add 'agent-shell-restart :around #'+agent-acp--restart-from-presentation-a)
(defconst +agent-acp--presentation-commands
  '(agent-shell-copy-session-id agent-shell-copy-last-output
    agent-shell-interrupt agent-shell-toggle-logging agent-shell-reset-logs
    agent-shell-view-traffic agent-shell-save-traffic agent-shell-view-acp-logs
    agent-shell-insert-shell-command-output agent-shell-open-transcript
    agent-shell-prompt-queue agent-shell-prompt-queue-resume agent-shell-prompt-queue-remove
    agent-shell-cycle-session-mode agent-shell-set-session-mode agent-shell-set-session-model
    agent-shell-set-session-thought-level agent-shell-set-session-config-option))
(dolist (command +agent-acp--presentation-commands)
  (advice-add command :around #'+agent-acp--command-from-presentation-a))
(dolist (command (append +agent-acp--presentation-commands
                         '(agent-shell-restart agent-shell-reload agent-shell-fork agent-shell-submit-override
                           agent-shell-viewport-view-last agent-shell-viewport-compose-peek-last
                           agent-shell-viewport-refresh agent-shell-prompt-compose agent-shell-other-buffer)))
  (when-let* ((modes (get command 'command-modes)))
    (put command 'command-modes (cl-adjoin '+agent-webview-chat-transcript-mode
                                          (cl-adjoin '+agent-webview-chat-draft-mode modes)))))
(setq agent-shell-viewport-display-function #'+agent-acp--viewport-show
      agent-shell-viewport-command-function #'+agent-acp--viewport-action)
(advice-add 'agent-shell-prompt-compose :override #'+agent-acp--viewport-compose)
(advice-add 'agent-shell-toggle :override #'+agent-acp--shell-toggle)
(add-hook 'window-buffer-change-functions #'+agent-view--window-buffer-change)

(defun +agent-acp--fence-permission-response (buffer state permission)
  "Limit PERMISSION's response to its still pending request in BUFFER.
The domain broker may answer asynchronously, after stop, restart or a
different answer has already settled the native ACP request (C15)."
  (let* ((request (map-elt (map-elt permission :tool-call) :permission-request-id))
         (client (map-elt state :client))
         (respond (map-elt permission :respond))
         (copy (copy-sequence permission)))
    (when (functionp respond)
      (map-put! copy :respond
                (lambda (option)
                  (when (and request
                             (+agent-acp-agent-buffer-p buffer)
                             (not (buffer-local-value 'remote-buffer-disconnected-p buffer))
                             (eq state (buffer-local-value 'agent-shell--state buffer))
                             (eq client (map-elt state :client))
                             (seq-some
                              (lambda (pair)
                                (equal request (map-elt (cdr pair) :permission-request-id)))
                              (map-pairs (map-elt state :tool-calls))))
                    (funcall respond option)))))
    copy))

(defun +agent-acp-permission-request (buffer tool-call-id)
  "Return the pending permission for TOOL-CALL-ID in BUFFER, with a fenced reply."
  (let* ((state (+agent-acp--state buffer))
         (tool (map-nested-elt state (list :tool-calls tool-call-id)))
         (request (map-elt tool :permission-request-id))
         (client (map-elt state :client)))
    (when (and request (not (buffer-local-value 'remote-buffer-disconnected-p buffer))
               (not (+agent-acp-client-exited-p buffer)))
      (+agent-acp--fence-permission-response
       buffer state
       (list (cons :tool-call tool)
             (cons :options (map-elt tool :permission-actions))
             (cons :respond
                   (lambda (option)
                     (agent-shell--send-permission-response
                      :client client :request-id request :option-id option
                      :state state :tool-call-id tool-call-id))))))))

(defun +agent-acp-set-permission-responder (buffer responder &optional settle-pending)
  "Install RESPONDER in BUFFER; SETTLE-PENDING also handles its current requests."
  (with-current-buffer buffer
    (setq-local agent-shell-permission-responder-function
                (and (functionp responder)
                     (lambda (permission)
                       (funcall responder
                                (+agent-acp--fence-permission-response
                                 buffer (+agent-acp--state buffer) permission)))))
    (when (and settle-pending (functionp responder))
      (dolist (tool-id (map-keys (map-elt (+agent-acp--state buffer) :tool-calls)))
        (when-let* ((permission (+agent-acp-permission-request buffer tool-id)))
          (funcall responder permission))))))

(defun +agent-acp-draft (buffer text)
  "Put TEXT in BUFFER's native input for review; do not submit it."
  (agent-shell-insert :text text :submit nil :shell-buffer buffer))

(defvar-local +agent-acp--prompt-receipt nil
  "Completion fact for the exact Noema prompt, independent of UI callbacks.")

(defun +agent-acp-prompt-receipt (buffer run-id)
  "Return BUFFER's completion receipt only when it belongs to RUN-ID.
No buffer text, elapsed time or absence of activity is evidence of success."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (equal (plist-get +agent-acp--prompt-receipt :run-id) run-id)
        +agent-acp--prompt-receipt))))

(defun +agent-acp--display-submitted-content (state content run-id)
  "Show Noema's submitted CONTENT using the upstream conversation renderer.
ACP servers need not echo live user messages.  This display is separate
from transport and preserves any draft at the native input prompt."
  (let ((namespace (format "noema-run-%s" (or run-id (map-elt state :request-count))))
        (texts (seq-filter (lambda (block) (equal (map-elt block 'type) "text")) content))
        (contexts (seq-remove (lambda (block) (equal (map-elt block 'type) "text")) content)))
    (when texts
      (agent-shell--update-fragment
       :state state :namespace-id namespace :block-id "submitted-input" :label-left "You"
       :body (mapconcat (lambda (block) (or (map-elt block 'text) "")) texts "\n\n")
       :expanded t :above-last-prompt t))
    (when contexts
      (agent-shell--update-fragment
       :state state :namespace-id namespace :block-id "submitted-context"
       :label-left (format "Context · %d attachments" (length contexts))
       :body (mapconcat
              (lambda (block)
                (format "%s%s"
                        (or (map-elt block 'name) (map-elt block 'type) "Context")
                        (if-let* ((uri (or (map-nested-elt block '(resource uri))
                                           (map-elt block 'uri))))
                            (concat "\n" uri) "")))
              contexts "\n\n")
       :expanded nil :navigation 'never :above-last-prompt t))))

(defun +agent-acp-structured-turn-p (buffer)
  "Whether a structured prompt is running in BUFFER.
shell-maker does not know about it, so the native input would otherwise send a
second, concurrent prompt into the same session."
  (eq (plist-get (buffer-local-value '+agent-acp--prompt-receipt buffer) :status)
      'pending))

(defun +agent-acp-input-frozen-p (buffer)
  "Whether the pending structured prompt in BUFFER owns frozen input."
  (and (+agent-acp-structured-turn-p buffer)
       (plist-get (buffer-local-value '+agent-acp--prompt-receipt buffer) :freeze-input)))

(defun +agent-acp--finish-prompt (buffer receipt &optional process-queue)
  "Restore native input for RECEIPT, unless BUFFER has begun another turn."
  (when (and (+agent-acp-agent-buffer-p buffer)
             (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer)))
    (with-current-buffer buffer
      (unwind-protect
          (agent-shell--update-fragment
           :state agent-shell--state
           :namespace-id (format "noema-run-%s" (or (plist-get receipt :run-id)
                                                   (map-elt agent-shell--state :request-count)))
           :block-id "turn-status"
           :label-left (cond ((eq (plist-get receipt :status) 'failed) "Failed")
                             ((equal (map-elt (plist-get receipt :response) 'stopReason) "cancelled")
                              "Stopped")
                             ((not (member (map-elt (plist-get receipt :response) 'stopReason)
                                           '(nil "" "end_turn"))) "Failed")
                             (t "Completed"))
           :above-last-prompt (and (not +agent-render--pending)
                                   (+agent-acp--live-input-p)))
        (+agent-acp-restore-prompt buffer)
        ;; A structured turn bypasses the native flow that sends the queue, and
        ;; the Run's owner may start the next one: leave it for the person.
        (unless process-queue (+agent-acp--hold-queue))
        (+agent-acp--changed)))))

(cl-defun +agent-acp-prompt (&key buffer content run-id on-success on-failure process-queue freeze-input)
  "Send CONTENT through BUFFER's initialized ACP session.
PROCESS-QUEUE continues native pending prompts after a normal completed turn.
FREEZE-INPUT makes the running prompt accept only queued follow-ups."
  (with-current-buffer buffer
    (when remote-buffer-disconnected-p
      (user-error "Remote target is disconnected; reconnect this agent session before sending"))
    (+agent-acp--clear-stop)
    (+agent-acp--turn-began)
    (setq-local +agent-acp-last-error nil)
    ;; A new turn is running; do not write a prompt into its output.
    (setq-local +agent-acp--prompt-owed nil)
    (let ((state agent-shell--state)
          (receipt (list :run-id run-id :status 'pending :freeze-input freeze-input :response nil :error nil
                         :fail nil))
          fail)
      (setq-local +agent-acp--prompt-receipt receipt)
      ;; `agent-shell--handle' normally advances the turn before dispatch.
      ;; Frozen structured prompts bypass that input parser, not turn identity.
      (shell-maker--increment-request-id)
      (setf (alist-get :request-count state) (shell-maker--current-request-id)
            (alist-get :last-entry-type state) nil
            (alist-get :last-activity-time state) (current-time))
      (setq agent-shell--state state)
      ;; Keep this before transport so even immediately streamed replies follow
      ;; their input.  The hidden renderer queues both in the same FIFO.
      (condition-case err
          (+agent-acp--display-submitted-content state content run-id)
        (error (message "Noema input display: %s" (error-message-string err))))
      ;; Kept on the receipt: closing the buffer settles a pending turn with it.
      (setq fail (lambda (error raw)
                   (when (eq (plist-get receipt :status) 'pending)
                     (setf (plist-get receipt :status) 'failed
                           (plist-get receipt :error) raw)
                     (when (and (buffer-live-p buffer)
                                (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer)))
                       (with-current-buffer buffer
                         (+agent-acp--clear-stop)
                         (setq +agent-acp--turn-started-at nil)
                         (unless remote-buffer-disconnected-p
                           (setq +agent-acp-last-error (or error "ACP request failed")))
                         (+agent-acp--hold-queue)))
                     (unwind-protect
                         (when on-failure (funcall on-failure error raw))
                       (+agent-acp--finish-prompt buffer receipt process-queue)
                       (when (and (buffer-live-p buffer)
                                  (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer)))
                         (+agent-acp--report-turn-complete
                          buffer '((:event . turn-complete) (:data . ((:stop-reason . "error"))))))))))
      (setf (plist-get receipt :fail) fail)
      (agent-shell--send-request
       :state state :client (map-elt state :client)
       :request (acp-make-session-prompt-request
                 :session-id (map-nested-elt state '(:session :id))
                 :prompt content)
       :buffer buffer
       :on-success (lambda (response)
                     ;; Record the protocol fact before any consumer/UI runs.
                     (setf (plist-get receipt :status) 'completed
                           (plist-get receipt :response) response)
                     (when (and (buffer-live-p buffer)
                                (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer)))
                       (with-current-buffer buffer
                         (+agent-acp--clear-stop)
                         (+agent-acp--turn-ended
                          (format "%s" (or (map-elt response 'stopReason) "")))))
                     (unwind-protect
                         (when on-success (funcall on-success response))
                       (+agent-acp--finish-prompt buffer receipt process-queue)
                       (when (and (buffer-live-p buffer)
                                  (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer)))
                         (+agent-acp--report-turn-complete
                          buffer `((:event . turn-complete)
                                   (:data . ((:stop-reason . ,(map-elt response 'stopReason)))))))
                       (when (and process-queue (buffer-live-p buffer)
                                  (eq receipt (buffer-local-value '+agent-acp--prompt-receipt buffer))
                                  (equal (map-elt response 'stopReason) "end_turn")
                                  (zerop (+agent-acp-held-prompt-count buffer))
                                  (> (+agent-acp-pending-prompt-count buffer) 0)
                                  (not (+agent-acp-busy-p buffer)))
                         ;; Submitting the next native turn needs an actual input
                         ;; prompt, even when this buffer's output was deferred.
                         (+agent-render-flush buffer)
                         (with-current-buffer buffer (agent-shell--prompt-queue-process-next)))))
       :on-failure fail))))

(defun +agent-acp-file-uri (file &optional session)
  "Return FILE as the `file://' uri agent-shell would put in a content block.
With SESSION, the path is the one that session's agent opens (see
`+agent-acp-agent-file'), so a remote agent gets its own machine's path.
Otherwise path resolution honours `agent-shell-path-resolver-function'."
  (concat "file://"
          (or (and session (+agent-acp-agent-file file session))
              (agent-shell--resolve-path (expand-file-name file)))))

(defun +agent-acp-file-metadata (file)
  "Return (:mime-type MIME :size BYTES) for FILE, or nil when unreadable.
Only metadata is read; the file contents are never loaded."
  (when-let* ((file (expand-file-name file))
              ((file-readable-p file))
              (meta (ignore-errors
                      (agent-shell--read-file-content :file-path file :shallow t))))
    (list :mime-type (map-elt meta :mime-type)
          :size (map-elt meta :size))))

(defun +agent-acp-enqueue (buffer text)
  "Queue TEXT as BUFFER's next turn through agent-shell's pending queue.
Used when a session is mid-turn: upstream sends the queued prompt itself once
the running turn finishes."
  (with-current-buffer buffer
    (agent-shell--prompt-queue-enqueue :prompt text)))

(defvar +agent-acp-separate-prompt-functions nil
  "Predicates called with BUFFER and queue TEXT that requires its own turn.")
(defvar +agent-acp-dispatch-prompt-functions nil
  "Handlers called with BUFFER and its head TEXT; non-nil owns dispatch.")

(defun +agent-acp-pop-prompt (buffer text)
  "Remove exactly TEXT from BUFFER's queue head before structured dispatch."
  (with-current-buffer buffer
    (unless (eq text (car (map-elt agent-shell--state :pending-prompts)))
      (user-error "Queued task no longer owns the next prompt"))
    (map-put! agent-shell--state :pending-prompts (cdr (map-elt agent-shell--state :pending-prompts)))))

(defun +agent-acp--queue-dispatch-a (original &rest args)
  "Preserve task identity when ORIGINAL drains the native prompt queue."
  (let* ((pending (map-elt agent-shell--state :pending-prompts))
         (separate (seq-some
                    (lambda (text)
                      (run-hook-with-args-until-success
                       '+agent-acp-separate-prompt-functions (current-buffer) text)) pending))
         (agent-shell-prompt-queue-merge (and agent-shell-prompt-queue-merge (not separate))))
    (unless (and pending (run-hook-with-args-until-success
                         '+agent-acp-dispatch-prompt-functions (current-buffer) (car pending)))
      (apply original args))))
(advice-add 'agent-shell--prompt-queue-process-next :around #'+agent-acp--queue-dispatch-a)

(defun +agent-acp--queue-changed-a (&rest _)
  "Report a queue length change, which agent-shell keeps to itself."
  (when (derived-mode-p 'agent-shell-mode) (+agent-acp--changed)))
(advice-add 'agent-shell--prompt-queue-enqueue :after #'+agent-acp--queue-changed-a)
(advice-add 'agent-shell--prompt-queue-process-next :after #'+agent-acp--queue-changed-a)

(defun +agent-acp-interrupt (buffer &optional force)
  "Interrupt the active request in BUFFER; FORCE skips confirmation."
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer (agent-shell-interrupt force))))

(defun +agent-acp-shutdown (buffer)
  "Shut down BUFFER's physical ACP client."
  (when (+agent-acp-agent-buffer-p buffer)
    (with-current-buffer buffer (agent-shell--shutdown))))

(defun +agent-acp-available-modes (buffer)
  "Return BUFFER's native ACP session modes."
  (with-current-buffer buffer
    (when (fboundp 'agent-shell--get-available-modes)
      (agent-shell--get-available-modes agent-shell--state))))

(cl-defun +agent-acp-set-mode (buffer mode-id on-success on-failure)
  "Set BUFFER to native MODE-ID and invoke completion callbacks."
  (with-current-buffer buffer
    (agent-shell--config-option-set-mode-id
     :mode-id mode-id :on-success on-success :on-failure on-failure)))

(defun +agent-acp--recent-agent ()
  "Return the agent of the most recently used session, as a string.
The current buffer's session counts first; without any, \"codex\"."
  (or (seq-some (lambda (buffer)
                  (and (+agent-acp-agent-buffer-p buffer)
                       (member (buffer-local-value '+agent-acp-session-agent buffer)
                               '("codex" "claude" "opencode" "agy" "antigravity"))
                       (let ((agent (buffer-local-value '+agent-acp-session-agent buffer)))
                         (if (equal agent "antigravity") "agy" agent))))
                (cons (current-buffer) (buffer-list)))
      "codex"))

;;;###autoload
(defun +agent/resume-saved (&optional agent)
  "Choose a saved conversation of AGENT in this workspace and restore it.
This needs no live session: a new client lists the provider's own record.
Cancelling, or finding nothing to restore, ends that client."
  (interactive
   (list (intern (completing-read "Resume with agent: " '("codex" "claude" "opencode" "agy")
                                  nil t nil nil (+agent-acp--recent-agent)))))
  (let* ((agent (or agent (intern (+agent-acp--recent-agent))))
         (source (+agent-acp-agent-buffer-p (current-buffer)))
         (root (or (and source +agent-acp-session-root) (+agent-acp-project-root)))
         (config (or (+agent-acp-config-for agent)
                     (user-error "No agent configuration for %s" agent)))
         (buffer (+agent-acp-start :config config :focus t :origin 'manual :choose-saved t
                                   :directory (if source default-directory (+agent-workspace root)))))
    (+agent-acp-adopt buffer :agent agent :origin 'manual :root root)
    buffer))

;;;###autoload
(defun +agent/start (&optional agent)
  "Start a reusable agent session in the current workspace."
  (interactive
   (list (intern (completing-read "Agent: " '("codex" "claude" "opencode" "agy" "pi" "magent") nil t nil nil "codex"))))
  (let* ((agent (or agent 'codex))
         (source (+agent-acp-agent-buffer-p (current-buffer)))
         (root (or (and source +agent-acp-session-root) (+agent-acp-project-root)))
         (directory (if source default-directory (+agent-workspace root)))
         (buffer
          (pcase agent
            ('magent (require 'magent-agent-shell) (magent-start))
            ('pi (require 'agent-shell-pi) (agent-shell-pi-start-agent))
            (_ (let ((config (+agent-acp-config-for agent)))
                 (unless config (user-error "No agent configuration for %s" agent))
                 (+agent-acp-start :config config :directory directory :origin 'manual :focus t))))))
    (when (+agent-acp-agent-buffer-p buffer)
      (+agent-acp-adopt buffer :agent agent :origin 'manual :root root))
    buffer))

(+agent-acp--retire-transcript-workspace)

(require 'tools/agent/appearance)

(provide 'tools/agent/acp)
;;; tools/agent/acp.el ends here
