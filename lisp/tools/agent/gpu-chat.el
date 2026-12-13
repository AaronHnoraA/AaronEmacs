;;; tools/agent/gpu-chat.el --- ETAF presentation of an ACP chat -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'map)
(require 'ring)
(require 'aaron-ui-etaf)
(require 'aaron-ui-etaf-code)
(require 'aaron-ui-etaf-selection)
(require 'tools/agent/acp)
(require 'agent-shell-list-edit)

(declare-function +agent-last-reply "tools/agent/menu" (&optional buffer))
(declare-function agent-shell-openai--codex-ascii-art "agent-shell-openai" ())
(declare-function agent-shell-anthropic--claude-code-ascii-art "agent-shell-anthropic" ())
(autoload '+agent-last-reply "tools/agent/menu")
(defvar aaron-ui-etaf-scroll-retained-refs)

(cl-defstruct +agent-gpu-chat
  backend views entries draft status chrome permissions questions
  response replied plan tools timer subscription logo)

(cl-defstruct +agent-gpu-chat-entry
  id title body kind status detail chunks stream source published)

(defvar-local +agent-gpu-chat--session nil)
(defvar-local +agent-gpu-chat--history nil)
(defvar-local +agent-gpu-chat--window nil)
(defvar-local +agent-gpu-chat--prompt-history nil)
(defvar-local +agent-gpu-chat--native-caret nil
  "Last pixel position given to the native cursor under the Metal surface.")
(defconst +agent-gpu-chat--history-page-size 24000)
(defconst +agent-gpu-chat--stream-block-size 4096)
(defconst +agent-gpu-chat--markdown-page-blocks 12
  "Number of top-level Markdown blocks in each page of a long reply.")
(defvar +agent-gpu-chat--views nil)
(defvar +agent-gpu-chat--split-timer nil)
(defvar +agent-gpu-chat--composer-caret-states (make-hash-table :test 'eq :weakness 'key)
  "Last revealed editor states, keyed by their live ETAF input sessions.")
(defvar +agent-gpu-chat--draft-row-cache (make-hash-table :test 'eq :weakness 'key)
  "Value offsets keyed by Ebox's array of painted rows.")

(define-minor-mode +agent-gpu-chat-mode
  "Expose Agent Shell commands in this ETAF conversation.")

(defun +agent-gpu-chat--menu-key ()
  "Open the native session menu outside the composer."
  (interactive)
  (if (etaf-text-input-active-p (etaf-runtime-for-buffer (current-buffer)))
      (call-interactively #'self-insert-command)
    (with-current-buffer (+agent-acp-command-buffer)
      (call-interactively #'+agent-session-menu))))

(defvar +agent-gpu-chat--menu-keys
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "?") #'+agent-gpu-chat--menu-key)
    (list (cons '+agent-view-session-buffer map)))
  "Agent Shell's session menu binding, active only in GPU chat buffers.")

(etaf-input-edit-command-add 'agent-shell-list-edit-newline)

(defun +agent-gpu-chat--paste (&optional from-kill-ring)
  "Paste clipboard text or attach the clipboard image to the active draft."
  (interactive "*")
  (let ((backend (buffer-local-value '+agent-view-session-buffer
                                     (window-buffer (selected-window)))))
    (if (and (buffer-live-p backend)
             (fboundp '+agent-shell--clipboard-kind)
             (eq (+agent-shell--clipboard-kind
                  (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS)))
                 'image))
        (insert
         (with-current-buffer backend
           (let ((file (agent-shell--save-clipboard-image
                        :destination-dir (agent-shell--dot-subdir "screenshots"))))
             (agent-shell--get-files-context :files (list file)))))
      (call-interactively (if from-kill-ring #'yank #'clipboard-yank)))))

(defun +agent-gpu-chat--yank ()
  "Yank clipboard images or the current kill-ring item."
  (interactive "*")
  (+agent-gpu-chat--paste t))

(etaf-input-edit-command-add '+agent-gpu-chat--paste)
(etaf-input-edit-command-add '+agent-gpu-chat--yank)

(defun +agent-gpu-chat--new-entry (title body kind status)
  "Create an entry with TITLE, BODY, KIND and STATUS."
  (make-+agent-gpu-chat-entry :id (gensym "chat-entry-")
                             :title title :body (etaf-ref body)
                             :kind kind :status (and status (etaf-ref status))))

(defun +agent-gpu-chat--publish (chat entry)
  "Add ENTRY to CHAT's view once."
  (unless (+agent-gpu-chat-entry-published entry)
    (let* ((ref (+agent-gpu-chat-entries chat))
           (entries (etaf-value ref)))
      (setf (+agent-gpu-chat-entry-published entry) t)
      (etaf-set-value ref (append (last entries 95) (list entry)))))
  entry)

(defun +agent-gpu-chat--append (chat title body &optional kind status)
  "Add an entry to CHAT and return it."
  (+agent-gpu-chat--publish chat (+agent-gpu-chat--new-entry title body kind status)))

(defun +agent-gpu-chat--flush (chat)
  "Publish pending stream chunks for CHAT's current response."
  (when (timerp (+agent-gpu-chat-timer chat))
    (cancel-timer (+agent-gpu-chat-timer chat)))
  (setf (+agent-gpu-chat-timer chat) nil)
  (when-let* ((entry (+agent-gpu-chat-response chat))
              (chunks (+agent-gpu-chat-entry-chunks entry))
              (body (+agent-gpu-chat-entry-body entry)))
    (etaf-batch
      (let ((text (concat (etaf-value body) (mapconcat #'identity (nreverse chunks))))
            (stream (+agent-gpu-chat-entry-stream entry)))
        (if (not stream)
            (etaf-set-value body text)
          (let ((start 0)
                completed)
            (while (>= (- (length text) start) +agent-gpu-chat--stream-block-size)
              (let* ((limit (+ start +agent-gpu-chat--stream-block-size))
                     (boundary (string-match "\n\n" (substring text limit (min (+ limit 512) (length text)))))
                     (end (if boundary (+ limit boundary 2) limit))
                     (block (substring text start end)))
                (push block (+agent-gpu-chat-entry-source entry))
                (push (cons (gensym "stream-") block) completed)
                (setq start end)))
            (when completed
              (etaf-set-value stream
                              (last (append (etaf-value stream) (nreverse completed)) 4)))
            (etaf-set-value body (substring text start)))))
      (setf (+agent-gpu-chat-entry-chunks entry) nil)
      (+agent-gpu-chat--publish chat entry))))

(defun +agent-gpu-chat--seal (chat)
  "Parse only CHAT's completed response as Markdown."
  (etaf-batch
    (+agent-gpu-chat--flush chat)
    (when-let* ((entry (+agent-gpu-chat-response chat))
                (body (+agent-gpu-chat-entry-body entry)))
      (setf (+agent-gpu-chat-response chat) nil)
      (when (eq (+agent-gpu-chat-entry-kind entry) 'message)
        (let* ((stream (+agent-gpu-chat-entry-stream entry))
               (parts (nreverse (+agent-gpu-chat-entry-source entry)))
               (text (concat (mapconcat #'identity parts) (etaf-value body))))
          (etaf-set-value body (+agent-gpu-chat--parse-markdown text))
          (etaf-set-value stream nil)
          (setf (+agent-gpu-chat-entry-source entry) nil)))
      (when-let* ((status (+agent-gpu-chat-entry-status entry)))
        (etaf-set-value status "completed")))))

(defun +agent-gpu-chat--receive (chat chunk &optional thought new-message)
  "Coalesce CHUNK into CHAT's current response."
  (when (and (stringp chunk) (not (string-empty-p chunk)))
    (when new-message (+agent-gpu-chat--seal chat))
    (let ((entry (or (+agent-gpu-chat-response chat)
                     (setf (+agent-gpu-chat-response chat)
                           (+agent-gpu-chat--new-entry
                            (if thought "Thinking" (unless (+agent-gpu-chat-replied chat) "Agent"))
                            "" (if thought 'thought 'message) (and thought "in_progress"))))))
      (unless thought
        (setf (+agent-gpu-chat-replied chat) t)
        (unless (+agent-gpu-chat-entry-stream entry)
          (setf (+agent-gpu-chat-entry-stream entry) (etaf-ref nil))))
      (push chunk (+agent-gpu-chat-entry-chunks entry)))
    (unless (timerp (+agent-gpu-chat-timer chat))
      (setf (+agent-gpu-chat-timer chat)
            (run-at-time 0.04 nil #'+agent-gpu-chat--flush chat)))))

(defun +agent-gpu-chat--tool (chat data)
  "Publish an ACP tool update DATA in CHAT without rebuilding its siblings."
  (let* ((id (map-elt data :tool-call-id))
         (tool (map-elt data :tool-call))
         (tools (+agent-gpu-chat-tools chat))
         (entry (and id (gethash id tools)))
         (status (or (map-elt tool :status) "pending")))
    (when id
      (unless entry
        (+agent-gpu-chat--seal chat)
        (setq entry (+agent-gpu-chat--append chat (or (map-elt tool :title) "Tool")
                                             "" 'tool status))
        (setf (+agent-gpu-chat-entry-detail entry) (etaf-ref nil))
        (puthash id entry tools))
      (etaf-set-value (+agent-gpu-chat-entry-detail entry) tool)
      (etaf-set-value (+agent-gpu-chat-entry-status entry) status)
      (when-let* ((request-id (map-elt tool :permission-request-id))
                  (ref (+agent-gpu-chat-permissions chat)))
        (etaf-set-value ref
                        (mapcar (lambda (request)
                                  (if (equal request-id (map-nested-elt request '(:tool-call :permission-request-id)))
                                      (cons (cons :tool-call tool) (assq-delete-all :tool-call (copy-sequence request)))
                                    request))
                                (etaf-value ref)))))))

(defun +agent-gpu-chat--show-plan (chat entries)
  "Update CHAT's current provider plan in place."
  (+agent-gpu-chat--seal chat)
  (let ((body (substring-no-properties (or (agent-shell--format-plan entries) ""))))
    (if-let* ((entry (+agent-gpu-chat-plan chat)))
        (etaf-set-value (+agent-gpu-chat-entry-body entry) body)
      (setf (+agent-gpu-chat-plan chat) (+agent-gpu-chat--append chat "Plan" body)))))

(defun +agent-gpu-chat--header-indicator (indicator)
  "Return INDICATOR's label and tooltip, including changes to either."
  (when (and (stringp indicator) (not (string-empty-p indicator)))
    (cons (substring-no-properties indicator) (get-text-property 0 'help-echo indicator))))

(defun +agent-gpu-chat--refresh-chrome (buffer)
  "Publish BUFFER's provider, model and queue status when they change."
  (when-let* (((buffer-live-p buffer))
              (chat (buffer-local-value '+agent-gpu-chat--session buffer)))
    (with-current-buffer buffer
      (let* ((ref (+agent-gpu-chat-chrome chat))
             (cwd (or (file-remote-p default-directory 'localname) default-directory))
             (target (remote-file-name-target default-directory))
             (chrome
              (list :agent (or (map-nested-elt agent-shell--state
                                              '(:agent-config :mode-line-name))
                               "Agent")
                    :workspace (file-name-nondirectory (directory-file-name cwd))
                    :target (unless (equal target "local") target)
                    :model (agent-shell-get-model-name agent-shell--state)
                    :mode (agent-shell-get-mode-name agent-shell--state)
                    :effort (agent-shell-get-thought-level-name agent-shell--state)
                    :session-id (and agent-shell-show-session-id
                                     (map-nested-elt agent-shell--state '(:session :id)))
                    :context-usage (when-let* ((indicator (+agent-gpu-chat--header-indicator
                                                           (agent-shell--context-usage-indicator))))
                                     ;; The mode line interprets doubled percent signs.
                                     (cons (string-replace "%%" "%" (car indicator)) (cdr indicator)))
                    :cost (+agent-gpu-chat--header-indicator (agent-shell--cost-indicator))
                    :startup (mapcar #'cdr (reverse +agent-chat--startup-log))
                    :session (or (map-nested-elt agent-shell--state '(:session :title))
                                 +agent-acp-session-name)
                    :hint (and +agent-input-mode
                               (string-trim (substring-no-properties (+agent-input--hint))))
                    :queue (+agent-acp-pending-prompt-count buffer)
                    :held (+agent-acp-held-prompt-count buffer))))
        (unless (equal chrome (etaf-value ref))
          (etaf-set-value ref chrome))
        (when (or (bound-and-true-p remote-buffer-disconnected-p)
                  (+agent-acp-client-exited-p buffer))
          (etaf-set-value (+agent-gpu-chat-status chat)
                          (if (bound-and-true-p remote-buffer-disconnected-p)
                              "Disconnected" "Client exited"))
          (etaf-set-value (+agent-gpu-chat-permissions chat) nil)
          (etaf-set-value (+agent-gpu-chat-questions chat) nil))))))

(defun +agent-gpu-chat--event (chat payload)
  "Apply Agent Shell event PAYLOAD to CHAT's presentation."
  (let ((data (map-elt payload :data)))
    (pcase (map-elt payload :event)
      ('init-finished
       (etaf-set-value (+agent-gpu-chat-status chat) "Ready")
       (+agent-gpu-chat--refresh-chrome (+agent-gpu-chat-backend chat)))
      ('session-restored (+agent-gpu-chat--load-recent chat))
      ('prompt-ready
       (let ((input (+agent-gpu-chat--native-input))
             (draft (etaf-value (+agent-gpu-chat-draft chat))))
         (if (string-empty-p input)
             (+agent-gpu-chat--set-draft chat draft)
           (etaf-set-value (+agent-gpu-chat-draft chat) input))))
      ('input-submitted
       (+agent-gpu-chat--seal chat)
       (+agent-gpu-chat--reset-prompt-history chat)
       (setf (+agent-gpu-chat-replied chat) nil)
       (+agent-gpu-chat--append chat "You"
                                (string-trim-right (or (map-elt data :prompt) "") "[\n\r]+"))
       (etaf-set-value (+agent-gpu-chat-status chat) "Running"))
      ((or 'agent-message-chunk 'agent-thought-chunk)
       (+agent-gpu-chat--receive chat (or (map-elt data :markdown) (map-elt data :text-chunk))
                                 (eq (map-elt payload :event) 'agent-thought-chunk)
                                 (map-elt data :new-message)))
      ('plan-updated (+agent-gpu-chat--show-plan chat (map-elt data :entries)))
      ('tool-call-update (+agent-gpu-chat--tool chat data))
      ('permission-request
       (when-let* ((permission (+agent-acp-permission-request
                                (+agent-gpu-chat-backend chat) (map-elt data :tool-call-id))))
         (+agent-gpu-chat--permission chat permission)))
      ('permission-response
       (let ((ref (+agent-gpu-chat-permissions chat))
             (id (map-elt data :request-id)))
         (etaf-set-value ref
                         (seq-remove
                          (lambda (request)
                            (equal id (map-nested-elt request
                                                      '(:tool-call :permission-request-id))))
                          (etaf-value ref)))))
      ((or 'elicitation-request 'elicitation-response)
       (+agent-gpu-chat--update-questions chat (map-elt data :request-id)))
      ('turn-complete
       (+agent-gpu-chat--seal chat)
       (setf (+agent-gpu-chat-plan chat) nil)
       (clrhash (+agent-gpu-chat-tools chat))
       (etaf-set-value (+agent-gpu-chat-status chat) "Ready"))
      ('error
       (+agent-gpu-chat--seal chat)
       (etaf-set-value (+agent-gpu-chat-status chat) "Error")
       (+agent-gpu-chat--append chat "Error" (or (map-elt data :message) "ACP request failed")))
      ('clean-up
       (mapc #'kill-buffer (copy-sequence (+agent-gpu-chat-views chat)))))))

(defun +agent-gpu-chat--permission (chat request)
  "Add the still-pending REQUEST to CHAT's approval area."
  (+agent-gpu-chat--seal chat)
  (let* ((ref (+agent-gpu-chat-permissions chat))
         (id (map-nested-elt request '(:tool-call :permission-request-id)))
         (other (seq-remove (lambda (entry)
                              (equal id (map-nested-elt entry '(:tool-call :permission-request-id))))
                            (etaf-value ref))))
    (etaf-set-value ref (append other (list request)))))

(defun +agent-gpu-chat--respond (chat request option)
  "Send OPTION for the pending permission REQUEST in CHAT."
  (when (memq request (etaf-value (+agent-gpu-chat-permissions chat)))
    (funcall (map-elt request :respond) (map-elt option :option-id))
    (when (and (equal (map-elt option :kind) "reject_once")
               (not (memq request (etaf-value (+agent-gpu-chat-permissions chat)))))
      (+agent-acp-stop (+agent-gpu-chat-backend chat)))))

(defun +agent-gpu-chat--update-questions (chat id)
  "Synchronize CHAT's question ID with Agent Shell's authoritative form."
  (let* ((ref (+agent-gpu-chat-questions chat))
         (other (seq-remove (lambda (form) (equal (map-elt form :id) id))
                            (etaf-value ref)))
         (form (with-current-buffer (+agent-gpu-chat-backend chat)
                 (agent-shell-elicitation--get agent-shell--state id))))
    (etaf-set-value ref (if (eq (map-elt form :status) 'pending)
                            (append other (list form))
                          other))))

(defun +agent-gpu-chat--answer-field (chat id field)
  "Edit FIELD of question ID using Agent Shell's answer schema."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (let* ((state agent-shell--state)
           (form (agent-shell-elicitation--get state id))
           (key (map-elt field :key))
           (value (map-nested-elt form (list :values key)))
           (choices (map-elt field :options))
           (answer
            (pcase (map-elt field :type)
              ((or 'single-select 'multi-select)
               (let* ((options (mapcar (lambda (option)
                                         (cons (map-elt option :title) (map-elt option :value)))
                                       choices))
                      (prompt (concat (agent-shell-elicitation--field-heading field) ": ")))
                 (if (eq (map-elt field :type) 'multi-select)
                     (mapcar (lambda (choice) (cdr (assoc choice options)))
                             (completing-read-multiple prompt options nil t))
                   (cdr (assoc (completing-read prompt options nil t) options)))))
              ('boolean (if (eq value t) :false t))
              (_ (agent-shell-elicitation--read-value :field field :value value)))))
      (agent-shell-elicitation--set-values
       state id (agent-shell-elicitation--clearing form key answer))))
  (+agent-gpu-chat--update-questions chat id))

(defun +agent-gpu-chat--answer (chat id action)
  "Settle CHAT's question ID with ACTION through Agent Shell."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (if (eq action 'accept)
        (agent-shell-elicitation--submit :state agent-shell--state :id id)
      (agent-shell-elicitation--respond :state agent-shell--state :id id :action action))))

(defun +agent-gpu-chat--native-input ()
  "Read the exact draft in the current Agent Shell buffer."
  (if-let* ((start (agent-shell--prompt-input-start)))
      (buffer-substring start (point-max))
    ""))

(defun +agent-gpu-chat--set-draft (chat text)
  "Keep CHAT's edited TEXT in the native draft for queue and lifecycle checks."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (when-let* ((start (agent-shell--prompt-input-start))
                (previous (+agent-gpu-chat--native-input))
                ((not (equal text previous))))
      (save-excursion
        (cond ((string-prefix-p previous text)
               (goto-char (point-max))
               (insert (substring text (length previous))))
              ((string-prefix-p text previous)
               (delete-region (+ start (length text)) (point-max)))
              (t (replace-region-contents start (point-max) (lambda () text)))))))
  (etaf-set-value (+agent-gpu-chat-draft chat) text))

(defun +agent-gpu-chat--send (chat text &optional override)
  "Submit TEXT through the existing input, using OVERRIDE for the queue chord."
  (unless (string-blank-p text)
    (let ((backend (+agent-gpu-chat-backend chat)))
      (+agent-gpu-chat--set-draft chat text)
      (with-current-buffer backend
        (goto-char (point-max))
        (unless (agent-shell--prompt-input-start)
          (user-error "Agent Shell is still preparing its input"))
        (if override (agent-shell-submit-override) (agent-shell-submit))
        (+agent-gpu-chat--sync-native-draft (list (cons :buffer backend)))))))

(defun +agent-gpu-chat--submit (chat &optional override)
  "Submit CHAT's current editor value using its native routing."
  (let* ((view (window-buffer (selected-window)))
         (runtime (and (memq view (+agent-gpu-chat-views chat)) (etaf-runtime-for-buffer view)))
         (editor (and runtime (etaf-input-active-p runtime))))
    (etaf-batch
      (+agent-gpu-chat--send chat (if editor (etaf-input-text editor)
                                  (etaf-value (+agent-gpu-chat-draft chat)))
                             override))
    (when (and runtime (eq view (window-buffer (selected-window)))
               (not (etaf-text-input-active-p runtime)))
      (etaf-text-input-begin runtime 'composer))))

(defun +agent-gpu-chat--backend-command (chat command)
  "Run interactive COMMAND in CHAT's existing Agent Shell buffer."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (call-interactively command)))

(defun +agent-gpu-chat--switch (chat)
  "Choose a session from CHAT's current project and management domain."
  (let* ((backend (+agent-gpu-chat-backend chat))
         (choices (with-current-buffer backend
                    (mapcar (lambda (buffer) (cons (+agent-acp--tab-label buffer) buffer))
                            (+agent-acp--project-buffers)))))
    (when choices
      (+agent-acp-show-buffer
       (cdr (assoc (completing-read "Session: " choices nil t nil nil
                                   (+agent-acp--tab-label backend))
                   choices))))))

(defun +agent-gpu-chat--history-boundary (position bottom)
  "Move POSITION back to a nearby line start within the history ending at BOTTOM."
  (save-excursion
    (goto-char (max (point-min) (min bottom position)))
    (let ((start (line-beginning-position)))
      (if (<= (- (point) start) 512) start (point)))))

(defun +agent-gpu-chat--history-page (chat history direction &optional query)
  "Read a page of CHAT into HISTORY, moving in DIRECTION."
  (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer)))
              ((etaf-text-input-active-p runtime)))
    (etaf-text-input-end 'blur))
  (let ((old (etaf-value history)))
    (with-current-buffer (+agent-gpu-chat-backend chat)
      (+agent-render-flush)
      (let* ((size +agent-gpu-chat--history-page-size)
             (bottom (+agent-gpu-chat--transcript-end))
             (match (and (consp direction) (cdr direction)))
             (match-start (and match (+agent-gpu-chat--history-boundary match bottom)))
             (end (pcase direction
                    (`(match . ,position) (min bottom (+ (max match-start position) size)))
                    ('earlier (or (plist-get old :start) bottom))
                    ('later (let ((next (+ (plist-get old :end) size)))
                              (if (>= next bottom) bottom
                                (+agent-gpu-chat--history-boundary next bottom))))
                    (_ bottom)))
             (start (cond (match-start match-start)
                          ((eq direction 'later) (plist-get old :end))
                          (t (+agent-gpu-chat--history-boundary (- end size) bottom))))
             (markdown (agent-shell--buffer-markdown-substring start end)))
        (etaf-set-value history
                        (list :start start :end end :earlier (> start (point-min))
                              :later (< end bottom) :markdown markdown
                              :match match :query query
                              :entry (make-+agent-gpu-chat-entry
                                      :id (gensym "history-")
                                      :kind 'message
                                      :body (etaf-ref (+agent-gpu-chat--parse-markdown markdown)))))))))

(defun +agent-gpu-chat--transcript-end ()
  "Return the end of the backing transcript, before the editable draft."
  (or (and (markerp (car comint-last-prompt))
           (marker-position (car comint-last-prompt)))
      (point-max)))

(defun +agent-gpu-chat--search (chat history)
  "Find a literal string in CHAT and open the page containing its last occurrence."
  (let ((query (read-string "Find in conversation: ")))
    (unless (string-empty-p query)
      (+agent-gpu-chat--find-match chat history query -1))))

(defun +agent-gpu-chat--find-match (chat history query direction &optional previous)
  "Find QUERY relative to PREVIOUS in CHAT and show it in HISTORY."
  (let ((match
         (with-current-buffer (+agent-gpu-chat-backend chat)
           (+agent-render-flush)
           (save-excursion
             (let ((end (+agent-gpu-chat--transcript-end)))
               (goto-char (if previous (max (point-min) (min end previous)) end))
               (if (< direction 0)
                   (search-backward query nil t)
                 (when (< (point) end) (forward-char))
                 (when (search-forward query end t)
                   (match-beginning 0))))))))
    (unless match (user-error "No more matches for %s" query))
    (+agent-gpu-chat--history-page chat history (cons 'match match) query)))

(defun +agent-gpu-chat--restored-activity-end (position end id)
  "Find the end of native activity ID starting at POSITION before END."
  (let ((next (next-single-property-change position 'agent-shell-ui-state nil end))
        (last nil))
    (setq last next)
    (while (< next end)
      (let ((state (get-text-property next 'agent-shell-ui-state))
            (finish (next-single-property-change next 'agent-shell-ui-state nil end)))
        (cond ((equal id (map-elt state :group-id)) (setq last finish next finish))
              ((and (null state) (string-blank-p (buffer-substring-no-properties next finish)))
               (setq next finish))
              (t (setq next end)))))
    last))

(defun +agent-gpu-chat--restore-response (start end)
  "Read native markup and fold boundaries for the response from START to END."
  (let ((position start) (prose start) entries)
    (cl-labels ((add-prose (from to)
                  (let ((markdown (agent-shell--buffer-markdown-substring from to)))
                    (unless (string-blank-p markdown)
                      (push (+agent-gpu-chat--new-entry "Agent" (+agent-gpu-chat--parse-markdown markdown)
                                                       'restored nil) entries)))))
      (while (< position end)
        (let* ((state (get-text-property position 'agent-shell-ui-state))
               (finish (next-single-property-change position 'agent-shell-ui-state nil end)))
          (if (eq (map-elt state :kind) 'group)
              (let* ((id (map-elt state :qualified-id))
                     (activity-end (+agent-gpu-chat--restored-activity-end position end id))
                     (label-start (text-property-any position finish 'agent-shell-ui-section 'label-left))
                     (label (and label-start
                                 (next-single-property-change label-start 'agent-shell-ui-section nil finish)))
                     (title (if label (string-trim (buffer-substring-no-properties label-start label)) "Activity")))
                (add-prose prose position)
                (push (+agent-gpu-chat--new-entry
                       title (agent-shell--buffer-markdown-substring finish activity-end)
                       'restored-activity "completed") entries)
                (setq position activity-end prose activity-end))
            (setq position finish))))
      (add-prose prose end))
    (nreverse entries)))

(defun +agent-gpu-chat--load-recent (chat)
  "Rebuild separate turns from CHAT's recent native conversation."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (+agent-render-flush)
    (let* ((end (+agent-gpu-chat--transcript-end))
           (start (+agent-gpu-chat--history-boundary (- end +agent-gpu-chat--history-page-size) end))
           (partial (> start (point-min)))
           entries)
      (save-restriction
        (narrow-to-region start end)
        (cl-labels ((add-reply (beg end)
                      (dolist (entry (+agent-gpu-chat--restore-response beg end))
                        (push entry entries))))
          (let ((prompts (agent-shell-chat--prompt-runs)))
            (when partial
              (add-reply start (or (caar prompts) end)))
            (while prompts
              (let* ((prompt (pop prompts))
                     (limit (or (caar prompts) end))
                     (marker (save-excursion
                               (goto-char (cdr prompt))
                               (shell-maker--find-marker "<shell-maker-end-of-prompt>" limit)))
                     (input (string-trim (buffer-substring-no-properties
                                          (cdr prompt) (or (car marker) limit)))))
                (unless (string-empty-p input)
                  (push (+agent-gpu-chat--new-entry "You" input nil nil) entries))
                (when marker
                  (add-reply (cdr marker) limit)))))))
      (setf (+agent-gpu-chat-response chat) nil)
      (etaf-set-value (+agent-gpu-chat-entries chat) (nreverse (seq-take entries 96))))))

(defun +agent-gpu-chat-focus (target)
  "Focus TARGET in the selected conversation presentation."
  (with-current-buffer (window-buffer (selected-window))
    (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer))))
      (when +agent-gpu-chat--history (etaf-set-value +agent-gpu-chat--history nil))
      (etaf-runtime-flush runtime)
      (if (eq target 'composer)
          (etaf-text-input-begin runtime target)
        (etaf-focus-within runtime target)))))

(defun +agent-gpu-chat-reading-toggle ()
  "Switch between reading the transcript and editing the draft."
  (with-current-buffer (window-buffer)
    (if (etaf-value +agent-gpu-chat--history)
        (+agent-gpu-chat-focus 'composer)
      (+agent-gpu-chat-read-latest))))

(defun +agent-gpu-chat-read-latest ()
  "Show the latest history page in the selected conversation."
  (with-current-buffer (window-buffer)
    (let ((chat (buffer-local-value '+agent-gpu-chat--session +agent-view-session-buffer)))
      (+agent-gpu-chat--history-page chat +agent-gpu-chat--history 'latest))))

(defun +agent-gpu-chat--scroll (where)
  "Scroll the current transcript or history page toward WHERE."
  (let* ((runtime (etaf-runtime-for-buffer (current-buffer)))
         (target (if (and +agent-gpu-chat--history (etaf-value +agent-gpu-chat--history))
                     'history-scroll 'transcript)))
    (if (integerp where)
        (etaf-scroll-by runtime target where)
      (etaf-scroll-to runtime target where))))

(defun +agent-gpu-chat--quote (chat &optional last-reply)
  "Quote the selected text or the LAST-REPLY in CHAT's draft."
  (when-let* ((text (if last-reply (+agent-last-reply (+agent-gpu-chat-backend chat))
                     (and (use-region-p)
                          (buffer-substring-no-properties (region-beginning) (region-end)))))
              ((not (string-blank-p text))))
    (let ((draft (etaf-value (+agent-gpu-chat-draft chat)))
          (quote (mapconcat (lambda (line) (concat "> " line)) (split-string text "\n") "\n")))
      (+agent-gpu-chat--set-draft chat (concat draft (unless (string-empty-p draft) "\n") quote "\n"))
      (deactivate-mark)))
  (+agent-gpu-chat-focus 'composer))

(defun +agent-gpu-chat--move-item (chat direction)
  "Move by DIRECTION through the transcript's messages and controls."
  (if-let* ((page (and +agent-gpu-chat--history (etaf-value +agent-gpu-chat--history)))
            (query (plist-get page :query)))
      (+agent-gpu-chat--find-match chat +agent-gpu-chat--history query direction (plist-get page :match))
    (let* ((runtime (etaf-runtime-for-buffer (window-buffer)))
           (scope (if (etaf-runtime-host-node runtime 'transcript) 'transcript 'history-scroll))
           (focused (etaf-focused-host-ref runtime))
           (items (seq-keep
                   (lambda (host)
                     (pcase-let ((`(,ref . ,props) host))
                     (when (and (not (eq ref 'startup-log)) (not (plist-get props :disabled))
                                  (or (eq (plist-get props :tab-index) -1)
                                      (memq (plist-get props :role) '(link button)))
                                  (memq scope (etaf-runtime-host-ancestor-refs runtime ref)))
                         ref)))
                   (etaf-runtime-host-props-entries runtime)))
           (index (seq-position items focused))
           (next (if index (+ index direction) (if (> direction 0) 0 (1- (length items))))))
      (when (<= 0 next (1- (length items)))
        (etaf-focus runtime (nth next items))))))

(defun +agent-gpu-chat--prompts (chat)
  "Return CHAT's nonempty input history, newest first."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (when (ring-p comint-input-ring)
      (seq-remove #'string-empty-p (ring-elements comint-input-ring)))))

(defun +agent-gpu-chat--reset-prompt-history (chat)
  "Discard any stale recall cursor in CHAT's presentation windows."
  (dolist (view (+agent-gpu-chat-views chat))
    (with-current-buffer view (setq +agent-gpu-chat--prompt-history nil))))

(defun +agent-gpu-chat--prompt-history (chat direction)
  "Recall a prompt in DIRECTION, returning to CHAT's draft after the newest."
  (with-current-buffer (window-buffer)
    (let* ((state +agent-gpu-chat--prompt-history)
           (prompts (or (plist-get state :prompts) (+agent-gpu-chat--prompts chat)))
           (index (+ (or (plist-get state :index) -1) direction))
           (draft (or (plist-get state :draft) (etaf-value (+agent-gpu-chat-draft chat)))))
      (when (and prompts (or state (> direction 0)))
        (setq index (max -1 (min index (1- (length prompts)))))
        (setq +agent-gpu-chat--prompt-history
              (and (>= index 0) (list :index index :prompts prompts :draft draft)))
        (+agent-gpu-chat--set-draft chat (if (< index 0) draft (nth index prompts)))
        (etaf-runtime-flush (etaf-runtime-for-buffer (current-buffer)))))))

(defun +agent-gpu-chat--pick-prompt (chat)
  "Replace CHAT's draft with a prompt selected from its history."
  (let ((prompts (delete-dups (+agent-gpu-chat--prompts chat))))
    (unless prompts (user-error "The conversation has no prompt history"))
    (+agent-gpu-chat--set-draft chat (completing-read "Prompt history: " prompts nil t))
    (with-current-buffer (window-buffer)
      (setq +agent-gpu-chat--prompt-history nil)
      (etaf-runtime-flush (etaf-runtime-for-buffer (current-buffer))))))

(defun +agent-gpu-chat--edit-draft (chat text)
  "Record TEXT as an edit of CHAT's current composer."
  (+agent-gpu-chat--reset-prompt-history chat)
  (+agent-gpu-chat--set-draft chat text))

(defun +agent-gpu-chat--page-direction (chat history direction)
  "Open CHAT's adjacent page in DIRECTION when HISTORY has one."
  (when (plist-get (etaf-value history) (if (eq direction 'earlier) :earlier :later))
    (+agent-gpu-chat--history-page chat history direction)))

(defun +agent-gpu-chat--quick-reply (chat reply)
  "Send REPLY through CHAT's ordinary prompt submission."
  (when (+agent-acp-busy-p (+agent-gpu-chat-backend chat))
    (user-error "Busy, please wait"))
  (let ((draft (etaf-value (+agent-gpu-chat-draft chat))))
    (+agent-gpu-chat-focus 'composer)
    (etaf-text-input-end 'blur)
    (+agent-gpu-chat--send chat (concat draft (unless (string-blank-p draft) "\n") reply))))

(defun +agent-gpu-chat--history-keys (chat history)
  "Keys available on CHAT's read-only HISTORY page."
  (append
   (list (list "b" (lambda () (+agent-gpu-chat--page-direction chat history 'earlier)))
         (list "f" (lambda () (+agent-gpu-chat--page-direction chat history 'later)))
         (list "o" (lambda () (+agent-gpu-chat-focus 'composer)))
         (list "q" (lambda () (+agent-acp-hide (+agent-gpu-chat-backend chat))))
         (list "v" (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-model)))
         (list "s" (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-mode)))
         (list "t" (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-thought-level))))
   (mapcar (lambda (binding)
             (list (car binding) (lambda () (+agent-gpu-chat--quick-reply chat (cdr binding)))))
           '(("y" . "yes") ("m" . "more") ("a" . "again") ("c" . "continue")
             ("1" . "1") ("2" . "2") ("3" . "3") ("4" . "4") ("5" . "5")
             ("6" . "6") ("7" . "7") ("8" . "8") ("9" . "9")))))

(defun +agent-gpu-chat--view-keys (chat &optional editing reading)
  "Reuse CHAT's shared session controller and native model commands."
  (append
   (list (list "C-c C-e"
               (lambda () (+agent-gpu-chat-focus 'composer)))
         (list "C-c C-n" #'+agent-acp-next-session)
         (list "C-c C-p" #'+agent-acp-previous-session)
         (list "C-<tab>" (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-cycle-session-mode)))
         (list "C-c C-c" (lambda () (+agent-acp-stop (+agent-gpu-chat-backend chat)))))
   (unless editing
     (list (list "j" (lambda () (+agent-gpu-chat--scroll 1)))
           (list "k" (lambda () (+agent-gpu-chat--scroll -1)))
           (list "g g" (lambda () (+agent-gpu-chat--scroll 'start)))
           (list "G" (lambda () (+agent-gpu-chat--scroll 'end)))
           (list "n" (lambda () (+agent-gpu-chat--move-item chat 1)))
           (list "p" (lambda () (+agent-gpu-chat--move-item chat -1)))
           (list "/" (lambda () (+agent-gpu-chat--search chat +agent-gpu-chat--history)))
           (list "i" (lambda () (+agent-gpu-chat-focus 'composer)))
           (list "r" (lambda () (+agent-gpu-chat--quote chat)))
           (list "R" (lambda () (+agent-gpu-chat--quote chat t)))))
   (unless (or editing reading)
     (list (list "a" (lambda () (+agent-gpu-chat-focus 'composer)))))
   (mapcar (lambda (binding)
             (list (car binding)
                   (lambda () (+agent-gpu-chat--backend-command chat (cdr binding)))))
           '(("C-c C-o" . +agent-acp-hide)
             ("C-c C-l" . +agent-acp-session-manager)
             ("C-c C-z" . +agent-session-menu)
             ("C-c C-v" . agent-shell-set-session-model)
             ("C-c C-m" . agent-shell-set-session-mode)
             ("C-c C-s" . agent-shell-set-session-config-option)
             ("C-c C-t" . agent-shell-set-session-thought-level)))))

(defvar +agent-gpu-chat--completion-window nil
  "Origin window while native completion runs inside the ETAF editor.")

(defun +agent-gpu-chat--completion-keeps-editor-a (original &optional window)
  "Keep the editor when its own completion temporarily selects a minibuffer."
  (let* ((origin +agent-gpu-chat--completion-window)
         (selected (if (window-live-p window)
                       (frame-selected-window (window-frame window))
                     (selected-window))))
    (unless (and (window-live-p origin)
                 (eq (window-buffer origin) (current-buffer))
                 (eq selected (active-minibuffer-window))
                 (eq origin (minibuffer-selected-window)))
      (funcall original window))))

(advice-add 'etaf-ui--text-input-blur :around #'+agent-gpu-chat--completion-keeps-editor-a)

(defun +agent-gpu-chat--complete-input (&optional automatically)
  "Complete in the native editor, respecting trigger switches if AUTOMATICALLY."
  (interactive)
  (when-let* ((origin (selected-window))
              (backend (buffer-local-value '+agent-view-session-buffer (window-buffer origin)))
              ((buffer-live-p backend))
              ((or (not automatically)
                   (buffer-local-value 'agent-shell-completion-mode backend))))
    (let ((+agent-gpu-chat--completion-window origin)
          (agent-shell-completion--shell-buffer backend)
          (agent-shell-file-completion-enabled
           (buffer-local-value 'agent-shell-file-completion-enabled backend))
          (agent-shell-command-completion-enabled
           (buffer-local-value 'agent-shell-command-completion-enabled backend)))
      (unwind-protect
          (condition-case nil
              (if automatically
                  (agent-shell--trigger-completion-at-point)
                (completion-at-point))
            (quit nil))
        (when (buffer-live-p backend)
          (with-current-buffer backend (agent-shell--clear-project-files-cache)))))))

(defun +agent-gpu-chat--insert-completion-trigger (count)
  "Insert a trigger COUNT times and offer Agent Shell completion."
  (interactive "p")
  (self-insert-command count)
  (+agent-gpu-chat--complete-input t))

(put '+agent-gpu-chat--insert-completion-trigger 'delete-selection t)
(etaf-input-edit-command-add '+agent-gpu-chat--insert-completion-trigger)
(etaf-input-edit-command-add '+agent-gpu-chat--complete-input)

(defun +agent-gpu-chat--composer-keys (chat)
  "Keep Agent Shell's newline, send, queue and completion chords in CHAT."
  (let ((send (lambda () (+agent-gpu-chat--submit chat)))
        (queue (lambda () (+agent-gpu-chat--submit chat t))))
    (append
     (list (list "RET" #'agent-shell-list-edit-newline)
           (list "<return>" #'agent-shell-list-edit-newline)
           (list "S-<return>" #'agent-shell-list-edit-newline)
           (list "C-v" #'+agent-gpu-chat--paste)
           (list "C-y" #'+agent-gpu-chat--yank)
           (list "@" #'+agent-gpu-chat--insert-completion-trigger)
           (list "/" #'+agent-gpu-chat--insert-completion-trigger)
           (list "M-TAB" #'+agent-gpu-chat--complete-input)
           (list "<M-tab>" #'+agent-gpu-chat--complete-input)
           (list "M-p" (lambda () (+agent-gpu-chat--prompt-history chat 1)))
           (list "M-n" (lambda () (+agent-gpu-chat--prompt-history chat -1)))
           (list "M-r" (lambda () (+agent-gpu-chat--pick-prompt chat)))
           (list "M-RET" send) (list "M-<return>" send)
           (list "M-S-RET" queue) (list "M-S-<return>" queue))
     (+agent-gpu-chat--view-keys chat t))))

(defun +agent-gpu-chat--completion-functions (chat)
  "Return the native Agent Shell CAPFs configured for CHAT's input."
  (mapcar (lambda (capf)
            (lambda ()
              (let ((agent-shell-completion--shell-buffer (+agent-gpu-chat-backend chat)))
                (funcall capf))))
          '(agent-shell--file-completion-at-point agent-shell--command-completion-at-point)))

(defun +agent-gpu-chat--composer-focus ()
  "Enter the same Evil input state used by the native chat composer."
  (when (and (bound-and-true-p evil-local-mode) (fboundp 'evil-insert-state))
    (unless (eq (bound-and-true-p evil-state) 'insert) (evil-insert-state))
    ;; The actual draft is edited in Ebox's editing buffer. The blank native
    ;; cursor anchor must never be treated as indentation Evil can delete.
    (setq-local evil-maybe-remove-spaces nil)))

(defun +agent-gpu-chat--draft-glyph-bounds (line)
  "Return the first and last value-glyph indices in a painted LINE."
  (let ((length (length line)))
    (when-let* ((first (text-property-not-all 0 length 'ebox-offset nil line)))
      (cons first
            (1- (if (get-text-property (1- length) 'ebox-offset line)
                    length
                  (previous-single-property-change length 'ebox-offset line first)))))))

(defun +agent-gpu-chat--draft-row-starts (paragraph session)
  "Return the value offset at the start of each painted row in PARAGRAPH."
  (let ((lines (ebox-para-lines paragraph)))
    (or (gethash lines +agent-gpu-chat--draft-row-cache)
        (let ((display (ebox--input-display session))
              (starts (make-vector (length lines) 0))
              (offset 0))
          (cl-loop for line across lines
                   for row from 0
                   for bounds = (+agent-gpu-chat--draft-glyph-bounds line)
                   do (when bounds (setq offset (get-text-property (car bounds) 'ebox-offset line)))
                   do (aset starts row offset)
                   do (when bounds (setq offset (1+ (get-text-property (cdr bounds) 'ebox-offset line))))
                   do (when (and (< offset (length display)) (= (aref display offset) ?\n))
                        (cl-incf offset)))
          (puthash lines starts +agent-gpu-chat--draft-row-cache)))))

(defun +agent-gpu-chat--caret-row (starts caret)
  "Locate CARET among the value offsets STARTS."
  (let ((first 0) (last (length starts)))
    (while (< first last)
      (let ((middle (/ (+ first last) 2)))
        (if (<= (aref starts middle) caret)
            (setq first (1+ middle))
          (setq last middle))))
    (max 0 (1- first))))

(defun +agent-gpu-chat--reveal-caret (session &optional step)
  "Reveal SESSION's caret, or the row one vertical STEP away."
  (when-let* ((buffer (ebox-mount-buffer (ebox--input-session-mount session)))
              ((buffer-live-p buffer))
              ((buffer-local-value '+agent-view-session-buffer buffer))
              (runtime (etaf-runtime-for-buffer buffer))
              (scroller (etaf-runtime-host-node runtime 'composer-scroll))
              ((ebox--scrollable-p scroller))
              (paragraph (cdr (ebox--input-para (ebox-input-session-node session)))))
    (let* ((geometry (ebox-node-layout scroller))
           (height (ebox-geo-vh geometry))
           (state (list (ebox--input-caret session) (ebox--input-session-value session)
                        (ebox--input-session-preedit session) (ebox-para-w paragraph) height)))
      ;; A wheel scroll may repaint without changing the input or its geometry.
      ;; In that case keep the position the reader chose.
      (when (or step (not (equal state (gethash session +agent-gpu-chat--composer-caret-states))))
        (puthash session state +agent-gpu-chat--composer-caret-states)
        (let* ((offset (ebox-node-scroll-offset scroller))
               (relative (- (ebox--item-top-in-root paragraph)
                            (ebox--item-top-in-root scroller)
                            (ebox-geo-mt geometry) (ebox-geo-pt geometry)))
               (starts (+agent-gpu-chat--draft-row-starts paragraph session))
               (row (+ relative (+agent-gpu-chat--caret-row starts (ebox--input-display-caret session))
                       (or step 0))))
          (cond ((< row 0) (etaf-scroll-to runtime 'composer-scroll (+ offset row)))
                ((>= row height)
                 (etaf-scroll-to runtime 'composer-scroll (+ offset row 1 (- height))))))))))

(defun +agent-gpu-chat--move-gpu-input-row (session paragraph step)
  "Move the GPU draft caret one visual STEP in the retained PARAGRAPH."
  (let* ((starts (+agent-gpu-chat--draft-row-starts paragraph session))
         (caret (ebox--input-display-caret session))
         (row (+agent-gpu-chat--caret-row starts caret))
         (target (+ row step))
         (lines (ebox-para-lines paragraph)))
    (setf (ebox--input-session-vertical-p session) t)
    (if (not (<= 0 target (1- (length lines))))
        'boundary
      (let* ((mount (ebox--input-session-mount session))
             (ebox--measure-buffer (ebox-mount-buffer mount))
             (paint (ebox-mount-paint-target mount))
             (ebox--measure-override (plist-get paint :measure-fn))
             (ebox--measure-tag (plist-get paint :metric-tag))
             (line (aref lines row))
             (bounds (+agent-gpu-chat--draft-glyph-bounds line))
             (position (or (text-property-any 0 (length line) 'ebox-offset caret line)
                           (if bounds (1+ (cdr bounds)) 0)))
             (x (or (ebox--input-session-goal-x session)
                    (ebox--part-width (substring line 0 position))))
             (next (aref lines target))
             (next-bounds (+agent-gpu-chat--draft-glyph-bounds next))
             (offset
              (if next-bounds
                  (let ((index (max (car next-bounds) (car (ebox--px-cut next x 0 0)))))
                    (if (> index (cdr next-bounds))
                        (1+ (get-text-property (cdr next-bounds) 'ebox-offset next))
                      (get-text-property index 'ebox-offset next)))
                (aref starts target))))
        (setf (ebox--input-session-goal-x session) x)
        (with-current-buffer (ebox--input-session-shadow session)
          (deactivate-mark)
          (goto-char (1+ (ebox--input-value-offset session offset))))
        (ebox--input-sync session)
        'moved))))

(defun +agent-gpu-chat--move-input-direction (original direction &optional runtime)
  "Move the active chat composer in DIRECTION using its painted rows."
  (if-let* ((step (pcase direction ('up -1) ('down 1)))
            (runtime (or runtime (etaf-runtime-for-buffer (current-buffer))))
            ((buffer-local-value '+agent-view-session-buffer (etaf-runtime-buffer runtime)))
            (session (etaf-input-active-p runtime)))
      (if-let* (((eq (plist-get (ebox-mount-paint-target (ebox--input-session-mount session)) :mode)
                      'exclusive))
                (paragraph (cdr (ebox--input-para (ebox-input-session-node session)))))
          ;; EGFX does not write its painted glyphs to the Emacs buffer.
          (+agent-gpu-chat--move-gpu-input-row session paragraph step)
        (+agent-gpu-chat--reveal-caret session 0)
        (+agent-gpu-chat--reveal-caret session step)
        (funcall original direction runtime))
    (funcall original direction runtime)))

(defun +agent-gpu-chat--place-native-caret (session window measure)
  "Give Cocoa a native caret under SESSION's Metal caret in WINDOW."
  (when-let* ((bounds (ebox--input-para (ebox-input-session-node session)))
              (owner (car bounds))
              (paragraph (cdr bounds))
              (starts (+agent-gpu-chat--draft-row-starts paragraph session))
              ((> (length starts) 0)))
    (let* ((display (ebox--input-display session))
           (caret (ebox--input-display-caret session))
           (row (+agent-gpu-chat--caret-row starts caret))
           (line (aref (ebox-para-lines paragraph) row))
           (glyphs (+agent-gpu-chat--draft-glyph-bounds line))
           (prefix (substring display (aref starts row) caret))
           (metrics (ebox--display-metrics (current-buffer)))
           (line-height (plist-get metrics :line-height))
           (box (ebox-node-layout owner))
           (left (+ (plist-get (ebox-node-geometry owner) :x) (ebox-geo-bl box)
                    (ebox-geo-pl box) (ebox-para-x paragraph)))
           (x (+ left (funcall measure prefix (and glyphs (get-text-property (car glyphs) 'face line)))))
           (y (* (+ (ebox--item-top-in-root paragraph) row) line-height))
           (x (max 0 (min (round x) (- (window-body-width window t) (plist-get metrics :char-width)))))
           (y (max 0 (min (round y) (- (window-body-height window t) line-height))))
           (vertical (>= y (frame-char-height (window-frame window))))
           (position (if vertical 3 2)))
      ;; Keep two blank lines at most behind EGFX.  Cocoa uses the selected
      ;; window's physical cursor, which was at (0,0) in the empty backing buffer.
      (unless (and (= (buffer-size) position)
                   (equal +agent-gpu-chat--native-caret (cons x y)))
        (with-silent-modifications
          (let ((inhibit-read-only t))
            (unless (= (buffer-size) position)
              (erase-buffer)
              (insert (if vertical "\n  " "  ")))
            (when vertical
              (put-text-property 1 2 'line-height (list '(t . 1.0) y)))
            (put-text-property (1- position) position 'display `(space :width (,x)))))
        (setq +agent-gpu-chat--native-caret (cons x y)))
      (goto-char position)
      (set-window-point window position))))

(defun +agent-gpu-chat--place-caret (original session)
  "Reveal SESSION's caret and use a native IME anchor for a Metal chat."
  (+agent-gpu-chat--reveal-caret session)
  (let* ((mount (ebox--input-session-mount session))
         (buffer (ebox-mount-buffer mount))
         (target (ebox-mount-paint-target mount)))
    (if-let* (((eq (plist-get target :mode) 'exclusive))
              ((buffer-live-p buffer))
              (window (buffer-local-value '+agent-gpu-chat--window buffer))
              ((window-live-p window))
              ((eq (window-buffer window) buffer))
              ((eq (window-system (window-frame window)) 'ns))
              (measure (plist-get target :measure-fn)))
        (with-current-buffer buffer (+agent-gpu-chat--place-native-caret session window measure))
      (funcall original session))))

(advice-add 'ebox--input-place-point :around #'+agent-gpu-chat--place-caret)
(advice-add 'etaf-input-move-direction :around #'+agent-gpu-chat--move-input-direction)

(defun +agent-gpu-chat--sync-native-draft (result)
  "Reflect another caller's Agent Shell insertion RESULT in its ETAF composer."
  (when-let* ((buffer (map-elt result :buffer))
              ((buffer-live-p buffer))
              (chat (buffer-local-value '+agent-gpu-chat--session buffer)))
    (with-current-buffer buffer
      (+agent-gpu-chat--reset-prompt-history chat)
      (etaf-set-value (+agent-gpu-chat-draft chat) (+agent-gpu-chat--native-input))))
  result)

(advice-add 'agent-shell--insert-to-shell-buffer :filter-return #'+agent-gpu-chat--sync-native-draft)

(defun +agent-gpu-chat--submit-native-a (original &rest arguments)
  "Submit through ORIGINAL when called directly from an ETAF conversation."
  (if-let* ((backend +agent-view-session-buffer))
      (etaf-batch
        (with-current-buffer backend
          (goto-char (point-max))
          (unwind-protect (apply original arguments)
            (+agent-gpu-chat--sync-native-draft (list (cons :buffer backend))))))
    (apply original arguments)))

(advice-add 'agent-shell-submit :around #'+agent-gpu-chat--submit-native-a '((depth . -90)))

(defun +agent-gpu-chat--open-link (chat url)
  "Open URL with Agent Shell's file and line navigation in CHAT's workspace."
  (if (string-match-p "\\`\\(?:https?\\|mailto\\):" url)
      (browse-url url)
    (with-current-buffer (+agent-gpu-chat-backend chat)
      (agent-shell-markdown--open-link (aaron-ui-etaf-decode-link url)))))

(defun +agent-gpu-chat--source-reference (text)
  "Recognize a source citation inside Markdown code TEXT without file I/O."
  (when (string-match-p
         (concat "\\`[^ \n]*[./][^ \n]+\\(?:#L\\|:\\)"
                 agent-shell-markdown--location-regexp "\\'")
         text)
    text))

(defun +agent-gpu-chat--image-file (chat url)
  "Resolve URL in CHAT's workspace for an inline preview, when allowed."
  (let ((network-image (string-match-p "\\`https?://" url)))
    (when (or (not network-image) +agent-shell-fetch-remote-images)
      (with-current-buffer (+agent-gpu-chat-backend chat)
        (agent-shell-markdown--resolve-image-url
         url :allow-bare-relative t
         :image-cache-directory (and network-image (agent-shell--dot-subdir "images")))))))

(defun +agent-gpu-chat--image-spec (chat url)
  "Create an image for URL in CHAT, keeping an unavailable source clickable."
  (when (display-graphic-p)
    (with-demoted-errors "Agent image: %S"
      (when-let* ((file (+agent-gpu-chat--image-file chat url)))
        (if (file-remote-p file)
            (with-temp-buffer
              (insert-file-contents-literally file)
              (create-image (buffer-string) nil t))
          (create-image file))))))

(etaf-define-component +agent-gpu-chat-image (&key chat url label initially-open)
  "Load conversation images on demand and retain their source link."
  :bindings ((image (etaf-ref nil)) (zoom (etaf-ref 1.0)))
  :setup (when initially-open
           (etaf-on-mounted
            (lambda () (etaf-set-value image (+agent-gpu-chat--image-spec chat url)))))
  :render
  (let* ((image-spec (etaf-value image))
         (metrics (etaf-display-metrics))
         (char-width (plist-get metrics :char-width))
         (line-height (plist-get metrics :line-height))
         (viewport (etaf-viewport))
         (columns (max 1 (min 72 (- (/ (or (car viewport) (* 72 char-width)) char-width) 8))))
         (size (and image-spec (image-size image-spec t)))
         (line-height (max (or line-height 1) 1))
         (scale (and size (min (etaf-value zoom)
                               (/ (* 1.0 columns char-width) (max (car size) 1))
                               (/ (* 32.0 line-height) (max (cdr size) 1)))))
         (rows (if size (max 1 (ceiling (* scale (cdr size)) line-height)) 1)))
    (etaf-view
     (column :width 'stretch
             :keys (when image-spec
                     (list (list "+" (lambda () (etaf-set-value zoom (* 1.2 (etaf-value zoom)))))
                           (list "-" (lambda () (etaf-set-value zoom (max 0.1 (/ (etaf-value zoom) 1.2)))))
                           (list "0" (lambda () (etaf-set-value zoom 1.0)))))
       (etaf-button :variant 'ghost :label (if image-spec "Hide image" label)
                    :help-echo url
                    :on-press (lambda ()
                                (if image-spec
                                    (etaf-set-value image nil)
                                  (if-let* ((spec (+agent-gpu-chat--image-spec chat url)))
                                      (etaf-set-value image spec)
                                    (+agent-gpu-chat--open-link chat url)))))
       (image :if image-spec :src image-spec
              :columns (if size (max 1 (ceiling (* scale (car size)) char-width)) columns)
              :rows rows)))))

(defun +agent-gpu-chat--media (chat kind node)
  "Create a display affordance for Markdown media NODE of KIND."
  (let* ((url (or (plist-get node :url) (plist-get node :src)))
         (label (or (plist-get node :alt) "Image")))
    (if (and url (memq kind '(image inline-image table-image)))
        (etaf-view (+agent-gpu-chat-image :chat chat :url url :label label))
      (etaf-view (etaf-button :label (if url "Open media" label) :variant 'ghost
                              :disabled (not url)
                              :on-press (lambda () (+agent-gpu-chat--open-link chat url)))))))

(defun +agent-gpu-chat--markdown-env (chat features)
  "Return the Markdown environment for CHAT and parser FEATURES."
  (let* ((cell (plist-get (etaf-display-metrics) :char-width))
         (columns (/ (or (car (etaf-viewport)) (* 94 cell)) cell)))
    (list :palette (aaron-ui-etaf-markdown-palette)
          :width (max 8 (- columns 6))
          :background (aaron-ui-color 'bg-base)
          :features features
          :heading-underline nil
          :render-code-block #'aaron-ui-etaf-render-code-block
          :render-media (lambda (kind node _env) (+agent-gpu-chat--media chat kind node))
          :code-link #'+agent-gpu-chat--source-reference
          :open-link (lambda (url) (+agent-gpu-chat--open-link chat url)))))

(etaf-define-component +agent-gpu-chat-markdown-block (&key chat block features separate)
  "Let a stable Markdown BLOCK keep its layout across stream updates."
  :render
  (when-let* ((view (etaf-doc-markdown-view-block
                     block (+agent-gpu-chat--markdown-env chat features))))
    (etaf-view
     (fragment
       (box :if separate :height '(lh 1))
       (expr view)))))

(defun +agent-gpu-chat--markdown-views (chat document blocks &optional cache)
  "Render BLOCKS of DOCUMENT, reusing matched Views from stream CACHE."
  (let ((features (plist-get document :features))
        separate)
    (cl-loop for block in blocks for index from 0
             unless (eq (plist-get block :type) 'comment)
             collect
             (let* ((key (or (plist-get block :begin) (format "block-%s" index)))
                    (props (list :key key :chat chat :block block
                                 :features features :separate separate))
                    (previous (and cache (gethash key cache))))
               (setq separate t)
               (if (and previous (equal (car previous) props))
                   (cdr previous)
                 (let ((view (etaf-node '+agent-gpu-chat-markdown-block props nil)))
                   (when cache (puthash key (cons props view) cache))
                   view))))))

(defun +agent-gpu-chat--inline-tex (text start end)
  "Read a backslash-delimited inline formula at START in TEXT."
  (when (and (< (+ start 2) end) (eq (aref text (1+ start)) ?\())
    (when-let* ((close (string-match (rx "\\)") text (+ start 2)))
                ((and (> close (+ start 2)) (<= (+ close 2) end)))
                (source (substring text (+ start 2) close))
                ((not (string-search "\n" source))))
      (cons (list :type 'math :display nil :text source) (+ close 2)))))

(defun +agent-gpu-chat--display-tex (lines)
  "Read a backslash-delimited display formula from the start of LINES."
  (let ((line (car lines)))
    (cond
     ((string-match (rx string-start (repeat 0 3 " ") "\\["
                        (group (* nonl)) "\\]" (* blank) string-end) line)
      (cons (list :type 'math :display t :text (string-trim (match-string 1 line)))
            (cdr lines)))
     ((string-match-p (rx string-start (repeat 0 3 " ") "\\[" (* blank) string-end) line)
      (let ((rest (cdr lines)) source)
        (while (and rest (not (string-match-p (rx string-start (* blank) "\\]"
                                                  (* blank) string-end) (car rest))))
          (push (pop rest) source))
        (when rest
          (cons (list :type 'math :display t :text (string-join (nreverse source) "\n"))
                (cdr rest))))))))

(defun +agent-gpu-chat--parse-markdown (text)
  "Parse chat TEXT, including TeX delimiters outside code and links."
  (if (string-match-p (rx "\\" (any "([")) text)
      (let ((etaf-doc-markdown-inline-extensions
             (cons '(math ?\\ +agent-gpu-chat--inline-tex) etaf-doc-markdown-inline-extensions))
            (etaf-doc-markdown-block-extensions
             (cons '(math +agent-gpu-chat--display-tex) etaf-doc-markdown-block-extensions)))
        (etaf-doc-markdown-parse text))
    (etaf-doc-markdown-parse text)))

(defun +agent-gpu-chat--stream-markdown (text)
  "Parse a bounded Markdown preview of TEXT when it has visible markup."
  (when (and (<= (length text) +agent-gpu-chat--stream-block-size)
             (string-match-p (rx (or "**" "__" "$" "\\(" "`" "[" "\n#" "\n-" "\n>" "\n\n")) text)
             ;; An open fence may continue across published chunks.
             (not (string-match-p (rx line-start (* space) (or "```" "~~~")) text)))
    (+agent-gpu-chat--parse-markdown text)))

(etaf-define-component +agent-gpu-chat-stream-block (&key chat body)
  "Render a live fragment independently of completed messages."
  :bindings ((source (etaf-prop :body))
             (cache (make-hash-table :test #'equal))
             (preview (etaf-computed
                       (lambda () (+agent-gpu-chat--stream-markdown (etaf-value source))))))
  :render
  (let ((document (etaf-value preview)))
    (if-let* ((blocks (plist-get document :children)))
        (etaf-view (column :width 'stretch
                     (expr (+agent-gpu-chat--markdown-views chat document blocks cache))))
      (etaf-view (text (expr body))))))

(defun +agent-gpu-chat--markdown-page-count (blocks)
  "Count the render pages covering BLOCKS."
  (max 1 (ceiling (length blocks) +agent-gpu-chat--markdown-page-blocks)))

(defun +agent-gpu-chat--markdown-page (blocks page)
  "Return zero-based PAGE of BLOCKS without reparsing Markdown."
  (seq-take (nthcdr (* page +agent-gpu-chat--markdown-page-blocks) blocks)
            +agent-gpu-chat--markdown-page-blocks))

(defun +agent-gpu-chat--show-markdown-page (entry selection page)
  "Show PAGE of ENTRY and reveal its start in the active transcript."
  (let ((runtime (etaf-current-runtime))
        (ref (+agent-gpu-chat-entry-id entry)))
    (etaf-set-value selection (cons ref page))
    (when (and runtime ref)
      (etaf-next-tick
       (lambda ()
         (when (and (etaf-runtime-mounted-p runtime)
                    (etaf-runtime-host-node runtime ref))
           (etaf-scroll-into-view runtime ref 'start)))))))

(etaf-define-component +agent-gpu-chat-message (&key chat entry selection recent history)
  "A conversation entry with stable identity and an independent body."
  :bindings ((message (etaf-prop :entry))
             (document (etaf-computed
                        (lambda ()
                          (let ((body (etaf-value (+agent-gpu-chat-entry-body (etaf-value message)))))
                            (and (consp body) body))))))
  :render
  (let* ((source (+agent-gpu-chat-entry-body entry))
         (body (etaf-value document))
         (stream (+agent-gpu-chat-entry-stream entry))
         (title (+agent-gpu-chat-entry-title entry))
         (user (equal title "You"))
         (markdown (and (consp body) (plist-get body :children)))
         (pages (+agent-gpu-chat--markdown-page-count markdown))
         (paged (> pages 2))
         (selected (and paged (etaf-value selection)))
         (page (cond ((not paged) nil)
                     ((eq (car selected) (+agent-gpu-chat-entry-id entry)) (cdr selected))
                     ((or history (eq (+agent-gpu-chat-entry-kind entry) 'restored)) 0)
                     (recent (1- pages))
                     (t 0)))
         (blocks (if paged
                     (and page (+agent-gpu-chat--markdown-page markdown page))
                   markdown)))
    (etaf-view
     (column :ref (+agent-gpu-chat-entry-id entry) :tab-index -1
             :width 'stretch :item-gap '(lh 0.2) :padding '((lh 0.15) (ch 1.5))
             :border-left (when user (list '(px 2) 'solid (aaron-ui-color 'accent-teal)))
       (box :if title :font-weight 'bold :color (aaron-ui-color (if user 'accent-teal 'accent-blue))
         (text (expr (if user "Me" title))))
       (expr (when stream
               (mapcar (lambda (block)
                         (etaf-view (+agent-gpu-chat-stream-block :key (car block) :chat chat :body (cdr block))))
                       (etaf-value stream))))
       (expr (if blocks
                 (+agent-gpu-chat--markdown-views chat body blocks)
               (unless body
                 (if stream
                     (etaf-view (+agent-gpu-chat-stream-block :key 'tail :chat chat
                                                            :body (etaf-value source)))
                   (etaf-view (text (expr (etaf-value source))))))))
       (flex :if page :flex-flow '(row wrap) :gap '((lh 0) (ch 1))
         (etaf-button :label "Earlier in reply" :variant 'ghost :disabled (zerop (or page 0))
                      :on-press (lambda () (+agent-gpu-chat--show-markdown-page entry selection (1- page))))
         (text :color (aaron-ui-color 'fg-muted)
               (expr (when page (format "%d/%d" (1+ page) pages))))
         (etaf-button :label "Later in reply" :variant 'ghost :disabled (eql page (1- pages))
                      :on-press (lambda () (+agent-gpu-chat--show-markdown-page entry selection (1+ page)))))))))

(etaf-define-component +agent-gpu-chat-output (&key body copy-label)
  "Read and copy arbitrarily long tool results in bounded pages."
  :bindings ((offset (etaf-ref 0)))
  :render
  (let* ((size 12000)
         (length (length body))
         (start (min (etaf-value offset) (max 0 (* size (/ (1- length) size)))))
         (end (min length (+ start size))))
    (etaf-view
     (column :width 'stretch
       (text (expr (substring body start end)))
       (row :item-gap '(ch 1)
         (etaf-button :if (> start 0) :label "Previous page" :variant 'ghost
                      :on-press (lambda () (etaf-set-value offset (max 0 (- start size)))))
         (etaf-button :if (< end length) :label "Next page" :variant 'ghost
                      :on-press (lambda () (etaf-set-value offset end)))
         (etaf-button :label copy-label :variant 'ghost
                      :on-press (lambda () (kill-new body))))))))

(etaf-define-component +agent-gpu-chat-diffs (&key diffs)
  "Inspect tool diffs in the conversation."
  :bindings ((details (etaf-ref nil)))
  :render
  (let ((output (etaf-value details)))
    (etaf-view
     (column :width 'stretch
       (etaf-button :label (if output "Hide changes" "View changes") :variant 'ghost
                    :on-press (lambda ()
                                (etaf-set-value details
                                                (unless output
                                                  (agent-shell--format-diffs-as-text diffs)))))
       (+agent-gpu-chat-output :if output :body output :copy-label "Copy changes")))))

(defun +agent-gpu-chat--image-location-p (path)
  "Return non-nil for PATHs that can be previewed as common image formats."
  (and (stringp path)
       (member (downcase (or (file-name-extension path) ""))
               '("png" "jpg" "jpeg" "webp" "gif" "svg" "tiff" "avif"))))

(etaf-define-component +agent-gpu-chat-tool (&key chat entry)
  "Show a compact tool row and expand its output on demand."
  :bindings ((expanded (etaf-ref (if (eq (+agent-gpu-chat-entry-kind entry) 'thought)
                                     agent-shell-thought-process-expand-by-default
                                   agent-shell-tool-use-expand-by-default))))
  :render
  (let* ((status (etaf-value (+agent-gpu-chat-entry-status entry)))
         (viewport (etaf-viewport))
         (char-width (plist-get (etaf-display-metrics) :char-width))
         (columns (/ (or (car viewport) (* 40 char-width)) char-width))
         (label (pcase status
                  ("completed" "✓") ("failed" "Failed")
                  ("in_progress" "Running") (_ "Waiting")))
         (color (pcase status
                  ("completed" 'accent-green) ("failed" 'role-critical) ("in_progress" 'accent-yellow)
                  (_ 'fg-muted)))
         (detail (and (etaf-value expanded) (+agent-gpu-chat-entry-detail entry)
                      (etaf-value (+agent-gpu-chat-entry-detail entry))))
         (body (when (etaf-value expanded)
                 (if detail
                     (with-current-buffer (+agent-gpu-chat-backend chat)
                       (agent-shell--tool-call-update-output-markdown
                        `((content . ,(map-elt detail :content))
                          (rawOutput . ,(map-elt detail :raw-output)))))
                   (etaf-value (+agent-gpu-chat-entry-body entry)))))
         (diffs (map-elt detail :diffs))
         (locations (map-elt detail :locations))
         (command (map-elt detail :command))
         (full-title (or (and detail (map-elt detail :title)) (+agent-gpu-chat-entry-title entry)))
         (title (truncate-string-to-width (replace-regexp-in-string "[\n\r\t]+" " " full-title)
                                          (max 8 (- (min 94 columns) 20)) nil nil "…")))
    (etaf-view
     (column :width 'stretch :padding '((lh 0) (ch 1))
       (row :width 'stretch :item-gap '(ch 1)
         (etaf-button :ref (+agent-gpu-chat-entry-id entry)
                      :variant 'ghost
                      :color (aaron-ui-color (if (eq (+agent-gpu-chat-entry-kind entry) 'thought)
                                                 'accent-mauve 'fg-main))
                      :padding '((lh 0) (ch 0))
                      :label (concat (if (etaf-value expanded) "▾ " "▸ ")
                                     title)
                      :on-press (lambda () (etaf-set-value expanded (not (etaf-value expanded)))))
         (box :padding '((lh 0) (ch 1))
           (text :color (aaron-ui-color color) (expr label))))
       (column :if (etaf-value expanded) :width 'stretch :padding '((lh 0) (ch 2))
         (text :if (and command (not (equal command full-title))) (expr command))
         (+agent-gpu-chat-output :if (and body (not (string-empty-p body)))
                                 :body body :copy-label "Copy output")
         (+agent-gpu-chat-diffs :if diffs :diffs diffs)
         (expr (seq-keep (lambda (location)
                           (when-let* ((path (map-elt location 'path)))
                             (let ((url (if-let* ((line (map-elt location 'line)))
                                            (format "%s#L%d" path (1+ line))
                                          path)))
                               (if (+agent-gpu-chat--image-location-p path)
                                   (etaf-view (+agent-gpu-chat-image
                                               :key path :chat chat :url path :label (file-name-nondirectory path)
                                               :initially-open (not (file-remote-p
                                                                    (buffer-local-value 'default-directory
                                                                                        (+agent-gpu-chat-backend chat))))))
                                 (etaf-view (etaf-button :label (file-name-nondirectory path)
                                                         :variant 'ghost
                                                         :on-press (lambda ()
                                                                     (+agent-gpu-chat--open-link chat url))))))))
                         locations)))))))

(defun +agent-gpu-chat--group-activity (entries)
  "Keep adjacent thought and tool ENTRIES together in transcript order."
  (let (result group)
    (dolist (entry entries)
      (if (memq (+agent-gpu-chat-entry-kind entry) '(tool thought))
          (push entry group)
        (when group (push (nreverse group) result) (setq group nil))
        (push entry result)))
    (when group (push (nreverse group) result))
    (nreverse result)))

(defun +agent-gpu-chat--running-p (chat)
  "Return non-nil while CHAT is processing a turn."
  (when-let* ((status (+agent-gpu-chat-status chat)))
    (equal (etaf-value status) "Running")))

(etaf-define-component +agent-gpu-chat-activity (&key chat entries latest)
  "Show and fold a native Agent Shell activity run."
  :bindings ((expansion (etaf-ref 'auto))
             (ref (gensym "chat-activity-")))
  :render
  (let* ((running (+agent-gpu-chat--running-p chat))
         (flight (and latest running))
         (open (pcase (etaf-value expansion)
                 ('auto (or (eq agent-shell-activity-group-expand-by-default t)
                            (and flight (eq agent-shell-activity-group-expand-by-default 'latest))))
                 ('open t)))
         (tools (seq-keep (lambda (entry)
                           (when-let* ((ref (+agent-gpu-chat-entry-detail entry))
                                       (detail (etaf-value ref)))
                             (cons (+agent-gpu-chat-entry-id entry) detail)))
                         entries))
         (thought (seq-find (lambda (entry) (eq (+agent-gpu-chat-entry-kind entry) 'thought)) entries))
         (thinking (and thought (equal (etaf-value (+agent-gpu-chat-entry-status thought)) "in_progress")))
         (label (if (and thinking (null tools)) "Thinking"
                  (agent-shell--activity-group-descriptive-text :members tools :thought thought))))
    (etaf-view
     (column :width 'stretch :padding '((lh 0) (ch 1.5))
       (etaf-button :ref ref :variant 'ghost :padding '((lh 0) (ch 0))
                    :color (aaron-ui-color (if flight 'accent-yellow 'accent-mauve))
                    :label (concat (if open "▾ " "▸ ") (if (string-empty-p label) "Activity" label))
                    :on-press (lambda () (etaf-set-value expansion (if open 'closed 'open))))
       (column :if open :width 'stretch :padding '((lh 0) (ch 1))
         (expr (mapcar (lambda (entry)
                         (etaf-view (+agent-gpu-chat-tool :key (+agent-gpu-chat-entry-id entry)
                                                         :chat chat :entry entry)))
                       entries)))))))

(etaf-define-component +agent-gpu-chat-permission (&key chat request)
  "Draw an ACP permission request with its provider-supplied options."
  :render
  (let* ((tool (map-elt request :tool-call))
         (input (map-elt tool :raw-input))
         (command (and (mapp input) (map-elt input 'command)))
         (plan (and (mapp input) (map-elt input 'plan)))
         (preview (and input (if (stringp command) command
                               (let ((print-level 4) (print-length 12))
                                 (prin1-to-string input)))))
         (options (map-elt request :options))
         (keys (seq-keep (lambda (option)
                           (when-let* ((key (map-elt option :char))
                                       ((not (equal key "C-c C-c"))))
                             (list key (lambda () (+agent-gpu-chat--respond chat request option)))))
                         options)))
    (etaf-view
     (column :width 'stretch :item-gap '(lh 0.2) :padding '((lh 0) (ch 1))
             :border-left (list '(px 2) 'solid (aaron-ui-color 'accent-yellow))
             :keys keys
       (box :width 'stretch :wrap-mode 'word :font-weight 'bold
         (text :color (aaron-ui-color 'accent-yellow)
               (expr (concat "Permission · " (or (map-elt tool :title) "Tool request")))))
       (box :if preview :width 'stretch :wrap-mode 'word
         (text (expr preview)))
       (text :if plan (expr (agent-shell--format-plan plan)))
       (+agent-gpu-chat-diffs :if (map-elt tool :diffs) :diffs (map-elt tool :diffs))
       (flex :flex-flow '(row wrap) :gap '((lh 0) (ch 2)) :width 'stretch
         (expr (mapcar (lambda (option)
                         (etaf-view
                          (etaf-button :key (map-elt option :option-id)
                                       :label (map-elt option :option)
                                       :variant 'ghost :padding '((lh 0) (ch 0))
                                       :help-echo (map-elt option :label)
                                       :on-press (lambda ()
                                                   (+agent-gpu-chat--respond chat request option))
                            (text :color (aaron-ui-color (if (equal (map-elt option :kind) "allow_once")
                                                            'accent-teal 'fg-main))
                                  (expr (map-elt option :option))))))
                       options)))))))

(etaf-define-component +agent-gpu-chat-question (&key chat form)
  "Render the provider's question with native field pickers."
  :render
  (let ((id (map-elt form :id)))
    (etaf-view
     (column :width 'stretch :item-gap '(lh 0.2) :padding '((lh 0) (ch 1))
             :border-left (list '(px 2) 'solid (aaron-ui-color 'accent-blue))
         (box :width 'stretch :wrap-mode 'word :font-weight 'bold
           (text :color (aaron-ui-color 'accent-blue)
                 (expr (or (map-elt form :message) "Question"))))
         (expr (mapcar
                (lambda (field)
                  (let ((value (map-nested-elt form (list :values (map-elt field :key)))))
                    (etaf-view
                     (etaf-button :label (format "%s · %s"
                                                (agent-shell-elicitation--field-heading field)
                                                (if value (agent-shell-elicitation--render-value field value)
                                                  "Choose"))
                                  :variant 'ghost :padding '((lh 0) (ch 0))
                                  :disabled (eq (map-elt field :type) 'unsupported)
                                  :on-press (lambda () (+agent-gpu-chat--answer-field chat id field))))))
                (map-elt form :fields)))
         (row :item-gap '(ch 1)
           (etaf-button :label "Submit" :variant 'ghost :color (aaron-ui-color 'accent-teal)
                        :on-press (lambda () (+agent-gpu-chat--answer chat id 'accept)))
           (etaf-button :label "Decline" :variant 'ghost
                        :on-press (lambda () (+agent-gpu-chat--answer chat id 'decline))))))))

(etaf-define-component +agent-gpu-chat-history (&key chat history page)
  "Show one page of the execution buffer's transcript."
  :bindings ((selection (etaf-ref nil)))
  :render
  (etaf-view
   (column :width 'stretch :flex-grow 1 :min-height '(lh 1) :cross-align 'center
     (row :width 'stretch :padding '((lh 0.3) (ch 2)) :item-gap '(ch 1)
       (etaf-button :label "Back to chat" :on-press (lambda () (etaf-set-value history nil)))
       (etaf-button :label "Older" :disabled (not (plist-get page :earlier))
                    :on-press (lambda () (+agent-gpu-chat--history-page chat history 'earlier)))
       (etaf-button :label "Newer" :disabled (not (plist-get page :later))
                    :on-press (lambda () (+agent-gpu-chat--history-page chat history 'later)))
       (etaf-button :label "Copy page"
                    :on-press (lambda () (kill-new (plist-get page :markdown)))))
     (column :ref 'history-scroll :key (plist-get page :start) :width 'stretch
             :overflow 'scroll :min-height '(lh 1) :flex-grow 1 :padding '((lh 1) (ch 1))
       (+agent-gpu-chat-message :chat chat :entry (plist-get page :entry)
                                :history t :selection selection)))))

(etaf-define-component +agent-gpu-chat-header-item (&key label ref color help action)
  "Draw an Agent Shell header field with optional keyboard and pointer activation."
  :view
  (etaf-button :ref ref :variant 'ghost :padding '((lh 0) (ch 0.25))
               :label label :help-echo help :on-press action
    (text :color (aaron-ui-color color) (expr label))))

(etaf-define-component +agent-gpu-chat-startup (&key log status logo accent)
  "Show the session's welcome artwork or its native startup steps."
  :bindings ((expanded (etaf-ref nil)))
  :render
  (let ((open (etaf-value expanded)))
    (etaf-view
     (column :width 'stretch :padding '((lh 0) (ch 1.5))
             :item-gap '(lh 0.2)
       (text :if (and logo (not open)) :color (aaron-ui-color accent) (expr logo))
       (etaf-button :if log :ref 'startup-log :variant 'ghost :padding '((lh 0) (ch 0))
                    :label (concat (if open "▾ " "▸ ")
                                   (if (equal status "Connecting") "Starting agent" "Startup log"))
                    :on-press (lambda () (etaf-set-value expanded (not open))))
       (column :if open :ref 'startup-details :width 'stretch :max-height '(vh 56)
               :overflow 'scroll :padding '((lh 0) (ch 2))
         (expr
          (mapcar (lambda (section)
                    (etaf-view
                     (column :width 'stretch
                       (text :color (aaron-ui-color 'fg-muted) (expr (or (car section) "")))
                       (box :if (not (string-blank-p (cdr section))) :width 'stretch :wrap-mode 'word
                         (text (expr (replace-regexp-in-string (rx (>= 2 "\n")) "\n"
                                                              (string-trim (cdr section)))))))))
                  log)))))))

(etaf-define-component +agent-gpu-chat-progress (&key chat last-entry agent)
  "Show a waiting or streaming cue before the provider has finished."
  :render
  (etaf-view
   (box :if (and agent-shell-show-busy-indicator (+agent-gpu-chat--running-p chat))
        :ref 'turn-progress :padding '((lh 0) (ch 1.5))
     (text :color (aaron-ui-color 'fg-muted)
           (expr (if (and last-entry (eq (+agent-gpu-chat-entry-kind last-entry) 'message))
                     "Responding…" (concat "Waiting for " agent "…")))))))

(etaf-define-component +agent-gpu-chat-transcript (&key chat startup connecting accent columns agent)
  "Update message entries independently of input and session controls."
  :bindings ((selection (etaf-ref nil)))
  :render
  (let* ((entries (etaf-value (+agent-gpu-chat-entries chat)))
         (items (+agent-gpu-chat--group-activity entries))
         (latest (car (last items)))
         (recent (seq-find (lambda (entry) (eq (+agent-gpu-chat-entry-kind entry) 'message))
                           (reverse entries)))
         (logo (when-let* (((not entries))
                           (art (+agent-gpu-chat-logo chat))
                           ((<= (apply #'max (mapcar #'string-width (split-string art "\n")))
                                (- columns 4))))
                 art)))
    (etaf-view
     (column :ref 'transcript :flex-grow 1 :flex-basis '(px 0) :min-height '(lh 1)
             :width 'stretch :overflow 'scroll :scroll-anchor 'end :cross-align 'center
       (column :width 'stretch :padding '((lh 1) (ch 1))
               :item-gap '(lh 0.7)
         (+agent-gpu-chat-startup :if (or startup logo) :log startup
                                  :status (and connecting "Connecting") :logo logo :accent accent)
         (expr (mapcar (lambda (entry)
                         (cond
                          ((consp entry)
                           (etaf-view (+agent-gpu-chat-activity
                                       :key (+agent-gpu-chat-entry-id (car entry))
                                       :chat chat :entries entry :latest (eq entry latest))))
                          ((eq (+agent-gpu-chat-entry-kind entry) 'restored-activity)
                           (etaf-view (+agent-gpu-chat-tool
                                       :key (+agent-gpu-chat-entry-id entry) :chat chat :entry entry)))
                          (t
                           (etaf-view (+agent-gpu-chat-message
                                       :key (+agent-gpu-chat-entry-id entry) :chat chat :entry entry
                                       :recent (eq entry recent) :selection selection)))))
                       items))
         (+agent-gpu-chat-progress :if (not (consp latest)) :chat chat :last-entry latest :agent agent))))))

(etaf-define-component +agent-gpu-chat-page (&key chat history)
  "The ETAF transcript, permission controls and native editable composer."
  :setup (aaron-ui-etaf-provide-theme)
  :render
  (let* ((draft (+agent-gpu-chat-draft chat))
         (chrome (etaf-value (+agent-gpu-chat-chrome chat)))
         (status (etaf-value (+agent-gpu-chat-status chat)))
         (queue (plist-get chrome :queue))
         (held (plist-get chrome :held))
         (permissions (etaf-value (+agent-gpu-chat-permissions chat)))
         (questions (etaf-value (+agent-gpu-chat-questions chat)))
         (page (etaf-value history))
         (viewport (etaf-viewport))
         (char-width (or (plist-get (etaf-display-metrics) :char-width) 1))
         (columns (/ (or (car viewport) 0) (max 1 char-width)))
         (wide (>= columns 68))
         (full-header (>= columns 100))
         (show-mode (>= columns 60))
         (agent (or (plist-get chrome :agent) "Agent"))
         (model (plist-get chrome :model))
         (effort (plist-get chrome :effort))
         (mode (plist-get chrome :mode))
         (session-id (plist-get chrome :session-id))
         (context-usage (plist-get chrome :context-usage))
         (cost (plist-get chrome :cost))
         (location (string-join (delq nil (list (plist-get chrome :workspace)
                                               (plist-get chrome :target))) " @ "))
         (hint (car (split-string (or (plist-get chrome :hint) "") "\n" t)))
         (running (equal status "Running"))
         (shortcut (when hint
                     (string-join (seq-take (split-string hint " · " t) (if running 2 1)) " · "))))
    (etaf-view
     (flex :flex-direction 'column :width '(vw 100) :height '(vh 100)
           :align-items 'center :overflow 'hidden
           :keys (append (when page (+agent-gpu-chat--history-keys chat history))
                         (+agent-gpu-chat--view-keys chat nil page))
       (row :ref 'session-header :width 'stretch :padding '((lh 0) (ch 1))
            :bgcolor (aaron-ui-color 'bg-code) :flex-shrink 0
         (+agent-gpu-chat-header-item :ref 'session-agent :color 'fg-strong
                                      :label (truncate-string-to-width agent (if full-header 14 8) nil nil "…")
                                      :help (concat (or (plist-get chrome :session) "Switch session")
                                                    (when session-id (concat "\nSession ID " session-id)))
                                      :action (lambda () (+agent-gpu-chat--switch chat)))
         (+agent-gpu-chat-header-item :if (and model (>= columns 26)) :ref 'session-model :color 'accent-blue
                                      :label (concat " ➤ " (truncate-string-to-width model (cond (full-header 15) (show-mode 12) (t 7)) nil nil "…"))
                                      :help (concat "Change model · " model)
                                      :action (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-model)))
         (+agent-gpu-chat-header-item :if (and full-header effort) :ref 'session-effort :color 'fg-muted
                                      :label (concat " ➤ " (truncate-string-to-width effort 8 nil nil "…"))
                                      :help (concat "Change reasoning effort · " effort)
                                      :action (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-thought-level)))
         (+agent-gpu-chat-header-item :if (and show-mode mode) :ref 'session-mode :color 'accent-yellow
                                      :label (concat " ➤ " (truncate-string-to-width mode (if full-header 18 7) nil nil "…"))
                                      :help (concat "Change session mode · " mode)
                                      :action (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-set-session-mode)))
         (box :if (not (string-empty-p location)) :help-echo location
              :padding '((lh 0) (ch 0.25))
           (text :color (aaron-ui-color 'accent-green)
                 (expr (concat " ➤ " (truncate-string-to-width
                                      (if show-mode location (or (plist-get chrome :target) location))
                                      (cond (full-header 18) (show-mode 12)
                                            (t (max 3 (min 12 (- columns 26)))))
                                      nil nil "…")))))
         (+agent-gpu-chat-header-item
          :if (and session-id (>= columns 112)) :ref 'session-id :color 'fg-muted
          :label (concat "  ID " (truncate-string-to-width session-id 12 nil nil "…"))
          :help (and session-id (concat "Copy session ID " session-id))
          :action (lambda () (+agent-gpu-chat--backend-command chat #'agent-shell-copy-session-id)))
         (box :if (and context-usage (>= columns 160))
              :ref 'session-context-usage :help-echo (cdr context-usage) :padding '((lh 0) (ch 1))
           (text :color (aaron-ui-color 'fg-muted) (expr (car context-usage))))
         (box :if (and cost (>= columns 160))
              :ref 'session-cost :help-echo (cdr cost) :padding '((lh 0) (ch 1))
           (text :color (aaron-ui-color 'fg-muted) (expr (car cost))))
         (box :if (and status (not (equal status "Ready"))) :help-echo status
           (text :color (aaron-ui-color (if (member status '("Error" "Disconnected" "Client exited"))
                                            'role-critical 'accent-yellow))
                 (expr (if full-header (concat "  " (truncate-string-to-width status 12 nil nil "…")) "  ●")))))
       (+agent-gpu-chat-history :if page :chat chat :history history :page page)
       (+agent-gpu-chat-transcript :if (not page) :chat chat :startup (plist-get chrome :startup)
                                    :connecting (equal status "Connecting") :columns columns
                                    :agent agent
                                    :accent (if (equal agent "Claude Code") 'accent-yellow 'fg-muted))
       (column :if (and (not page) (or permissions questions)) :ref 'requests
               :width 'stretch :max-height '(vh 42)
               :overflow 'scroll :padding '((lh 0) (ch 2)) :flex-shrink 0
         (expr (mapcar (lambda (request)
                         (etaf-view (+agent-gpu-chat-permission
                                     :key (map-nested-elt request '(:tool-call :permission-request-id))
                                     :chat chat :request request)))
                       permissions))
         (expr (mapcar (lambda (form)
                         (etaf-view (+agent-gpu-chat-question :key (map-elt form :id)
                                                            :chat chat :form form)))
                       questions)))
       (column :if (not page) :ref 'composer-region :width 'stretch
               :padding '((lh 0) (ch 1.5)) :flex-shrink 0
               :bgcolor (aaron-ui-color 'bg-panel)
               :border-top (list '(px 1) 'solid (aaron-ui-color 'border-subtle))
         (column :ref 'composer-scroll :width 'stretch :min-height '(lh 1)
                 :max-height '(vh 30) :overflow 'scroll
           (flex :flex-direction 'row :align-items 'start :width 'stretch :gap '((lh 0) (ch 1))
             (box :font-weight 'bold (text :color (aaron-ui-color 'accent-teal) "❯"))
             (column :width 'stretch :min-width '(px 0) :flex-grow 1 :flex-basis '(px 0)
               (etaf-text-input :ref 'composer :value draft :rows 1 :width 'stretch
                                :variant 'plain :hide-label t :label "Message" :submit-on-return nil
                                :on-focus #'+agent-gpu-chat--composer-focus
                                :on-change (lambda (text) (+agent-gpu-chat--edit-draft chat text))
                                :keys (+agent-gpu-chat--composer-keys chat)
                                :completion-functions (+agent-gpu-chat--completion-functions chat)
                                :on-submit (lambda (text) (+agent-gpu-chat--send chat text))))))
         (flex :flex-flow '(row wrap) :width 'stretch :gap '((lh 0) (ch 1))
           (etaf-button :ref 'send :label (if running "Follow up" "Send")
                        :variant 'ghost :color (aaron-ui-color 'accent-teal)
                        :font-weight 'bold
                        :on-press (lambda () (+agent-gpu-chat--submit chat)))
           (etaf-button :if running :label "Stop" :variant 'ghost
                        :on-press (lambda () (+agent-acp-stop (+agent-gpu-chat-backend chat))))
           (etaf-button :if (and queue (> queue 0)) :variant 'ghost
                        :label (if (and held (> held 0))
                                   (format "Queue %d · %d held" queue held)
                                 (format "Queue %d" queue))
                        :on-press (lambda () (+agent/queue (+agent-gpu-chat-backend chat))))
           (etaf-button :label "Actions" :variant 'ghost
                        :on-press (lambda () (+agent-gpu-chat--backend-command chat #'+agent-session-menu)))
           (etaf-button :label "History" :variant 'ghost
                        :on-press (lambda () (+agent-gpu-chat--history-page chat history 'latest)))
           (box :if (and wide shortcut) :help-echo hint
             (text :color (aaron-ui-color 'fg-muted) (expr (concat "   " shortcut)))))
         (box :if (and (not wide) running shortcut) :width 'stretch :wrap-mode 'word
              :help-echo hint
           (text :color (aaron-ui-color 'fg-muted) (expr shortcut))))))))

(defun +agent-gpu-chat--attach (backend)
  "Create a view model of BACKEND using its hydrated native history."
  (with-current-buffer backend
    (or +agent-gpu-chat--session
        (let ((chat (make-+agent-gpu-chat
                     :backend backend :entries (etaf-ref nil)
                     :draft (etaf-ref (+agent-gpu-chat--native-input))
                     :status (etaf-ref (cond ((+agent-acp-busy-p backend) "Running")
                                              ((agent-shell-initialized-p) "Ready")
                                              (t "Connecting")))
                     :chrome (etaf-ref nil)
                     :logo (when (or agent-shell-show-welcome-message +agent-chat--welcome-enabled)
                             (pcase (map-nested-elt agent-shell--state '(:agent-config :identifier))
                               ('codex (when (fboundp 'agent-shell-openai--codex-ascii-art)
                                         (substring-no-properties (agent-shell-openai--codex-ascii-art))))
                               ('claude-code (when (fboundp 'agent-shell-anthropic--claude-code-ascii-art)
                                               (substring-no-properties (agent-shell-anthropic--claude-code-ascii-art))))))
                     :permissions (etaf-ref nil) :questions (etaf-ref nil)
                     :tools (make-hash-table :test #'equal))))
          (+agent-gpu-chat--load-recent chat)
          (setq-local +agent-gpu-chat--session chat)
          (+agent-gpu-chat--refresh-chrome backend)
          chat))))

(defun +agent-gpu-chat--subscribe (chat)
  "Watch CHAT's ACP events and hydrate any requests that are already pending."
  (let ((backend (+agent-gpu-chat-backend chat)))
    (setf (+agent-gpu-chat-subscription chat)
          (+agent-acp-subscribe :buffer backend
                                :callback (lambda (payload)
                                            (etaf-batch (+agent-gpu-chat--event chat payload)))))
    (with-current-buffer backend
      (setq-local +agent-render--projected-prose t)
      (dolist (tool-id (map-keys (map-elt agent-shell--state :tool-calls)))
        (when-let* ((permission (+agent-acp-permission-request backend tool-id)))
          (+agent-gpu-chat--permission chat permission)))
      (dolist (entry (map-pairs (map-elt agent-shell--state :elicitations)))
        (+agent-gpu-chat--update-questions chat (car entry))))))

(defun +agent-gpu-chat--detach (chat)
  "Release CHAT's view resources while its native session continues."
  (when (timerp (+agent-gpu-chat-timer chat))
    (cancel-timer (+agent-gpu-chat-timer chat)))
  (setf (+agent-gpu-chat-timer chat) nil)
  (let ((backend (+agent-gpu-chat-backend chat)))
    (+agent-acp-unsubscribe :buffer backend :subscription (+agent-gpu-chat-subscription chat))
    (setf (+agent-gpu-chat-subscription chat) nil)
    (when (buffer-live-p backend)
      (with-current-buffer backend
        (when (eq +agent-gpu-chat--session chat)
          (setq +agent-gpu-chat--session nil
                +agent-render--projected-prose nil))))))

;;;###autoload
(defun +agent-gpu-chat-open (&optional backend window)
  "Open the ETAF presentation for Agent Shell BACKEND in WINDOW."
  (interactive)
  (let* ((backend (+agent-acp-command-buffer backend))
         (chat (+agent-gpu-chat--attach backend))
         (window (or window (selected-window)))
         (old-buffer (window-buffer window))
         (text-scale (buffer-local-value 'text-scale-mode-amount old-buffer))
         (view (and (memq old-buffer (+agent-gpu-chat-views chat))
                    (eq window (buffer-local-value '+agent-gpu-chat--window old-buffer))
                    old-buffer))
         (record (window-parameter window '+agent-view))
         (dedicated (window-dedicated-p window)))
    (unless view
      (let ((history (etaf-ref nil)))
        (setq view (generate-new-buffer (format "*Chat · %s*" (string-trim (buffer-name backend) "\\*" "\\*"))))
        (set-window-dedicated-p window nil)
        (unwind-protect
            (condition-case failure
                (with-selected-window window
                  (set-window-buffer window view)
                  (with-current-buffer view
                    (unless (zerop text-scale) (text-scale-set text-scale)))
                  (etaf-mount view (etaf-view (+agent-gpu-chat-page :chat chat :history history))
                              (list :renderer (if (display-graphic-p (window-frame window)) 'auto 'text)
                                    :text-selection t))
                  (with-current-buffer view
                    (setq-local +agent-view-session-buffer backend
                                +agent-gpu-chat--window window
                                +agent-gpu-chat--history history
                                +agent-input-mode (buffer-local-value '+agent-input-mode backend)
                                aaron-ui-etaf-scroll-retained-refs '(transcript history-scroll)
                                +buffer-end-function #'+agent-acp-close
                                +buffer-hide-function #'+agent-acp-hide
                                default-directory (buffer-local-value 'default-directory backend)
                                emulation-mode-map-alists
                                (cons '+agent-gpu-chat--menu-keys emulation-mode-map-alists))
                    (agent-shell--enable-dnd)
                    (+agent-gpu-chat-mode 1)
                    (aaron-ui-etaf-enable-selection
                     (lambda (runtime)
                       (if (etaf-runtime-host-node runtime 'history-scroll) 'history-scroll 'transcript)))
                    (add-hook 'text-scale-mode-hook #'aaron-ui-etaf-refresh-text-scale nil t)
                    (when (fboundp '+agent-shell-treemacs-source-h)
                      (+agent-shell-treemacs-source-h))
                    (yank-media-handler "image/.*" #'agent-shell--yank-media-image)
                    (add-hook 'kill-buffer-hook
                              (lambda () (+agent-gpu-chat--release-view chat view)) nil t)
                    (add-hook 'window-buffer-change-functions
                              (lambda (window)
                                (unless (window-parameter window 'aaron-ui-preview)
                                  (+agent-acp-clear-attention backend))) nil t))
                  (push view +agent-gpu-chat--views)
                  (push view (+agent-gpu-chat-views chat))
                  (unless (+agent-gpu-chat-subscription chat) (+agent-gpu-chat--subscribe chat)))
              (error
               (set-window-buffer window old-buffer)
               (kill-buffer view)
               (unless (+agent-gpu-chat-views chat) (+agent-gpu-chat--detach chat))
               (signal (car failure) (cdr failure))))
          (set-window-dedicated-p window dedicated))))
    (when (or (eq (plist-get record :buffer) backend)
              (eq (plist-get record :buffer) old-buffer))
      (set-window-parameter window '+agent-view (plist-put (copy-sequence record) :buffer view)))
    view))

(defun +agent-gpu-chat--release-view (chat view)
  "Release VIEW and stop listening when CHAT has no other presentation."
  (setq +agent-gpu-chat--views (delq view +agent-gpu-chat--views))
  (setf (+agent-gpu-chat-views chat) (delq view (+agent-gpu-chat-views chat)))
  (unless (+agent-gpu-chat-views chat) (+agent-gpu-chat--detach chat)))

(defun +agent-gpu-chat--close-target (buffer-or-name)
  "Resolve a normal chat view selected for explicit buffer ending."
  (when-let* ((view (get-buffer (or buffer-or-name (current-buffer))))
              ((buffer-live-p view))
              ((buffer-local-value '+agent-gpu-chat-mode view))
              (backend (buffer-local-value '+agent-view-session-buffer view))
              ((buffer-live-p backend))
              (window (buffer-local-value '+agent-gpu-chat--window view)))
    (unless (and (window-live-p window) (window-parameter window 'aaron-ui-preview))
      backend)))

(defun +agent-gpu-chat--kill-buffer-command (original &optional target)
  "Close the session when the native kill command selects its conversation."
  (if-let* (((called-interactively-p 'any))
            (backend (+agent-gpu-chat--close-target target)))
      (+agent-acp-close backend)
    (funcall original target)))

(defun +agent-gpu-chat--kill-perspective-buffer (original target)
  "Use the Agent close checks for a conversation chosen in Perspective."
  (if-let* ((backend (+agent-gpu-chat--close-target target)))
      (+agent-acp-close backend)
    (funcall original target)))

(advice-add 'kill-buffer :around #'+agent-gpu-chat--kill-buffer-command)
(with-eval-after-load 'perspective
  (advice-add 'persp-kill-buffer* :around #'+agent-gpu-chat--kill-perspective-buffer))

(defun +agent-gpu-chat--prune-views (&rest _)
  "Release presentations whose windows were closed or repurposed."
  (dolist (view (copy-sequence +agent-gpu-chat--views))
    (unless (get-buffer-window view t) (kill-buffer view))))

(defun +agent-gpu-chat--adopt-split-views ()
  "Give a split made by Emacs its own chat Runtime and scroll position."
  (setq +agent-gpu-chat--split-timer nil)
  (dolist (view (copy-sequence +agent-gpu-chat--views))
    (when (buffer-live-p view)
      (let ((owner (buffer-local-value '+agent-gpu-chat--window view))
            (backend (+agent-view-session view)))
        (dolist (window (get-buffer-window-list view nil t))
          (unless (eq window owner) (+agent-view-present backend window))))))
  (+agent-gpu-chat--prune-views))

(defun +agent-gpu-chat--window-state (frame)
  "Release closed chat views and schedule any newly copied views in FRAME."
  (+agent-gpu-chat--prune-views)
  (unless (timerp +agent-gpu-chat--split-timer)
    (when (seq-some (lambda (window)
                      (with-current-buffer (window-buffer window)
                        (and +agent-gpu-chat--window (not (eq window +agent-gpu-chat--window)))))
                    (window-list frame 'nomini))
      (setq +agent-gpu-chat--split-timer (run-at-time 0 nil #'+agent-gpu-chat--adopt-split-views)))))

(add-hook 'window-state-change-functions #'+agent-gpu-chat--window-state)

(add-hook '+agent-acp-changed-functions #'+agent-gpu-chat--refresh-chrome)

(provide 'tools/agent/gpu-chat)
;;; tools/agent/gpu-chat.el ends here
