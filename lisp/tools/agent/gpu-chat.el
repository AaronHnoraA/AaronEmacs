;;; tools/agent/gpu-chat.el --- ETAF presentation of an ACP chat -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'map)
(require 'aaron-ui-etaf)
(require 'etaf-doc)
(require 'tools/agent/acp)
(require 'agent-shell-list-edit)

(cl-defstruct +agent-gpu-chat
  backend view entries draft status chrome permissions questions
  response replied tools timer subscription previous-responder responder)

(cl-defstruct +agent-gpu-chat-entry
  id title body kind status chunks)

(defvar-local +agent-gpu-chat--session nil)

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

(defun +agent-gpu-chat--paste ()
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
      (call-interactively #'clipboard-yank))))

(etaf-input-edit-command-add '+agent-gpu-chat--paste)

(defun +agent-gpu-chat--append (chat title body &optional kind status)
  "Add an entry to CHAT and return it."
  (let* ((entry (make-+agent-gpu-chat-entry :id (gensym "chat-entry-")
                                          :title title :body (etaf-ref body)
                                          :kind kind :status (and status (etaf-ref status))))
         (entries (etaf-value (+agent-gpu-chat-entries chat))))
    (etaf-set-value (+agent-gpu-chat-entries chat)
                    (append (last entries 95) (list entry)))
    entry))

(defun +agent-gpu-chat--flush (chat)
  "Publish pending stream chunks for CHAT's current response."
  (when (timerp (+agent-gpu-chat-timer chat))
    (cancel-timer (+agent-gpu-chat-timer chat)))
  (setf (+agent-gpu-chat-timer chat) nil)
  (when-let* ((entry (+agent-gpu-chat-response chat))
              (chunks (+agent-gpu-chat-entry-chunks entry))
              (body (+agent-gpu-chat-entry-body entry)))
    (etaf-set-value body
                    (concat (etaf-value body)
                            (apply #'concat (nreverse chunks))))
    (setf (+agent-gpu-chat-entry-chunks entry) nil)))

(defun +agent-gpu-chat--seal (chat)
  "Parse only CHAT's completed response as Markdown."
  (+agent-gpu-chat--flush chat)
  (when-let* ((entry (+agent-gpu-chat-response chat))
              (body (+agent-gpu-chat-entry-body entry)))
    (setf (+agent-gpu-chat-response chat) nil)
    (etaf-set-value body (etaf-doc-markdown-parse (etaf-value body)))))

(defun +agent-gpu-chat--receive (chat chunk)
  "Coalesce CHUNK into CHAT's current response."
  (when (and (stringp chunk) (not (string-empty-p chunk)))
    (let ((entry (or (+agent-gpu-chat-response chat)
                     (setf (+agent-gpu-chat-response chat)
                           (+agent-gpu-chat--append
                            chat (unless (+agent-gpu-chat-replied chat) "Agent") "")))))
      (setf (+agent-gpu-chat-replied chat) t)
      (push chunk (+agent-gpu-chat-entry-chunks entry)))
    (unless (timerp (+agent-gpu-chat-timer chat))
      (setf (+agent-gpu-chat-timer chat)
            (run-at-time 0.04 nil #'+agent-gpu-chat--flush chat)))))

(defun +agent-gpu-chat--tool (chat data)
  "Publish an ACP tool update DATA in CHAT without rebuilding its siblings."
  (+agent-gpu-chat--seal chat)
  (let* ((id (map-elt data :tool-call-id))
         (tool (map-elt data :tool-call))
         (tools (+agent-gpu-chat-tools chat))
         (entry (and id (gethash id tools)))
         (output (agent-shell--tool-call-update-output-markdown
                  `((content . ,(map-elt tool :content))
                    (rawOutput . ,(map-elt tool :raw-output)))))
         (status (or (map-elt tool :status) "pending")))
    (if entry
        (progn
          (etaf-set-value (+agent-gpu-chat-entry-status entry) status)
          (unless (string-empty-p output)
            (etaf-set-value (+agent-gpu-chat-entry-body entry) output)))
      (when id
        (puthash id (+agent-gpu-chat--append chat (or (map-elt tool :title) "Tool")
                                            output 'tool status)
                 tools)))))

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
      ('init-finished (etaf-set-value (+agent-gpu-chat-status chat) "Ready"))
      ('prompt-ready
       (let ((input (+agent-gpu-chat--native-input))
             (draft (etaf-value (+agent-gpu-chat-draft chat))))
         (if (string-empty-p input)
             (+agent-gpu-chat--set-draft chat draft)
           (etaf-set-value (+agent-gpu-chat-draft chat) input))))
      ('input-submitted
       (+agent-gpu-chat--seal chat)
       (setf (+agent-gpu-chat-replied chat) nil)
       (+agent-gpu-chat--append chat "You" (map-elt data :prompt))
       (etaf-set-value (+agent-gpu-chat-status chat) "Running"))
      ('agent-message-chunk (+agent-gpu-chat--receive chat (map-elt data :text-chunk)))
      ('tool-call-update (+agent-gpu-chat--tool chat data))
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
       (clrhash (+agent-gpu-chat-tools chat))
       (etaf-set-value (+agent-gpu-chat-status chat) "Ready"))
      ('error
       (+agent-gpu-chat--seal chat)
       (etaf-set-value (+agent-gpu-chat-status chat) "Error")
       (+agent-gpu-chat--append chat "Error" (or (map-elt data :message) "ACP request failed")))
      ('clean-up
       (+agent-gpu-chat--flush chat)
       (when-let* ((view (+agent-gpu-chat-view chat))
                   ((buffer-live-p view)))
         (kill-buffer view))))))

(defun +agent-gpu-chat--permission (chat request)
  "Make REQUEST available in CHAT, retaining Agent Shell's approval entry."
  (+agent-gpu-chat--seal chat)
  (let* ((ref (+agent-gpu-chat-permissions chat))
         (id (map-nested-elt request '(:tool-call :permission-request-id)))
         (other (seq-remove (lambda (entry)
                              (equal id (map-nested-elt entry '(:tool-call :permission-request-id))))
                            (etaf-value ref))))
    (etaf-set-value ref (append other (list request))))
  nil)

(defun +agent-gpu-chat--respond (chat request option)
  "Send OPTION for the pending permission REQUEST in CHAT."
  (when (memq request (etaf-value (+agent-gpu-chat-permissions chat)))
    (funcall (map-elt request :respond) (map-elt option :option-id))))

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
                ((not (equal text (+agent-gpu-chat--native-input)))))
      (save-excursion (replace-region-contents start (point-max) (lambda () text)))))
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
        (when (buffer-live-p backend)
          (etaf-set-value (+agent-gpu-chat-draft chat) (+agent-gpu-chat--native-input)))))))

(defun +agent-gpu-chat--submit (chat &optional override)
  "Submit CHAT's current editor value using its native routing."
  (+agent-gpu-chat--send chat
                         (or (etaf-text-input-end 'blur)
                             (etaf-value (+agent-gpu-chat-draft chat)))
                         override))

(defun +agent-gpu-chat--backend-command (chat command)
  "Run interactive COMMAND in CHAT's existing Agent Shell buffer."
  (with-current-buffer (+agent-gpu-chat-backend chat)
    (call-interactively command)))

(defun +agent-gpu-chat--show-native (chat)
  "Visit CHAT's complete native transcript through the existing workspace."
  (let ((view (+agent-gpu-chat-view chat))
        (+agent-gpu-chat-default nil))
    (+agent-acp-show-buffer (+agent-gpu-chat-backend chat))
    (when (and (buffer-live-p view) (not (get-buffer-window view t)))
      (kill-buffer view))))

(defun +agent-gpu-chat--view-keys (chat)
  "Reuse CHAT's shared session controller and native model commands."
  (append
   (list (list "C-c C-e"
               (lambda () (etaf-text-input-begin (etaf-runtime-for-buffer (current-buffer)) 'composer)))
         (list "C-c C-n" (lambda () (let ((+agent-gpu-chat-default t)) (+agent-acp-next-session))))
         (list "C-c C-p" (lambda () (let ((+agent-gpu-chat-default t)) (+agent-acp-previous-session))))
         (list "C-c C-c" (lambda () (+agent-acp-stop (+agent-gpu-chat-backend chat)))))
   (mapcar (lambda (binding)
             (list (car binding)
                   (lambda () (+agent-gpu-chat--backend-command chat (cdr binding)))))
           '(("C-c C-o" . +agent-acp-hide)
             ("C-c C-l" . +agent-acp-session-manager)
             ("C-c C-z" . +agent-session-menu)
             ("C-c C-v" . agent-shell-set-session-model)
             ("C-c C-m" . agent-shell-set-session-mode)
             ("C-c C-t" . agent-shell-set-session-thought-level)))))

(defun +agent-gpu-chat--composer-keys (chat)
  "Keep Agent Shell's newline, send, queue and completion chords in CHAT."
  (let ((send (lambda () (+agent-gpu-chat--submit chat)))
        (queue (lambda () (+agent-gpu-chat--submit chat t))))
    (append
     (list (list "RET" #'agent-shell-list-edit-newline)
           (list "<return>" #'agent-shell-list-edit-newline)
           (list "S-<return>" #'agent-shell-list-edit-newline)
           (list "C-v" #'+agent-gpu-chat--paste)
           (list "M-RET" send) (list "M-<return>" send)
           (list "M-S-RET" queue) (list "M-S-<return>" queue))
     (+agent-gpu-chat--view-keys chat))))

(defun +agent-gpu-chat--completion-functions (chat)
  "Return the native Agent Shell CAPFs configured for CHAT's input."
  (mapcar (lambda (capf)
            (lambda ()
              (let ((agent-shell-completion--shell-buffer (+agent-gpu-chat-backend chat)))
                (funcall capf))))
          '(agent-shell--file-completion-at-point agent-shell--command-completion-at-point)))

(defun +agent-gpu-chat--composer-focus (chat)
  "Enter the same Evil input state used by the native chat composer."
  (with-current-buffer (+agent-gpu-chat-view chat)
    (when (and (bound-and-true-p evil-local-mode) (fboundp 'evil-insert-state))
      (evil-insert-state))))

(defun +agent-gpu-chat--sync-native-draft (result)
  "Reflect another caller's Agent Shell insertion RESULT in its ETAF composer."
  (when-let* ((buffer (map-elt result :buffer))
              ((buffer-live-p buffer))
              (chat (buffer-local-value '+agent-gpu-chat--session buffer)))
    (with-current-buffer buffer
      (etaf-set-value (+agent-gpu-chat-draft chat) (+agent-gpu-chat--native-input))))
  result)

(advice-add 'agent-shell-insert :filter-return #'+agent-gpu-chat--sync-native-draft)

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

(etaf-define-component +agent-gpu-chat-message (&key chat entry)
  "A conversation entry with stable identity and an independent body."
  :render
  (let* ((body (etaf-value (+agent-gpu-chat-entry-body entry)))
         (markdown (and (consp body) (plist-get body :children))))
    (etaf-view
     (column :width 'stretch :item-gap '(lh 0.3) :padding '((lh 0) (ch 1))
       (etaf-label :if (+agent-gpu-chat-entry-title entry) :text (+agent-gpu-chat-entry-title entry)
                   :variant 'strong
                   :color (aaron-ui-color
                           (if (equal (+agent-gpu-chat-entry-title entry) "You")
                               'accent-teal 'fg-muted)))
       (expr (if markdown
                 (etaf-doc-markdown-view-blocks
                  markdown (list :palette (aaron-ui-etaf-markdown-palette)
                                 :features (plist-get body :features)
                                 :heading-underline nil
                                 :code-link #'+agent-gpu-chat--source-reference
                                 :open-link (lambda (url) (+agent-gpu-chat--open-link chat url))))
               (etaf-view (text (expr (if (stringp body) body ""))))))))))

(etaf-define-component +agent-gpu-chat-tool (&key entry)
  "Show a compact tool row and expand its output on demand."
  :bindings ((expanded (etaf-ref nil)))
  :render
  (let* ((status (etaf-value (+agent-gpu-chat-entry-status entry)))
         (viewport (etaf-viewport))
         (char-width (plist-get (etaf-display-metrics) :char-width))
         (columns (/ (or (car viewport) (* 40 char-width)) char-width))
         (label (pcase status
                  ("completed" "Done") ("failed" "Failed")
                  ("in_progress" "Running") (_ "Waiting")))
         (color (pcase status
                  ("failed" 'role-critical) ("in_progress" 'accent-yellow)
                  (_ 'fg-muted)))
         (body (and (etaf-value expanded)
                    (etaf-value (+agent-gpu-chat-entry-body entry))))
         (title (truncate-string-to-width (+agent-gpu-chat-entry-title entry)
                                          (max 8 (- (min 94 columns) 20)) nil nil "…")))
    (etaf-view
     (column :width 'stretch :padding '((lh 0) (ch 1))
       (row :width 'stretch :item-gap '(ch 1)
         (etaf-button :ref (+agent-gpu-chat-entry-id entry)
                      :variant 'ghost
                      :label (concat (if (etaf-value expanded) "▾ " "▸ ")
                                     title)
                      :help-echo (+agent-gpu-chat-entry-title entry)
                      :on-press (lambda () (etaf-set-value expanded (not (etaf-value expanded)))))
         (etaf-label :text label :color (aaron-ui-color color)))
       (text :if (and (stringp body) (not (string-empty-p body)))
             :padding '((lh 0) (ch 2)) (expr body))))))

(etaf-define-component +agent-gpu-chat-permission (&key chat request)
  "Draw an ACP permission request with its provider-supplied options."
  :render
  (let* ((tool (map-elt request :tool-call))
         (input (map-elt tool :raw-input))
         (command (and (mapp input) (map-elt input 'command)))
         (preview (and input (if (stringp command) command
                               (let ((print-level 4) (print-length 12))
                                 (prin1-to-string input))))))
    (etaf-view
     (etaf-panel :title "Permission"
       (column :item-gap '(lh 1)
         (etaf-label :text (or (map-elt tool :title) "Tool request"))
         (text :if preview :wrap-mode 'word (expr preview))
         (column :item-gap '(lh 0.2)
           (expr (mapcar (lambda (option)
                           (etaf-view
                            (etaf-button :key (map-elt option :option-id)
                                         :label (map-elt option :option)
                                         :on-press (lambda ()
                                                     (+agent-gpu-chat--respond chat request option)))))
                         (map-elt request :options)))))))))

(etaf-define-component +agent-gpu-chat-question (&key chat form)
  "Render the provider's question with native field pickers."
  :render
  (let ((id (map-elt form :id)))
    (etaf-view
     (etaf-panel :title "Question"
       (column :item-gap '(lh 1)
         (etaf-label :if (map-elt form :message) :text (map-elt form :message))
         (expr (mapcar
                (lambda (field)
                  (let ((value (map-nested-elt form (list :values (map-elt field :key)))))
                    (etaf-view
                     (etaf-button :label (format "%s · %s"
                                                (agent-shell-elicitation--field-heading field)
                                                (if value (agent-shell-elicitation--render-value field value)
                                                  "Choose"))
                                  :variant 'secondary
                                  :disabled (eq (map-elt field :type) 'unsupported)
                                  :on-press (lambda () (+agent-gpu-chat--answer-field chat id field))))))
                (map-elt form :fields)))
         (row :item-gap '(ch 1)
           (etaf-button :label "Submit" :variant 'primary
                        :on-press (lambda () (+agent-gpu-chat--answer chat id 'accept)))
           (etaf-button :label "Decline" :variant 'secondary
                        :on-press (lambda () (+agent-gpu-chat--answer chat id 'decline)))))))))

(etaf-define-component +agent-gpu-chat-page (&key chat)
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
         (viewport (etaf-viewport))
         (char-width (plist-get (etaf-display-metrics) :char-width))
         (wide (>= (or (car viewport) 0) (* 70 char-width))))
    (etaf-view
     (flex :flex-direction 'column :width '(vw 100) :height '(vh 100)
           :align-items 'center :overflow 'hidden :keys (+agent-gpu-chat--view-keys chat)
       (row :width 'stretch :padding '((lh 0.25) (ch 2)) :item-gap '(ch 2)
            :bgcolor (aaron-ui-color 'bg-panel) :flex-shrink 0
         (etaf-label :text (or (plist-get chrome :agent) "Agent") :variant 'strong)
         (etaf-label :text status
                     :variant (if (member status '("Error" "Disconnected" "Client exited"))
                                  'danger 'muted))
         (etaf-label :if (plist-get chrome :target)
                     :text (truncate-string-to-width (or (plist-get chrome :target) "")
                                                      (if wide 24 12) nil nil "…")
                     :variant 'muted)
         (etaf-label :if wide :text (or (plist-get chrome :model) "") :variant 'muted)
         (etaf-label :if wide :text (or (plist-get chrome :workspace) "") :variant 'muted))
       (column :ref 'transcript :flex-grow 1 :flex-basis '(px 0) :min-height '(lh 1)
               :width 'stretch :overflow 'scroll :scroll-anchor 'end :cross-align 'center
         (column :width 'stretch :max-width '(ch 94) :padding '((lh 1) (ch 1))
                 :item-gap '(lh 0.7)
           (expr (mapcar (lambda (entry)
                           (if (eq (+agent-gpu-chat-entry-kind entry) 'tool)
                               (etaf-view (+agent-gpu-chat-tool
                                           :key (+agent-gpu-chat-entry-id entry) :entry entry))
                             (etaf-view (+agent-gpu-chat-message
                                         :key (+agent-gpu-chat-entry-id entry) :chat chat :entry entry))))
                         (etaf-value (+agent-gpu-chat-entries chat))))))
       (column :if (or permissions questions) :ref 'requests
               :width 'stretch :max-width '(ch 94) :max-height '(vh 42)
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
       (column :width 'stretch :max-width '(ch 94) :padding '((lh 0.5) (ch 2))
               :item-gap '(lh 0.5) :flex-shrink 0
         (etaf-label :if (and queue (> queue 0))
                     :text (if (and held (> held 0))
                               (format "%d queued · %d held" queue held)
                             (format "%d queued" queue))
                     :variant 'muted)
         (etaf-text-input :ref 'composer :value draft :rows 2 :width 'stretch
                          :hide-label t :placeholder "Message or /command"
                          :on-focus (lambda () (+agent-gpu-chat--composer-focus chat))
                          :on-change (lambda (text) (+agent-gpu-chat--set-draft chat text))
                          :keys (+agent-gpu-chat--composer-keys chat)
                          :completion-functions (+agent-gpu-chat--completion-functions chat)
                          :on-submit (lambda (text) (+agent-gpu-chat--send chat text)))
         (row :width 'stretch :item-gap '(ch 1)
           (etaf-button :ref 'send :label (if (equal status "Running") "Follow up" "Send")
                        :variant 'primary
                        :on-press (lambda () (+agent-gpu-chat--submit chat)))
           (etaf-button :if (equal status "Running") :label "Stop" :variant 'ghost
                        :on-press (lambda () (+agent-acp-stop (+agent-gpu-chat-backend chat))))
           (etaf-button :label "Transcript" :variant 'ghost
                        :on-press (lambda ()
                                    (let ((view (+agent-gpu-chat-view chat)))
                                      (etaf-next-tick (lambda ()
                                                        (when (buffer-live-p view)
                                                          (+agent-gpu-chat--show-native chat)))))))))))))

(defun +agent-gpu-chat--attach (backend)
  "Create a view model of BACKEND using its hydrated native history."
  (with-current-buffer backend
    (or +agent-gpu-chat--session
        (let ((chat (make-+agent-gpu-chat
                     :backend backend :entries (etaf-ref nil)
                     :draft (etaf-ref (+agent-gpu-chat--native-input))
                     :status (etaf-ref (if (agent-shell-initialized-p) "Ready" "Connecting"))
                     :chrome (etaf-ref nil)
                     :permissions (etaf-ref nil) :questions (etaf-ref nil)
                     :tools (make-hash-table :test #'equal))))
          (+agent-render-flush backend)
          (when-let* ((start (agent-shell--prompt-input-start))
                      (from (max (point-min) (- start 24000)))
                      (history (agent-shell--buffer-markdown-substring from start))
                      ((not (string-blank-p history))))
            (+agent-gpu-chat--append chat "Earlier in this session"
                                    (etaf-doc-markdown-parse history)))
          (setq-local +agent-gpu-chat--session chat)
          (+agent-gpu-chat--refresh-chrome backend)
          chat))))

(defun +agent-gpu-chat--subscribe (chat)
  "Attach CHAT's event listener and mirror native permission controls."
  (let ((backend (+agent-gpu-chat-backend chat)))
    (with-current-buffer backend
      (let ((previous agent-shell-permission-responder-function))
        (setf (+agent-gpu-chat-previous-responder chat) previous)
        (+agent-acp-set-permission-responder
         backend
         (lambda (request)
           (or (and previous (funcall previous request))
               (+agent-gpu-chat--permission chat request)))
         t))
      (setf (+agent-gpu-chat-responder chat) agent-shell-permission-responder-function)
      (dolist (entry (map-pairs (map-elt agent-shell--state :elicitations)))
        (+agent-gpu-chat--update-questions chat (car entry))))
    (setf (+agent-gpu-chat-subscription chat)
          (+agent-acp-subscribe :buffer backend
                                :callback (lambda (payload) (+agent-gpu-chat--event chat payload))))))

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
          (setq +agent-gpu-chat--session nil))
        (when (and (+agent-gpu-chat-responder chat)
                   (eq agent-shell-permission-responder-function
                       (+agent-gpu-chat-responder chat)))
          (setq agent-shell-permission-responder-function
                (+agent-gpu-chat-previous-responder chat)))))))

;;;###autoload
(defun +agent-gpu-chat-open (&optional backend window)
  "Open the ETAF presentation for Agent Shell BACKEND in WINDOW."
  (interactive)
  (let* ((backend (+agent-acp-command-buffer backend))
         (chat (+agent-gpu-chat--attach backend))
         (view (+agent-gpu-chat-view chat))
         (window (or window (selected-window)))
         (old-buffer (window-buffer window))
         (record (window-parameter window '+agent-view))
         (dedicated (window-dedicated-p window)))
    (unless (buffer-live-p view)
      (setq view (generate-new-buffer (format "*GPU %s" (buffer-name backend))))
      (setf (+agent-gpu-chat-view chat) view))
    (with-current-buffer view
      (setq-local +agent-view-session-buffer backend
                  default-directory (buffer-local-value 'default-directory backend)))
    (set-window-dedicated-p window nil)
    (unwind-protect
        (condition-case failure
            (progn
              (set-window-buffer window view)
              (select-window window)
              (unless (etaf-runtime-for-buffer view)
                (aaron-ui-etaf-mount-graphics view (etaf-view (+agent-gpu-chat-page :chat chat)))
                (with-current-buffer view
                  (setq-local emulation-mode-map-alists
                              (cons '+agent-gpu-chat--menu-keys emulation-mode-map-alists))
                  (add-hook 'kill-buffer-hook (lambda () (+agent-gpu-chat--detach chat)) nil t))
                (+agent-gpu-chat--subscribe chat))
              (when (eq (plist-get record :buffer) backend)
                (set-window-parameter window '+agent-view
                                      (plist-put (copy-sequence record) :buffer view))))
          (error
           (set-window-buffer window old-buffer)
           (+agent-gpu-chat--detach chat)
           (kill-buffer view)
           (signal (car failure) (cdr failure))))
      (set-window-dedicated-p window dedicated))
    view))

(add-hook '+agent-acp-changed-functions #'+agent-gpu-chat--refresh-chrome)

(provide 'tools/agent/gpu-chat)
;;; tools/agent/gpu-chat.el ends here
