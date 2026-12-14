;;; manager.el --- One front door for agent sessions -*- lexical-binding: t; -*-

;;; Commentary:
;; ECA's workspace organization and HQ's real-buffer navigation, on Aaron's
;; retained UI.  This view owns no execution, transcript or polling loop.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tools/agent/sessions)
(require 'aaron-ui)
(require 'button)
(require 'tools/agent/ui)

(autoload '+agent/history "tools/agent/history" nil t)
(autoload '+agent-top "tools/agent/top" nil t)
(declare-function aaron-ui-float-show "aaron-ui-float" (buffer &rest options))
(declare-function aaron-ui-float-available-p "aaron-ui-float" ())
(declare-function aaron-ui-float-panel-for-buffer "aaron-ui-float" (buffer))
(declare-function aaron-ui-float-panel-frame "aaron-ui-float" (panel))
(declare-function aaron-ui-float-visible-p "aaron-ui-float" (panel))
(declare-function aaron-ui-float-hide "aaron-ui-float" (&optional panel))
(declare-function aaron-ui-float-preview-buffer "aaron-ui-float" (panel buffer &rest options))
(declare-function aaron-ui-float-clear-preview "aaron-ui-float" (panel))
(declare-function aaron-ui-float-preview-window "aaron-ui-float" (panel))
(autoload '+agent-session-menu "tools/agent/menu" nil t)

(defconst +agent-manager-buffer-name "*Agent Manager*")
(defvar-local +agent-manager--model nil)
(defvar-local +agent-manager--timer nil)
(defvar-local +agent-manager--origin nil)
(defvar-local +agent-manager--root nil)
(defvar-local +agent-manager--target nil)
(defvar-local +agent-manager--directory nil)
(defvar-local +agent-manager--scope 'all)
(defvar-local +agent-manager--query "")
(defvar-local +agent-manager--selected nil)
(defvar-local +agent-manager--watching nil)
(defvar-local +agent-manager--view 'sessions)
(defvar-local +agent-manager--collapsed nil)

(defun +agent-manager--visible-sessions (sessions)
  "SESSIONS whose workspace is open, including search matches."
  (seq-remove (lambda (session)
                (and (string-empty-p +agent-manager--query)
                     (member (+agent-manager--group session) +agent-manager--collapsed)))
              sessions))

(defun +agent-manager--preview ()
  "Preview the selected real buffer; never replace its display owner."
  (when-let* (((featurep 'aaron-ui-float))
              (panel (aaron-ui-float-panel-for-buffer (current-buffer)))
              ((aaron-ui-float-visible-p panel)))
    (if (or (eq +agent-manager--view 'usage)
            (not (+agent-acp-agent-buffer-p +agent-manager--selected)))
        (aaron-ui-float-clear-preview panel)
      (let* ((owner (current-buffer))
             (session +agent-manager--selected)
             (current (aaron-ui-float-preview-window panel))
             (+agent-acp-previewing t)
             (window (aaron-ui-float-preview-buffer
                      panel (if (window-live-p current) (window-buffer current) owner)
                      :sidebar-width 46
                      :on-hide (lambda () (with-current-buffer owner (+agent-manager-hide))))))
        (+agent-view-present session window)))))

(defun +agent-manager--needs-attention-p (session)
  "Whether SESSION has an unresolved request, error or unread result."
  (+agent-session-attention-rank session))

(defun +agent-manager--group (session)
  "Group SESSION by target and workspace, never by basename alone."
  (+agent-pool-key session))

(defun +agent-manager--sessions (sessions scope root query &optional target)
  "Filter and stably group SESSIONS using SCOPE, ROOT and literal QUERY."
  (let ((needle (downcase query))
        (inbox (eq scope 'attention)))
    (sort
     (seq-filter
      (lambda (session)
        (and (eq (+agent-session-kind session) 'agent)
             (not (+agent-session-private-p session))
             (pcase scope
               ('project (equal (+agent-pool-key (list :root root :target target))
                                (+agent-pool-key session)))
               ('attention (+agent-manager--needs-attention-p session))
               (_ t))
             (or (string-empty-p needle)
                 (string-match-p
                  (regexp-quote needle)
                  (downcase (format "%s %s %s %s %s %s %s %s"
                                    (plist-get session :name)
                                    (plist-get session :agent)
                                    (plist-get session :root)
                                    (plist-get (plist-get session :group) :label)
                                    (plist-get (plist-get session :usage) :model)
                                    (or (plist-get session :title) "")
                                    (or (plist-get session :last-prompt) "")
                                    (if (plist-get session :background) "background worker" "")))))))
      sessions)
     (lambda (a b)
       (let ((ga (+agent-manager--group a)) (gb (+agent-manager--group b))
             (ra (and inbox (+agent-session-attention-rank a)))
             (rb (and inbox (+agent-session-attention-rank b))))
         (cond ((and ra rb (/= ra rb)) (< ra rb))
               ((equal ga gb)
                (string-lessp (or (plist-get a :name) "")
                              (or (plist-get b :name) "")))
               (t (string-lessp (format "%s" ga) (format "%s" gb)))))))))

(defun +agent-manager--selected-session ()
  "Read the selected live entity again before executing an action."
  (unless (+agent-acp-agent-buffer-p +agent-manager--selected)
    (user-error "Select an agent session first"))
  +agent-manager--selected)

(defun +agent-manager-refresh ()
  "Refresh retained state without starting processes or querying a host."
  (interactive)
  (when +agent-manager--model
    (let* ((all (+agent-manager--sessions (+agent-acp-sessions) 'all nil ""))
           (sessions (+agent-manager--sessions
                      all +agent-manager--scope +agent-manager--root
                      +agent-manager--query +agent-manager--target)))
      (unless (seq-find (lambda (session)
                         (eq (plist-get session :buffer) +agent-manager--selected))
                       (+agent-manager--visible-sessions sessions))
        (setq +agent-manager--selected
              (plist-get (car (+agent-manager--visible-sessions sessions)) :buffer)))
      (setq +agent-manager--model
            (list :sessions sessions :selected +agent-manager--selected
                  :scope +agent-manager--scope :query +agent-manager--query
                  :view +agent-manager--view :collapsed +agent-manager--collapsed
                  :total (length all)
                  :attention (cl-count-if #'+agent-manager--needs-attention-p all)))
      (when (derived-mode-p '+agent-manager-mode) (+agent-manager--render))
      (+agent-manager--preview))))

(defun +agent-manager--visible-p ()
  (when-let* ((buffer (get-buffer +agent-manager-buffer-name)))
    (get-buffer-window buffer 'visible)))

(defun +agent-manager--cancel-timer ()
  (when (timerp +agent-manager--timer) (cancel-timer +agent-manager--timer))
  (setq +agent-manager--timer nil))

(defun +agent-manager--changed-h (_source)
  "Coalesce state changes only while the manager is visible."
  (when-let* ((buffer (get-buffer +agent-manager-buffer-name)))
    (with-current-buffer buffer
      (if (not (+agent-manager--visible-p))
          (+agent-manager--suspend)
        (unless (timerp +agent-manager--timer)
          (setq +agent-manager--timer
                (run-at-time
                 0.15 nil
                 (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (setq +agent-manager--timer nil)
                       (when (+agent-manager--visible-p)
                         (+agent-manager-refresh))))))))))))

(defun +agent-manager--suspend (&optional _panel)
  "Release UI work, keeping every agent and the retained view intact."
  (when-let* ((buffer (get-buffer +agent-manager-buffer-name)))
    (with-current-buffer buffer
      (+agent-manager--cancel-timer)
      (remove-hook '+agent-acp-changed-functions #'+agent-manager--changed-h)
      (setq +agent-manager--watching nil))))

(defun +agent-manager--killed-h ()
  (+agent-manager--suspend)
  (setq +agent-manager--model nil +agent-manager--selected nil
        +agent-manager--origin nil))

(defun +agent-manager-hide ()
  "Dismiss the manager and return to its source window; agents keep running."
  (interactive)
  (let ((origin +agent-manager--origin)
        (buffer (current-buffer)))
    (+agent-manager--suspend)
    (if-let* (((featurep 'aaron-ui-float))
              (panel (aaron-ui-float-panel-for-buffer buffer)))
        (aaron-ui-float-hide panel)
      (quit-window))
    (when (window-live-p origin) (select-window origin))))

(defun +agent-manager-select (buffer)
  "Select and preview BUFFER without marking it read or sending input."
  (unless (eq buffer +agent-manager--selected)
    (setq +agent-manager--selected buffer)
    (+agent-manager-refresh)))

(defun +agent-manager-next (&optional count)
  "Move COUNT entities through the current filtered list."
  (interactive "p")
  (let* ((sessions (+agent-manager--visible-sessions (plist-get +agent-manager--model :sessions)))
         (buffers (mapcar (lambda (session) (plist-get session :buffer)) sessions))
         (index (or (seq-position buffers +agent-manager--selected) 0)))
    (when buffers
      (+agent-manager-select
       (nth (mod (+ index (or count 1)) (length buffers)) buffers)))))

(defun +agent-manager-previous () (interactive) (+agent-manager-next -1))

(defun +agent-manager-scope (scope)
  (setq +agent-manager--scope scope)
  (+agent-manager-refresh))

(defun +agent-manager-cycle-scope ()
  (interactive)
  (+agent-manager-scope
   (pcase +agent-manager--scope ('all 'project) ('project 'attention) (_ 'all))))

(defun +agent-manager-view (view)
  "Switch the shared surface to VIEW without changing its source window."
  (setq +agent-manager--view view
        +agent-manager--scope (if (eq view 'attention) 'attention 'all))
  (+agent-manager-refresh))

(defun +agent-manager-toggle-group (&optional group)
  "Fold GROUP, or the selected workspace, retaining fold state on refresh."
  (interactive)
  (let ((group (or group
                   (+agent-manager--group
                    (+agent-session-snapshot (+agent-manager--selected-session))))))
    (setq +agent-manager--collapsed
          (if (member group +agent-manager--collapsed)
              (remove group +agent-manager--collapsed)
            (cons group +agent-manager--collapsed)))
    (+agent-manager-refresh)))

(defun +agent-manager-toggle-project ()
  (interactive)
  (+agent-manager-scope (if (eq +agent-manager--scope 'project) 'all 'project)))

(defun +agent-manager-search (query)
  (interactive (list (read-string "Filter agents: " +agent-manager--query)))
  (setq +agent-manager--query query)
  (+agent-manager-refresh))

(defun +agent-manager-open (&optional input selected-buffer)
  "Open the selected real buffer, optionally focusing INPUT."
  (interactive)
  (let ((buffer (or selected-buffer (+agent-manager--selected-session))))
    (+agent-manager-hide)
    (if input (+agent-acp-focus-input buffer) (+agent-acp-show-buffer buffer))))

(defun +agent-manager-input () (interactive) (+agent-manager-open t))

(defun +agent-manager-new ()
  "Start in the source workspace, never the manager's incidental directory."
  (interactive)
  (let ((source +agent-manager--selected)
        (directory (if (buffer-live-p +agent-manager--selected)
                       (buffer-local-value 'default-directory +agent-manager--selected)
                     +agent-manager--directory)))
    (+agent-manager-hide)
    (if (+agent-acp-agent-buffer-p source)
        (with-current-buffer source (call-interactively #'+agent/start))
      (let ((default-directory directory)) (call-interactively #'+agent/start)))))

(defun +agent-manager-resume ()
  "Open native history, with no automatic replay.
Without a live selection a new client lists the provider's saved conversations."
  (interactive)
  (let ((buffer +agent-manager--selected)
        (directory +agent-manager--directory))
    (+agent-manager-hide)
    (if (+agent-acp-agent-buffer-p buffer)
        (progn (+agent-acp-show-buffer buffer)
               (with-current-buffer buffer (call-interactively #'+agent/history)))
      (let ((default-directory directory))
        (call-interactively #'+agent/history)))))

(defun +agent-manager-queue ()
  "Manage the selected session's queued prompts."
  (interactive)
  (let ((buffer (+agent-manager--selected-session)))
    (+agent-manager-hide)
    (+agent/queue buffer)))

(defun +agent-manager-changes ()
  "Open a file the selected session changed."
  (interactive)
  (let ((buffer (+agent-manager--selected-session)))
    (+agent-manager-hide)
    (+agent-session-changes buffer)))

(defun +agent-manager-review ()
  "Enter the selected session at its pending native request."
  (interactive)
  (let ((buffer (+agent-manager--selected-session)))
    (+agent-manager-hide)
    (+agent-acp-review-request buffer)))

(defun +agent-manager-action (operation)
  "Dispatch OPERATION to the selected session through its shared adapter."
  (let ((buffer (+agent-manager--selected-session)))
    (pcase operation
      ('stop (+agent-acp-stop buffer))
      ('close (+agent-acp-close buffer))
      ('rename (+agent-session-rename buffer))
      ('restart (+agent-manager-hide) (+agent-session-restart buffer))
      ('fork (+agent-manager-hide) (+agent-session-fork buffer))
      ('model (+agent-manager-hide) (+agent-acp-show-buffer buffer)
              (with-current-buffer buffer (call-interactively #'agent-shell-set-session-model)))
      ('queue (+agent-manager-hide) (+agent-acp-show-buffer buffer)
              (+agent-queue-resume buffer)))
    (when (eq (current-buffer) (get-buffer +agent-manager-buffer-name))
      (+agent-manager-refresh))))

(dolist (pair '((stop . +agent-manager-stop) (close . +agent-manager-end)
                (rename . +agent-manager-rename) (restart . +agent-manager-restart)))
  (let ((operation (car pair)))
    (defalias (cdr pair) (lambda () (interactive) (+agent-manager-action operation)))))

(defun +agent-manager--state-label (session)
  "A quiet, human readable label for SESSION's separate state facts."
  (let ((state (+agent-sessions--state session)))
    (or (cdr (assoc state '(("approval" . "Approval needed") ("answer" . "Answer needed")
                           ("stop-unconfirmed" . "Stop unconfirmed")
                           ("running" . "Working") ("starting" . "Starting")
                           ("stopping" . "Stopping") ("dead" . "Process ended")
                           ("disconnected" . "Disconnected") ("failed" . "Failed")
                           ("idle" . "Ready")))) state)))

(defun +agent-manager--state-color (session)
  (aaron-ui-color
   (pcase (+agent-sessions--state session)
     ((or "approval" "answer" "stopping") 'accent-yellow)
     ((or "dead" "disconnected" "failed" "stop-unconfirmed") 'accent-red-strong)
     ("running" 'accent-cyan) (_ 'fg-muted))))

(defun +agent-manager--activity (session)
  "One line saying what SESSION is about, from its reported title or last prompt."
  (or (plist-get session :title) (plist-get session :last-prompt)))

(defun +agent-manager--status-line (session)
  "SESSION's state with its elapsed time and queue."
  (string-join (append (and (plist-get session :background) '("Background"))
                      (list (+agent-manager--state-label session))
                      (+agent-session-progress session))
               " · "))

(defun +agent-manager--usage-line (session)
  "Display only reported usage, without treating unknown values as zero."
  (let* ((usage (plist-get session :usage))
         (size (plist-get usage :context-size))
         (used (plist-get usage :context-used))
         (cost (plist-get usage :cost)))
    (format "Context %s%s"
            (if (and (numberp size) (> size 0) (numberp used))
                (format "%d%%" (round (* 100.0 (/ (float used) size)))) "—")
            (if (numberp cost) (format "  ·  %s %.2f" (or (plist-get usage :currency) "Cost") cost) ""))))

(defvar +agent-manager--next-id 0)
(defvar-local +agent-manager--id nil)
(defvar-local +agent-manager--last-state nil)
(defconst +agent-manager--page-size 80)

(defun +agent-manager--entity-id (buffer)
  (with-current-buffer buffer
    (or +agent-manager--id
        (setq +agent-manager--id (cl-incf +agent-manager--next-id)))))

(defun +agent-manager--label (text &optional length)
  (when (stringp text)
    (let ((limit (or length 150)))
      (if (> (length text) limit) (concat (substring text 0 limit) "…") text))))

(defun +agent-manager--usage (session)
  (let* ((usage (plist-get session :usage))
         (used (plist-get usage :context-used))
         (size (plist-get usage :context-size))
         (fraction (and (numberp used) (>= used 0) (numberp size) (> size 0)
                        (min 1.0 (/ (float used) size)))))
    (list :name (+agent-manager--label (plist-get session :name))
          :model (+agent-manager--label
                  (or (plist-get usage :model) (plist-get usage :model-id) "Model not reported"))
          :workspace (+agent-manager--label (plist-get session :root) 400)
          :status (+agent-manager--label (+agent-manager--status-line session))
          :fraction fraction
          :context (if fraction (format "Context · %s / %s" (+agent-ui-count used) (+agent-ui-count size))
                     "Context · not reported")
          :metrics (vector
                    (vector "Input tokens" (+agent-ui-usage-count usage :input))
                    (vector "Output tokens" (+agent-ui-usage-count usage :output))
                    (vector "Cache read" (+agent-ui-usage-count usage :cached-read))
                    (vector "Cache write" (+agent-ui-usage-count usage :cached-write))
                    (vector "Reported cost" (+agent-ui-cost usage))
                    (vector "Turns" (+agent-ui-count (plist-get usage :turns)))
                    (vector "Context peak" (+agent-ui-usage-count usage :context-peak))
                    (vector "Compactions" (+agent-ui-count (plist-get usage :compactions)))))))

(defun +agent-manager--row (session usage)
  (let ((buffer (plist-get session :buffer)))
    (list :id (+agent-manager--entity-id buffer)
          :name (+agent-manager--label (or (plist-get session :name) (buffer-name buffer)))
          :status (+agent-manager--label
                   (format "%s · %s" (or (plist-get session :agent) "agent")
                           (+agent-manager--status-line session)))
          :color (+agent-manager--state-color session)
          :activity (+agent-manager--label (+agent-manager--activity session))
          :meta (+agent-manager--label
                 (if usage (+agent-manager--usage-line session)
                   (concat (or (plist-get (plist-get session :group) :label) "Interactive")
                           " · " (or (plist-get (plist-get session :usage) :model) "Model pending")))))))

(defun +agent-manager--group-id (group)
  (secure-hash 'sha256 (prin1-to-string group)))

(defun +agent-manager--snapshot (data)
  "Convert DATA from the manager into a bounded manager view model."
  (let* ((sessions (plist-get data :sessions))
         (selected (plist-get data :selected))
         (query (plist-get data :query))
         (view (plist-get data :view))
         (session (seq-find (lambda (entry) (eq (plist-get entry :buffer) selected)) sessions))
         (groups (seq-group-by #'+agent-manager--group sessions))
         (entries
          (apply #'append
                 (mapcar (lambda (group)
                           (let* ((key (car group))
                                  (folded (and (string-empty-p query)
                                               (member key (plist-get data :collapsed)))))
                             (cons (list :heading key :length (length (cdr group)) :folded folded)
                                   (unless folded (cdr group)))))
                         groups)))
         (index (or (seq-position entries selected (lambda (entry buffer)
                                                     (eq (plist-get entry :buffer) buffer)))
                    0))
         (start (* (/ index +agent-manager--page-size) +agent-manager--page-size))
         (page (seq-take (nthcdr start entries) +agent-manager--page-size)))
    (list :view (symbol-name (or view 'sessions)) :scope (symbol-name (or (plist-get data :scope) 'all))
          :total (or (plist-get data :total) 0) :attention (or (plist-get data :attention) 0)
          :query (+agent-manager--label (or query ""))
          :selected (and session (+agent-manager--entity-id selected))
          :pageStart start :entryCount (length entries)
          :rows
          (vconcat
           (mapcar
            (lambda (entry)
              (if-let* ((group (plist-get entry :heading)))
                  (let ((root (or (cadr group) "workspace")))
                    (list :group (+agent-manager--group-id group)
                          :name (+agent-manager--label (file-name-nondirectory (directory-file-name root)))
                          :status (+agent-manager--label
                                   (format "%s · %s" (or (car group) "local") (abbreviate-file-name root)))
                          :count (plist-get entry :length)
                          :collapsed (if (plist-get entry :folded) t :false)))
                (+agent-manager--row entry (eq view 'usage))))
            page))
          :status (and session (+agent-manager--label (+agent-manager--status-line session)))
          :detail (and session (+agent-manager--label
                                (or (plist-get session :request) (+agent-session-error-text session)) 800))
          :review (if (memq (plist-get session :attention-kind) '(permission input)) t :false)
          :usage (and session (eq view 'usage) (+agent-manager--usage session)))))

(defvar-keymap +agent-manager-mode-map
  :parent special-mode-map
  "j" #'+agent-manager-next
  "k" #'+agent-manager-previous
  "<down>" #'+agent-manager-next
  "<up>" #'+agent-manager-previous
  "RET" #'+agent-manager-open
  "q" #'+agent-manager-hide
  "<escape>" #'+agent-manager-hide
  "n" #'+agent-manager-new
  "i" #'+agent-manager-input
  "a" #'+agent-manager-review
  "." #'+agent-session-menu
  "C-c C-z" #'+agent-session-menu
  "/" #'+agent-manager-search
  "p" #'+agent-manager-toggle-project
  "z" #'+agent-manager-toggle-group
  "g" #'+agent-manager-refresh
  "h" #'+agent-manager-resume
  "Q" #'+agent-manager-queue
  "l" #'+agent-manager-changes
  "s" #'+agent-manager-stop
  "r" #'+agent-manager-rename
  "R" #'+agent-manager-restart
  "x" #'+agent-manager-end)

(define-derived-mode +agent-manager-mode special-mode "Agent Manager"
  (setq-local +agent-manager--model (list :sessions nil) truncate-lines t)
  (add-hook 'kill-buffer-hook #'+agent-manager--killed-h nil t))

(defun +agent-manager--render ()
  (let* ((snapshot (+agent-manager--snapshot +agent-manager--model))
         (selected (plist-get snapshot :selected))
         (inhibit-read-only t)
         location)
    (erase-buffer)
    (insert (propertize (format "Agents · %s · %d sessions

"
                                (plist-get snapshot :scope) (plist-get snapshot :total))
                        'face 'bold))
    (dolist (entry '(("New" . +agent-manager-new) ("Filter" . +agent-manager-search)
                     ("Scope" . +agent-manager-toggle-project) ("Close" . +agent-manager-hide)))
      (insert-text-button (car entry) 'follow-link t 'action
                          (lambda (_) (call-interactively (cdr entry))))
      (insert "    "))
    (insert "

")
    (mapc
     (lambda (row)
       (if (plist-get row :group)
           (insert (propertize (format "%s %s (%d)
"
                                       (if (eq (plist-get row :collapsed) t) "▸" "▾")
                                       (plist-get row :name) (plist-get row :count)) 'face 'shadow))
         (let* ((id (plist-get row :id))
                (active (eql id selected))
                (session (seq-find
                          (lambda (entry) (eql id (+agent-manager--entity-id (plist-get entry :buffer))))
                          (plist-get +agent-manager--model :sessions))))
           (when active (setq location (point)))
           (insert (if active "› " "  "))
           (insert-text-button (plist-get row :name) 'follow-link t 'action
                               (lambda (_) (+agent-manager-select (plist-get session :buffer))))
           (insert "  " (plist-get row :status) "
")
           (when-let* ((activity (plist-get row :activity)))
             (insert "    " (propertize activity 'face 'shadow) "
")))))
     (plist-get snapshot :rows))
    (when-let* ((detail (plist-get snapshot :detail)))
      (insert "
" detail "
"))
    (when-let* ((usage (plist-get snapshot :usage)))
      (insert "
" (plist-get usage :context) "
")
      (mapc (lambda (metric) (insert (aref metric 0) "  " (aref metric 1) "
"))
            (plist-get usage :metrics)))
    (goto-char (or location (point-min)))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (set-window-point window (point)))))

(defun +agent-manager-show (&optional view project)
  "Show VIEW in the shared manager, optionally restricted to PROJECT."
  (let* ((buffer (get-buffer-create +agent-manager-buffer-name))
         (origin (selected-window))
         (source (+agent-view-session (window-buffer origin)))
         (directory default-directory)
         (target (remote-file-name-target directory))
         (root (or (and (+agent-acp-agent-buffer-p source)
                        (buffer-local-value '+agent-acp-session-root source))
                   (+agent-acp-project-root)))
         (float (and (display-graphic-p) (require 'aaron-ui-float nil t)
                     (aaron-ui-float-available-p))))
    (with-current-buffer buffer
      (unless (derived-mode-p '+agent-manager-mode) (+agent-manager-mode))
      (unless (eq (window-buffer origin) buffer)
        (unless (and (equal root +agent-manager--root) (equal target +agent-manager--target))
          (setq +agent-manager--query "" +agent-manager--selected nil))
        (setq +agent-manager--origin origin +agent-manager--root root
              +agent-manager--target target +agent-manager--directory directory
              default-directory directory)
        (when (+agent-acp-agent-buffer-p source) (setq +agent-manager--selected source)))
      (when view
        (setq +agent-manager--view view
              +agent-manager--scope (cond ((eq view 'attention) 'attention)
                                         (project 'project) (t 'all)))))
    (let ((panel (if float
                     (aaron-ui-float-show buffer :key 'agent-manager :title "Agents"
                                          :width '(fraction 0.72 96) :height '(fraction 0.68 30)
                                          :kill-on-close t :on-hide #'+agent-manager--suspend)
                   (pop-to-buffer buffer))))
      (with-current-buffer buffer
        (add-hook '+agent-acp-changed-functions #'+agent-manager--changed-h)
        (setq +agent-manager--watching t)
        (+agent-manager-refresh))
      panel)))

;;;###autoload
(defun +agent/manager (&optional all-projects)
  "Open the project pool manager; toggle it when it already has focus.
With prefix ALL-PROJECTS start in the cross-project overview."
  (interactive "P")
  (let* ((buffer (get-buffer +agent-manager-buffer-name))
         (panel (and buffer (featurep 'aaron-ui-float)
                     (aaron-ui-float-panel-for-buffer buffer))))
    (if (and (+agent-manager--visible-p) panel
             (eq (selected-frame) (aaron-ui-float-panel-frame panel)))
        (with-current-buffer buffer (+agent-manager-hide))
      (+agent-manager-show 'sessions (not all-projects)))))

;;;###autoload
(defun +agent/usage (&optional project)
  "Show session usage in the shared daily management surface."
  (interactive "P")
  (+agent-manager-show 'usage project))

(defalias 'agent-manager #'+agent/manager)

(provide 'tools/agent/manager)
;;; manager.el ends here
