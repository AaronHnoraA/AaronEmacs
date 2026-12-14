;;; tools/agent/manager-flutter.el --- Agent manager Flutter view -*- lexical-binding: t; -*-

(require 'tools/agent/manager)

(declare-function emacs-flutter-request "emacs-flutter" (session method params callback &optional timeout))
(declare-function emacs-flutter-deferred "emacs-flutter" (run))
(declare-function emacs-flutter-session-buffer "emacs-flutter" (session))
(declare-function emacs-flutter-session-ready "emacs-flutter" (session))
(defvar emacs-flutter-mode-map)

(defvar +agent-manager-flutter--next-id 0)
(defvar-local +agent-manager-flutter--id nil)
(defvar-local +agent-manager-flutter--last-state nil)
(defconst +agent-manager-flutter--page-size 80)

(defun +agent-manager-flutter--entity-id (buffer)
  (with-current-buffer buffer
    (or +agent-manager-flutter--id
        (setq +agent-manager-flutter--id (cl-incf +agent-manager-flutter--next-id)))))

(defun +agent-manager-flutter--label (text &optional length)
  (when (stringp text)
    (let ((limit (or length 150)))
      (if (> (length text) limit) (concat (substring text 0 limit) "…") text))))

(defun +agent-manager-flutter--usage (session)
  (let* ((usage (plist-get session :usage))
         (used (plist-get usage :context-used))
         (size (plist-get usage :context-size))
         (fraction (and (numberp used) (>= used 0) (numberp size) (> size 0)
                        (min 1.0 (/ (float used) size)))))
    (list :name (+agent-manager-flutter--label (plist-get session :name))
          :model (+agent-manager-flutter--label
                  (or (plist-get usage :model) (plist-get usage :model-id) "Model not reported"))
          :workspace (+agent-manager-flutter--label (plist-get session :root) 400)
          :status (+agent-manager-flutter--label (+agent-manager--status-line session))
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

(defun +agent-manager-flutter--row (session usage)
  (let ((buffer (plist-get session :buffer)))
    (list :id (+agent-manager-flutter--entity-id buffer)
          :name (+agent-manager-flutter--label (or (plist-get session :name) (buffer-name buffer)))
          :status (+agent-manager-flutter--label
                   (format "%s · %s" (or (plist-get session :agent) "agent")
                           (+agent-manager--status-line session)))
          :color (+agent-manager--state-color session)
          :activity (+agent-manager-flutter--label (+agent-manager--activity session))
          :meta (+agent-manager-flutter--label
                 (if usage (+agent-manager--usage-line session)
                   (concat (or (plist-get (plist-get session :group) :label) "Interactive")
                           " · " (or (plist-get (plist-get session :usage) :model) "Model pending")))))))

(defun +agent-manager-flutter--group-id (group)
  (secure-hash 'sha256 (prin1-to-string group)))

(defun +agent-manager-flutter--snapshot (data)
  "Convert DATA from the manager into a bounded Flutter view model."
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
         (start (* (/ index +agent-manager-flutter--page-size) +agent-manager-flutter--page-size))
         (page (seq-take (nthcdr start entries) +agent-manager-flutter--page-size)))
    (list :view (symbol-name (or view 'sessions)) :scope (symbol-name (or (plist-get data :scope) 'all))
          :total (or (plist-get data :total) 0) :attention (or (plist-get data :attention) 0)
          :query (+agent-manager-flutter--label (or query ""))
          :selected (and session (+agent-manager-flutter--entity-id selected))
          :pageStart start :entryCount (length entries)
          :rows
          (vconcat
           (mapcar
            (lambda (entry)
              (if-let* ((group (plist-get entry :heading)))
                  (let ((root (or (cadr group) "workspace")))
                    (list :group (+agent-manager-flutter--group-id group)
                          :name (+agent-manager-flutter--label (file-name-nondirectory (directory-file-name root)))
                          :status (+agent-manager-flutter--label
                                   (format "%s · %s" (or (car group) "local") (abbreviate-file-name root)))
                          :count (plist-get entry :length)
                          :collapsed (if (plist-get entry :folded) t :false)))
                (+agent-manager-flutter--row entry (eq view 'usage))))
            page))
          :status (and session (+agent-manager-flutter--label (+agent-manager--status-line session)))
          :detail (and session (+agent-manager-flutter--label
                                (or (plist-get session :request) (+agent-session-error-text session)) 800))
          :review (if (memq (plist-get session :attention-kind) '(permission input)) t :false)
          :usage (and session (eq view 'usage) (+agent-manager-flutter--usage session))
          :colors (aaron-ui-colors '((background . bg-base) (panel . bg-panel) (text . fg-main)
                                    (muted . fg-muted) (accent . accent-blue) (selection . bg-surface-strong))))))

(defun +agent-manager-flutter--state (flutter _params)
  (with-current-buffer (emacs-flutter-session-buffer flutter)
    (+agent-manager-flutter--snapshot +agent-manager--model)))

(defun +agent-manager-flutter--send ()
  (when (emacs-flutter-session-ready +agent-manager--flutter)
    (let ((state (+agent-manager-flutter--snapshot +agent-manager--model)))
      (unless (equal state +agent-manager-flutter--last-state)
        (setq +agent-manager-flutter--last-state state)
        (emacs-flutter-request +agent-manager--flutter "manager/update" state #'ignore)))))

(defconst +agent-manager-flutter--actions
  '(("new" . +agent-manager-new) ("close" . +agent-manager-hide)
    ("filter" . +agent-manager-search) ("scope" . +agent-manager-toggle-project)))

(defun +agent-manager-flutter--action (flutter params)
  (emacs-flutter-deferred
   (lambda ()
     (with-current-buffer (emacs-flutter-session-buffer flutter)
       (let* ((id (plist-get params :id))
              (value (plist-get params :value))
              (items (plist-get +agent-manager--model :sessions)))
         (pcase id
           ((or "select" "open" "review" "actions")
            (let ((row (seq-find (lambda (item)
                                   (let ((buffer (plist-get item :buffer)))
                                     (and (buffer-live-p buffer)
                                          (eql (+agent-manager-flutter--entity-id buffer) value))))
                                 (+agent-manager--visible-sessions items))))
              (unless row (user-error "That session has left this view"))
              (if (equal id "open") (+agent-manager-open nil (plist-get row :buffer))
                (+agent-manager-select (plist-get row :buffer))
                (pcase id
                  ("review" (+agent-manager-review))
                  ("actions" (call-interactively #'+agent-session-menu))))))
           ("group"
            (let* ((groups (seq-group-by #'+agent-manager--group items))
                   (group (seq-find (lambda (entry) (equal (+agent-manager-flutter--group-id (car entry)) value))
                                    groups)))
              (unless group (user-error "That workspace has left this view"))
              (+agent-manager-toggle-group (car group))))
           ("view"
            (unless (member value '("sessions" "attention" "usage")) (user-error "Unknown view"))
            (+agent-manager-view (intern value)))
           ("page" (+agent-manager-next (if (equal value "next") +agent-manager-flutter--page-size
                                          (- +agent-manager-flutter--page-size))))
           (_ (if-let* ((command (assoc-default id +agent-manager-flutter--actions)))
                  (call-interactively command)
                (user-error "Unknown manager action"))))
         nil)))))

(defvar-keymap +agent-manager-flutter-mode-map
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

(defun +agent-manager-flutter--show (view project fresh origin source-agent directory target root)
  "Show the manager for VIEW with the native preview beside the Flutter view."
  (let ((buffer (get-buffer +agent-manager-buffer-name)))
    (when (and buffer (not (buffer-local-value '+agent-manager--flutter buffer)))
      (kill-buffer buffer)
      (setq buffer nil))
    (let* ((panel nil)
           (setup
            (lambda (buffer)
              (with-current-buffer buffer
                (when fresh
                  (unless (and (equal root +agent-manager--root) (equal target +agent-manager--target))
                    (setq +agent-manager--query "" +agent-manager--selected nil))
                  (setq-local +agent-manager--origin origin +agent-manager--root root
                              +agent-manager--target target +agent-manager--directory directory
                              default-directory directory)
                  (setq +agent-manager--selected
                        (or source-agent
                            (and (+agent-acp-agent-buffer-p +agent-manager--selected)
                                 (equal root (buffer-local-value '+agent-acp-session-root +agent-manager--selected))
                                 +agent-manager--selected)
                            (plist-get (car (+agent-pool-sessions root target)) :buffer))))
                (when view
                  (setq +agent-manager--view view
                        +agent-manager--scope (cond ((eq view 'attention) 'attention)
                                                   (project 'project) (t 'all)))))
              (setq panel (aaron-ui-float-show
                           buffer :key 'agent-manager :title "Agents" :kill-on-close t
                           :width '(fraction 0.72 96) :height '(fraction 0.68 30)
                           :on-hide #'+agent-manager--suspend)))))
      (if buffer (funcall setup buffer)
        (let ((flutter (aaron-ui-flutter-open
                        +agent-manager-buffer-name
                        '(("manager/state" . +agent-manager-flutter--state)
                          ("manager/action" . +agent-manager-flutter--action))
                        setup)))
          (setq buffer (emacs-flutter-session-buffer flutter))
          (with-current-buffer buffer
            (use-local-map (make-composed-keymap +agent-manager-flutter-mode-map emacs-flutter-mode-map))
            (setq-local +agent-manager--flutter flutter +agent-manager--model (list :sessions nil))
            (add-hook 'kill-buffer-hook #'+agent-manager--killed-h nil t))))
      (with-current-buffer buffer
        (add-hook '+agent-acp-changed-functions #'+agent-manager--changed-h)
        (setq +agent-manager--watching t)
        (+agent-manager-refresh))
      panel)))

(provide 'tools/agent/manager-flutter)
;;; tools/agent/manager-flutter.el ends here
