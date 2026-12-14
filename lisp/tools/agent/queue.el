;;; tools/agent/queue.el --- Review and edit queued prompts -*- lexical-binding: t; -*-

;;; Commentary:
;; agent-shell owns delivery of `:pending-prompts'; the runtime holds what a
;; stop or failure took out of it (C37).  This module edits both as one ordered
;; list and resumes it.  The panel owns only its selection: closing it changes
;; nothing, and it never sends a prompt without an explicit key.  See C39.

;;; Code:

(require 'seq)
(require 'aaron-ui-flutter)
(require 'tools/agent/sessions)

(declare-function emacs-flutter-deferred "emacs-flutter" (run))
(declare-function emacs-flutter-request "emacs-flutter" (session method params callback &optional timeout))
(declare-function emacs-flutter-session-buffer "emacs-flutter" (session))
(declare-function emacs-flutter-session-ready "emacs-flutter" (session))
(declare-function aaron-ui-float-show "aaron-ui-float" (buffer &rest options))
(declare-function aaron-ui-float-available-p "aaron-ui-float" ())
(declare-function aaron-ui-float-panel-for-buffer "aaron-ui-float" (buffer))
(declare-function aaron-ui-float-hide "aaron-ui-float" (&optional panel))
(declare-function agent-shell--prompt-queue-process-next "agent-shell-prompt-queue" ())
(declare-function agent-shell--prompt-queue-read "agent-shell-prompt-queue" (&rest args))
(defvar agent-shell-prompt-queue-merge)

(defconst +agent-queue-buffer-name "*Agent Queue*")

;;;; The queue as one list

(defun +agent-queue-items (buffer)
  "Return BUFFER's queued prompts in sending order, held ones first."
  (append (buffer-local-value '+agent-acp--held-prompts buffer)
          (+agent-acp-state-value buffer '(:pending-prompts))))

(defun +agent-queue--store (buffer items held)
  "Make ITEMS BUFFER's queue, the first HELD of them held."
  (with-current-buffer buffer
    (setq +agent-acp--held-prompts (seq-take items held))
    (map-put! agent-shell--state :pending-prompts (seq-drop items held))
    (+agent-acp--changed)))

(defun +agent-queue--require-index (buffer index)
  "Signal unless INDEX still names one of BUFFER's queued prompts."
  (unless (and (natnump index) (< index (length (+agent-queue-items buffer))))
    (user-error "That prompt has left the queue")))

(defun +agent-queue--ready (buffer)
  "Signal unless BUFFER's client can accept a prompt now."
  (when (buffer-local-value 'remote-buffer-disconnected-p buffer)
    (user-error "Remote target is disconnected; reconnect the session first"))
  (when (+agent-acp-client-exited-p buffer)
    (user-error "The agent process has ended; reconnect the session first"))
  (unless (eq (+agent-acp-state-value buffer '(:init-finished)) t)
    (user-error "The agent is still starting")))

(defun +agent-queue-remove (buffer index)
  "Remove the prompt at INDEX of BUFFER's queue."
  (+agent-queue--require-index buffer index)
  (let ((held (+agent-acp-held-prompt-count buffer))
        (items (+agent-queue-items buffer)))
    (+agent-queue--store buffer
                         (append (seq-take items index) (seq-drop items (1+ index)))
                         (if (< index held) (1- held) held))))

(defun +agent-queue-edit (buffer index text)
  "Replace the prompt at INDEX of BUFFER's queue with TEXT."
  (+agent-queue--require-index buffer index)
  (when (string-empty-p (string-trim text)) (user-error "The prompt is empty"))
  (let ((items (copy-sequence (+agent-queue-items buffer))))
    (setf (nth index items) text)
    (+agent-queue--store buffer items (+agent-acp-held-prompt-count buffer))))

(defun +agent-queue-move (buffer index delta)
  "Move the prompt at INDEX of BUFFER's queue by DELTA; return its new index.
Held is a property of the positions, so a prompt moved past them joins them."
  (+agent-queue--require-index buffer index)
  (let* ((items (copy-sequence (+agent-queue-items buffer)))
         (target (max 0 (min (1- (length items)) (+ index delta))))
         (prompt (nth index items)))
    (setq items (append (seq-take items index) (seq-drop items (1+ index))))
    (setq items (append (seq-take items target) (list prompt) (seq-drop items target)))
    (+agent-queue--store buffer items (+agent-acp-held-prompt-count buffer))
    target))

(defun +agent-queue-clear (buffer)
  "Remove every queued prompt of BUFFER."
  (+agent-queue--store buffer nil 0))

(defun +agent-queue-hold (buffer)
  "Hold all of BUFFER's queue until an explicit resume."
  (let ((items (+agent-queue-items buffer)))
    (+agent-queue--store buffer items (length items))))

;;;###autoload
(defun +agent-queue-resume (&optional buffer)
  "Release BUFFER's held prompts and send the queue, now or after this turn."
  (interactive)
  (let* ((buffer (+agent-acp-command-buffer buffer))
         (items (+agent-queue-items buffer)))
    (unless items (user-error "No queued prompts"))
    (+agent-queue--ready buffer)
    (+agent-queue--store buffer items 0)
    (if (+agent-acp-busy-p buffer)
        (message "Queued prompts will follow the running turn")
      (with-current-buffer buffer (agent-shell--prompt-queue-process-next)))))

(defun +agent-queue-send-now (buffer index)
  "Send the prompt at INDEX of BUFFER's queue without waiting for its turn.
A running turn receives it by steering.  An agent that cannot steer refuses:
interrupting its work is a separate, explicit decision."
  (+agent-queue--require-index buffer index)
  (+agent-queue--ready buffer)
  (when (+agent-acp-busy-p buffer)
    (unless (+agent-acp-can-steer-p buffer)
      (user-error "This agent cannot take input during a turn; stop it first"))
    (when (with-current-buffer buffer
            (or (agent-shell--permission-pending-p)
                (agent-shell-elicitation--pending-p)))
      (let ((prompt (nth index (+agent-queue-items buffer)))
            (turn (+agent-acp-state-value buffer '(:request-count))))
        (unless (y-or-n-p "Shell is pending user action (Steering may cancel work).  Steer anyway?")
          (user-error "Steering cancelled"))
        ;; ACP can drain the queue or begin another turn during confirmation.
        (unless (and (buffer-live-p buffer)
                     (eq prompt (nth index (+agent-queue-items buffer)))
                     (equal turn (+agent-acp-state-value buffer '(:request-count))))
          (user-error "The queue or active turn changed during confirmation"))
        (+agent-queue--ready buffer))))
  (let ((busy (+agent-acp-busy-p buffer))
        (items (+agent-queue-items buffer))
        (held (+agent-acp-held-prompt-count buffer))
        sent)
    ;; A synchronous failure restores the row.  A steer declined later is
    ;; held by the transport callback (C37).
    (unwind-protect
        (let ((prompt (nth index items)))
          (with-current-buffer buffer
            (if busy
                (progn
                  (+agent-queue-remove buffer index)
                  (+agent-acp-steer prompt))
              ;; This is a move to the queue head. Let the tracked request
              ;; observe the move after it has acquired its new position.
              (let ((+agent-acp-changed-functions nil))
                (+agent-queue-remove buffer index)
                (map-put! agent-shell--state :pending-prompts
                          (cons prompt (map-elt agent-shell--state :pending-prompts))))
              (let ((agent-shell-prompt-queue-merge nil))
                (agent-shell--prompt-queue-process-next))))
          (setq sent t))
      (unless sent
        (+agent-queue--store buffer items held)))))

;;;; Panel

(defvar-local +agent-queue--session nil "The agent buffer this panel shows.")
(defvar-local +agent-queue--selected 0 "Index of the selected prompt.")
(defvar-local +agent-queue--flutter nil)
(defvar-local +agent-queue--flutter-failed nil)
(defvar-local +agent-queue--revision 0)
(defvar-local +agent-queue--last-queue nil)
(defvar-local +agent-queue--last-view nil)
(defvar-local +agent-queue--origin nil)
(defconst +agent-queue--page-size 100)

(defun +agent-queue--session-live ()
  "Return the panel's session, or signal that it has ended."
  (unless (+agent-acp-agent-buffer-p +agent-queue--session)
    (user-error "This session has ended"))
  +agent-queue--session)

(defun +agent-queue--state-line (session)
  "Describe agent SESSION's execution state in one line."
  (let ((snapshot (+agent-session-snapshot session)))
    (string-join (cons (+agent-sessions--state snapshot)
                       (+agent-session-progress snapshot))
                 " · ")))

(defun +agent-queue--same-items-p (first second)
  "Whether FIRST and SECOND contain the same queued prompt objects in order."
  (and (= (length first) (length second))
       (cl-every #'eq first second)))

(defun +agent-queue--snapshot ()
  "Capture the visible queue and its revision for either renderer."
  (let* ((session (+agent-queue--session-live))
         (items (+agent-queue-items session))
         (held (+agent-acp-held-prompt-count session))
         (count (length items))
         (selected (max 0 (min +agent-queue--selected (1- count))))
         (start (* (/ selected +agent-queue--page-size) +agent-queue--page-size)))
    (pcase-let ((`(,old-session ,old-held ,old-selected ,old-items) +agent-queue--last-queue))
      (unless (and (eq session old-session) (eql held old-held) (eql selected old-selected)
                   (+agent-queue--same-items-p items old-items))
        (setq +agent-queue--last-queue (list session held selected (copy-sequence items)))
        (cl-incf +agent-queue--revision)))
    (setq +agent-queue--selected selected)
    (list :items (vconcat (mapcar #'+agent-queue--preview
                                 (seq-take (nthcdr start items) +agent-queue--page-size)))
          :count count :start start :selected selected :held held
          :revision +agent-queue--revision :title (+agent-acp--tab-label session)
          :state (+agent-queue--state-line session)
          :colors (aaron-ui-colors '((background . bg-base) (panel . bg-panel)
                                    (text . fg-main) (muted . fg-muted) (accent . accent-blue)
                                    (selection . bg-surface-strong) (warning . accent-yellow))))))

(defun +agent-queue--preview (prompt)
  "Return the bounded single-line preview of PROMPT."
  (let* ((limit 180)
         (truncated (> (length prompt) limit))
         (text (if truncated (substring prompt 0 limit) prompt)))
    (concat (replace-regexp-in-string "[ \t\n]+" " " text) (and truncated "…"))))

(defun +agent-queue-refresh ()
  "Redraw the panel from the session's real queue."
  (interactive)
  (when (+agent-acp-agent-buffer-p +agent-queue--session)
    (let ((snapshot (+agent-queue--snapshot)))
      (if +agent-queue--flutter
          (when (and (emacs-flutter-session-ready +agent-queue--flutter)
                     (not (equal snapshot +agent-queue--last-view)))
            (setq +agent-queue--last-view snapshot)
            (let ((buffer (current-buffer)))
              (emacs-flutter-request
               +agent-queue--flutter "queue/update" snapshot
               (lambda (_ error)
                 (when (and error (buffer-live-p buffer))
                   (with-current-buffer buffer
                     (when (eq snapshot +agent-queue--last-view)
                       (setq +agent-queue--last-view nil))))))))
        (+agent-queue--render-text snapshot)))))

(defun +agent-queue--changed-h (source)
  "Follow changes to the shown session while the panel is on screen."
  (when-let* ((panel (get-buffer +agent-queue-buffer-name)))
    (with-current-buffer panel
      (cond ((not (get-buffer-window panel 'visible)) (+agent-queue--suspend))
            ((not (buffer-live-p +agent-queue--session)) (+agent-queue-hide))
            ((eq source +agent-queue--session) (+agent-queue-refresh))))))

(defun +agent-queue--suspend (&optional _panel)
  "Release the panel's event subscription; the queue is unaffected."
  (remove-hook '+agent-acp-changed-functions #'+agent-queue--changed-h)
  (remove-hook 'after-load-theme-hook #'+agent-queue--theme-changed))

(defun +agent-queue--theme-changed (&rest _)
  (when-let* ((buffer (get-buffer +agent-queue-buffer-name)))
    (with-current-buffer buffer (+agent-queue-refresh))))

(defun +agent-queue--watch ()
  (add-hook '+agent-acp-changed-functions #'+agent-queue--changed-h)
  (add-hook 'after-load-theme-hook #'+agent-queue--theme-changed))

(defun +agent-queue-hide ()
  "Close the panel and return to where it was opened."
  (interactive)
  (let ((origin +agent-queue--origin) (buffer (current-buffer)))
    (+agent-queue--suspend)
    (if-let* (((featurep 'aaron-ui-float))
              (panel (aaron-ui-float-panel-for-buffer buffer)))
        (aaron-ui-float-hide panel)
      (when-let* ((window (get-buffer-window buffer 'visible)))
        (quit-window nil window)))
    (when (and (window-live-p origin) (frame-visible-p (window-frame origin)))
      (select-window origin))))

(defun +agent-queue--session-killed ()
  "Release the queue panel if its source session is being killed."
  (let ((session (current-buffer)))
    (when-let* ((panel (get-buffer +agent-queue-buffer-name))
                ((eq session (buffer-local-value '+agent-queue--session panel))))
      (kill-buffer panel))))

(defun +agent-queue-next (&optional count)
  "Select the COUNTth next prompt."
  (interactive "p")
  (let ((length (length (+agent-queue-items (+agent-queue--session-live)))))
    (when (> length 0)
      (setq +agent-queue--selected (mod (+ +agent-queue--selected (or count 1)) length))
      (+agent-queue-refresh))))

(defun +agent-queue-previous () "Select the previous prompt." (interactive) (+agent-queue-next -1))

(defun +agent-queue--page (delta)
  "Select the first prompt of the page DELTA pages away."
  (let* ((count (length (+agent-queue-items (+agent-queue--session-live))))
         (page (/ +agent-queue--selected +agent-queue--page-size))
         (last (/ (max 0 (1- count)) +agent-queue--page-size)))
    (setq +agent-queue--selected (* (max 0 (min last (+ page delta))) +agent-queue--page-size))
    (+agent-queue-refresh)))

(defun +agent-queue-next-page () "Select the next page." (interactive) (+agent-queue--page 1))
(defun +agent-queue-previous-page () "Select the previous page." (interactive) (+agent-queue--page -1))

(defun +agent-queue-edit-selected ()
  "Edit the selected prompt in the minibuffer."
  (interactive)
  (let* ((session (+agent-queue--session-live))
         (index +agent-queue--selected)
         (items (copy-sequence (+agent-queue-items session)))
         (old (progn (+agent-queue--require-index session index) (nth index items)))
         (text (with-current-buffer session
                 (agent-shell--prompt-queue-read :initial old))))
    (unless (+agent-queue--same-items-p items (+agent-queue-items session))
      (user-error "That prompt changed while you were editing it"))
    (+agent-queue-edit session index text)
    (+agent-queue-refresh)))

(defun +agent-queue-remove-selected ()
  "Remove the selected prompt."
  (interactive)
  (+agent-queue-remove (+agent-queue--session-live) +agent-queue--selected)
  (+agent-queue-refresh))

(defun +agent-queue--move-selected (delta)
  "Move the selected prompt by DELTA and keep it selected."
  (setq +agent-queue--selected
        (+agent-queue-move (+agent-queue--session-live) +agent-queue--selected delta))
  (+agent-queue-refresh))

(defun +agent-queue-move-down () "Send the selected prompt later." (interactive) (+agent-queue--move-selected 1))
(defun +agent-queue-move-up () "Send the selected prompt earlier." (interactive) (+agent-queue--move-selected -1))

(defun +agent-queue-send-selected ()
  "Send the selected prompt now."
  (interactive)
  (let ((buffer (+agent-queue--session-live)))
    ;; An agent that cannot steer keeps the prompt queued for the next turn;
    ;; that is the expected outcome, not an error to report.
    (if (and (+agent-acp-busy-p buffer) (not (+agent-acp-can-steer-p buffer)))
        (message "This agent cannot take input mid-turn; the prompt stays queued for the next turn (stop the turn to send it now)")
      (+agent-queue-send-now buffer +agent-queue--selected)))
  (+agent-queue-refresh))

(defun +agent-queue-hold-all ()
  "Hold the whole queue."
  (interactive)
  (+agent-queue-hold (+agent-queue--session-live))
  (+agent-queue-refresh))

(defun +agent-queue-resume-all ()
  "Resume the whole queue."
  (interactive)
  (+agent-queue-resume (+agent-queue--session-live))
  (+agent-queue-refresh))

(defun +agent-queue-clear-all ()
  "Remove the whole queue, after asking."
  (interactive)
  (let* ((session (+agent-queue--session-live))
         (items (copy-sequence (+agent-queue-items session)))
         (count (length items)))
    (when (and (> count 0)
               (y-or-n-p (format "Remove all %d queued prompts? " count)))
      (unless (+agent-queue--same-items-p items (+agent-queue-items session))
        (user-error "The queue changed. Review it before removing the prompts"))
      (+agent-queue-clear session)
      (+agent-queue-refresh))))

(defun +agent-queue--hint (held count)
  "Say what will happen to COUNT prompts, HELD of them held."
  (cond ((zerop count) "Nothing is queued.")
        ((> held 0) "Held after a stop or failure. r resumes them.")
        (t "Sent when the running turn ends normally.")))

(defvar-keymap +agent-queue-mode-map
  :parent special-mode-map
  "j" #'+agent-queue-next
  "k" #'+agent-queue-previous
  "<down>" #'+agent-queue-next
  "<up>" #'+agent-queue-previous
  "<next>" #'+agent-queue-next-page
  "<prior>" #'+agent-queue-previous-page
  "e" #'+agent-queue-edit-selected
  "d" #'+agent-queue-remove-selected
  "J" #'+agent-queue-move-down
  "K" #'+agent-queue-move-up
  "s" #'+agent-queue-send-selected
  "r" #'+agent-queue-resume-all
  "h" #'+agent-queue-hold-all
  "x" #'+agent-queue-clear-all
  "g" #'+agent-queue-refresh
  "q" #'+agent-queue-hide
  "<escape>" #'+agent-queue-hide)

(define-derived-mode +agent-queue-mode special-mode "Agent Queue"
  "Review the selected agent's pending prompts."
  (setq-local truncate-lines t)
  (add-hook 'kill-buffer-hook #'+agent-queue--suspend nil t))

(with-eval-after-load 'evil
  (evil-set-initial-state '+agent-queue-mode 'emacs))

(defun +agent-queue--render-text (snapshot)
  "Show SNAPSHOT in the native queue view."
  (let ((inhibit-read-only t)
        (items (plist-get snapshot :items))
        (count (plist-get snapshot :count))
        (start (plist-get snapshot :start))
        (held (plist-get snapshot :held))
        (selected (plist-get snapshot :selected))
        (selected-start (point-min)))
    (erase-buffer)
    (insert (propertize "Message queue\n" 'face 'bold)
            (plist-get snapshot :title) "\n"
            (plist-get snapshot :state) "\n\n"
            (format "%d pending · %d held\n" count held)
            (+agent-queue--hint held count) "\n\n")
    (dotimes (row (length items))
      (let ((index (+ start row)))
        (when (= index selected) (setq selected-start (point)))
        (insert (propertize (format "%2d %s %s\n" (1+ index) (if (< index held) "held" "    ")
                                    (aref items row))
                            'face (if (= index selected) 'highlight 'default)))))
    (when (> count (length items))
      (insert (format "\nShowing %d–%d of %d · PageUp/PageDown\n"
                      (1+ start) (+ start (length items)) count)))
    (insert "\ne edit · d remove · J/K order · s send now · r resume · h hold · q close")
    (goto-char selected-start)
    (dolist (window (get-buffer-window-list (current-buffer) nil 'visible))
      (set-window-point window selected-start))))

(defun +agent-queue--flutter-state (flutter _params)
  "Return the current queue in FLUTTER's buffer."
  (with-current-buffer (emacs-flutter-session-buffer flutter)
    (+agent-queue--snapshot)))

(defconst +agent-queue--actions
  '(("edit" . +agent-queue-edit-selected) ("remove" . +agent-queue-remove-selected)
    ("up" . +agent-queue-move-up) ("down" . +agent-queue-move-down)
    ("send" . +agent-queue-send-selected) ("hold" . +agent-queue-hold-all)
    ("resume" . +agent-queue-resume-all) ("clear" . +agent-queue-clear-all)
    ("next-page" . +agent-queue-next-page) ("previous-page" . +agent-queue-previous-page)))

(defun +agent-queue--flutter-action (flutter params)
  "Validate and run a queue action from FLUTTER."
  (emacs-flutter-deferred
   (lambda ()
     (with-current-buffer (emacs-flutter-session-buffer flutter)
       (let ((id (plist-get params :id))
             (index (plist-get params :index)))
         (if (equal id "close")
             (+agent-queue-hide)
           (unless (eql (plist-get (+agent-queue--snapshot) :revision) (plist-get params :revision))
             (+agent-queue-refresh)
             (user-error "The queue changed. Choose the prompt again"))
           (when (member id '("select" "edit" "remove" "up" "down" "send"))
             (+agent-queue--require-index (+agent-queue--session-live) index)
             (setq +agent-queue--selected index))
           (if (equal id "select")
               (+agent-queue-refresh)
             (if-let* ((command (assoc-default id +agent-queue--actions)))
                 (funcall command)
               (user-error "Unknown queue action"))))
         nil)))))

(defun +agent-queue--show (buffer)
  "Display queue BUFFER in a child frame or a normal window."
  (if (and (display-graphic-p) (require 'aaron-ui-float nil t) (aaron-ui-float-available-p))
      (aaron-ui-float-show buffer :key 'agent-queue :title "Agent queue"
                           :width '(fraction 0.55 70) :height '(fraction 0.48 22)
                           :kill-on-close t :on-hide #'+agent-queue--suspend)
    (pop-to-buffer buffer)))

(defun +agent-queue--initialize (session origin)
  "Point the current panel at SESSION and remember the ORIGIN window."
  (when (and (window-live-p origin) (not (eq (window-buffer origin) (current-buffer))))
    (setq-local +agent-queue--origin origin))
  (setq-local +agent-queue--session session
              +agent-queue--selected 0
              default-directory (buffer-local-value 'default-directory session))
  (with-current-buffer session
    (add-hook 'kill-buffer-hook #'+agent-queue--session-killed nil t)))

(defun +agent-queue--flutter-exit (flutter _status)
  "Keep the queue usable in its text view after FLUTTER exits."
  (let ((buffer (emacs-flutter-session-buffer flutter)))
    (with-current-buffer buffer
      (when (+agent-acp-agent-buffer-p +agent-queue--session)
        (let ((session +agent-queue--session)
              (origin +agent-queue--origin)
              (selected +agent-queue--selected)
              (focused (eq (window-buffer (selected-window)) buffer))
              (visible (get-buffer-window buffer 'visible)))
          (+agent-queue-mode)
          (+agent-queue--initialize session origin)
          (setq +agent-queue--flutter-failed t
                +agent-queue--selected selected)
          (+agent-queue-refresh)
          (when visible
            (let ((prior (selected-window)))
              (when (and (window-live-p origin) (frame-visible-p (window-frame origin)))
                (select-window origin))
              (+agent-queue--show buffer)
              (when (and (not focused) (window-live-p prior) (frame-visible-p (window-frame prior)))
                (select-frame-set-input-focus (window-frame prior))
                (select-window prior)))
            (+agent-queue--watch))
          t)))))

(defun +agent-queue--open-flutter (session origin)
  "Open a new Flutter queue for SESSION from ORIGIN."
  (let* ((flutter (aaron-ui-flutter-open
                   +agent-queue-buffer-name
                   '(("queue/state" . +agent-queue--flutter-state)
                     ("queue/action" . +agent-queue--flutter-action))
                   (lambda (buffer)
                     (with-current-buffer buffer
                       (+agent-queue--initialize session origin)
                       (use-local-map
                        (make-composed-keymap (list +agent-queue-mode-map (current-local-map))))
                       (add-hook 'kill-buffer-hook #'+agent-queue--suspend nil t))
                     (+agent-queue--show buffer))
                   #'+agent-queue--flutter-exit))
         (buffer (emacs-flutter-session-buffer flutter)))
    (with-current-buffer buffer
      (unless +agent-queue--flutter-failed
        (setq-local +agent-queue--flutter flutter)))
    buffer))

(defun +agent-queue--open-existing (buffer session origin &optional failed)
  "Use BUFFER for SESSION or create a native panel if BUFFER is nil."
  (let ((buffer (or buffer (get-buffer-create +agent-queue-buffer-name))))
    (with-current-buffer buffer
      (unless (or +agent-queue--flutter (derived-mode-p '+agent-queue-mode))
        (+agent-queue-mode))
      (when failed (setq +agent-queue--flutter-failed t))
      (+agent-queue--initialize session origin)
      (+agent-queue-refresh))
    (+agent-queue--show buffer)
    buffer))

;;;###autoload
(defun +agent/queue (&optional session)
  "Manage the queued prompts of agent SESSION."
  (interactive)
  (let* ((session (+agent-acp-command-buffer session))
         (origin (selected-window))
         (buffer (get-buffer +agent-queue-buffer-name))
         (flutter (and (not (and buffer (buffer-local-value '+agent-queue--flutter-failed buffer)))
                       (aaron-ui-flutter-available-p))))
    (when (and buffer
               (not (eq (not (null flutter))
                        (not (null (buffer-local-value '+agent-queue--flutter buffer))))))
      (kill-buffer buffer)
      (setq buffer nil))
    (setq buffer
          (if (and flutter (null buffer))
              (condition-case err
                  (+agent-queue--open-flutter session origin)
                (error
                 (message "Flutter queue: %s" (error-message-string err))
                 (+agent-queue--open-existing nil session origin t)))
            (+agent-queue--open-existing buffer session origin)))
    (+agent-queue--watch)
    buffer))

(provide 'tools/agent/queue)
;;; tools/agent/queue.el ends here
