;;; views.el --- Agent presentation belongs to windows -*- lexical-binding: t; -*-

;;; Commentary:
;; One display controller over the real agent-shell buffers.  A session has
;; one process and project identity; its source, location and return point
;; belong to a window, recorded by this controller alone.

;;; Code:
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'window)
(declare-function +agent-acp-agent-buffer-p "tools/agent/acp" (&optional buffer))
(declare-function agent-shell--insert-to-shell-buffer "agent-shell" (&rest arguments))
(declare-function agent-shell-viewport--shell-buffer "agent-shell-viewport" (&optional buffer))
(defvar agent-shell-viewport--compose-snapshot)
(defvar +window-buffer-replacement)
(defvar +agent-view-replacement-windows nil)
(defvar +agent-view--legacy-windows nil)
(defvar +agent-view--legacy-timer nil)
(defvar-local +agent-view-session-buffer nil
  "Execution buffer represented by this presentation buffer.")
(defvar-local +agent-view--legacy-draft-transferred nil)

(defun +agent-view-session (buffer)
  "Return the execution buffer represented by BUFFER."
  (or (and (buffer-live-p buffer)
           (buffer-local-value '+agent-view-session-buffer buffer))
      buffer))

(defun +agent-view--window-for-session (buffer frame)
  "Find a window for BUFFER's session in FRAME."
  (seq-find (lambda (window)
              (eq (+agent-view-session (window-buffer window)) buffer))
            (window-list frame 'nomini)))

(defun +agent-view-visible-p (buffer &optional visible-only)
  "Find a window displaying BUFFER, limiting to visible frames if VISIBLE-ONLY."
  (seq-some (lambda (frame)
              (when (or (not visible-only) (eq (frame-visible-p frame) t))
                (+agent-view--window-for-session buffer frame)))
            (frame-list)))

(defun +agent-view-windows (buffer)
  "Return one primary window for each live presentation of BUFFER."
  (cl-loop for frame in (frame-list)
           append (seq-filter
                   (lambda (window)
                     (eq (+agent-view-session (window-buffer window)) buffer))
                   (window-list frame 'nomini))))

(autoload '+agent-webview-chat-open "tools/agent/chat-webview" nil t)
(declare-function +agent-webview-chat-focus-input "tools/agent/chat-webview" ())

(defun +agent-view--native-chat (buffer window)
  "Display BUFFER directly in WINDOW as the native chat fallback."
  (let ((dedicated (window-dedicated-p window))
        (record (window-parameter window '+agent-view)))
    (unwind-protect
        (progn
          (set-window-dedicated-p window nil)
          (set-window-parameter window '+agent-view-native-chat buffer)
          (set-window-buffer window buffer)
          (when (fboundp '+agent-render-native-labels)
            (+agent-render-native-labels buffer))
          (when record
            (set-window-parameter window '+agent-view
                                  (plist-put (copy-sequence record) :buffer buffer))))
      (set-window-dedicated-p window dedicated))))

(defun +agent-view-present (buffer window)
  "Mount BUFFER's conversation in WINDOW and return that window."
  (let ((previous (window-buffer window)))
    (if (and (display-graphic-p (window-frame window))
             (condition-case err
                 (+agent-webview-chat-open buffer window)
               (error
                (message "Agent Shell WebView unavailable: %s" (error-message-string err))
                nil)))
        (set-window-parameter window '+agent-view-native-chat nil)
      (+agent-view--native-chat buffer window))
    (when (and (buffer-live-p previous)
               (not (eq previous buffer))
               (eq (+agent-view--legacy-shell previous) buffer))
      (condition-case err
          (+agent-view--transfer-legacy-draft previous buffer)
        (error (display-warning 'agent-shell (error-message-string err))))))
  window)

(defun +agent-view-focus-input ()
  "Focus the current chat's input using its active renderer."
  (cond ((and (fboundp '+agent-webview-chat-focus-input)
              (+agent-webview-chat-focus-input)))
        ((+agent-acp-agent-buffer-p (window-buffer))
         (with-current-buffer (window-buffer) (goto-char (point-max))))))

(defun +agent-view--legacy-shell (buffer)
  "Find the backing session when BUFFER is a legacy shell or viewport."
  (cond ((+agent-acp-agent-buffer-p buffer) buffer)
        ((with-current-buffer buffer
           (derived-mode-p 'agent-shell-viewport-edit-mode 'agent-shell-viewport-view-mode))
         (agent-shell-viewport--shell-buffer buffer))))

(defun +agent-view--transfer-legacy-draft (view backend)
  "Move VIEW's pending compose input into BACKEND once."
  (unless (eq view backend)
    (with-current-buffer view
      (unless +agent-view--legacy-draft-transferred
        (let ((draft (if (derived-mode-p 'agent-shell-viewport-edit-mode)
                         (buffer-substring-no-properties (point-min) (point-max))
                       (map-elt agent-shell-viewport--compose-snapshot :content))))
          (when (and draft (not (string-blank-p draft)))
            (agent-shell--insert-to-shell-buffer :shell-buffer backend :text draft :no-focus t))
          (setq +agent-view--legacy-draft-transferred t))))))

(defun +agent-view--convert-legacy-windows ()
  "Honor ordinary buffer switches by mounting the conversation in the same window."
  (let ((pending +agent-view--legacy-windows))
    (setq +agent-view--legacy-windows nil +agent-view--legacy-timer nil)
    (dolist (entry pending)
      (pcase-let ((`(,window . ,previous) entry))
        (when (and (window-live-p window) (eq (window-buffer window) previous))
          (when-let* ((backend (+agent-view--legacy-shell previous)))
            (condition-case err
                (with-selected-window window
                  (+agent-view--record window previous (+agent-view-origin-window window))
                  (+agent-view-present backend window))
              (error (display-warning 'agent-shell (error-message-string err))))))))))

(defun +agent-view--window-buffer-change (frame)
  "Queue newly displayed native Agent Shell views in FRAME for conversion."
  (dolist (window (window-list frame 'nomini))
    (when (and (not (eq (window-parameter window '+agent-view-native-chat) (window-buffer window)))
               (+agent-view--legacy-shell (window-buffer window)))
      (setf (alist-get window +agent-view--legacy-windows) (window-buffer window))))
  (when (and +agent-view--legacy-windows (not (timerp +agent-view--legacy-timer)))
    ;; Mount the presentation outside redisplay.
    (setq +agent-view--legacy-timer
          (run-at-time 0 nil #'+agent-view--convert-legacy-windows))))

(defun +agent-view--replacement-deletable-p (window _frame)
  "Keep a synchronously replaced execution view through native buffer kill."
  (not (memq window +agent-view-replacement-windows)))

(declare-function +agent-acp-agent-buffer-p "tools/agent/acp" (buffer))
(declare-function +agent-acp--install-workspace-tabs "tools/agent/acp" (buffer))
(declare-function +portal-popup-display-buffer "term/portal/popup" (buffer))
(declare-function +portal-popup-hide-buffer "term/portal/popup" (buffer))
(declare-function +portal/hide-popup "term/portal/popup" ())
(declare-function +window--repair-after-close "ui/windows/config"
                  (window closing previous &optional directory listing))

(defun +agent-view-parent-frame (&optional frame)
  "Resolve FRAME to its ordinary parent, never a child-frame dock."
  (let ((frame (or frame (selected-frame))))
    (while (frame-parent frame) (setq frame (frame-parent frame)))
    frame))

(defun +agent-view--agent-window-p (window)
  (and (window-live-p window)
       (or (+agent-acp-agent-buffer-p (+agent-view-session (window-buffer window)))
           (+agent-view--legacy-shell (window-buffer window)))
       (not (window-parameter window 'aaron-ui-preview))))

(defun +agent-view--editor-window-p (window frame)
  (and (window-live-p window) (eq (window-frame window) frame)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (+agent-acp-agent-buffer-p (+agent-view-session (window-buffer window))))))

(defun +agent-view--editor-window (frame)
  "Return FRAME's most recently used editor without displaying anything."
  (car (sort (seq-filter (lambda (window) (+agent-view--editor-window-p window frame))
                         (window-list frame 'nomini))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun +agent-view-origin-window (&optional window)
  "Resolve WINDOW's source in its own frame; never use another session's past."
  (let* ((window (or window (selected-window)))
         (frame (+agent-view-parent-frame (window-frame window)))
         (record (window-parameter window '+agent-view))
         (origin (and (eq (window-buffer window) (plist-get record :buffer))
                      (plist-get record :origin))))
    (cond ((+agent-view--editor-window-p origin frame) origin)
          ((+agent-view--editor-window-p window frame) window)
          (t (+agent-view--editor-window frame)))))

(defun +agent-view--managed-p (window)
  "A current agent view, rather than a stale tag on a new editing buffer."
  (and (+agent-view--agent-window-p window)
       (or (window-parameter window 'agent-workspace)
           (window-parameter window '+portal-popup)
           (let ((record (window-parameter window '+agent-view)))
             (and (eq (window-buffer window) (plist-get record :buffer))
                  (plist-get record :agent-kind))))))

(defun +agent-view--kind (window)
  (cond ((window-parameter window '+portal-popup) 'popup)
        ((window-parameter window 'agent-workspace) 'dock)
        (t 'embedded)))

(defun +agent-view--record (window buffer origin &optional previous)
  "Record BUFFER's presentation in WINDOW, retaining its non-agent source."
  (let* ((old (window-parameter window '+agent-view))
         (old-valid (and (eq (window-buffer window) (plist-get old :buffer)) old))
         (source (or origin (plist-get old-valid :origin)))
         (previous (or previous (plist-get old-valid :previous))))
    (set-window-parameter window '+agent-view
                          (list :buffer buffer :origin source :previous previous
                                :agent-kind (+agent-view--kind window)))))

(defun +agent-view--previous (window)
  "Capture a non-agent buffer in WINDOW before an explicit embedded display."
  (let ((buffer (window-buffer window)))
    (unless (+agent-acp-agent-buffer-p (+agent-view-session buffer))
      (list buffer (window-point window) (window-start window)))))

(defun +agent-view-embed (buffer window)
  "Explicitly display BUFFER in WINDOW and remember its previous editor."
  (unless (window-live-p window) (user-error "The requested agent window was closed"))
  (let ((previous (+agent-view--previous window))
        (origin (+agent-view-origin-window window)))
    (+agent-view--record window buffer origin previous)
    (select-frame-set-input-focus (window-frame window))
    (select-window window)
    (+agent-view-present buffer window)))

(defun +agent-view--new-dock (buffer frame)
  "Allocate a free right-hand slot without replacing an existing side view."
  (let ((used (mapcar (lambda (window) (window-parameter window 'window-slot))
                      (seq-filter (lambda (window) (eq (window-parameter window 'window-side) 'right))
                                  (window-list frame 'nomini))))
        (slot 0))
    (while (memq slot used) (cl-incf slot))
    (with-selected-frame frame
      (display-buffer-in-side-window
       buffer `((side . right) (slot . ,slot) (window-width . 0.42)
                (window-parameters . ((agent-workspace . t))))))))

(defvar +agent-view-request nil
  "Dynamically scoped presentation for an explicit physical replacement.
It expires with the restart/resume command and never becomes buffer ownership.")

(defun +agent-view-exit-preview ()
  "Leave a temporary preview before an explicit conversation operation."
  (when-let* ((hide (window-parameter (selected-window) 'aaron-ui-preview-hide-function)))
    (funcall hide)))

(defun +agent-view-capture (buffer)
  "Capture BUFFER's current-frame view for a synchronous physical replacement."
  (when-let* ((window (if (eq (+agent-view-session (window-buffer (selected-window))) buffer)
                         (selected-window)
                       (+agent-view--window-for-session buffer (selected-frame)))))
    (unless (window-parameter window 'aaron-ui-preview)
      (list :window window :frame (window-frame window) :kind (+agent-view--kind window)
            :record (copy-sequence (window-parameter window '+agent-view))
            :origin (+agent-view-origin-window window)))))

(defun +agent-view--place (buffer)
  "Show BUFFER in the current view, a local view, or a new local dock.
A buffer's former popup membership never overrides the active chat window.
User-created agent splits and windows in other frames are left alone."
  ;; An action from any preview session transfers to its parent's controller.
  (+agent-view-exit-preview)
  (let* ((request +agent-view-request)
         (selected (selected-window))
         (frame (if (frame-live-p (plist-get request :frame)) (plist-get request :frame)
                  (+agent-view-parent-frame (window-frame selected))))
         (origin (or (plist-get request :origin) (+agent-view-origin-window selected)))
         (previous (plist-get (plist-get request :record) :previous))
         (custom (buffer-local-value '+agent-acp-display-buffer-function buffer))
         (popup-preference (eq custom #'+portal-popup-display-buffer))
         ;; Pre-controller here/move-out sessions stored a closure over their
         ;; old window.  It is a stale placement, not a domain frame contract.
         (special (and custom (not popup-preference)
                       (or (symbolp custom)
                           (not (memq (buffer-local-value '+agent-acp-session-origin buffer)
                                      '(manual popup here))))))
         (window
          (or (and (window-live-p (plist-get request :window)) (plist-get request :window))
              (and (not request) (eq (window-frame selected) frame)
                   (+agent-view--agent-window-p selected)
                   (eq (+agent-view-session (window-buffer selected)) buffer) selected)
              (seq-find (lambda (candidate)
                          (and (+agent-view--agent-window-p candidate)
                               (eq (+agent-view-session (window-buffer candidate)) buffer)))
                        (window-list frame 'nomini))
              (and (not request) (eq (window-frame selected) frame)
                   (+agent-view--agent-window-p selected) selected)
              (and (not request)
                   (car (sort (seq-filter #'+agent-view--managed-p (window-list frame 'nomini))
                              (lambda (a b) (> (window-use-time a) (window-use-time b)))))))))
    (cond
     ;; Explicit domain intervention displays retain their own frame contract.
     (special
      (let* ((result (funcall custom buffer))
             (window (cond ((window-live-p result) result)
                           ((eq (+agent-view-session (window-buffer)) buffer) (selected-window))
                           (t (+agent-view-visible-p buffer)))))
        (when window
          (+agent-view--record window (window-buffer window) origin)
          window)))
     ((or (eq (plist-get request :kind) 'popup)
          (and window (window-parameter window '+portal-popup)))
      (let ((previous (or previous (and window (+agent-view--previous window)))))
        (select-frame-set-input-focus frame)
        (when (window-live-p window) (select-window window))
        (+portal-popup-display-buffer buffer)
        (setq window (selected-window))
        (+agent-view--record window (window-buffer window) origin previous)
        (select-window window)
        window))
     (window
      (let ((previous (or previous (+agent-view--previous window))))
        (+agent-view--record window buffer origin previous)
        (set-window-dedicated-p window nil)
        (when (window-parameter window 'agent-workspace)
          (set-window-parameter window 'agent-workspace-root
                                (buffer-local-value '+agent-acp-session-root buffer)))
        (select-frame-set-input-focus frame)
        (select-window window)
        window))
     ((and popup-preference (not request))
      (select-frame frame)
      (+portal-popup-display-buffer buffer)
      (+agent-view--record (selected-window) (window-buffer) origin)
      (selected-window))
     (t
      (let ((window (+agent-view--new-dock buffer frame)))
        (set-window-parameter window 'agent-workspace-root
                              (buffer-local-value '+agent-acp-session-root buffer))
        (+agent-view--record window buffer origin)
        (select-frame-set-input-focus frame)
        (select-window window)
        window)))))

(defun +agent-view-show (buffer)
  "Show BUFFER's conversation using the active window's placement."
  (when-let* ((window (+agent-view--place buffer)))
    (+agent-view-present buffer window)))

(defun +agent-view--restore-editor (window record)
  "Restore WINDOW's non-agent content without resurrecting another session."
  (let* ((previous (plist-get record :previous))
         (buffer (car previous)))
    (unless (and (buffer-live-p buffer)
                 (not (+agent-acp-agent-buffer-p (+agent-view-session buffer)))
                 (not (+agent-view--legacy-shell buffer)))
      (setq previous
            (seq-find (lambda (entry)
                        (and (buffer-live-p (car entry))
                             (not (+agent-acp-agent-buffer-p (+agent-view-session (car entry))))
                             (not (+agent-view--legacy-shell (car entry)))
                             (not (string-prefix-p " " (buffer-name (car entry))))))
                      (window-prev-buffers window))
            buffer (car previous))
      (when previous
        (setq previous (list buffer (nth 2 previous) (nth 1 previous)))))
    (if buffer
        (progn
          (set-window-dedicated-p window nil)
          (set-window-buffer window buffer)
          (when (integer-or-marker-p (cadr previous)) (set-window-point window (cadr previous)))
          (when (integer-or-marker-p (caddr previous)) (set-window-start window (caddr previous) t)))
      ;; A user-created view may have no source history at all.  The shared
      ;; window layer owns the final project/dashboard fallback (C10).
      (if (not (eq window (window-main-window (window-frame window))))
          (delete-window window)
        (let* ((closing (window-buffer window))
               (directory (buffer-local-value 'default-directory closing)))
          (set-window-buffer window (get-buffer-create "*scratch*"))
          (if (fboundp '+window--repair-after-close)
              (+window--repair-after-close window closing nil directory)
            (with-selected-window window (dired directory))))))))

(defun +agent-view-hide (buffer)
  "Hide BUFFER's local view; hiding a background view never changes focus."
  (let* ((selected (selected-window))
         (frame (window-frame selected))
         (current (if (eq (+agent-view-session (window-buffer selected)) buffer) selected
                    (+agent-view--window-for-session buffer frame)))
         (foreground (eq selected current))
         (window current))
    (when (window-live-p window)
      (if-let* ((hide (window-parameter window 'aaron-ui-preview-hide-function)))
          (when foreground (funcall hide))
        (let* ((record (window-parameter window '+agent-view))
               (origin (+agent-view-origin-window window))
               (presentation (window-buffer window))
               (kind (+agent-view--kind window)))
          (set-window-parameter window '+agent-view nil)
          (pcase kind
            ('popup (+portal-popup-hide-buffer buffer))
            ('dock (delete-window window))
            (_ (+agent-view--restore-editor window record)))
          (when (and foreground (window-live-p origin) (not (eq origin window)))
            (select-frame-set-input-focus (window-frame origin))
            (select-window origin))
          (when (and (buffer-live-p presentation)
                     (buffer-local-value '+agent-view-session-buffer presentation)
                     (not (with-current-buffer presentation
                            (derived-mode-p '+agent-webview-chat-draft-mode)))
                     (not (get-buffer-window presentation t)))
            (kill-buffer presentation)))))))

(defun +agent-view-abandon (view old-buffer)
  "Release VIEW after a failed physical replacement of OLD-BUFFER.
Only the still-owned window is repaired; an editor repurposed meanwhile is
never reclaimed by an old return record."
  (when-let* ((window (plist-get view :window))
              ((window-live-p window))
              (current (plist-get (window-parameter window '+agent-view) :buffer))
              ((or (eq (+agent-view-session current) old-buffer)
                   (eq current (plist-get (plist-get view :record) :buffer)))))
    (let ((record (plist-get view :record)))
      (set-window-parameter window '+agent-view nil)
      (save-selected-window
        (with-selected-window window
          (pcase (plist-get view :kind)
            ('popup (+portal/hide-popup))
            ('dock (delete-window window))
            (_ (+agent-view--restore-editor window record))))))))

(provide 'tools/agent/views)
;;; views.el ends here
