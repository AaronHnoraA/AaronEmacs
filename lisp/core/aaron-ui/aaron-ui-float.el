;;; aaron-ui-float.el --- Floating Aaron UI surfaces -*- lexical-binding: t; -*-

;;; Commentary:
;; A child-frame host for ordinary buffers and ETAF Views.  The host owns only
;; display, chrome and focus; callers own the content and decide whether close
;; kills their buffer.  Hidden surfaces keep their content and session alive.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'aaron-ui)

(defvar etaf-pip-frame-backend)

(cl-defstruct (aaron-ui-float--panel (:constructor aaron-ui-float--make))
  buffer frame parent key title width height owned kill-on-close on-close
  on-hide actions green-left green-right green-help
  header-before position size expanded normal-size preview-window
  (focusable t) (chrome t) (fringe-width 0))

(defvar aaron-ui-float--panels nil "Live Aaron UI floating surfaces.")
(defvar-local aaron-ui-float--current nil "Floating host of this buffer.")

(defvar aaron-ui-float-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'aaron-ui-float-close)
    (define-key map (kbd "<escape>") #'aaron-ui-float-hide)
    (define-key map (kbd "M-w") #'aaron-ui-float-hide)
    (define-key map (kbd "C-c C-=") #'aaron-ui-float-toggle-size)
    map)
  "Keys for ETAF Views owned by the floating host.")

(define-minor-mode aaron-ui-float-view-mode
  "Provide close and hide keys in an Aaron UI ETAF floating View."
  :init-value nil :lighter nil :keymap aaron-ui-float-view-mode-map)

(defun aaron-ui-float-live-p (panel)
  "Return non-nil when PANEL still owns a live buffer."
  (and (aaron-ui-float--panel-p panel)
       (memq panel aaron-ui-float--panels)
       (buffer-live-p (aaron-ui-float--panel-buffer panel))))

(defun aaron-ui-float-panel-frame (panel)
  "Return PANEL's live child frame, or nil."
  (when (aaron-ui-float-live-p panel)
    (let ((frame (aaron-ui-float--panel-frame panel)))
      (and (frame-live-p frame) frame))))

(defun aaron-ui-float-visible-p (panel)
  "Return non-nil when PANEL's child frame is visible."
  (when-let* ((frame (aaron-ui-float-panel-frame panel)))
    (frame-visible-p frame)))

(defun aaron-ui-float-reopen (panel)
  "Show an existing PANEL again and focus it without replacing its content."
  (when (aaron-ui-float-live-p panel)
    (aaron-ui-float-show (aaron-ui-float--panel-buffer panel))))

(defun aaron-ui-float-panel-for-buffer (buffer)
  "Return the floating host of BUFFER, if any."
  (when (buffer-live-p buffer)
    (let ((panel (buffer-local-value 'aaron-ui-float--current buffer)))
      (and (aaron-ui-float-live-p panel) panel))))

(defun aaron-ui-float--parent (frame)
  "Return the ordinary parent frame of FRAME."
  (while (frame-parent frame)
    (setq frame (frame-parent frame)))
  frame)

(defun aaron-ui-float-available-p ()
  "Whether the selected frame can host a graphical Aaron floating surface."
  (and (not noninteractive) (not emacs-basic-display) (display-graphic-p)
       (not (eq (frame-parameter nil 'minibuffer) 'only))))

(defun aaron-ui-float--park-frame (panel)
  "Return PANEL's graphical child frame to ETAF's shared pool."
  (when-let* ((frame (aaron-ui-float--panel-frame panel))
              ((frame-live-p frame)))
    (let ((parent (aaron-ui-float--panel-parent panel)))
      (when (eq frame (selected-frame))
        (aaron-ui-float--focus-parent panel))
      (when (funcall (plist-get etaf-pip-frame-backend :park) frame parent nil)
        (let ((window (frame-root-window frame)))
          (set-window-prev-buffers window nil)
          (set-window-next-buffers window nil))))
    (setf (aaron-ui-float--panel-frame panel) nil)))

(defun aaron-ui-float--show-frame (panel parent width height)
  "Show PANEL with the shared ETAF child-frame host on PARENT."
  (require 'etaf-posframe)
  (let ((frame (aaron-ui-float-panel-frame panel))
        (buffer (aaron-ui-float--panel-buffer panel)))
    (unless frame
      (let* ((pixel-width (* width (frame-char-width parent)))
             (pixel-height (* height (frame-char-height parent)))
             (position (aaron-ui-float--panel-position panel))
             (geo (list :frame-px-w pixel-width :frame-px-h pixel-height
                        :left (or (car-safe position)
                                  (max 0 (/ (- (frame-pixel-width parent) pixel-width) 2)))
                        :top (or (cdr-safe position)
                                 (max 0 (/ (- (frame-pixel-height parent) pixel-height) 2))))))
        (setq frame (funcall (plist-get etaf-pip-frame-backend :acquire)
                             parent geo (aaron-ui-color 'bg-base) (aaron-ui-color 'fg-main)))
        (unless (frame-live-p frame) (error "ETAF did not return a live child frame"))
        (setf (aaron-ui-float--panel-frame panel) frame
              (aaron-ui-float--panel-parent panel) parent)
        (let ((window (frame-root-window frame)))
          (set-window-dedicated-p window nil)
          (set-window-parameter window 'header-line-format
                                (unless (aaron-ui-float--panel-chrome panel) 'none))
          (set-window-parameter window 'mode-line-format 'none)
          (set-window-buffer window buffer)
          (set-window-fringes window (aaron-ui-float--panel-fringe-width panel)
                              (aaron-ui-float--panel-fringe-width panel))
          (set-window-dedicated-p window t)
          (set-window-point window (with-current-buffer buffer (point)))))
      (set-frame-parameter frame 'no-accept-focus (not (aaron-ui-float--panel-focusable panel)))
      (set-frame-parameter frame 'cursor-type (unless (aaron-ui-float--panel-owned panel) 'bar))
      (funcall (plist-get etaf-pip-frame-backend :paint-border)
               frame (aaron-ui-color 'border-subtle)))
    (unless (frame-visible-p frame) (make-frame-visible frame))
    (aaron-ui-float--refit panel)
    (when (aaron-ui-float--panel-focusable panel)
      (select-frame frame)
      (funcall (plist-get etaf-pip-frame-backend :focus) frame))
    frame))

(defun aaron-ui-float--dimension (value parent axis)
  "Convert VALUE to columns or rows of PARENT along AXIS."
  (let ((maximum (if (eq axis 'width) (frame-width parent)
                   (frame-height parent))))
    (max 4 (min (- maximum 2)
                (cond ((numberp value) (truncate value))
                      ((and (consp value) (eq (car value) 'fraction))
                       (truncate (* maximum (cadr value))))
                      (t (truncate (* maximum
                                      (if (eq axis 'width) 0.65 0.55)))))))))

(defun aaron-ui-float--button (label help action &optional color right-action)
  "Return a clickable LABEL with HELP, ACTION, COLOR and RIGHT-ACTION."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1]
                (lambda (_event) (interactive "e") (funcall action)))
    (define-key map [header-line down-mouse-1] #'ignore)
    (when right-action
      (define-key map [header-line mouse-3]
                  (lambda (_event) (interactive "e") (funcall right-action)))
      (define-key map [header-line down-mouse-3] #'ignore))
    (propertize label 'keymap map 'local-map map 'mouse-face 'highlight
                'pointer 'hand 'help-echo help
                'face (and color `(:foreground ,color :weight bold)))))

(defun aaron-ui-float--header ()
  "Render the current surface's shared title bar."
  (when-let* ((panel aaron-ui-float--current))
    (let* ((title (or (aaron-ui-float--panel-title panel) "浮窗"))
           (lights
            (concat
             (aaron-ui-float--button "●" "关闭浮窗"
                                     (lambda () (aaron-ui-float-close panel))
                                     "#FF5F57")
             "  "
             (aaron-ui-float--button "●" "隐藏浮窗，保留内容"
                                     (lambda () (aaron-ui-float-hide panel))
                                     "#FEBC2E")
             "  "
             (aaron-ui-float--button "●"
                                     (or (aaron-ui-float--panel-green-help panel)
                                         "放大或恢复浮窗")
                                     (or (aaron-ui-float--panel-green-left panel)
                                         (lambda () (aaron-ui-float-toggle-size panel)))
                                     "#28C840"
                                     (aaron-ui-float--panel-green-right panel))))
           (actions
            (mapconcat (lambda (entry)
                         (aaron-ui-float--button
                          (car entry) (car entry) (cdr entry)))
                       (aaron-ui-float--panel-actions panel) "  "))
           (width (max 1 (window-total-width)))
           (space (max 1 (- width (string-width title)
                            (string-width lights) (string-width actions) 3)))
           (face `(:background ,(aaron-ui-color 'bg-panel)
                    :foreground ,(aaron-ui-color 'fg-main)
                    :weight bold :box nil :extend t)))
      (concat (propertize " " 'face face)
              lights
              (propertize (concat "  " title (make-string space ?\s)) 'face face)
              actions " "))))

(defun aaron-ui-float--remember (panel)
  "Remember PANEL's position and size before hiding it."
  (when-let* ((frame (aaron-ui-float-panel-frame panel)))
    (setf (aaron-ui-float--panel-position panel) (frame-position frame)
          (aaron-ui-float--panel-size panel)
          (cons (frame-width frame) (frame-height frame)))))

(defun aaron-ui-float--focus-parent (panel)
  "Restore input focus after PANEL loses visibility."
  (let ((parent (aaron-ui-float--panel-parent panel)))
    (when (frame-live-p parent)
      (funcall (or (and (boundp 'etaf-pip-frame-backend)
                        (plist-get etaf-pip-frame-backend :focus))
                   #'select-frame-set-input-focus)
               parent))))

(defun aaron-ui-float-content-window (panel)
  "Return the window showing PANEL's own content, independent of focus."
  (when-let* ((frame (aaron-ui-float-panel-frame panel)))
    (get-buffer-window (aaron-ui-float--panel-buffer panel) frame)))

(defun aaron-ui-float--discard-preview (panel)
  "Remove PANEL's preview window and return non-nil when it was live."
  (let ((window (aaron-ui-float--panel-preview-window panel)))
    (setf (aaron-ui-float--panel-preview-window panel) nil)
    (when (window-live-p window)
      (set-window-dedicated-p window nil)
      (delete-window window)
      t)))

(defun aaron-ui-float-clear-preview (panel)
  "Remove PANEL's temporary preview window, leaving its buffer alive."
  (when (and (aaron-ui-float-live-p panel) (aaron-ui-float--discard-preview panel))
    (aaron-ui-float--refit panel)))

(defun aaron-ui-float-preview-window (panel)
  "Return PANEL's preview window when it is live."
  (let ((window (aaron-ui-float--panel-preview-window panel)))
    (and (window-live-p window) window)))

(cl-defun aaron-ui-float-preview-buffer (panel buffer &key (sidebar-width 42) on-hide)
  "Show existing BUFFER beside PANEL's content without selecting it.
SIDEBAR-WIDTH is the content width in columns.  ON-HIDE, when supplied,
is the preview window's dismissal command.  No buffer is owned or copied."
  (unless (and (aaron-ui-float-visible-p panel) (buffer-live-p buffer))
    (user-error "Preview requires a visible panel and live buffer"))
  (let* ((content (aaron-ui-float-content-window panel))
         (existing (aaron-ui-float--panel-preview-window panel))
         (window
          (if (window-live-p existing) existing
            (let ((window-min-width 16) (ignore-window-parameters t))
              (split-window content
                            (max 24 (min sidebar-width
                                         (- (window-total-width content) 24)))
                            'right)))))
    (setf (aaron-ui-float--panel-preview-window panel) window)
    (set-window-parameter window 'aaron-ui-preview t)
    (set-window-parameter window 'aaron-ui-preview-hide-function on-hide)
    (set-window-parameter window 'no-delete-other-windows t)
    (unless (eq (window-buffer window) buffer) (set-window-buffer window buffer))
    (unless (window-live-p existing) (aaron-ui-float--refit panel))
    window))

(defun aaron-ui-float-hide (&optional panel)
  "Hide PANEL while keeping its buffer and session alive."
  (interactive)
  (let ((panel (or panel aaron-ui-float--current)))
    (when (aaron-ui-float-live-p panel)
      (aaron-ui-float--remember panel)
      (aaron-ui-float--discard-preview panel)
      (when-let* ((frame (aaron-ui-float-panel-frame panel)))
        (when (eq frame (selected-frame)) (aaron-ui-float--focus-parent panel))
        (make-frame-invisible frame t))
      (when-let* ((callback (aaron-ui-float--panel-on-hide panel)))
        (condition-case err (funcall callback panel)
          (error (message "Aaron float hide callback: %s"
                          (error-message-string err)))))
      t)))

(defun aaron-ui-float--release-buffer ()
  "Detach this buffer's floating host before a kill or major mode change."
  (when (aaron-ui-float-live-p aaron-ui-float--current)
    (aaron-ui-float-close aaron-ui-float--current t)))

(defun aaron-ui-float--delete-frame (frame)
  "Release Aaron surfaces whose child or parent FRAME is being deleted."
  (dolist (panel (copy-sequence aaron-ui-float--panels))
    (when (and (aaron-ui-float-live-p panel)
               (or (eq frame (aaron-ui-float--panel-frame panel))
                   (eq frame (aaron-ui-float--panel-parent panel))))
      (let ((child (aaron-ui-float-panel-frame panel))
            (buffer (aaron-ui-float--panel-buffer panel)))
        ;; Emacs is tearing down this frame tree.  Do not return its child
        ;; to the pool or let killing a dedicated buffer delete it recursively.
        (when child
          (dolist (window (get-buffer-window-list buffer nil child))
            (set-window-dedicated-p window nil)))
        (setf (aaron-ui-float--panel-frame panel) nil
              (aaron-ui-float--panel-parent panel) nil
              (aaron-ui-float--panel-preview-window panel) nil)
        (aaron-ui-float-close panel t)
        (when (and (aaron-ui-float--panel-owned panel) (buffer-live-p buffer))
          (kill-buffer buffer))))))

(defun aaron-ui-float-close (&optional panel no-kill)
  "Close PANEL; with NO-KILL leave its buffer alone.
An owned ETAF View is unmounted.  A caller's buffer is killed only when its
`:kill-on-close' option was supplied."
  (interactive)
  (let ((panel (or panel aaron-ui-float--current)))
    (when (aaron-ui-float-live-p panel)
      (let ((buffer (aaron-ui-float--panel-buffer panel)))
        (if (and (not no-kill)
                 (or (aaron-ui-float--panel-owned panel)
                     (aaron-ui-float--panel-kill-on-close panel)))
            ;; The kill hook finishes teardown.  If a query refuses the kill,
            ;; the panel and its buffer stay together.
            (progn (kill-buffer buffer) (not (buffer-live-p buffer)))
          (aaron-ui-float--remember panel)
          (aaron-ui-float--discard-preview panel)
          (setq aaron-ui-float--panels (delq panel aaron-ui-float--panels))
          (unless aaron-ui-float--panels
            (remove-hook 'window-size-change-functions
                         #'aaron-ui-float--window-size-changed)
            (remove-hook 'delete-frame-functions #'aaron-ui-float--delete-frame))
          (with-current-buffer buffer
            (remove-hook 'kill-buffer-hook #'aaron-ui-float--release-buffer t)
            (remove-hook 'change-major-mode-hook #'aaron-ui-float--release-buffer t)
            (aaron-ui-float-view-mode -1)
            (let ((header (aaron-ui-float--panel-header-before panel)))
              (if (car header)
                  (setq-local header-line-format (cdr header))
                (kill-local-variable 'header-line-format)))
            (kill-local-variable 'aaron-ui-float--current))
          (when (and (aaron-ui-float--panel-owned panel)
                     (fboundp 'etaf-runtime-for-buffer))
            (when-let* ((runtime (etaf-runtime-for-buffer buffer)))
              (ignore-errors (etaf-unmount runtime))))
          ;; Release EGFX before making its frame available to another View.
          (aaron-ui-float--park-frame panel)
          (when-let* ((callback (aaron-ui-float--panel-on-close panel)))
            (condition-case err (funcall callback panel)
              (error (message "Aaron float close callback: %s"
                              (error-message-string err)))))
          t)))))

(defun aaron-ui-float-toggle-size (&optional panel)
  "Expand or restore PANEL without changing the parent window layout."
  (interactive)
  (let* ((panel (or panel aaron-ui-float--current))
         (frame (aaron-ui-float-panel-frame panel))
         (parent (and frame (aaron-ui-float--panel-parent panel))))
    (when (and frame (frame-live-p parent))
      (if (aaron-ui-float--panel-expanded panel)
          (let ((size (aaron-ui-float--panel-normal-size panel)))
            (set-frame-size frame (car size) (cdr size))
            (setf (aaron-ui-float--panel-expanded panel) nil))
        (setf (aaron-ui-float--panel-normal-size panel)
              (cons (frame-width frame) (frame-height frame))
              (aaron-ui-float--panel-expanded panel) t)
        (set-frame-size frame
                        (max 4 (truncate (* (frame-width parent) 0.88)))
                        (max 4 (truncate (* (frame-height parent) 0.84)))))
      (set-frame-position
       frame
       (+ (car (frame-position parent))
          (max 0 (/ (- (frame-pixel-width parent)
                       (frame-pixel-width frame)) 2)))
       (+ (cdr (frame-position parent))
          (max 0 (/ (- (frame-pixel-height parent)
                       (frame-pixel-height frame)) 2))))
      (aaron-ui-float--refit panel)
      t)))

(defun aaron-ui-float--refit (panel)
  "Reflow an ETAF View hosted by PANEL after a frame resize."
  (when (and (aaron-ui-float-live-p panel)
             (aaron-ui-float--panel-owned panel)
             (fboundp 'etaf-runtime-for-buffer))
    (when-let* ((window (aaron-ui-float-content-window panel))
                (runtime (etaf-runtime-for-buffer
                          (aaron-ui-float--panel-buffer panel))))
      (condition-case err
          (etaf-runtime-refit runtime
                              (window-body-width window t)
                              (window-body-height window))
        (error (message "Aaron float View refit: %s"
                        (error-message-string err)))))))

(defun aaron-ui-float--window-size-changed (frame)
  "Reflow ETAF panels when FRAME changes size."
  (dolist (panel (copy-sequence aaron-ui-float--panels))
    (when (eq frame (aaron-ui-float-panel-frame panel))
      (aaron-ui-float--refit panel))))

(defun aaron-ui-float-show (buffer &rest options)
  "Display ordinary BUFFER in an Aaron UI child frame.
OPTIONS: :key, :title, :width, :height, :actions (label . function),
:green-left and :green-right override the green light's mouse actions;
:kill-on-close, :on-close, :on-hide, :owned.  Width and height are character
counts or (fraction N).  :position gives a parent-relative pixel pair.
:focusable and :chrome default to t.  :fringe-width is in pixels.
Return a panel; hidden panels can be shown again.
This GUI-only API does not change the parent frame's window layout."
  (unless (and (buffer-live-p buffer) (aaron-ui-float-available-p))
    (user-error "Aaron UI floating surfaces require a live buffer and GUI"))
  (let* ((parent (aaron-ui-float--parent (selected-frame)))
         (key (plist-get options :key))
         (previous (or (aaron-ui-float-panel-for-buffer buffer)
                       (and key
                            (cl-find-if
                             (lambda (item)
                               (equal key (aaron-ui-float--panel-key item)))
                             aaron-ui-float--panels))))
         (panel (if (and previous
                         (eq buffer (aaron-ui-float--panel-buffer previous)))
                    previous
                  (aaron-ui-float--make
                   :buffer buffer :parent parent :key key
                   :title (plist-get options :title)
                   :width (plist-get options :width)
                   :height (plist-get options :height)
                   :actions (plist-get options :actions)
                   :owned (plist-get options :owned)
                   :focusable (if (plist-member options :focusable)
                                  (plist-get options :focusable) t)
                   :chrome (if (plist-member options :chrome)
                               (plist-get options :chrome) t)
                   :fringe-width (or (plist-get options :fringe-width) 0)
                   :kill-on-close (plist-get options :kill-on-close)
                   :on-close (plist-get options :on-close)
                   :on-hide (plist-get options :on-hide)
                   :green-left (plist-get options :green-left)
                   :green-right (plist-get options :green-right)
                   :green-help (plist-get options :green-help)))))
    ;; Child frames cannot retain another invocation's parent.  Recreate only
    ;; the display frame; keep the buffer, runtime and user state alive.
    (when-let* ((old-frame (aaron-ui-float-panel-frame panel))
                ((not (eq (frame-parent old-frame) parent))))
      (aaron-ui-float--discard-preview panel)
      (aaron-ui-float--park-frame panel)
      (setf (aaron-ui-float--panel-position panel) nil
            (aaron-ui-float--panel-size panel) nil))
    (when (and previous (not (eq previous panel)))
      (unless (aaron-ui-float-close previous)
        (user-error "The existing Aaron panel declined to close")))
    (unless (memq panel aaron-ui-float--panels)
      (with-current-buffer buffer
        (setf (aaron-ui-float--panel-header-before panel)
              (cons (local-variable-p 'header-line-format) header-line-format))
        (setq-local aaron-ui-float--current panel)
        (setq-local header-line-format '(:eval (aaron-ui-float--header)))
        (when (aaron-ui-float--panel-owned panel)
          (aaron-ui-float-view-mode 1))
        (add-hook 'kill-buffer-hook #'aaron-ui-float--release-buffer nil t)
        (add-hook 'change-major-mode-hook #'aaron-ui-float--release-buffer nil t))
      (unless aaron-ui-float--panels
        (add-hook 'window-size-change-functions
                  #'aaron-ui-float--window-size-changed)
        (add-hook 'delete-frame-functions #'aaron-ui-float--delete-frame))
      (push panel aaron-ui-float--panels))
    (when (aaron-ui-float-visible-p panel)
      (aaron-ui-float--remember panel))
    (when-let* ((position (plist-get options :position)))
      (setf (aaron-ui-float--panel-position panel) position
            (aaron-ui-float--panel-size panel) nil
            (aaron-ui-float--panel-width panel) (plist-get options :width)
            (aaron-ui-float--panel-height panel) (plist-get options :height)))
    (condition-case err
        (let* ((size (aaron-ui-float--panel-size panel))
               (width (or (car-safe size)
                          (aaron-ui-float--dimension
                           (aaron-ui-float--panel-width panel) parent 'width)))
               (height (or (cdr-safe size)
                           (aaron-ui-float--dimension
                            (aaron-ui-float--panel-height panel) parent 'height))))
          (when-let* ((position (plist-get options :position))
                      (frame (aaron-ui-float-panel-frame panel)))
            (unless (equal (frame-position frame) position)
              (set-frame-position frame (car position) (cdr position)))
            (unless (and (= (frame-width frame) width) (= (frame-height frame) height))
              (set-frame-size frame width height)))
          (aaron-ui-float--show-frame panel parent width height)
          panel)
      ((error quit)
       (aaron-ui-float-close panel t)
       (signal (car err) (cdr err))))))

(defun aaron-ui-float-show-view (view &rest options)
  "Mount ETAF VIEW and show it through the same Aaron UI host.
The host owns the generated buffer and unmounts the Runtime on close."
  (require 'aaron-ui-etaf)
  (let* ((parent (aaron-ui-float--parent (selected-frame)))
         (width (aaron-ui-float--dimension (plist-get options :width)
                                            parent 'width))
         (height (aaron-ui-float--dimension (plist-get options :height)
                                             parent 'height))
         (buffer (generate-new-buffer " *Aaron UI View*"))
         panel)
    (unwind-protect
        (progn
          (aaron-ui-etaf-mount-graphics
           buffer view (list :viewport-width (* width (frame-char-width parent))
                             :viewport-height height))
          (setq panel (apply #'aaron-ui-float-show buffer
                             :owned t :width width :height height options)))
      (unless panel
        (when (buffer-live-p buffer)
          ;; The View was never published.  An application kill query cannot
          ;; take ownership of this abandoned allocation.
          (with-current-buffer buffer
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buffer))))))))

(provide 'aaron-ui-float)
;;; aaron-ui-float.el ends here
