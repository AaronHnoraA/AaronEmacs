;;; aaron-ui-float.el --- Floating Aaron UI surfaces -*- lexical-binding: t; -*-

;;; Commentary:
;; A child-frame host for Emacs buffers.  The host owns only
;; display, chrome and focus; callers own the content and decide whether close
;; kills their buffer.  Hidden surfaces keep their content and session alive.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'aaron-ui)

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
  "Keys for buffers owned by the floating host.")

(define-minor-mode aaron-ui-float-view-mode
  "Provide close and hide keys in an Aaron UI floating buffer."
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
  "Hide PANEL's child frame and keep it available on its parent."
  (when-let* ((frame (aaron-ui-float--panel-frame panel))
              ((frame-live-p frame)))
    (when (eq frame (selected-frame))
      (aaron-ui-float--focus-parent panel))
    (make-frame-invisible frame t)
    ;; Cocoa still queries the view after hiding it. Leave it attached to a
    ;; live buffer until the next panel takes the frame.
    (let ((window (frame-root-window frame))
          (buffer (get-buffer-create " *Aaron floating frame*")))
      (with-current-buffer buffer
        (setq-local mode-line-format nil header-line-format nil
                    tab-line-format nil cursor-type nil))
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer)
      (set-window-hscroll window 0)
      (set-window-prev-buffers window nil)
      (set-window-next-buffers window nil))
    (modify-frame-parameters frame '((no-accept-focus . t) (aaron-ui-float-parked . t)))
    (setf (aaron-ui-float--panel-frame panel) nil)))

(defun aaron-ui-float--acquire-frame (parent width height left top)
  "Return a hidden child frame of PARENT at LEFT and TOP with pixel dimensions."
  (let ((frame (cl-find-if (lambda (candidate)
                             (and (eq (frame-parent candidate) parent)
                                  (frame-parameter candidate 'aaron-ui-float-parked)))
                           (frame-list)))
        (colors `((background-color . ,(aaron-ui-color 'bg-base))
                  (foreground-color . ,(aaron-ui-color 'fg-main)))))
    (if frame
        (modify-frame-parameters frame (cons '(aaron-ui-float-parked . nil) colors))
      (setq frame
            (make-frame
             (append
              `((parent-frame . ,parent) (minibuffer . nil) (visibility . nil)
                (width . (text-pixels . ,width)) (height . (text-pixels . ,height))
                (left . ,left) (top . ,top)
                (undecorated . t) (tab-bar-lines . 0) (tool-bar-lines . 0)
                (menu-bar-lines . 0) (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil)
                (left-fringe . 0) (right-fringe . 0) (border-width . 0)
                (internal-border-width . 1) (child-frame-border-width . 1) (line-spacing . 0)
                (drag-with-header-line . t) (drag-internal-border . t)
                (top-visible . 24) (snap-width . 12) (z-group . above) (no-other-frame . t))
              colors))))
    ;; Cocoa can change the text size while applying the child frame's font.
    (unless (and (= (frame-text-width frame) width) (= (frame-text-height frame) height))
      (set-frame-size frame width height t))
    (unless (equal (frame-position frame) (cons left top))
      (set-frame-position frame left top))
    frame))

(defun aaron-ui-float--show-frame (panel parent width height)
  "Show PANEL in a native child frame on PARENT."
  (let ((frame (aaron-ui-float-panel-frame panel))
        (buffer (aaron-ui-float--panel-buffer panel)))
    (unless frame
      (let* ((pixel-width (* width (frame-char-width parent)))
             (pixel-height (* height (frame-char-height parent)))
             (position (aaron-ui-float--panel-position panel))
             (left (or (car-safe position) (max 0 (/ (- (frame-pixel-width parent) pixel-width) 2))))
             (top (or (cdr-safe position) (max 0 (/ (- (frame-pixel-height parent) pixel-height) 2)))))
        (setq frame (aaron-ui-float--acquire-frame parent pixel-width pixel-height left top))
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
      (set-face-background (if (facep 'child-frame-border) 'child-frame-border 'internal-border)
                           (aaron-ui-color 'border-subtle) frame))
    (unless (frame-visible-p frame) (make-frame-visible frame))
    (when (aaron-ui-float--panel-focusable panel)
      (select-frame-set-input-focus frame))
    frame))

(defun aaron-ui-float--dimension (value parent axis)
  "Convert VALUE to columns or rows of PARENT along AXIS."
  (let ((maximum (if (eq axis 'width) (frame-width parent)
                   (frame-height parent))))
    (max 4 (min (- maximum 2)
                (cond ((numberp value) (truncate value))
                      ((and (consp value) (eq (car value) 'fraction))
                       (truncate (min (* maximum (cadr value))
                                      (or (caddr value) maximum))))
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
      (select-frame-set-input-focus parent))))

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
  (when (aaron-ui-float-live-p panel) (aaron-ui-float--discard-preview panel)))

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
        (when (and (or (aaron-ui-float--panel-owned panel)
                       (aaron-ui-float--panel-kill-on-close panel))
                   (buffer-live-p buffer))
          (kill-buffer buffer))))))

(defun aaron-ui-float-close (&optional panel no-kill)
  "Close PANEL; with NO-KILL leave its buffer alone.
A caller's buffer is killed only when its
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
            (set-frame-size frame (car size) (cdr size) t)
            (setf (aaron-ui-float--panel-expanded panel) nil))
        (setf (aaron-ui-float--panel-normal-size panel)
              (cons (frame-text-width frame) (frame-text-height frame))
              (aaron-ui-float--panel-expanded panel) t)
        (set-frame-size frame
                        (truncate (* (frame-text-width parent) 0.88))
                        (truncate (* (frame-text-height parent) 0.84))
                        t))
      (set-frame-position
       frame
       (max 0 (/ (- (frame-pixel-width parent) (frame-pixel-width frame)) 2))
       (max 0 (/ (- (frame-pixel-height parent) (frame-pixel-height frame)) 2)))
      t)))

(defun aaron-ui-float-show (buffer &rest options)
  "Display ordinary BUFFER in an Aaron UI child frame.
OPTIONS: :key, :title, :width, :height, :actions (label . function),
:green-left and :green-right override the green light's mouse actions;
:kill-on-close, :on-close, :on-hide, :owned.  Width and height are character
counts or (fraction N [MAX]), with MAX in parent character units.
:position gives a parent-relative pixel pair.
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

(provide 'aaron-ui-float)
;;; aaron-ui-float.el ends here
