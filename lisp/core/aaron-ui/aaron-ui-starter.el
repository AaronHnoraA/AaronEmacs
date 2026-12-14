;;; aaron-ui-starter.el --- Aaron UI and Native Canvas samples -*- lexical-binding: t; -*-

(require 'aaron-ui-board)

(defconst aaron-ui-starter--buffer-name "*Emacs UI Starter*")
(defconst aaron-ui-starter--notes-buffer-name "*UI Starter Notes*")
(defconst aaron-ui-starter--canvas-buffer-name "*UI Starter Canvas*")
(defvar-local aaron-ui-starter--updates 0)

(defconst aaron-ui-starter--canvas-width 120)
(defconst aaron-ui-starter--canvas-height 72)
(defvar-local aaron-ui-starter--pixels nil)
(defvar-local aaron-ui-starter--image nil)
(defvar-local aaron-ui-starter--phase nil)

(defun aaron-ui-starter-redraw-canvas ()
  "Change the pixel pattern in the displayed Native Canvas."
  (interactive)
  (unless aaron-ui-starter--image
    (user-error "Open the Canvas sample first"))
  (setq aaron-ui-starter--phase (not aaron-ui-starter--phase))
  (let ((accent (aaron-ui-canvas-color 'accent-cyan))
        (background (aaron-ui-canvas-color 'bg-panel)))
    (dotimes (y aaron-ui-starter--canvas-height)
      (dotimes (x aaron-ui-starter--canvas-width)
        (aset aaron-ui-starter--pixels
              (+ x (* y aaron-ui-starter--canvas-width))
              (if (eq (< (mod (+ x y) 36) 18) aaron-ui-starter--phase)
                  accent
                background)))))
  (canvas-refresh aaron-ui-starter--image t))

(defvar-keymap aaron-ui-starter-canvas-mode-map
  :parent special-mode-map
  "g" #'aaron-ui-starter-redraw-canvas)

(defun aaron-ui-starter--release-canvas ()
  "Release this buffer's generated Canvas and evict its cached image."
  (when aaron-ui-starter--image
    (let ((inhibit-read-only t)
          (buffer-undo-list t)
          start)
      (save-restriction
        (widen)
        (while (setq start (text-property-any (point-min) (point-max)
                                              'aaron-ui-starter-canvas-content t))
          (delete-region start (next-single-property-change
                                start 'aaron-ui-starter-canvas-content nil (point-max))))))
    (image-flush aaron-ui-starter--image t)
    (setq aaron-ui-starter--image nil
          aaron-ui-starter--pixels nil
          aaron-ui-starter--phase nil)))

(define-derived-mode aaron-ui-starter-canvas-mode special-mode "Native Canvas"
  "Show a mutable ARGB32 image owned by this buffer."
  (add-hook 'kill-buffer-hook #'aaron-ui-starter--release-canvas nil t)
  (add-hook 'change-major-mode-hook #'aaron-ui-starter--release-canvas nil t))

(defun aaron-ui-starter-canvas ()
  "Display a native pixel surface beside the native sample."
  (interactive)
  (unless (aaron-ui-native-canvas-available-p)
    (user-error "This frame has no Emacs Native Canvas"))
  (let ((buffer (get-buffer-create aaron-ui-starter--canvas-buffer-name)))
    (with-current-buffer buffer
      (unless aaron-ui-starter--image
        (aaron-ui-starter-canvas-mode)
        (setq aaron-ui-starter--pixels
              (make-vector (* aaron-ui-starter--canvas-width
                              aaron-ui-starter--canvas-height) 0)
              aaron-ui-starter--image
              (create-image aaron-ui-starter--pixels 'canvas t
                            :data-width aaron-ui-starter--canvas-width
                            :data-height aaron-ui-starter--canvas-height))
        (let ((inhibit-read-only t)
              (start (point)))
          (insert (propertize "g  Update pixels"
                              'face (aaron-ui-surface-face 'panel))
                  "\n\n")
          (insert (propertize " " 'display aaron-ui-starter--image))
          (insert "\n")
          (add-text-properties start (point)
                               '(aaron-ui-starter-canvas-content t
                                 rear-nonsticky (aaron-ui-starter-canvas-content))))
        (aaron-ui-starter-redraw-canvas)))
    (display-buffer buffer '(display-buffer-pop-up-window))))

(defun aaron-ui-starter-edit-notes ()
  "Open the sample's notes in a native editable buffer."
  (interactive)
  (pop-to-buffer
   (or (get-buffer aaron-ui-starter--notes-buffer-name)
       (with-current-buffer (get-buffer-create aaron-ui-starter--notes-buffer-name)
         (text-mode)
         (current-buffer)))))

(defun aaron-ui-starter--update ()
  "Increment the starter's local counter and refresh its board."
  (interactive)
  (cl-incf aaron-ui-starter--updates)
  (aaron-ui-starter--render))

(defun aaron-ui-starter--render ()
  "Render the native Aaron UI sample."
  (aaron-ui-board-render
   (lambda ()
     (aaron-ui-board-insert-page-header
      "Aaron UI" :subtitle (format "Updates: %d" aaron-ui-starter--updates)
      :actions (append
                '((:label "Update view" :command aaron-ui-starter--update :primary t)
                  (:label "Edit notes" :command aaron-ui-starter-edit-notes))
                (when (aaron-ui-native-canvas-available-p)
                  '((:label "Native Canvas" :command aaron-ui-starter-canvas))))))))

;;;###autoload
(defun aaron-ui-starter-open (&optional graphics)
  "Open the native UI sample.  With GRAPHICS open the Canvas sample."
  (interactive "P")
  (if (and graphics (aaron-ui-native-canvas-available-p))
      (aaron-ui-starter-canvas)
    (let ((buffer (get-buffer-create aaron-ui-starter--buffer-name)))
      (switch-to-buffer buffer)
      (unless (derived-mode-p 'aaron-ui-board-mode) (aaron-ui-board-mode))
      (aaron-ui-starter--render)
      buffer)))

(defun aaron-ui-starter-renderer ()
  "Report the starter's current native presentation."
  (interactive)
  (let ((info (if (derived-mode-p 'aaron-ui-starter-canvas-mode)
                  '(:backend canvas :active t)
                '(:backend text :active t))))
    (when (called-interactively-p 'interactive) (message "%S" info))
    info))

(provide 'aaron-ui-starter)
;;; aaron-ui-starter.el ends here
