;;; aaron-ui-starter.el --- ETAF application and native buffers -*- lexical-binding: t; -*-

(require 'aaron-ui-etaf)

(declare-function canvas-refresh "image.c" (image &optional reload))
(declare-function etaf-gpu-available-p "etaf-gpu" (&optional buffer-or-name))
(declare-function etaf-gpu-info "etaf-gpu" (&optional buffer-or-name))

(defconst aaron-ui-starter--buffer-name "*Emacs UI Starter*")
(defconst aaron-ui-starter--notes-buffer-name "*UI Starter Notes*")
(defconst aaron-ui-starter--canvas-buffer-name "*UI Starter Canvas*")
(defvar-local aaron-ui-starter--updates nil)
(defvar-local aaron-ui-starter--graphics nil)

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
  "Display a native pixel surface beside the ETAF application."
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

(etaf-define-component aaron-ui-starter-page (&key updates on-update)
  "Show the application's UPDATES and dispatch ON-UPDATE on activation."
  :setup (aaron-ui-etaf-provide-theme)
  :view
  (column :width 'stretch :padding '((lh 1) (ch 2)) :item-gap '(lh 1)
    (etaf-label :text "Aaron UI" :variant 'heading)
    (etaf-label :ref 'counter :text (format "Updates: %d" (etaf-value updates)))
    (column :width 'stretch :item-gap '(lh 1)
      (etaf-button :ref 'update-view :label "Update view" :variant 'primary
                   :on-press on-update)
      (etaf-button :ref 'edit-notes :label "Edit notes"
                   :on-press #'aaron-ui-starter-edit-notes)
      (when (aaron-ui-native-canvas-available-p)
        (etaf-button :ref 'open-canvas :label "Native Canvas"
                     :on-press #'aaron-ui-starter-canvas)))))

;;;###autoload
(defun aaron-ui-starter-open (&optional graphics)
  "Open the sample with ETAF's text backend, or prefer EGFX with GRAPHICS.
Interactively, a prefix argument requests GRAPHICS."
  (interactive "P")
  (let ((buffer (get-buffer-create aaron-ui-starter--buffer-name))
        (graphics (and graphics (display-graphic-p))))
    (switch-to-buffer buffer)
    (unless (and (etaf-runtime-for-buffer buffer)
                 (eq graphics aaron-ui-starter--graphics)
                 (or (not graphics)
                     (plist-get (aaron-ui-starter-renderer) :active)
                     (not (etaf-gpu-available-p buffer))))
      (let* ((updates (or aaron-ui-starter--updates (etaf-ref 0)))
             (view (etaf-view
                    (aaron-ui-starter-page
                     :updates updates
                     :on-update (lambda ()
                                  (etaf-set-value updates (1+ (etaf-value updates))))))))
        (if graphics
            (aaron-ui-etaf-mount-graphics buffer view)
          (etaf-mount buffer view))
        (setq-local aaron-ui-starter--updates updates
                    aaron-ui-starter--graphics graphics)))
    buffer))

(defun aaron-ui-starter-renderer ()
  "Inspect the renderer currently publishing the sample View."
  (interactive)
  (when (etaf-runtime-for-buffer aaron-ui-starter--buffer-name)
    (let* ((gpu (and (featurep 'etaf-gpu)
                     (etaf-gpu-info aaron-ui-starter--buffer-name)))
           (info (if (plist-get gpu :active) gpu '(:backend text :active nil))))
      (when (called-interactively-p 'interactive) (message "%S" info))
      info)))

(provide 'aaron-ui-starter)
;;; aaron-ui-starter.el ends here
