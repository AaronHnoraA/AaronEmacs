;;; aaron-ui-starter.el --- ETAF and native graphics application starter -*- lexical-binding: t; -*-

(require 'aaron-ui-etaf)

(declare-function canvas-refresh "image.c" (image &optional reload))
(declare-function etaf-gpu-info "etaf-gpu" (&optional buffer-or-name))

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

(define-derived-mode aaron-ui-starter-canvas-mode special-mode "Native Canvas"
  "Show a mutable ARGB32 image owned by this buffer.")

(defun aaron-ui-starter-canvas ()
  "Display a native pixel surface beside the ETAF application."
  (interactive)
  (unless (aaron-ui-native-canvas-available-p)
    (user-error "This frame has no Emacs Native Canvas"))
  (let ((buffer (get-buffer-create "*UI Starter Canvas*")))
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
        (let ((inhibit-read-only t))
          (insert (propertize "g  Update pixels"
                              'face (aaron-ui-surface-face 'panel))
                  "\n\n")
          (insert (propertize " " 'display aaron-ui-starter--image))
          (insert "\n"))
        (aaron-ui-starter-redraw-canvas)))
    (display-buffer buffer '(display-buffer-pop-up-window))))

(etaf-define-component aaron-ui-starter-page ()
  "Demonstrate ETAF state and a separate Native Canvas surface."
  :bindings ((clicks (etaf-ref 0)))
  :setup (aaron-ui-etaf-provide-theme)
  :view
  (column :width 'stretch :padding '((lh 1) (ch 2)) :item-gap '(lh 1)
    (etaf-label :text "Aaron UI" :variant 'heading)
    (etaf-panel :title "Graphics"
      (column :width 'stretch :item-gap '(lh 1)
        (etaf-label :ref 'counter :text (format "Updates: %d" (etaf-value clicks)))
        (row :item-gap '(ch 2)
          (etaf-button :ref 'update-view :label "Update view" :variant 'primary
                       :on-press (lambda ()
                                   (etaf-set-value clicks (1+ (etaf-value clicks)))))
          (etaf-button :ref 'open-canvas :label "Native Canvas"
                       :on-press #'aaron-ui-starter-canvas))))))

;;;###autoload
(defun aaron-ui-starter-open ()
  "Open the sample with the standard graphical backend."
  (interactive)
  (let ((buffer (get-buffer-create "*Emacs UI Starter*")))
    (switch-to-buffer buffer)
    (aaron-ui-etaf-mount-graphics buffer (etaf-view (aaron-ui-starter-page)))))

(defun aaron-ui-starter-renderer ()
  "Inspect the renderer currently publishing the sample View."
  (interactive)
  (let ((info (and (require 'etaf-gpu nil t)
                   (etaf-gpu-info "*Emacs UI Starter*"))))
    (when (called-interactively-p 'interactive) (message "%S" info))
    info))

(provide 'aaron-ui-starter)
;;; aaron-ui-starter.el ends here
