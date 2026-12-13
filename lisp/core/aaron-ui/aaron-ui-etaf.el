;;; aaron-ui-etaf.el --- Aaron palette for ETAF applications -*- lexical-binding: t; -*-

;;; Commentary:
;; ETAF owns layout, input and retained state.  Aaron UI owns the colors that
;; its catalog Components inherit.  Load this bridge only when an ETAF surface
;; is opened; the ordinary Emacs theme does not need the ETAF runtime.

;;; Code:

(require 'aaron-ui)
(require 'etaf)
(require 'etaf-ui)
(require 'aaron-ui-etaf-inline)
(require 'face-remap)
(require 'url-util)

(declare-function etaf-posframe-show "etaf-posframe" (view &rest options))
(defvar posframe-mouse-banish-function)
(defvar aaron-ui-etaf--panel-gpu nil
  "Whether the current Aaron panel is requesting graphics.")

(defun aaron-ui-etaf--probe-dedicated-window (probe frame window)
  "Let ETAF's temporary font PROBE use FRAME's dedicated WINDOW."
  (if-let* (((window-live-p window))
            ((eq (window-frame window) frame))
            (dedication (window-dedicated-p window)))
      (with-selected-window window
        ;; ETAF 0.3.25 swaps in a temporary Latin/CJK sample using
        ;; save-window-excursion, which restores the selected frame's layout.
        (unwind-protect
            (progn
              (set-window-dedicated-p window nil)
              (funcall probe frame window))
          (when (window-live-p window)
            (set-window-dedicated-p window dedication))))
    (funcall probe frame window)))

(with-eval-after-load 'etaf-gpu
  (advice-add 'etaf--gpu-probe-frame-fonts :around
              #'aaron-ui-etaf--probe-dedicated-window)
  (require 'aaron-ui-etaf-scroll))

(defun aaron-ui-etaf--apply-text-scale (state)
  "Apply the owning buffer's native Emacs text scale to GPU STATE."
  (when-let* ((buffer (etaf--gpu-state-buffer state))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (bound-and-true-p text-scale-mode)
        (let ((scale (expt text-scale-mode-step text-scale-mode-amount)))
          (cl-callf * (etaf--gpu-state-base-font-size state) scale)
          (cl-callf * (etaf--gpu-state-base-ascent state) scale))))))

(with-eval-after-load 'etaf-gpu
  (advice-add 'etaf--gpu-sync-base-metrics :after #'aaron-ui-etaf--apply-text-scale))

(defvar aaron-ui-etaf--atlas-lines (make-hash-table :test 'eq :weakness 'key)
  "Metal paint rows split for the current font metrics and backing scale.")

(defun aaron-ui-etaf--atlas-line (line state limit)
  "Split the paint runs of LINE to fit LIMIT logical pixels in STATE."
  (let ((start 0) (length (length line)) split)
    (while (< start length)
      (let* ((end (min (next-single-property-change start 'face line length)
                       (next-single-property-change start 'display line length)))
             (face (get-text-property start 'face line)))
        (when (and (not (get-text-property start 'display line))
                   (> (etaf--gpu-measure-string state (substring-no-properties line start end) face)
                      limit))
          (let* ((offset start)
                 (edges (vconcat
                         (cons start (mapcar (lambda (glyph) (cl-incf offset (length glyph)))
                                             (string-glyph-split
                                              (substring-no-properties line start end))))))
                 (last (1- (length edges)))
                 (first 0))
            (unless split (setq split (copy-sequence line)))
            (while (< first last)
              (let ((low (1+ first)) (high last) (from (aref edges first)))
                (while (< low high)
                  (let ((mid (/ (+ low high 1) 2)))
                    (if (<= (etaf--gpu-measure-string
                             state (substring-no-properties line from (aref edges mid)) face) limit)
                        (setq low mid)
                      (setq high (1- mid)))))
                ;; Distinct face objects give the paint backend a run boundary
                ;; without changing any resolved attributes or breaking a glyph.
                (put-text-property from (aref edges low) 'face
                                   (if (consp face) (copy-sequence face) (list face)) split)
                (setq first low)))))
        (setq start end)))
    (or split line)))

(defun aaron-ui-etaf--paint-atlas-lines (paint state ops para &rest args)
  "Keep long Metal text runs below the CoreText atlas width cap."
  (let* ((canvas (etaf--gpu-state-canvas state))
         (scale (and canvas (egfx-surface-scale (egfx-canvas-surface canvas))))
         ;; EGFX caps a macOS raster label at 2044 physical pixels, including
         ;; the glyph overhang and padding. Keep a small physical margin.
         (limit (and scale (/ 1960.0 (max 1.0 scale))))
         (lines (plist-get para :lines)))
    (when (and limit (> (or (plist-get para :w) 0) limit) (vectorp lines))
      (let ((metrics (list limit (etaf--gpu-state-base-font-size state)
                           (etaf--gpu-state-base-font-family state)
                           (etaf--gpu-state-base-cjk-family state)))
            (paint-lines nil))
        (dotimes (i (length lines))
          (let* ((line (aref lines i))
                 (cached (gethash line aaron-ui-etaf--atlas-lines))
                 (result (if (equal (car cached) metrics) (cdr cached)
                           (let ((split (aaron-ui-etaf--atlas-line line state limit)))
                             (puthash line (cons metrics (unless (eq split line) split))
                                      aaron-ui-etaf--atlas-lines)
                             (unless (eq split line) split)))))
            (when result
              (unless paint-lines (setq paint-lines (copy-sequence lines)))
              (aset paint-lines i result))))
        (when paint-lines (setq para (plist-put (copy-sequence para) :lines paint-lines)))))
    (apply paint state ops para args)))

(with-eval-after-load 'etaf-gpu
  (when (eq system-type 'darwin)
    (advice-add 'etaf--gpu-emit-para :around #'aaron-ui-etaf--paint-atlas-lines)))

(defun aaron-ui-etaf-refresh-text-scale ()
  "Reflow this ETAF view after changing the normal Emacs text scale."
  (when-let* (((boundp 'etaf--gpu-states))
              (state (gethash (current-buffer) etaf--gpu-states))
              (mount (ebox-buffer-mount (current-buffer))))
    (etaf--gpu-sync-base-metrics state)
    (ebox--mutation (ebox--mark (ebox-mount-root mount) ebox--d-layout))))

(defun aaron-ui-etaf--frame (buffer-or-name)
  "Find the frame showing BUFFER-OR-NAME, preferring the selected frame."
  (let* ((buffer (get-buffer buffer-or-name))
         (window (and buffer
                      (or (get-buffer-window buffer (selected-frame))
                          (get-buffer-window buffer t)))))
    (if window (window-frame window) (selected-frame))))

(defun aaron-ui-etaf--graphics-options (buffer-or-name options)
  "Add the graphical renderer policy to BUFFER-OR-NAME's mount OPTIONS."
  (if (plist-member options :renderer)
      options
    (plist-put (copy-sequence options) :renderer
               (if (display-graphic-p (aaron-ui-etaf--frame buffer-or-name))
                   'auto
                 'text))))

(defun aaron-ui-etaf-mount-graphics (buffer-or-name view &optional options)
  "Mount VIEW into BUFFER-OR-NAME, preferring EGFX on graphical frames.
ETAF falls back to its text renderer if EGFX is unavailable.  OPTIONS
are forwarded to `etaf-mount', including any explicit :renderer choice."
  (etaf-mount buffer-or-name view
              (aaron-ui-etaf--graphics-options buffer-or-name options)))

(defun aaron-ui-etaf--default-renderer (mount buffer-or-name view &optional options)
  "Apply Aaron's renderer policy during an Aaron panel MOUNT."
  (if aaron-ui-etaf--panel-gpu
      (let ((aaron-ui-etaf--panel-gpu nil))
        (funcall mount buffer-or-name view
                 (aaron-ui-etaf--graphics-options buffer-or-name options)))
    (funcall mount buffer-or-name view options)))

(with-eval-after-load 'etaf-posframe
  ;; Posframe 0.3.7 does not expose the Runtime's :renderer mount option.
  (advice-add 'etaf-runtime-mount :around #'aaron-ui-etaf--default-renderer))

(defvar aaron-ui-etaf--theme-ref nil
  "Shared reactive Theme for Aaron UI ETAF applications.")

(defun aaron-ui-etaf-decode-link (part)
  "Decode a Markdown link's path or fragment PART as UTF-8."
  (decode-coding-string (url-unhex-string (encode-coding-string part 'utf-8)) 'utf-8))

(defun aaron-ui-etaf-markdown-palette ()
  "Return the shared ETAF Doc colors for the current Aaron theme."
  (aaron-ui-colors
   '((:ink . fg-main) (:muted . fg-muted) (:faint . fg-faint)
     (:heading . fg-strong) (:accent . accent-cyan)
     (:accent-soft . bg-surface-strong) (:panel . bg-panel)
     (:code-bg . bg-code) (:border . border-subtle)
     (:quote-bg . bg-elevated) (:quote-bar . accent-blue)
     (:table-header . bg-panel) (:table-stripe . bg-elevated)
     (:ok . accent-green) (:ok-soft . bg-success)
     (:warn . accent-yellow) (:warn-soft . bg-elevated)
     (:danger . accent-red-strong) (:danger-soft . bg-danger)
     (:important . accent-mauve) (:important-soft . bg-elevated))))

(defun aaron-ui-etaf-theme (&optional variant)
  "Return ETAF and ETAF UI Theme tokens for Aaron VARIANT.
VARIANT defaults to the currently selected Aaron theme."
  (let* ((variant (or variant aaron-ui-current-variant))
         (content (aaron-ui-surface-face 'content variant))
         (bg (plist-get content :background))
         (fg (plist-get content :foreground)))
    (append
     (list :bgcolor bg :color fg
           :ui-mode (if (eq variant 'lotus) 'light 'dark))
     (etaf-ui-theme-tokens
      (list :bg bg :fg fg
            :panel (plist-get (aaron-ui-surface-face 'panel variant) :background)
            :track (plist-get (aaron-ui-surface-face 'control variant) :background)
            :border (aaron-ui-color 'border-subtle nil variant)
            :muted (aaron-ui-color 'fg-muted nil variant)
            :dim (aaron-ui-color 'fg-faint nil variant)
            :accent (aaron-ui-color 'accent-cyan nil variant)
            :accent-fg bg
            :accent-soft (plist-get (aaron-ui-surface-face 'selection variant) :background)
            :success (aaron-ui-color 'accent-green nil variant)
            :success-bg (aaron-ui-color 'bg-success nil variant)
            :warning (aaron-ui-color 'accent-yellow nil variant)
            :danger (aaron-ui-color 'accent-red-strong nil variant)
            :danger-bg (aaron-ui-color 'bg-danger nil variant)
            :info (aaron-ui-color 'accent-blue nil variant))))))

(defun aaron-ui-etaf--refresh-theme (&rest _)
  "Update mounted ETAF applications after an Aaron theme change."
  (when aaron-ui-etaf--theme-ref
    (etaf-set-value aaron-ui-etaf--theme-ref (aaron-ui-etaf-theme))))

(defun aaron-ui-etaf-theme-ref ()
  "Return the shared reactive Aaron Theme for ETAF Components."
  (unless aaron-ui-etaf--theme-ref
    (setq aaron-ui-etaf--theme-ref (etaf-ref (aaron-ui-etaf-theme)))
    (add-hook 'after-load-theme-hook #'aaron-ui-etaf--refresh-theme))
  aaron-ui-etaf--theme-ref)

(defun aaron-ui-etaf-provide-theme ()
  "Give this ETAF subtree Aaron colors and declare them to a panel host."
  (let ((theme (aaron-ui-etaf-theme-ref)))
    (etaf-theme-provide theme)
    (let ((surface (etaf-surface-host)))
      (when surface
        (etaf-surface-declare surface :theme theme)))))

(defun aaron-ui-etaf-show-panel (view &rest options)
  "Open VIEW in the shared ETAF panel host with the Aaron palette.
OPTIONS are the public `etaf-posframe-show' options.  Closing the panel
releases its Runtime, so an application that needs to reopen must own
its durable state outside the panel."
  (require 'etaf-posframe)
  (let ((posframe-mouse-banish-function #'ignore)
        (aaron-ui-etaf--panel-gpu t))
    (apply #'etaf-posframe-show
           (if (functionp view)
               (lambda ()
                 (let ((aaron-ui-etaf--panel-gpu nil)) (funcall view)))
             view)
           (if (plist-member options :theme)
               options
             (plist-put options :theme (aaron-ui-etaf-theme-ref))))))

(etaf-define-component aaron-ui-etaf-preview-page ()
  "Show the standard Aaron palette on official ETAF UI Components."
  :bindings ((status (etaf-ref "Ready")))
  :setup (aaron-ui-etaf-provide-theme)
  :view
  (column :width 'stretch :padding '((lh 1) (ch 2)) :item-gap '(lh 1)
    (etaf-label :text "Aaron UI · ETAF" :variant 'heading)
    (etaf-label :text "ETAF View 和状态；ETAF UI 控件；Aaron 主题色。"
                :variant 'muted)
    (etaf-panel :title "组件预览"
      (column :width 'stretch :item-gap '(lh 1)
        (row :item-gap '(ch 1)
          (etaf-badge :text "Ready" :variant 'success)
          (etaf-badge :text "Notice" :variant 'info)
          (etaf-badge :text "Warning" :variant 'warning))
        (etaf-label :text status)
        (row :item-gap '(ch 1)
          (etaf-button :label "Update" :variant 'primary
                       :on-press (lambda ()
                                   (setf (etaf-value status) "Updated")))
          (etaf-button :label "Reset" :variant 'secondary
                       :on-press (lambda ()
                                   (setf (etaf-value status) "Ready"))))))
    (etaf-label :text "Tab 切换控件，RET 激活，q 关闭浮窗。"
                :variant 'muted)))

;;;###autoload
(defun aaron-ui-etaf-preview ()
  "Open a small Aaron themed ETAF UI development preview."
  (interactive)
  (let ((view (etaf-view (aaron-ui-etaf-preview-page))))
    (if (display-graphic-p)
        (aaron-ui-etaf-show-panel
         view :key 'aaron-ui-etaf-preview :title "Aaron UI · ETAF"
         :width 54 :height 15 :focusable t :draggable t)
      (pop-to-buffer (etaf-mount "*Aaron UI ETAF Preview*" view)))))

(provide 'aaron-ui-etaf)
;;; aaron-ui-etaf.el ends here
