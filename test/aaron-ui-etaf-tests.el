;;; aaron-ui-etaf-tests.el --- Aaron ETAF integration checks -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'aaron-ui-etaf)
(require 'aaron-ui-docs)
(require 'aaron-ui-float)
(require 'aaron-ui-activity)
(require 'aaron-ui-performance)

(ert-deftest aaron-ui-etaf-metal-keeps-wide-mixed-text ()
  "Retina atlas runs fit without losing characters or breaking their row."
  (skip-unless (and (eq system-type 'darwin) (display-graphic-p)))
  (require 'etaf-gpu)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (aaron-ui-etaf-mount-graphics (current-buffer) (etaf-view (text "Font probe")))
      (let* ((mounted (gethash (current-buffer) etaf--gpu-states))
             (canvas (etaf--gpu-state-canvas mounted))
             (state (etaf--gpu-state-make
                     :canvas canvas
                     :base-font-size (etaf--gpu-state-base-font-size mounted)
                     :base-font-family (etaf--gpu-state-base-font-family mounted)))
             (line (apply #'concat (make-list 26 "宽窗中文 Latin with \u00e9 中文 ")))
             (limit (/ 1960.0 (egfx-surface-scale (egfx-canvas-surface canvas))))
             (ops (list nil)))
        (etaf--gpu-emit-para state ops (list :w 9000 :lines (vector line)) 1 1 20.0 "#ffffff" nil)
        (let ((runs (seq-filter (lambda (op) (eq (car op) :text)) (nreverse (car ops)))))
          (should (> (length runs) 1))
          (should (equal (string-trim-right line)
                         (string-trim-right
                          (mapconcat (lambda (op) (plist-get (cddr op) :text)) runs))))
          (should (cl-every (lambda (op)
                             (<= (etaf--gpu-measure-string state (plist-get (cddr op) :text) nil)
                                 limit))
                           runs)))))))

(ert-deftest aaron-ui-etaf-retained-wheel-keeps-offset-and-follow ()
  (skip-unless (display-graphic-p))
  (require 'aaron-ui-etaf-scroll)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local aaron-ui-etaf-scroll-retained-refs '(transcript))
      (let* ((body (etaf-ref (make-string 80 ?\n)))
             (buffer (aaron-ui-etaf-mount-graphics
                       (current-buffer)
                       (etaf-view (column :ref 'transcript :height '(lh 10)
                                          :width 'stretch :overflow 'scroll :scroll-anchor 'end
                                    (text (expr (etaf-value body)))))))
             (runtime (etaf-runtime-for-buffer buffer))
             (state (gethash (current-buffer) etaf--gpu-states))
             (node (etaf-runtime-host-node runtime 'transcript))
             (group (etaf--gpu-content-gid (ebox--paint-id node)))
             (height (etaf--gpu-state-line-height state))
             (end (etaf-scroll-offset runtime 'transcript))
             (flushes (etaf--gpu-state-flush-count state)))
        (should (> end 2))
        (aaron-ui-etaf-scroll--pan state node (* -1.5 height))
        (let ((offset (etaf-scroll-offset runtime 'transcript)))
          (should (= offset (- end 2)))
          (should (= offset (ebox-geo-scroll (ebox-node-layout node))))
          (should-not (ebox-node-pinned node))
          (should (= flushes (etaf--gpu-state-flush-count state)))
          (should (= (nth 4 (gethash group (etaf--gpu-state-group-cache state)))
                     (* (- (+ offset 0.5)) height)))
          (etaf-set-value body (make-string 95 ?\n))
          (should (= offset (etaf-scroll-offset runtime 'transcript))))
        (aaron-ui-etaf-scroll--pan state node (* 100 height))
        (should (ebox-node-pinned node))
        (let ((offset (etaf-scroll-offset runtime 'transcript)))
          (etaf-set-value body (make-string 98 ?\n))
          (should (= (+ offset 3) (etaf-scroll-offset runtime 'transcript))))))))

(ert-deftest aaron-ui-etaf-graphical-mount-respects-renderer-and-other-options ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _frame) t)))
    (cl-letf (((symbol-function 'etaf-mount) (lambda (_buffer _view options) options)))
      (let ((options (list :text-selection t)))
        (should (equal (aaron-ui-etaf-mount-graphics "*Probe*" nil options)
                       '(:text-selection t :renderer auto)))
        (should (equal options '(:text-selection t))))
      (should (equal (aaron-ui-etaf-mount-graphics "*Probe*" nil '(:renderer text))
                     '(:renderer text))))))

(ert-deftest aaron-ui-etaf-graphical-mount-falls-back-without-egfx ()
  (require 'etaf-gpu)
  (let ((buffer (generate-new-buffer " *Aaron UI fallback test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _frame) t))
                  ((symbol-function 'etaf-gpu-available-p) #'ignore))
          (aaron-ui-etaf-mount-graphics buffer (etaf-view (etaf-label :text "Still visible")))
          (should-not (plist-get (etaf-gpu-info buffer) :active))
          (with-current-buffer buffer
            (should (string-match-p "Still visible" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-etaf-panel-renderer-policy-keeps-upstream-defaults ()
  (require 'etaf-posframe)
  (let ((panel-buffer (generate-new-buffer " *ETAF panel mount test*"))
        (ordinary (generate-new-buffer " *ETAF upstream mount test*"))
        probes)
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p)
                   (lambda (&optional _frame) t))
                  ((symbol-function 'etaf-gpu-available-p)
                   (lambda (&optional candidate)
                     (push candidate probes)
                     nil))
                  ((symbol-function 'etaf-posframe-show)
                   (lambda (view &rest _)
                     (etaf-mount panel-buffer (funcall view)))))
          (let ((etaf-runtime-mount-functions
                 (list (lambda (runtime)
                         (when (eq (etaf-runtime-buffer runtime) panel-buffer)
                           (etaf-mount ordinary (etaf-view (etaf-label :text "Hook"))))))))
            (aaron-ui-etaf-show-panel
             (lambda ()
               (etaf-mount ordinary (etaf-view (etaf-label :text "Factory")))
               (etaf-view (etaf-label :text "Aaron panel")))))
          (etaf-mount ordinary (etaf-view (etaf-label :text "Ordinary view")))
          (should (equal probes (list panel-buffer))))
      (kill-buffer panel-buffer)
      (kill-buffer ordinary))))

(ert-deftest aaron-ui-etaf-managed-panel-uses-metal-and-releases-runtime ()
  "The shared ETAF panel is interactive on Metal and owns its Runtime."
  (skip-unless (and (display-graphic-p)
                    (require 'etaf-gpu nil t)
                    (etaf-gpu-available-p)))
  (let* ((before (aaron-ui-float--parent (selected-frame)))
         (state (etaf-ref "Open"))
         (panel (aaron-ui-etaf-show-panel
                 (etaf-view (etaf-button :ref 'test-action
                                         :label state
                                         :on-press (lambda () (etaf-set-value state "Updated"))))
                 :key 'aaron-panel-ert :width 36 :height 8 :fill-height t
                 :title "Aaron test" :focusable t))
         (frame (etaf-posframe-panel-frame panel))
         (buffer (window-buffer (frame-root-window frame)))
         (runtime (etaf-runtime-for-buffer buffer)))
    (unwind-protect
        (progn
          (should (eq (frame-parent frame) before))
          (should (plist-get (etaf-gpu-info buffer) :active))
          (should (eq (plist-get (etaf-gpu-info buffer) :backend) 'gpu))
          (etaf-focus runtime 'test-action)
          (etaf-activate runtime)
          (should (equal (etaf-value state) "Updated")))
      (etaf-posframe-hide panel))
    (should-not (etaf-posframe-live-p panel))
    (should-not (etaf-runtime-mounted-p runtime))
    (should-not (buffer-live-p buffer))))

(ert-deftest aaron-ui-float-borrows-the-etaf-frame-pool-without-moving-focus ()
  "An anchored buffer preview uses ETAF's frame lifecycle."
  (skip-unless (aaron-ui-float-available-p))
  (let* ((origin (frame-selected-window (aaron-ui-float--parent (selected-frame))))
         (buffer (generate-new-buffer " *Aaron passive preview test*"))
         panel frame)
    (unwind-protect
        (with-selected-window origin
          (setq panel (aaron-ui-float-show buffer :position '(8 . 12)
                                           :width 24 :height 5 :focusable nil :chrome nil)
                frame (aaron-ui-float-panel-frame panel))
          (should (eq (selected-window) origin))
          (should (eq (frame-parent frame) (window-frame origin)))
          (should (eq (window-buffer (aaron-ui-float-content-window panel)) buffer))
          (aaron-ui-float-hide panel)
          (should-not (aaron-ui-float-visible-p panel))
          (should (eq (aaron-ui-float-reopen panel) panel))
          (should (eq (aaron-ui-float-panel-frame panel) frame))
          (should (eq (selected-window) origin))
          (should (aaron-ui-float-close panel))
          (should (buffer-live-p buffer))
          (should (frame-live-p frame))
          (should-not (frame-visible-p frame))
          (should-not (window-prev-buffers (frame-root-window frame)))
          (should-not (window-next-buffers (frame-root-window frame)))
          (should-not (get-buffer-window buffer t)))
      (when (aaron-ui-float-live-p panel) (aaron-ui-float-close panel t))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-float-parent-frame-deletion-releases-its-owned-view ()
  (skip-unless (aaron-ui-float-available-p))
  (let ((parent (make-frame '((width . 72) (height . 22))))
        (borrowed (generate-new-buffer " *Aaron borrowed frame test*"))
        owned-panel borrowed-panel owned runtime)
    (unwind-protect
        (progn
          (with-selected-frame parent
            (setq owned-panel
                  (aaron-ui-float-show-view (etaf-view (etaf-label :text "Owned"))
                                            :focusable nil)
                  owned (window-buffer (aaron-ui-float-content-window owned-panel))
                  runtime (etaf-runtime-for-buffer owned)
                  borrowed-panel
                  (aaron-ui-float-show borrowed :focusable nil :kill-on-close t))
            (aaron-ui-float-hide owned-panel))
          (should runtime)
          (delete-frame parent t)
          (should-not (aaron-ui-float-live-p owned-panel))
          (should-not (etaf-runtime-mounted-p runtime))
          (should-not (buffer-live-p owned))
          (should-not (aaron-ui-float-live-p borrowed-panel))
          (should (buffer-live-p borrowed))
          (should-not (buffer-local-value 'aaron-ui-float--current borrowed)))
      (when (aaron-ui-float-live-p owned-panel) (aaron-ui-float-close owned-panel))
      (when (aaron-ui-float-live-p borrowed-panel) (aaron-ui-float-close borrowed-panel t))
      (when (frame-live-p parent) (delete-frame parent t))
      (when (buffer-live-p borrowed) (kill-buffer borrowed)))))

(ert-deftest aaron-ui-float-repeated-cycles-reuse-one-child-and-release-resources ()
  (skip-unless (aaron-ui-float-available-p))
  (let ((parent (make-frame '((width . 72) (height . 22))))
        (baseline (copy-sequence aaron-ui-float--panels))
        panel child)
    (unwind-protect
        (with-selected-frame parent
          (dotimes (_ 12)
            (setq panel (aaron-ui-float-show-view
                         (etaf-view (etaf-label :text "Lifecycle")) :focusable nil))
            (let* ((frame (aaron-ui-float-panel-frame panel))
                   (buffer (window-buffer (aaron-ui-float-content-window panel)))
                   (runtime (etaf-runtime-for-buffer buffer)))
              (should runtime)
              (if child (should (eq child frame)) (setq child frame))
              (aaron-ui-float-hide panel)
              (should (etaf-runtime-mounted-p runtime))
              (aaron-ui-float-reopen panel)
              (should (eq runtime (etaf-runtime-for-buffer buffer)))
              (aaron-ui-float-close panel)
              (should-not (buffer-live-p buffer))
              (should-not (etaf-runtime-mounted-p runtime))
              (should-not (memq panel aaron-ui-float--panels))))
          (should (equal aaron-ui-float--panels baseline))
          (unless baseline
            (should-not (memq #'aaron-ui-float--delete-frame delete-frame-functions))
            (should-not (memq #'aaron-ui-float--window-size-changed
                              window-size-change-functions))))
      (when (aaron-ui-float-live-p panel) (aaron-ui-float-close panel))
      (when (frame-live-p parent) (delete-frame parent t)))))

(ert-deftest aaron-ui-docs-metal-floating-links-survive-resize ()
  "A dedicated Metal child window can refit and activate Markdown links."
  (skip-unless (and (display-graphic-p)
                    (require 'etaf-gpu nil t)
                    (etaf-gpu-available-p)))
  (let* ((directory (make-temp-file "aaron-docs-metal-" t))
         (home (expand-file-name "Home.md" directory))
         (next (expand-file-name "Next page.md" directory))
         (body (apply #'concat (make-list 48 "Reading body.\n\n")))
         (parent (aaron-ui-float--parent (selected-frame)))
         (aaron-ui-docs--panel nil)
         (aaron-ui-docs--entry nil)
         (aaron-ui-docs--history nil)
         (aaron-ui-docs--history-index -1)
         (aaron-ui-docs--catalog nil)
         opened)
    (unwind-protect
        (progn
          (with-temp-file home
            (insert "# Home\n\n[Local](Next%20page.md#later)\n\n"
                    "[Web](https://example.org/)\n\n"
                    "[Jump](#ending)\n\n" body "## Ending\n\n" body))
          (with-temp-file next
            (insert "# Next\n\n" body "## Later\n\n" body))
          (let* ((show (symbol-function 'aaron-ui-float-show-view))
                 (panel
                  (cl-letf (((symbol-function 'aaron-ui-float-show-view)
                             (lambda (view &rest options)
                               (apply show view (plist-put options :key 'aaron-docs-metal-test)))))
                    (with-selected-frame parent
                      (aaron-ui-document-panel home))))
                 (window (aaron-ui-float-content-window panel))
                 (buffer (window-buffer window))
                 (runtime (etaf-runtime-for-buffer buffer))
                 (frame (window-frame window))
                 (dedication (window-dedicated-p window))
                 (etaf--gpu-font-probe-cache (make-hash-table :test #'equal)))
            (should (eq (frame-parent frame) parent))
            (should dedication)
            ;; Model a resize timer running with the parent frame selected.
            (with-selected-frame parent
              (aaron-ui-float-toggle-size panel)
              (ebox--window-size-change-sync-frame frame))
            (should (eq (window-buffer window) buffer))
            (should (eq (window-dedicated-p window) dedication))
            (etaf-runtime-flush runtime)
            (should (plist-get (etaf-gpu-info buffer) :active))
            (should (eq (plist-get (etaf-gpu-info buffer) :backend) 'gpu))
            (let* ((aaron-ui-etaf-trackpad-scroll-speed 1.0)
                   (node (etaf-runtime-host-node runtime 'aaron-ui-docs-scroll))
                   (rect (ebox-node-geometry node))
                   (state (gethash buffer etaf--gpu-states))
                   (group (etaf--gpu-content-gid (ebox--paint-id node)))
                   (cache (etaf--gpu-state-group-cache state))
                   (old-y (nth 4 (gethash group cache)))
                   (start (float-time))
                   (x (+ 2 (plist-get rect :x)))
                   (lh (etaf--gpu-state-line-height state))
                   (y (* (+ 2 (plist-get rect :y)) lh)))
              (etaf--gpu-handle-wheel state (list :precise t :x x :y y :dy -1.5))
              (should (= (etaf-scroll-offset runtime 'aaron-ui-docs-scroll) 0))
              (should (= (nth 4 (gethash group cache)) (- old-y 1.5)))
              (etaf--gpu-handle-wheel state (list :precise t :x x :y y :dy (- lh)))
              (should (= (etaf-scroll-offset runtime 'aaron-ui-docs-scroll) 1))
              (should (= (nth 4 (gethash group cache)) (- old-y lh 1.5)))
              (message "Aaron Metal wheel, two event updates: %.2f ms"
                       (* 1000 (- (float-time) start)))
              (etaf-scroll-to runtime 'aaron-ui-docs-scroll 'start)
              (should (= (nth 4 (gethash group cache)) old-y)))
            (cl-labels ((link (url)
                          (car (cl-find-if
                                (lambda (entry)
                                  (and (eq (plist-get (cdr entry) :role) 'link)
                                       (equal (plist-get (cdr entry) :help-echo) url)))
                                (etaf-runtime-host-props-entries runtime)))))
              (with-selected-window window
                (cl-letf (((symbol-function 'browse-url)
                           (lambda (url &rest _) (setq opened url))))
                  (etaf-focus runtime (link "https://example.org/"))
                  (etaf-activate runtime)
                  (should (equal opened "https://example.org/")))
                (etaf-focus runtime (link "#ending"))
                (etaf-activate runtime)
                (should (> (etaf-scroll-offset runtime 'aaron-ui-docs-scroll) 0))
                (etaf-scroll-to runtime 'aaron-ui-docs-scroll 'start)
                (etaf-runtime-flush runtime)
                (let* ((ref (link "Next%20page.md#later"))
                       (node (etaf-runtime-host-node runtime ref))
                       (rect (ebox-node-geometry node))
                       (info (etaf-gpu-info buffer))
                       (line-height (plist-get info :line-height)))
                  (etaf--gpu-handle-click
                   (gethash buffer etaf--gpu-states)
                   (list :x (+ 2 (plist-get rect :x))
                         :y (- (* (+ 0.5 (plist-get rect :y)) line-height)
                               (plist-get info :scroll-y))))
                  (should (equal (plist-get (etaf-value aaron-ui-docs--entry) :file) next))
                  (let* ((page (etaf-value aaron-ui-docs--entry))
                         (ref (aaron-ui-docs--ref "later" (plist-get page :refs))))
                    (should (etaf-runtime-host-node runtime ref)))
                  (should (> (etaf-scroll-offset runtime 'aaron-ui-docs-scroll) 0)))))
            (with-selected-frame parent
              (aaron-ui-float-toggle-size panel)
              (let ((ebox--window-size-change-pending-frames (list frame))
                    (ebox--window-size-change-timer nil)
                    (ebox--text-scale-pending nil))
                (ebox--window-size-change-drain)))
            (should (eq (window-buffer window) buffer))
            (should (eq (window-dedicated-p window) dedication))))
      (aaron-ui-docs--close)
      (delete-directory directory t))))

(ert-deftest aaron-ui-shares-surface-colors-across-renderers ()
  (dolist (variant '(wave dragon lotus))
    (let* ((face (aaron-ui-surface-face 'panel variant))
           (color (plist-get face :background))
           (theme (aaron-ui-etaf-theme variant)))
      (should (equal color (plist-get theme :ui-panel-bg)))
      (should (equal (downcase color)
                     (format "#%06x" (logand #xffffff
                                           (aaron-ui-canvas-color 'bg-panel variant))))))))

(ert-deftest aaron-ui-etaf-markdown-resolves-the-theme-palette-once ()
  (dolist (aaron-ui-current-variant '(wave dragon lotus))
    (let ((resolve (symbol-function 'aaron-ui--palette-for-variant))
          (ink (aaron-ui-color 'fg-main))
          (panel (aaron-ui-color 'bg-panel))
          (builds 0))
      (cl-letf (((symbol-function 'aaron-ui--palette-for-variant)
                 (lambda (&optional variant)
                   (cl-incf builds)
                   (funcall resolve variant))))
        (let ((markdown (aaron-ui-etaf-markdown-palette)))
          (should (equal (alist-get :ink markdown) ink))
          (should (equal (alist-get :table-header markdown) panel))
          (should (= builds 1)))))))

(ert-deftest aaron-ui-starter-runs-actions-and-keeps-native-notes ()
  (require 'aaron-ui-starter)
  (let ((aaron-ui-starter--buffer-name " *Aaron UI starter test*")
        (aaron-ui-starter--notes-buffer-name " *Aaron UI starter notes test*"))
    (unwind-protect
        (save-window-excursion
          (aaron-ui-starter-open)
          (let* ((buffer (current-buffer))
                 (runtime (etaf-runtime-for-buffer buffer)))
            (should runtime)
            (should (eq (plist-get (aaron-ui-starter-renderer) :backend) 'text))
            (etaf-focus runtime 'update-view)
            (etaf-activate runtime)
            (etaf-runtime-flush runtime)
            (should (string-match-p "Updates: 1" (buffer-string)))
            (etaf-focus runtime 'edit-notes)
            (etaf-activate runtime)
            (let ((notes (get-buffer aaron-ui-starter--notes-buffer-name)))
              (should notes)
              (should (eq (window-buffer (selected-window)) notes))
              (with-current-buffer notes
                (should (eq major-mode 'text-mode))
                (insert "原生输入")))
            (aaron-ui-starter-open)
            (should (eq (current-buffer) buffer))
            (should (string-match-p "Updates: 1" (buffer-string)))
            (aaron-ui-starter-open t)
            (when (and (display-graphic-p) (etaf-gpu-available-p buffer))
              (should (eq (plist-get (aaron-ui-starter-renderer) :backend) 'gpu)))
            (aaron-ui-starter-open)
            (should (eq (plist-get (aaron-ui-starter-renderer) :backend) 'text))
            (should (string-match-p "Updates: 1" (buffer-string)))
            (aaron-ui-starter-edit-notes)
            (should (equal (buffer-string) "原生输入"))))
      (dolist (name (list aaron-ui-starter--buffer-name
                          aaron-ui-starter--notes-buffer-name))
        (when-let* ((buffer (get-buffer name))) (kill-buffer buffer))))))

(ert-deftest aaron-ui-starter-retries-graphics-only-when-egfx-becomes-available ()
  (require 'aaron-ui-starter)
  (let ((aaron-ui-starter--buffer-name " *Aaron UI graphics retry test*")
        can-use-gpu
        (mounts 0))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                    ((symbol-function 'etaf-gpu-available-p)
                     (lambda (&optional _) can-use-gpu))
                    ((symbol-function 'aaron-ui-etaf-mount-graphics)
                     (lambda (buffer view &optional _)
                       (cl-incf mounts)
                       (etaf-mount buffer view))))
            (aaron-ui-starter-open t)
            (aaron-ui-starter-open t)
            (should (= mounts 1))
            (setq can-use-gpu t)
            (aaron-ui-starter-open t)
            (should (= mounts 2))))
      (when-let* ((buffer (get-buffer aaron-ui-starter--buffer-name)))
        (kill-buffer buffer)))))

(ert-deftest aaron-ui-starter-native-canvas-refreshes-the-displayed-image ()
  (require 'aaron-ui-starter)
  (skip-unless (aaron-ui-native-canvas-available-p))
  (let ((aaron-ui-starter--canvas-buffer-name " *Aaron UI Canvas test*")
        (flush (symbol-function 'image-flush))
        buffer image released)
    (unwind-protect
        (save-window-excursion
          (aaron-ui-starter-canvas)
          (setq buffer (get-buffer aaron-ui-starter--canvas-buffer-name))
          (should (window-live-p (get-buffer-window buffer)))
          (with-current-buffer buffer
            (setq image aaron-ui-starter--image)
            (let ((pixel (aref aaron-ui-starter--pixels 0)))
              (should (eq (plist-get (cdr image) :type) 'canvas))
              (aaron-ui-starter-redraw-canvas)
              (should (text-property-any (point-min) (point-max) 'display image))
              (should (eq aaron-ui-starter--image image))
              (should (/= (aref aaron-ui-starter--pixels 0) pixel))))
          (cl-letf (((symbol-function 'image-flush)
                     (lambda (spec &optional frame)
                       (when (and (eq spec image) (eq frame t))
                         (setq released t))
                       (funcall flush spec frame))))
            (kill-buffer buffer))
          (should released)
          (should-not (get-buffer aaron-ui-starter--canvas-buffer-name)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest aaron-ui-starter-mode-change-releases-the-canvas-display ()
  (require 'aaron-ui-starter)
  (skip-unless (aaron-ui-native-canvas-available-p))
  (let ((aaron-ui-starter--canvas-buffer-name " *Aaron UI Canvas mode test*")
        buffer)
    (unwind-protect
        (save-window-excursion
          (aaron-ui-starter-canvas)
          (setq buffer (get-buffer aaron-ui-starter--canvas-buffer-name))
          (with-current-buffer buffer
            (let ((image aaron-ui-starter--image)
                  (inhibit-read-only t))
              (goto-char (point-min))
              (insert "Borrowed text\n")
              (text-mode)
              (should-not (text-property-any (point-min) (point-max) 'display image))
              (should (equal (buffer-string) "Borrowed text\n")))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(etaf-define-component aaron-ui-etaf-test-host (&key surface)
  "Mount the preview under SURFACE as a floating host would."
  :setup (etaf-surface-provide surface)
  :view (aaron-ui-etaf-preview-page))

(ert-deftest aaron-ui-etaf-theme-follows-every-aaron-variant ()
  "Catalog controls and the View background use the selected Aaron palette."
  (dolist (variant '(wave dragon lotus))
    (let ((theme (aaron-ui-etaf-theme variant)))
      (should (equal (plist-get theme :bgcolor)
                     (aaron-ui-color 'bg-base nil variant)))
      (should (equal (plist-get theme :ui-button-primary-bg)
                     (aaron-ui-color 'accent-cyan nil variant)))
      (should (equal (plist-get theme :ui-panel-bg)
                     (aaron-ui-color 'bg-panel nil variant)))
      (should (eq (plist-get theme :ui-mode)
                  (if (eq variant 'lotus) 'light 'dark))))))

(ert-deftest aaron-ui-etaf-open-pages-read-updated-theme ()
  "A mounted View's shared Theme changes when the Aaron variant changes."
  (let ((previous-variant aaron-ui-current-variant)
        (ref (aaron-ui-etaf-theme-ref)))
    (unwind-protect
        (dolist (variant '(lotus wave))
          (setq aaron-ui-current-variant variant)
          (aaron-ui-etaf--refresh-theme)
          (should (equal (plist-get (etaf-value ref) :ui-panel-bg)
                         (aaron-ui-color 'bg-panel nil variant))))
      (setq aaron-ui-current-variant previous-variant)
      (aaron-ui-etaf--refresh-theme))))

(ert-deftest aaron-ui-etaf-panel-chrome-uses-the-view-theme ()
  "A posframe host receives the same Theme ref as its child controls."
  (let* ((surface (etaf-surface-create))
         (buffer (etaf-mount
                  "*Aaron Surface Check*"
                  (etaf-view (aaron-ui-etaf-test-host :surface surface)))))
    (unwind-protect
        (should (eq (etaf-surface-theme surface)
                    (aaron-ui-etaf-theme-ref)))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-config-manual-renders-and-scrolls ()
  "The Config manual has a contents list and a scrollable document body."
  (let* ((file (expand-file-name "docs/design/config-management.md"
                                 user-emacs-directory))
         (document (etaf-doc-markdown-parse
                    (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string))))
         (entry (etaf-ref (list :document document :file file
                                :title "我的配置文档"
                                :actions (list (cons "Customize" #'ignore)))))
         (buffer (etaf-mount
                  "*Aaron Config Manual Test*"
                  (etaf-view (aaron-ui-docs-page :entry entry))
                  '(:viewport-width 1200 :viewport-height 32))))
    (unwind-protect
        (with-current-buffer buffer
          (should (string-match-p "目录" (buffer-string)))
          (should (string-match-p "Config" (buffer-string)))
          (should (string-match-p "Customize" (buffer-string)))
          (let ((runtime (etaf-runtime-for-buffer buffer)))
            (should (> (etaf-scroll-to runtime 'aaron-ui-docs-scroll 'end) 0))))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-docs-centers-reading-area-and-moves-outline-on-refit ()
  "Wide documents center the two columns. Narrow readers use an outline drawer."
  (let* ((paragraphs (mapconcat #'identity (make-list 20 "Reading body.") "\n\n"))
         (source (concat "# Heading\n\n" paragraphs "\n\n## Later\n\n" paragraphs))
         (document (etaf-doc-markdown-parse source))
         (refs (obarray-make))
         (heading (aaron-ui-docs--ref "heading" refs))
         (entry (etaf-ref (list :document document :file "example.md" :refs refs)))
         (buffer (etaf-mount "*Aaron Document Measure Test*"
                             (etaf-view (aaron-ui-docs-page :entry entry))
                             '(:viewport-width 1200 :viewport-height 20))))
    (unwind-protect
        (let* ((runtime (etaf-runtime-for-buffer buffer))
               (cell (plist-get (etaf-display-metrics runtime) :char-width)))
          (etaf-runtime-refit runtime (* 150 cell) 20)
          (etaf-runtime-flush runtime)
          (let* ((outline (etaf-runtime-host-node runtime 'aaron-ui-docs-outline))
                 (wide (and outline (ebox-node-geometry outline)))
                 (body (ebox-node-geometry
                        (etaf-runtime-host-node runtime 'aaron-ui-docs-scroll))))
            (should wide)
            (should (<= (abs (- (plist-get wide :x) (* 19 cell))) cell))
            (should (= (plist-get wide :width) (* 26 cell)))
            (should (= (plist-get body :width) (* 86 cell)))
            (etaf-runtime-refit runtime (* 64 cell) 20)
            (etaf-runtime-flush runtime)
            (let ((body (ebox-node-geometry
                          (etaf-runtime-host-node runtime 'aaron-ui-docs-scroll))))
              (should-not (etaf-runtime-host-node runtime 'aaron-ui-docs-outline))
              (should (<= (plist-get body :x) cell))
              (should (= (plist-get body :width) (* 64 cell)))
              (should (etaf-host-ref-bounds runtime heading))
              (should-not (eq (intern-soft (symbol-name heading)) heading))
              (with-current-buffer buffer
                (etaf-focus runtime 'aaron-ui-docs-outline-toggle)
                (etaf-activate runtime)
                (etaf-runtime-flush runtime)
                (should (etaf-host-ref-bounds runtime 'aaron-ui-docs-outline-items))
                (etaf-focus runtime (aaron-ui-docs--ref "later" refs t))
                (etaf-activate runtime)
                (etaf-runtime-flush runtime)
                (should-not (etaf-runtime-host-node runtime 'aaron-ui-docs-outline-items))
                (should (eq (etaf-focused-host-ref runtime) 'aaron-ui-docs-outline-toggle))
                (should (> (etaf-scroll-offset runtime 'aaron-ui-docs-scroll) 0))))))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-activity-long-page-scrolls-inside-viewport ()
  "A long Activity tab scrolls within the shared monitor viewport."
  (let* ((rows (cl-loop for index below 30
                        collect (list :ref (intern (format "activity-row-%d" index))
                                      :kind 'service :badge "run"
                                      :title (format "Process %d" index)
                                      :detail "Command")))
         (state (etaf-ref (list :summary "30 processes"
                                :sections (list (list :key 'services
                                                      :title "Services"
                                                      :rows rows)))))
         (performance-state (etaf-ref nil))
         (selected (etaf-ref 'activity))
         (buffer (generate-new-buffer " *activity scroll test*")))
    (unwind-protect
        (progn
          (etaf-mount buffer (aaron-ui-performance-view performance-state
                                                     selected state buffer)
                      '(:viewport-width 700 :viewport-height 12))
          (with-current-buffer buffer
            (let ((runtime (etaf-runtime-for-buffer buffer)))
              (goto-char (point-min))
              (ebox-scroll-down 3)
              (should (> (etaf-scroll-offset runtime 'performance-scroll) 0))
              (ebox-scroll-up 3)
              (should (= (etaf-scroll-offset runtime 'performance-scroll) 0))
              (should (eq (key-binding (kbd "<next>"))
                          #'ebox-scroll-page-down))
              (should (eq (key-binding [wheel-down])
                          #'ebox-wheel-scroll-down))
              (should (> (etaf-scroll-to runtime 'performance-scroll 'end) 0))
              (should (= (etaf-scroll-to runtime 'performance-scroll 0) 0)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest aaron-ui-documentation-home-links-are-local-and-rendered ()
  "The Emacs/Noema documentation map links to readable repository files."
  (let* ((file (expand-file-name "docs/guide/documentation-center.md"
                                 user-emacs-directory))
         (source (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string)))
         (document (etaf-doc-markdown-parse source))
         (entry (etaf-ref (list :document document :file file
                                :title "Emacs · Noema 文档")))
         (buffer (etaf-mount
                  "*Aaron Docs Home Test*"
                  (etaf-view (aaron-ui-docs-page :entry entry))
                  '(:viewport-width 1200 :viewport-height 32))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (should (string-match-p "Emacs 配置" (buffer-string)))
            (should (string-match-p "Noema" (buffer-string))))
          (with-temp-buffer
            (insert source)
            (goto-char (point-min))
            (while (re-search-forward "\\]([^#)]+\\.md)" nil t)
              (let* ((relative (substring (match-string 0) 2 -1))
                     (target (expand-file-name relative
                                               (file-name-directory file))))
                (should (file-readable-p target))))))
      (kill-buffer buffer))))

(ert-deftest aaron-ui-documentation-history-returns-without-remounting ()
  "Previous and next update the mounted page through its ETAF ref."
  (let* ((first '(:file "first.md"))
         (second '(:file "second.md"))
         (aaron-ui-docs--history (list first second))
         (aaron-ui-docs--history-index 1)
         (aaron-ui-docs--entry (etaf-ref second)))
    (aaron-ui-docs--navigate -1)
    (should (= aaron-ui-docs--history-index 0))
    (should (equal (etaf-value aaron-ui-docs--entry) first))
    (aaron-ui-docs--navigate 1)
    (should (= aaron-ui-docs--history-index 1))
    (should (equal (etaf-value aaron-ui-docs--entry) second))))

(ert-deftest aaron-ui-documentation-reuses-unchanged-parses-within-the-reader ()
  (let ((file (make-temp-file "aaron-docs-revisit" nil ".md" "# First\n"))
        (aaron-ui-docs--panel nil)
        (aaron-ui-docs--entry nil)
        (aaron-ui-docs--history nil)
        (aaron-ui-docs--history-limit 2)
        (aaron-ui-docs--history-index -1)
        (aaron-ui-docs--catalog nil)
        (parse (symbol-function 'etaf-doc-markdown-parse))
        (parses 0))
    (unwind-protect
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                  ((symbol-function 'aaron-ui-float-show-view) (lambda (&rest _) 'panel))
                  ((symbol-function 'aaron-ui-float-live-p) (lambda (_) t))
                  ((symbol-function 'aaron-ui-float-visible-p) #'ignore)
                  ((symbol-function 'aaron-ui-float-reopen) #'identity)
                  ((symbol-function 'etaf-doc-markdown-parse)
                   (lambda (&rest args)
                     (cl-incf parses)
                     (apply parse args))))
          (aaron-ui-document-panel file)
          (let ((first (etaf-value aaron-ui-docs--entry)))
            (aaron-ui-document-panel file)
            (should (eq (etaf-value aaron-ui-docs--entry) first))
            (should (= (length aaron-ui-docs--history) 1))
            (aaron-ui-document-panel file "Different title")
            (should (eq (plist-get (etaf-value aaron-ui-docs--entry) :document)
                        (plist-get first :document)))
            (should (= parses 1))
            (write-region "# Second heading\n" nil file nil 'silent)
            (aaron-ui-document-panel file)
            (should (= parses 2))
            (should-not (eq (plist-get (etaf-value aaron-ui-docs--entry) :document)
                            (plist-get first :document)))
            (should (= (length aaron-ui-docs--history) 2))
            (aaron-ui-docs--navigate -1)
            (should (equal (plist-get (etaf-value aaron-ui-docs--entry) :title)
                           "Different title"))))
      (delete-file file))))

(ert-deftest aaron-ui-documentation-next-opens-the-first-linked-page ()
  "The green title control works on the documentation home page."
  (let* ((home (expand-file-name "docs/guide/documentation-center.md"
                                 user-emacs-directory))
         (first (expand-file-name "docs/architecture.md"
                                  user-emacs-directory))
         (aaron-ui-docs--catalog (list home first))
         (aaron-ui-docs--history (list (list :file home)))
         (aaron-ui-docs--history-index 0)
         (aaron-ui-docs--entry (etaf-ref (list :file home)))
         opened)
    (cl-letf (((symbol-function 'aaron-ui-document-panel)
               (lambda (file &rest _args) (setq opened file))))
      (aaron-ui-docs--navigate 1))
    (should (equal opened first))))

(ert-deftest aaron-ui-documentation-title-has-shared-traffic-lights ()
  "The Aaron UI host keeps clickable lights and document navigation."
  (let ((aaron-ui-float--current
         (aaron-ui-float--make
          :title aaron-ui-docs--panel-title
          :green-left #'ignore :green-right #'ignore)))
    (let ((bar (aaron-ui-float--header)))
      (should-not (string-match-p "上一页\\|下一页" bar))
      (let ((start 0) positions)
        (while (string-match "●" bar start)
          (push (match-beginning 0) positions)
          (setq start (match-end 0)))
        (setq positions (nreverse positions))
        (should (= (length positions) 3))
        (should (equal (mapcar (lambda (position)
                                 (plist-get (get-text-property position 'face bar)
                                            :foreground))
                               positions)
                       '("#FF5F57" "#FEBC2E" "#28C840")))
        (dolist (position positions)
          (should (commandp
                   (lookup-key (get-text-property position 'keymap bar)
                               [header-line mouse-1]))))
        (should (commandp
                 (lookup-key (get-text-property (nth 2 positions) 'keymap bar)
                             [header-line mouse-3])))))))

(ert-deftest aaron-ui-float-hide-keeps-buffer-close-obeys-owner ()
  "The generic host separates hiding from ending a caller's buffer."
  (let ((buffer (generate-new-buffer " *Aaron Float Lifecycle*"))
        panel shown)
    (unwind-protect
        (cl-letf (((symbol-function 'aaron-ui-float-available-p) (lambda () t))
                  ((symbol-function 'aaron-ui-float--show-frame)
                   (lambda (value _parent _width _height) (setq shown value)))
                  ((symbol-function 'select-frame-set-input-focus)
                   (lambda (&rest _) nil)))
          (setq panel (aaron-ui-float-show
                       buffer :title "Lifecycle" :kill-on-close t))
          (should (eq shown panel))
          (should (aaron-ui-float-live-p panel))
          (should (aaron-ui-float-hide panel))
          (should (buffer-live-p buffer))
          (should (aaron-ui-float-close panel))
          (should-not (buffer-live-p buffer))
          (should-not (memq panel aaron-ui-float--panels)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest aaron-ui-float-aborted-open-releases-the-generated-view ()
  (let (buffer runtime panel)
    (unwind-protect
        (cl-letf (((symbol-function 'aaron-ui-float-available-p) (lambda () t))
                  ((symbol-function 'aaron-ui-float--show-frame)
                   (lambda (surface &rest _)
                     (setq panel surface
                           buffer (aaron-ui-float--panel-buffer surface)
                           runtime (etaf-runtime-for-buffer buffer))
                     (with-current-buffer buffer
                       (setq-local kill-buffer-query-functions '(ignore)))
                     (signal 'quit nil))))
          (should (eq 'cancelled
                      (condition-case nil
                          (aaron-ui-float-show-view (etaf-view (etaf-label :text "Abort")))
                        (quit 'cancelled))))
          (should runtime)
          (should-not (etaf-runtime-mounted-p runtime))
          (should-not (buffer-live-p buffer))
          (should-not (memq panel aaron-ui-float--panels)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest aaron-ui-float-borrowed-buffer-restores-its-header-and-owner ()
  (let ((buffer (generate-new-buffer " *Aaron borrowed lifecycle test*"))
        panel (closes 0))
    (unwind-protect
        (cl-letf (((symbol-function 'aaron-ui-float-available-p) (lambda () t))
                  ((symbol-function 'aaron-ui-float--show-frame) #'ignore))
          (setq panel (aaron-ui-float-show buffer :on-close (lambda (_) (cl-incf closes))))
          (should (local-variable-p 'header-line-format buffer))
          (aaron-ui-float-close panel)
          (should-not (local-variable-p 'header-line-format buffer))
          (setq panel (aaron-ui-float-show buffer :on-close (lambda (_) (cl-incf closes))))
          (with-current-buffer buffer (text-mode))
          (should (buffer-live-p buffer))
          (should-not (memq panel aaron-ui-float--panels))
          (should (= closes 2)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest aaron-ui-float-refused-key-replacement-keeps-the-first-owner ()
  (let ((original (generate-new-buffer " *Aaron existing key test*"))
        (replacement (generate-new-buffer " *Aaron replacement key test*"))
        panel)
    (unwind-protect
        (cl-letf (((symbol-function 'aaron-ui-float-available-p) (lambda () t))
                  ((symbol-function 'aaron-ui-float--show-frame) #'ignore)
                  ((symbol-function 'kill-buffer) (lambda (&optional _) nil)))
          (setq panel (aaron-ui-float-show original :key 'aaron-test-key :kill-on-close t))
          (should-error (aaron-ui-float-show replacement :key 'aaron-test-key)
                        :type 'user-error)
          (should (eq (aaron-ui-float-panel-for-buffer original) panel))
          (should-not (aaron-ui-float-panel-for-buffer replacement)))
      (when (buffer-live-p original) (kill-buffer original))
      (when (buffer-live-p replacement) (kill-buffer replacement)))))

(provide 'aaron-ui-etaf-tests)
;;; aaron-ui-etaf-tests.el ends here
