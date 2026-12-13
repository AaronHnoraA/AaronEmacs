;;; aaron-ui-etaf-tests.el --- Aaron ETAF integration checks -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'aaron-ui-etaf)
(require 'aaron-ui-docs)
(require 'aaron-ui-float)
(require 'aaron-ui-activity)
(require 'aaron-ui-performance)

(ert-deftest aaron-ui-etaf-defaults-to-gpu-in-a-graphical-frame ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _frame) t)))
    (let ((mount (lambda (_buffer _view options) options)))
      (should (eq (plist-get (aaron-ui-etaf--default-renderer mount "*Probe*" nil)
                             :renderer)
                  'auto))
      (should (eq (plist-get (aaron-ui-etaf--default-renderer
                             mount "*Probe*" nil '(:renderer text))
                             :renderer)
                  'text)))))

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
          (should-not (get-buffer-window buffer t)))
      (when (aaron-ui-float-live-p panel) (aaron-ui-float-close panel t))
      (kill-buffer buffer))))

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
                  (should (etaf-runtime-host-node runtime 'aaron-ui-doc-later))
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

(ert-deftest aaron-ui-graphics-starter-uses-a-terminal-view-in-batch ()
  (require 'aaron-ui-starter)
  (let ((buffer (generate-new-buffer " *Aaron UI starter test*")))
    (unwind-protect
        (progn
          (aaron-ui-etaf-mount-graphics buffer (etaf-view (aaron-ui-starter-page)))
          (let ((runtime (etaf-runtime-for-buffer buffer)))
            (should runtime)
            (etaf-focus runtime 'update-view)
            (etaf-activate runtime)
            (etaf-runtime-flush runtime)
            (with-current-buffer buffer
              (should (string-match-p "Updates: 1" (buffer-string))))))
      (kill-buffer buffer))))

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
         (entry (etaf-ref (list :document document :file "example.md")))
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
              (should (etaf-host-ref-bounds runtime 'aaron-ui-doc-heading))
              (with-current-buffer buffer
                (etaf-focus runtime 'aaron-ui-docs-outline-toggle)
                (etaf-activate runtime)
                (etaf-runtime-flush runtime)
                (should (etaf-host-ref-bounds runtime 'aaron-ui-docs-outline-items))
                (etaf-focus runtime 'aaron-ui-docs-link-later)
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

(provide 'aaron-ui-etaf-tests)
;;; aaron-ui-etaf-tests.el ends here
