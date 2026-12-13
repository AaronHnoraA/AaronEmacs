;;; aaron-ui-docs.el --- Markdown reference in an ETAF panel -*- lexical-binding: t; -*-

;;; Commentary:
;; Read a repository Markdown document beside the current work without
;; replacing a window.  Parse file revisions before publication, outside the View.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'aaron-ui-etaf)
(require 'etaf-doc)

(autoload 'config-board "config-tools" nil t)
(autoload '+config/ask-agent "tools/agent/config" nil t)

(defvar aaron-ui-docs--panel nil "The live ETAF document panel.")
(defvar aaron-ui-docs--entry nil "Reactive document shown in the panel.")
(defvar aaron-ui-docs--history nil "Documents visited in the current reader.")
(defvar aaron-ui-docs--history-index -1 "Current index in document history.")
(defvar aaron-ui-docs--catalog nil "Ordered Markdown pages linked from the docs home.")
(defconst aaron-ui-docs--history-limit 64
  "Maximum number of page snapshots kept by the document reader.")

(defconst aaron-ui-docs--panel-title "Emacs · Noema 文档"
  "Title used to identify the document reader in the ETAF host.")

(defun aaron-ui-docs--ref (id refs &optional outline)
  "Return heading ID's symbol from the document's private REFS table.
With OUTLINE, return the reference for its outline control."
  (intern (concat (if outline "aaron-ui-docs-link-" "aaron-ui-doc-") id) refs))

(defun aaron-ui-docs--follow-link (url file actions refs)
  "Follow Markdown URL relative to FILE, keeping ACTIONS on linked pages."
  (cond
   ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" url)
    (browse-url url))
   (t
    (let* ((separator (string-search "#" url))
           (relative (aaron-ui-etaf-decode-link (substring url 0 separator)))
           (heading (and separator
                         (aaron-ui-etaf-decode-link (substring url (1+ separator))))))
      (if (string-empty-p relative)
          (aaron-ui-docs--scroll-to (etaf-runtime-for-buffer (current-buffer)) heading refs)
        (let ((target (expand-file-name relative (file-name-directory file))))
          (if (and (file-readable-p target)
                   (equal (downcase (or (file-name-extension target) "")) "md"))
              (when-let* ((panel (aaron-ui-document-panel target nil actions))
                          (window (aaron-ui-float-content-window panel))
                          (runtime (etaf-runtime-for-buffer (window-buffer window)))
                          (entry aaron-ui-docs--entry)
                          (page (etaf-value entry)))
                (etaf-next-tick
                 (lambda ()
                   (when (and (etaf-runtime-mounted-p runtime)
                              (eq page (etaf-value entry)))
                     (aaron-ui-docs--scroll-to runtime heading (plist-get page :refs))))))
            (let ((parent (frame-parent (selected-frame))))
              (when (frame-live-p parent)
                (select-frame-set-input-focus parent))
              (find-file target)))))))))

(defun aaron-ui-docs--scroll-to (runtime heading refs)
  "Scroll RUNTIME to HEADING in REFS, or to the start without HEADING."
  (when runtime
    (etaf-runtime-flush runtime)
    (if (and heading (not (string-empty-p heading)))
        (let ((ref (aaron-ui-docs--ref heading refs)))
          (if (etaf-runtime-host-node runtime ref)
              (etaf-scroll-into-view runtime ref 'start)
            (message "文档里没有这个标题：%s" heading)))
      (etaf-scroll-to runtime 'aaron-ui-docs-scroll 0))))

(defun aaron-ui-docs--navigate (delta)
  "Move DELTA entries through the document reader history."
  (let ((index (+ aaron-ui-docs--history-index delta)))
    (cond
     ((and (<= 0 index) (< index (length aaron-ui-docs--history)))
      (setq aaron-ui-docs--history-index index)
      (etaf-set-value aaron-ui-docs--entry
                      (nth index aaron-ui-docs--history)))
     ((and (> delta 0) aaron-ui-docs--catalog)
      (let* ((page (etaf-value aaron-ui-docs--entry))
             (tail (member (plist-get page :file) aaron-ui-docs--catalog))
             (next (cadr tail)))
        (if next
            (aaron-ui-document-panel next nil (plist-get page :actions))
          (message "已经是最后一篇文档"))))
     (t (message "没有上一页")))))

(defun aaron-ui-docs--reset ()
  "Release references held by the closed document reader."
  (setq aaron-ui-docs--panel nil
        aaron-ui-docs--entry nil
        aaron-ui-docs--history nil
        aaron-ui-docs--history-index -1
        aaron-ui-docs--catalog nil))

(defun aaron-ui-docs--close ()
  "Close the floating document reader."
  (interactive)
  (if (and aaron-ui-docs--panel (aaron-ui-float-live-p aaron-ui-docs--panel))
      (aaron-ui-float-close aaron-ui-docs--panel)
    (aaron-ui-docs--reset)))

(defun aaron-ui-docs--leave-panel (action)
  "Close the current floating document, then run ACTION."
  (aaron-ui-docs--close)
  (funcall action))

(defun aaron-ui-docs--action-field (action field)
  "Return FIELD from ACTION, accepting legacy label/function cons cells."
  (if (keywordp (car action))
      (plist-get action field)
    (pcase field
      (:label (car action))
      (:command (cdr action)))))

(defun aaron-ui-docs--outline-buttons (outline label-width refs &optional on-select)
  "Build OUTLINE buttons using REFS within LABEL-WIDTH columns.
Run ON-SELECT after jumping when the outline is in a drawer."
  (mapcar
   (lambda (heading)
     (pcase-let ((`(,level ,title ,id . ,_) heading))
       (let ((label (concat (make-string (min 4 (max 0 (1- level))) ?\s)
                            title)))
         (etaf-view
          (etaf-button
           :ref (aaron-ui-docs--ref id refs t)
           :label (truncate-string-to-width label label-width nil nil "…")
           :aria-label title :help-echo title :variant 'ghost
           :on-press
           (lambda ()
             (etaf-scroll-into-view (etaf-runtime-for-buffer (current-buffer))
                                    (aaron-ui-docs--ref id refs) 'start)
             (when on-select (funcall on-select))))))))
   outline))

(etaf-define-component aaron-ui-docs-compact-outline (&key outline refs rows columns)
  "Open a scrollable outline over the single-column reading view."
  :bindings ((open (etaf-ref nil)))
  :render
  (let ((close (lambda () (etaf-set-value open nil)))
        (drawer-width (min 46 columns)))
    (etaf-view
     (fragment
      (etaf-button :ref 'aaron-ui-docs-outline-toggle :label "目录"
                   :variant 'secondary :on-press (lambda () (etaf-set-value open t)))
      (etaf-drawer :open open :title "目录" :placement 'left
                   :width (list 'ch drawer-width) :on-close close
        (column :ref 'aaron-ui-docs-outline-items :width 'stretch
                :height (list 'lh (max 1 (- rows 4))) :overflow 'scroll
          (expr (aaron-ui-docs--outline-buttons outline (max 4 (- drawer-width 6)) refs
                                                close))))))))

(etaf-define-component aaron-ui-docs-page (&key entry)
  "Render the reactive Markdown ENTRY in the floating reader."
  :bindings ((view-refs (obarray-make)))
  :setup (aaron-ui-etaf-provide-theme)
  :render
  (let* ((_theme (etaf-value (aaron-ui-etaf-theme-ref)))
         (page (etaf-value entry))
         (document (plist-get page :document))
         (refs (or (plist-get page :refs) view-refs))
         (file (plist-get page :file))
         (title (plist-get page :title))
         (actions (plist-get page :actions))
         (outline (plist-get document :outline))
         (blocks (plist-get document :children))
         (viewport (etaf-viewport))
         (cell-width (plist-get (etaf-display-metrics) :char-width))
         (columns (/ (or (car viewport) (* 112 cell-width)) cell-width))
         (compact-outline (and outline (< columns 102)))
         (toolbar (or actions compact-outline))
         (rows (max 12 (or (cdr viewport) 32)))
         (body-height (max 6 (- rows (if toolbar 3 1))))
         (env (list :palette (aaron-ui-etaf-markdown-palette)
                    :features (plist-get document :features)
                    :line-grid t
                    :open-link (lambda (url)
                                 (aaron-ui-docs--follow-link url file actions refs)))))
    (etaf-view
     (column :width '(vw 100) :height '(vh 100) :overflow 'hidden
             :cross-align 'center
       (expr
        (when toolbar
          (etaf-view
           (row :width 'stretch :max-width '(ch 112)
                :height '(lh 2) :padding '((lh 0) (ch 1))
                :item-gap '(ch 1)
             (aaron-ui-docs-compact-outline :if compact-outline
                                            :outline outline :refs refs
                                            :rows rows :columns columns)
             (expr
              (mapcar
               (lambda (action)
                 (etaf-view
                  (etaf-button
                   :label (aaron-ui-docs--action-field action :label)
                   :variant 'secondary
                   :on-press
                   (lambda ()
                     (let ((command (aaron-ui-docs--action-field
                                     action :command)))
                       (if (aaron-ui-docs--action-field action :keep-open)
                           (funcall command)
                         (aaron-ui-docs--leave-panel command)))))))
               actions))))))
       (flex :width 'stretch :max-width '(ch 112) :height (list 'lh body-height)
         (column :if (and outline (not compact-outline))
                 :ref 'aaron-ui-docs-outline :width '(ch 26) :flex-shrink 0
                 :height (list 'lh body-height) :overflow 'scroll
                 :border-right (list '(px 1) 'solid (aaron-ui-color 'border-subtle))
                 :padding '((lh 1) (ch 2)) :item-gap '(lh 0)
           (etaf-label :text "目录" :variant 'strong)
           (expr (aaron-ui-docs--outline-buttons outline 20 refs)))
         (column :ref 'aaron-ui-docs-scroll
                 :flex-grow 1 :flex-basis '(px 0) :min-width '(px 0)
                 :height (list 'lh body-height) :overflow 'scroll
                 :padding '((lh 1) (ch 2)) :item-gap '(lh 1)
           (expr
            (mapcar
             (lambda (block)
               (let ((ref (and (eq (plist-get block :type) 'heading)
                               (aaron-ui-docs--ref (plist-get block :id) refs))))
                 (etaf-view
                  (box :ref ref :width 'stretch
                    (expr (etaf-doc-markdown-view-block block env))))))
             blocks))))))))

(defun aaron-ui-docs--file-version (file)
  "Return a version key for the contents of FILE, or nil if unavailable."
  (let ((attributes (file-attributes file)))
    (when (stringp (file-attribute-type attributes))
      (setq attributes (file-attributes (file-truename file))))
    (when attributes
      (list file
            (file-attribute-file-identifier attributes)
            (file-attribute-size attributes)
            (file-attribute-modification-time attributes)
            (file-attribute-status-change-time attributes)
            etaf-doc-markdown-flavor))))

(defun aaron-ui-docs--load-page (file title actions)
  "Return a reader page for FILE, TITLE and ACTIONS.
Share the parsed document with pages for the same file version."
  (let* ((version (aaron-ui-docs--file-version file))
         (current (and aaron-ui-docs--entry (etaf-value aaron-ui-docs--entry)))
         (cached (when version
                   (if (equal version (plist-get current :version))
                       current
                     (cl-find version aaron-ui-docs--history :test #'equal
                              :key (lambda (page) (plist-get page :version))))))
         (document (or (plist-get cached :document)
                       (etaf-doc-markdown-parse
                        (with-temp-buffer
                          (insert-file-contents file)
                          (buffer-string)))))
         (title (or title (plist-get document :title) (file-name-base file))))
    (if (and cached (equal title (plist-get cached :title))
             (equal actions (plist-get cached :actions)))
        cached
      (list :version version :file file :title title :actions actions
            :document document :refs (or (plist-get cached :refs) (obarray-make))))))

;;;###autoload
(defun aaron-ui-document-panel (file &optional title actions)
  "Open local Markdown FILE in a floating ETAF document reader.
The graphical reader has a contents list and optional ACTIONS, each a
label/function pair.  TTY opens the original file."
  (interactive
   (list (read-file-name
          "Markdown document: "
          (expand-file-name "docs/" user-emacs-directory) nil t)))
  (let ((file (expand-file-name file)))
    (unless (and (file-readable-p file)
                 (equal (downcase (or (file-name-extension file) "")) "md"))
      (user-error "Not a readable Markdown document: %s" file))
    (if (not (display-graphic-p))
        (find-file-read-only file)
      (require 'aaron-ui-float)
      (unless (and aaron-ui-docs--panel
                   (aaron-ui-float-live-p aaron-ui-docs--panel))
        (setq aaron-ui-docs--panel nil
              aaron-ui-docs--entry nil
              aaron-ui-docs--history nil
              aaron-ui-docs--history-index -1))
      (let ((page (aaron-ui-docs--load-page file title actions)))
        (unless (and aaron-ui-docs--history
                     (eq page (nth aaron-ui-docs--history-index aaron-ui-docs--history)))
          (let* ((history (append (cl-subseq aaron-ui-docs--history 0
                                            (1+ aaron-ui-docs--history-index))
                                  (list page)))
                 (size (length history))
                 (drop (max 0 (- size aaron-ui-docs--history-limit))))
            (setq aaron-ui-docs--history (nthcdr drop history)
                  aaron-ui-docs--history-index (- size drop 1))))
        (if aaron-ui-docs--panel
            (progn
              (unless (eq page (etaf-value aaron-ui-docs--entry))
                (etaf-set-value aaron-ui-docs--entry page))
              (if (and (aaron-ui-float-visible-p aaron-ui-docs--panel)
                       (eq (selected-frame)
                           (aaron-ui-float-panel-frame aaron-ui-docs--panel)))
                  aaron-ui-docs--panel
                (aaron-ui-float-reopen aaron-ui-docs--panel)))
          (setq aaron-ui-docs--entry (etaf-ref page))
          (unwind-protect
              (setq aaron-ui-docs--panel
                    (aaron-ui-float-show-view
                     (etaf-view (aaron-ui-docs-page :entry aaron-ui-docs--entry))
                     :key 'aaron-ui-document
                     :title aaron-ui-docs--panel-title
                     :width '(fraction 0.78) :height '(fraction 0.78)
                     :on-close (lambda (_panel) (aaron-ui-docs--reset))
                     :green-left (lambda () (aaron-ui-docs--navigate -1))
                     :green-right (lambda () (aaron-ui-docs--navigate 1))
                     :green-help "左键上一页，右键下一页；C-c C-= 改大小"))
            (unless aaron-ui-docs--panel
              (aaron-ui-docs--reset))))))))

;;;###autoload
(defun config-manual-panel ()
  "Read this configuration's own docs in an ETAF floating panel."
  (interactive)
  (aaron-ui-document-panel
   (expand-file-name "docs/design/config-management.md" user-emacs-directory)
   "我的配置文档"
   (list (cons "Customize" #'config-board)
         (list :label "Ask · 询问配置" :keep-open t
               :command (lambda ()
                          (call-interactively #'+config/ask-agent))))))

;;;###autoload
(defun aaron-ui-docs-home ()
  "Open the Emacs and Noema documentation map in an ETAF panel."
  (interactive)
  (let* ((file (expand-file-name "docs/guide/documentation-center.md"
                                 user-emacs-directory))
         (catalog
          (cons file
                (with-temp-buffer
                  (insert-file-contents file)
                  (let (links)
                    (goto-char (point-min))
                    (while (re-search-forward "\\]([^)#]+\\.md)" nil t)
                      (let* ((link (substring (match-string 0) 2 -1))
                             (target (expand-file-name link
                                                       (file-name-directory file))))
                        (when (file-readable-p target)
                          (push target links))))
                    (nreverse links))))))
    (setq aaron-ui-docs--history nil
          aaron-ui-docs--history-index -1)
    (aaron-ui-document-panel
     file "Emacs · Noema 文档"
     (list (list :label "Ask · 询问配置" :keep-open t
                 :command (lambda ()
                            (call-interactively #'+config/ask-agent)))
           (cons "Emacs 官方手册" #'info-emacs-manual)))
    (setq aaron-ui-docs--catalog catalog)))

(provide 'aaron-ui-docs)
;;; aaron-ui-docs.el ends here
