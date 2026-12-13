;;; tools/agent/history-ui.el --- ETAF reader for saved conversations -*- lexical-binding: t; -*-

(require 'tools/agent/history)
(require 'aaron-ui-etaf)
(require 'etaf-doc)
(require 'seq)

(declare-function agent-shell-markdown--open-link "agent-shell-markdown" (url))

(defconst +agent-history--view-initial 20)
(defconst +agent-history--view-max-messages 40)
(defconst +agent-history--view-pages 24)
(defvar-local +agent-history--view-row nil)
(defvar-local +agent-history--view-next nil)
(defvar-local +agent-history--view-index 0)
(defvar-local +agent-history--view-cursors nil)
(defvar-local +agent-history--view-page nil)
(defvar-local +agent-history--preview-ref nil)

(etaf-define-component +agent-history-preview (&key entry-ref)
  "Display a bounded selection from the saved conversation."
  :setup (aaron-ui-etaf-provide-theme)
  :render
  (pcase-let* ((`(,row . ,pages) (etaf-value entry-ref))
               (title (replace-regexp-in-string "[\n\r\t ]+" " "
                                               (or (plist-get row :title) "(untitled)")))
               (messages (or (car pages)
                             (when-let* ((prompt (plist-get row :prompt)))
                               (list (cons "user" (truncate-string-to-width
                                                   prompt +agent-history--message-chars nil nil "…")))))))
    (etaf-view
     (column :ref 'history-preview :width '(vw 100) :height '(vh 100)
             :overflow 'scroll :padding '((lh 0.5) (ch 1)) :item-gap '(lh 0.5)
       (etaf-label :text title :variant 'strong)
       (etaf-label :text (format "%s · %s · %s" (plist-get row :agent)
                                 (+agent-history--when (plist-get row :updated))
                                 (or (plist-get row :cwd) "")) :variant 'muted)
       (expr (mapcar (lambda (message)
                       (etaf-view
                        (column :width 'stretch
                          (etaf-label :text (if (equal (car message) "user") "You" "Agent") :variant 'strong)
                          (box :width 'stretch :wrap-mode 'word
                            (text (expr (cdr message)))))))
                     messages))
       (etaf-label :text (cond ((null (cdr pages)) "Start of conversation")
                              ((>= (length messages) +agent-history--preview-max-messages)
                               "Open the conversation for earlier messages")
                              (t "Scroll for earlier messages"))
                   :variant 'muted)))))

(defun +agent-history--publish-preview (&optional reset)
  "Refresh the current picker preview.  With RESET, return to the top."
  (let* ((entry +agent-history--preview-entry)
         (snapshot (cons (car entry) (cons (cadr entry) (cddr entry))))
         (runtime (etaf-runtime-for-buffer (current-buffer))))
    (if runtime
        (etaf-set-value +agent-history--preview-ref snapshot)
      (let ((ref (etaf-ref snapshot)))
        (etaf-mount (current-buffer) (etaf-view (+agent-history-preview :entry-ref ref))
                    (list :renderer 'auto :viewport-width (* (frame-char-width) +agent-history--preview-width)
                          :viewport-height 18))
        (setq-local +agent-history--preview-entry entry
                    +agent-history--preview-ref ref)
        (use-local-map (make-composed-keymap +agent-history--preview-mouse-map (current-local-map)))
        (setq runtime (etaf-runtime-for-buffer (current-buffer)))))
    (etaf-runtime-flush runtime)
    (when reset (etaf-scroll-to runtime 'history-preview 'start))))

(defun +agent-history--scroll-preview (lines)
  "Scroll the picker preview by LINES and load older messages at its end."
  (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer)))
              (node (etaf-runtime-host-node runtime 'history-preview)))
    (let ((offset (etaf-scroll-by runtime 'history-preview lines))
          (layout (ebox-node-layout node)))
      (when (and (> lines 0) (>= offset (- (ebox-geo-ch layout) (ebox-geo-vh layout))))
        (+agent-history--preview-more)))))

(defun +agent-history--unmount-preview ()
  "Release the picker Runtime and clear its retained data."
  (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer))))
    (etaf-unmount runtime))
  (setq +agent-history--preview-ref nil)
  (let ((inhibit-read-only t)) (erase-buffer)))

(define-minor-mode +agent-history-view-mode
  "Read a saved Agent Shell conversation in ETAF."
  :lighter " History")

(defun +agent-history--read-view-page (row cursor count)
  "Return COUNT messages and the next cursor from ROW beginning at CURSOR."
  (let ((+agent-history--message-chars 20000)
        (position (if (consp cursor) (car cursor) cursor))
        (skip (if (consp cursor) (cdr cursor) 0))
        (pages 0)
        messages)
    (while (and position (< (length messages) count) (< pages +agent-history--view-pages))
      (pcase-let* ((`(,page . ,next) (+agent-history--page row (unless (eq position t) position)))
                   (remaining (seq-drop page skip))
                   (take (min (length remaining) (- count (length messages)))))
        (setq messages (append messages (seq-take remaining take)))
        (if (< take (length remaining))
            (cl-incf skip take)
          (setq position next skip 0)))
      (cl-incf pages))
    (cons (nreverse messages) (if (> skip 0) (cons position skip) position))))

(defun +agent-history--set-view-page (index cursor count)
  "Load INDEX at CURSOR into the current reader, aiming for COUNT messages."
  (pcase-let* ((`(,messages . ,next) (+agent-history--read-view-page +agent-history--view-row cursor count))
                (entries (mapcar (lambda (message)
                                   (cons (if (equal (car message) "user") "You" "Agent")
                                         (etaf-doc-markdown-parse (cdr message))))
                                 messages)))
    (setq +agent-history--view-index index +agent-history--view-next next)
    (etaf-set-value +agent-history--view-page
                    (list :index index :entries entries :older next
                          :markdown (mapconcat (lambda (message) (cdr message)) messages "\n\n")))
    (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer))))
      (etaf-runtime-flush runtime))))

(defun +agent-history/view-earlier (&optional count)
  "Open the next older page of COUNT messages in this reader."
  (interactive "P")
  (if (not +agent-history--view-next)
      (message "This is the start of the conversation")
    (let* ((index (1+ +agent-history--view-index))
           (existing (nth index +agent-history--view-cursors))
           (target (if count (min +agent-history--view-max-messages
                                  (max 1 (prefix-numeric-value count)))
                     (or (cdr existing) +agent-history--view-initial))))
      (when (or count (not existing))
        (setq +agent-history--view-cursors
              (append (seq-take +agent-history--view-cursors index)
                      (list (cons +agent-history--view-next target)))))
      (+agent-history--set-view-page index +agent-history--view-next target))))

(defun +agent-history/view-newer ()
  "Open the next newer page in this reader."
  (interactive)
  (if (zerop +agent-history--view-index)
      (message "This is the latest page")
    (let* ((index (1- +agent-history--view-index))
           (entry (nth index +agent-history--view-cursors)))
      (+agent-history--set-view-page index (car entry) (cdr entry)))))

(defun +agent-history/view-resume ()
  "Open this conversation through the shared restore controller."
  (interactive)
  (+agent-history-open +agent-history--view-row))

(defun +agent-history/view-transcript ()
  "Open the original transcript file read-only."
  (interactive)
  (if-let* ((file (plist-get +agent-history--view-row :file)))
      (let ((+programmatic-file-visit t)) (view-file file))
    (user-error "This conversation is in a database: %s"
                (+agent-history--transcript-reference +agent-history--view-row))))

(defun +agent-history--reader-close ()
  "Close the reader and release its retained page."
  (interactive)
  (quit-window t))

(etaf-define-component +agent-history-reader (&key row page-ref directory)
  "Render one saved conversation page, using the same palette as live chat."
  :setup (aaron-ui-etaf-provide-theme)
  :render
  (let ((page (etaf-value page-ref)))
    (etaf-view
     (flex :flex-direction 'column :width '(vw 100) :height '(vh 100)
           :overflow 'hidden :align-items 'center
           :keys '(("<" +agent-history/view-earlier) (">" +agent-history/view-newer)
                   ("r" +agent-history/view-resume) ("o" +agent-history/view-transcript)
                   ("q" +agent-history--reader-close))
       (column :width 'stretch :padding '((lh 0.5) (ch 2))
               :bgcolor (aaron-ui-color 'bg-panel) :flex-shrink 0
         (etaf-label :text (or (plist-get row :title) (plist-get row :id)) :variant 'strong)
         (row :item-gap '(ch 1) :width 'stretch
           (etaf-button :label "Older" :disabled (not (plist-get page :older))
                        :on-press #'+agent-history/view-earlier)
           (etaf-button :label "Newer" :disabled (zerop (plist-get page :index))
                        :on-press #'+agent-history/view-newer)
           (etaf-button :label "Resume" :variant 'primary :on-press #'+agent-history/view-resume)
           (etaf-button :label "Source" :variant 'ghost :on-press #'+agent-history/view-transcript)
           (etaf-button :label "Copy page" :variant 'ghost
                        :on-press (lambda () (kill-new (plist-get page :markdown))))))
       (column :ref 'saved-transcript :key (plist-get page :index) :width 'stretch :max-width '(ch 94)
               :overflow 'scroll :min-height '(lh 1) :flex-grow 1 :flex-basis '(px 0)
               :padding '((lh 0.5) (ch 1)) :item-gap '(lh 0.6)
         (expr
          (mapcar (lambda (entry)
                    (etaf-view
                     (column :width 'stretch
                       (etaf-label :text (car entry) :variant 'strong)
                       (expr (let ((doc (cdr entry)))
                               (etaf-doc-markdown-view-blocks
                                (plist-get doc :children)
                                (list :features (plist-get doc :features)
                                      :palette (aaron-ui-etaf-markdown-palette)
                                      :open-link (lambda (url)
                                                   (let ((default-directory directory))
                                                     (agent-shell-markdown--open-link
                                                      (aaron-ui-etaf-decode-link url)))))))))))
                  (plist-get page :entries))))))))

(defun +agent-history-view (row)
  "Open the saved conversation ROW in a read-only ETAF view."
  (let* ((title (replace-regexp-in-string "[\n\r\t ]+" " " (or (plist-get row :title) (plist-get row :id))))
         (name (format "*History: %s*" (truncate-string-to-width title 48 nil nil "…")))
         (existing (get-buffer name))
         (buffer (if (and existing (not (equal row (buffer-local-value '+agent-history--view-row existing))))
                     (generate-new-buffer name)
                   (get-buffer-create name)))
         (directory (+agent-history--directory row default-directory)))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (unless (and (etaf-runtime-for-buffer buffer) (equal row +agent-history--view-row))
        (let* ((cursor (or (when-let* ((file (plist-get row :file)))
                             (ignore-errors (file-attribute-size (file-attributes file))))
                           t))
               (page (etaf-ref nil))
               (view (etaf-view (+agent-history-reader :row row :page-ref page :directory directory))))
          (setq-local +agent-history--view-row row +agent-history--view-page page)
          (+agent-history--set-view-page 0 cursor +agent-history--view-initial)
          (let ((next +agent-history--view-next))
            (etaf-mount buffer view (list :renderer (if (display-graphic-p) 'auto 'text)
                                          :text-selection t))
            ;; Mount uses ETAF's major mode, which clears the reader locals.
            (setq-local default-directory directory
                        +agent-history--view-row row +agent-history--view-page page
                        +agent-history--view-next next
                        +agent-history--view-cursors (list (cons cursor +agent-history--view-initial))
                        +agent-history--view-index 0))
          (+agent-history-view-mode 1))))
    buffer))

(provide 'tools/agent/history-ui)
;;; history-ui.el ends here
