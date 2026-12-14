;;; aaron-ui-docs-flutter.el --- Markdown reader in Flutter -*- lexical-binding: t; -*-

(require 'aaron-ui-flutter)
(require 'aaron-ui-float)
(require 'browse-url)
(require 'url-util)

(declare-function emacs-flutter-deferred "emacs-flutter" (run))
(declare-function emacs-flutter-request "emacs-flutter" (session method params callback &optional timeout))
(declare-function emacs-flutter-session-ready "emacs-flutter" (session))
(declare-function emacs-flutter-session-buffer "emacs-flutter" (session))
(declare-function aaron-ui-docs--action-field "aaron-ui-docs" (action field))
(defvar aaron-ui-docs--catalog)
(defvar emacs-flutter-mode-map)

(defconst aaron-ui-docs-flutter--chunk-size 8192)
(defvar aaron-ui-docs-flutter--panel nil)
(defvar aaron-ui-docs-flutter--session nil)
(defvar aaron-ui-docs-flutter--pages nil)
(defvar aaron-ui-docs-flutter--index -1)
(defvar aaron-ui-docs-flutter--current nil)
(defvar aaron-ui-docs-flutter--revision 0)
(defvar aaron-ui-docs-flutter--anchor nil)

(defun aaron-ui-docs-flutter--page (file title actions)
  "Reuse the source for the current revision of FILE."
  (let* ((attributes (file-attributes (file-truename file)))
         (version (list file (file-attribute-modification-time attributes)
                        (file-attribute-size attributes) (file-attribute-file-identifier attributes)))
         (cached (seq-find (lambda (page) (equal (plist-get page :version) version))
                           aaron-ui-docs-flutter--pages))
         (body (or (plist-get cached :body)
                   (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string))))
         (title (or title (and (string-match "^# +\\(.+\\)$" body) (match-string 1 body))
                    (file-name-base file))))
    (list :version version :file file :title title :body body :actions actions
          :contentKey (or (plist-get cached :contentKey) (secure-hash 'sha256 body)))))

(defun aaron-ui-docs-flutter--snapshot ()
  "Return the current document metadata; transfer its source by chunk."
  (let* ((page aaron-ui-docs-flutter--current)
         (file (plist-get page :file))
         (body (plist-get page :body)))
    (list :revision aaron-ui-docs-flutter--revision
          :title (plist-get page :title) :anchor aaron-ui-docs-flutter--anchor
          :contentKey (plist-get page :contentKey)
          :size (length body)
          :canBack (if (> aaron-ui-docs-flutter--index 0) t :false)
          :canNext (if (or (< (1+ aaron-ui-docs-flutter--index) (length aaron-ui-docs-flutter--pages))
                           (cadr (member file aaron-ui-docs--catalog))) t :false)
          :actions (vconcat
                    (mapcar (lambda (action) (aaron-ui-docs--action-field action :label))
                            (plist-get page :actions)))
          :colors (aaron-ui-colors '((background . bg-base) (panel . bg-panel)
                                    (text . fg-main) (muted . fg-muted) (accent . accent-blue))))))

(defun aaron-ui-docs-flutter--state (_session _params)
  (aaron-ui-docs-flutter--snapshot))

(defun aaron-ui-docs-flutter--chunk (_session params)
  (let* ((body (plist-get aaron-ui-docs-flutter--current :body))
         (offset (plist-get params :offset)))
    (unless (and (eql (plist-get params :revision) aaron-ui-docs-flutter--revision)
                 (natnump offset) (<= offset (length body)))
      (user-error "The document has changed"))
    (let ((next (min (length body) (+ offset aaron-ui-docs-flutter--chunk-size))))
      (list :text (substring body offset next) :next next))))

(defun aaron-ui-docs-flutter--publish (page &optional anchor)
  (setq aaron-ui-docs-flutter--current page
        aaron-ui-docs-flutter--anchor anchor)
  (cl-incf aaron-ui-docs-flutter--revision)
  (when (and aaron-ui-docs-flutter--session
             (emacs-flutter-session-ready aaron-ui-docs-flutter--session))
    (emacs-flutter-request aaron-ui-docs-flutter--session "document/update"
                           (aaron-ui-docs-flutter--snapshot) #'ignore)))

(defun aaron-ui-docs-flutter--navigate (delta)
  (let ((next (+ aaron-ui-docs-flutter--index delta)))
    (cond
     ((and (natnump next) (< next (length aaron-ui-docs-flutter--pages)))
      (setq aaron-ui-docs-flutter--index next)
      (aaron-ui-docs-flutter--publish (nth next aaron-ui-docs-flutter--pages)))
     ((and (> delta 0) aaron-ui-docs--catalog)
      (when-let* ((page aaron-ui-docs-flutter--current)
                  (file (cadr (member (plist-get page :file) aaron-ui-docs--catalog))))
        (aaron-ui-docs-flutter-show file nil (plist-get page :actions)))))))

(defun aaron-ui-docs-flutter-back () (interactive) (aaron-ui-docs-flutter--navigate -1))
(defun aaron-ui-docs-flutter-next () (interactive) (aaron-ui-docs-flutter--navigate 1))

(defun aaron-ui-docs-flutter-close ()
  "Close the document reader."
  (interactive)
  (when aaron-ui-docs-flutter--panel (aaron-ui-float-close aaron-ui-docs-flutter--panel)))

(defun aaron-ui-docs-flutter--link (url)
  "Follow a clicked document link relative to the current source file."
  (unless (stringp url) (user-error "Invalid link"))
  (let* ((page aaron-ui-docs-flutter--current)
         (separator (string-search "#" url))
         (relative (decode-coding-string (url-unhex-string (substring url 0 separator)) 'utf-8))
         (anchor (and separator (decode-coding-string (url-unhex-string (substring url (1+ separator))) 'utf-8))))
    (cond
     ((string-match-p "\\`\\(?:https?\\|mailto\\):" url) (browse-url url))
     ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" url) (user-error "Unsupported link scheme"))
     ((string-empty-p relative) (aaron-ui-docs-flutter--publish page anchor))
     (t
      (let ((target (expand-file-name relative (file-name-directory (plist-get page :file)))))
        (unless (file-readable-p target) (user-error "Cannot read %s" target))
        (if (equal (downcase (or (file-name-extension target) "")) "md")
            (aaron-ui-docs-flutter-show target nil (plist-get page :actions) anchor)
          (let ((parent (frame-parent (selected-frame))))
            (when (frame-live-p parent) (select-frame-set-input-focus parent))
            (find-file target))))))))

(defun aaron-ui-docs-flutter--action (_session params)
  (emacs-flutter-deferred
   (lambda ()
     (let ((id (plist-get params :id))
           (value (plist-get params :value)))
       (unless (or (equal id "close") (eql (plist-get params :revision) aaron-ui-docs-flutter--revision))
         (user-error "The document has changed"))
       (pcase id
         ("back" (aaron-ui-docs-flutter-back))
         ("next" (aaron-ui-docs-flutter-next))
         ("close" (aaron-ui-docs-flutter-close))
         ("open" (let ((file (plist-get aaron-ui-docs-flutter--current :file)))
                    (aaron-ui-docs-flutter-close)
                    (find-file-read-only file)))
         ("link" (aaron-ui-docs-flutter--link value))
         ("action"
          (let* ((actions (plist-get aaron-ui-docs-flutter--current :actions))
                 (action (and (natnump value) (< value (length actions)) (nth value actions)))
                 (command (and action (aaron-ui-docs--action-field action :command))))
            (unless (functionp command) (user-error "Unknown document action"))
            (unless (aaron-ui-docs--action-field action :keep-open)
              (aaron-ui-docs-flutter-close))
            (funcall command)))
         (_ (user-error "Unknown document action"))))
     nil)))

(defvar-keymap aaron-ui-docs-flutter-mode-map
  "q" #'aaron-ui-docs-flutter-close
  "<escape>" #'aaron-ui-docs-flutter-close
  "M-<left>" #'aaron-ui-docs-flutter-back
  "M-<right>" #'aaron-ui-docs-flutter-next
  "C-c C-=" #'aaron-ui-float-toggle-size)

(defun aaron-ui-docs-flutter--reset (&optional _panel)
  (setq aaron-ui-docs-flutter--panel nil
        aaron-ui-docs-flutter--session nil
        aaron-ui-docs-flutter--pages nil
        aaron-ui-docs-flutter--current nil
        aaron-ui-docs-flutter--index -1))

(defun aaron-ui-docs-flutter-show (file title actions &optional anchor)
  "Open FILE with TITLE and ACTIONS at ANCHOR in the Flutter reader."
  (let ((page (aaron-ui-docs-flutter--page file title actions)))
    (unless (equal aaron-ui-docs-flutter--current page)
      (let* ((pages (append (seq-take aaron-ui-docs-flutter--pages (1+ aaron-ui-docs-flutter--index))
                            (list page)))
             (kept (last pages 64)))
        (setq aaron-ui-docs-flutter--pages kept aaron-ui-docs-flutter--index (1- (length kept)))))
    (aaron-ui-docs-flutter--publish page anchor)
    (if (aaron-ui-float-live-p aaron-ui-docs-flutter--panel)
        (aaron-ui-float-reopen aaron-ui-docs-flutter--panel)
      (setq aaron-ui-docs-flutter--session
            (aaron-ui-flutter-open
             "*Emacs · Noema 文档*"
             '(("document/state" . aaron-ui-docs-flutter--state)
               ("document/chunk" . aaron-ui-docs-flutter--chunk)
               ("document/action" . aaron-ui-docs-flutter--action))
             (lambda (buffer)
               (with-current-buffer buffer
                 (use-local-map
                  (make-composed-keymap aaron-ui-docs-flutter-mode-map emacs-flutter-mode-map)))
               (setq aaron-ui-docs-flutter--panel
                     (aaron-ui-float-show
                      buffer :key 'aaron-ui-document :title "Emacs · Noema 文档"
                      :width '(fraction 0.70 100) :height '(fraction 0.70 31) :kill-on-close t
                      :on-close #'aaron-ui-docs-flutter--reset
                      :green-left #'aaron-ui-docs-flutter-back
                      :green-right #'aaron-ui-docs-flutter-next
                      :green-help "左键上一页，右键下一页"))))))
    aaron-ui-docs-flutter--panel))

(provide 'aaron-ui-docs-flutter)
;;; aaron-ui-docs-flutter.el ends here
