;;; tools/agent/history-ui.el --- Native reader for saved conversations -*- lexical-binding: t; -*-

(require 'tools/agent/history)
(require 'button)
(require 'markdown-mode)
(require 'seq)

(defconst +agent-history--view-initial 20)
(defconst +agent-history--view-max-messages 40)
(defconst +agent-history--view-pages 24)
(defvar-local +agent-history--view-row nil)
(defvar-local +agent-history--view-next nil)
(defvar-local +agent-history--view-index 0)
(defvar-local +agent-history--view-cursors nil)
(defvar-local +agent-history--view-page nil)
(define-derived-mode +agent-history-preview-mode special-mode "History Preview"
  "Show a bounded transcript while the history picker has focus."
  (setq-local truncate-lines nil word-wrap t cursor-type nil)
  (set-keymap-parent +agent-history-preview-mode-map +agent-history--preview-mouse-map))

(defun +agent-history--publish-preview (&optional reset)
  "Render the current picker entry.  With RESET, return to its beginning."
  (pcase-let* ((`(,row . ,pages) +agent-history--preview-entry)
               (messages (or (car pages)
                             (when-let* ((prompt (plist-get row :prompt)))
                               (list (cons "user" prompt)))))
               (windows (get-buffer-window-list (current-buffer) nil t))
               (starts (mapcar #'window-start windows)))
    (unless (derived-mode-p '+agent-history-preview-mode)
      (+agent-history-preview-mode)
      (setq-local +agent-history--preview-entry (cons row pages)))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize (replace-regexp-in-string "[\n\r\t ]+" " "
                                                   (or (plist-get row :title) "(untitled)"))
                          'face 'bold) "\n")
      (insert (format "%s · %s · %s\n\n" (plist-get row :agent)
                      (+agent-history--when (plist-get row :updated))
                      (or (plist-get row :cwd) "")))
      (dolist (message messages)
        (insert (propertize (if (equal (car message) "user") "You" "Agent") 'face 'bold)
                "\n" (cdr message) "\n\n"))
      (insert (cond ((null (cdr pages)) "Start of conversation")
                    ((>= (length messages) +agent-history--preview-max-messages)
                     "Open the conversation for earlier messages")
                    (t "Scroll for earlier messages")))
      (goto-char (point-min))
      (cl-mapc (lambda (window start)
                 (set-window-start window (if reset (point-min) (min start (point-max))) t))
               windows starts))))

(defun +agent-history--scroll-preview (lines)
  "Scroll the preview window by LINES without taking picker focus."
  (when-let* ((window (get-buffer-window (current-buffer) t)))
    (save-excursion
      (goto-char (window-start window))
      (vertical-motion lines window)
      (set-window-start window (point) t)
      (when (and (> lines 0)
                 (save-excursion
                   (vertical-motion (window-body-height window) window)
                   (eobp)))
        (+agent-history--preview-more)))))

(defun +agent-history--unmount-preview ()
  "Clear the reusable picker buffer."
  (let ((inhibit-read-only t)) (erase-buffer)))

(defvar-keymap +agent-history-view-mode-map
  "<" #'+agent-history/view-earlier
  ">" #'+agent-history/view-newer
  "r" #'+agent-history/view-resume
  "o" #'+agent-history/view-transcript
  "q" #'+agent-history--reader-close)

(define-minor-mode +agent-history-view-mode
  "Navigate saved Agent Shell conversations."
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
               (markdown (mapconcat #'cdr messages "\n\n"))
               (inhibit-read-only t))
    (setq +agent-history--view-index index +agent-history--view-next next
          +agent-history--view-page (list :index index :entries messages :older next :markdown markdown))
    (erase-buffer)
    (insert (propertize (or (plist-get +agent-history--view-row :title)
                            (plist-get +agent-history--view-row :id)) 'face 'bold) "\n")
    (dolist (action (list (and next '("Older" . +agent-history/view-earlier))
                          (and (> index 0) '("Newer" . +agent-history/view-newer))
                          '("Resume" . +agent-history/view-resume)
                          '("Source" . +agent-history/view-transcript)
                          '("Copy page" . +agent-history--copy-page)))
      (when action
        (insert-text-button (car action) 'action (lambda (_) (funcall (cdr action))))
        (insert "  ")))
    (insert "\n\n")
    (dolist (message messages)
      (insert "## " (if (equal (car message) "user") "You" "Agent")
              "\n\n" (cdr message) "\n\n"))
    (goto-char (point-min))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (set-window-start window (point-min) t))))

(defun +agent-history--copy-page ()
  "Copy the Markdown for the displayed page."
  (kill-new (plist-get +agent-history--view-page :markdown)))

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

(defun +agent-history-view (row)
  "Open the saved conversation ROW in a read-only Markdown buffer."
  (let* ((title (replace-regexp-in-string "[\n\r\t ]+" " " (or (plist-get row :title) (plist-get row :id))))
         (name (format "*History: %s*" (truncate-string-to-width title 48 nil nil "…")))
         (existing (get-buffer name))
         (buffer (if (and existing (not (equal row (buffer-local-value '+agent-history--view-row existing))))
                     (generate-new-buffer name)
                   (get-buffer-create name)))
         (directory (+agent-history--directory row default-directory)))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (unless (and +agent-history-view-mode (equal row +agent-history--view-row))
        (let ((cursor (or (when-let* ((file (plist-get row :file)))
                            (ignore-errors (file-attribute-size (file-attributes file))))
                          t)))
          (markdown-view-mode)
          (setq-local default-directory directory
                      +agent-history--view-row row
                      +agent-history--view-cursors (list (cons cursor +agent-history--view-initial)))
          (+agent-history-view-mode 1)
          (+agent-history--set-view-page 0 cursor +agent-history--view-initial))))
    buffer))

(provide 'tools/agent/history-ui)
;;; history-ui.el ends here
