;;; aaron-ui-docs.el --- Aaron Markdown document reader -*- lexical-binding: t; -*-

(require 'aaron-ui-flutter)

(autoload 'config-board "config-tools" nil t)
(autoload '+config/ask-agent "tools/agent/config" nil t)

(defvar aaron-ui-docs--catalog nil
  "Ordered Markdown pages linked from the documentation home.")

(defun aaron-ui-docs--action-field (action field)
  "Return FIELD from ACTION, accepting legacy label/function cons cells."
  (if (keywordp (car action))
      (plist-get action field)
    (pcase field
      (:label (car action))
      (:command (cdr action)))))

;;;###autoload
(defun aaron-ui-document-panel (file &optional title actions)
  "Open Markdown FILE in the Aaron reader.
TITLE and ACTIONS configure the graphical panel. The native reader opens
the source read-only when the graphical host is unavailable."
  (interactive
   (list (read-file-name "Markdown document: "
                         (expand-file-name "docs/" user-emacs-directory) nil t)))
  (let ((file (expand-file-name file)))
    (unless (and (file-readable-p file)
                 (equal (downcase (or (file-name-extension file) "")) "md"))
      (user-error "Not a readable Markdown document: %s" file))
    (if (and (not noninteractive) (display-graphic-p)
             (not (file-remote-p file)) (aaron-ui-flutter-available-p))
        (progn
          (require 'aaron-ui-docs-flutter)
          (aaron-ui-docs-flutter-show file title actions))
      (find-file-read-only file))))

;;;###autoload
(defun config-manual-panel ()
  "Read this configuration's own docs in the Aaron document reader."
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
  "Open the Emacs and Noema documentation map in the Aaron document reader."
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
    (setq aaron-ui-docs--catalog catalog)
    (aaron-ui-document-panel
     file "Emacs · Noema 文档"
     (list (list :label "Ask · 询问配置" :keep-open t
                 :command (lambda ()
                            (call-interactively #'+config/ask-agent)))
           (cons "Emacs 官方手册" #'info-emacs-manual)))))

(provide 'aaron-ui-docs)
;;; aaron-ui-docs.el ends here
