;;; aaron-ui-docs.el --- Aaron Markdown document reader -*- lexical-binding: t; -*-

(require 'cl-lib)

(autoload 'config-board "config-tools" nil t)
(autoload '+config/ask-agent "tools/agent/config" nil t)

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
TITLE and ACTIONS configure the read-only document header."
  (interactive
   (list (read-file-name "Markdown document: "
                         (expand-file-name "docs/" user-emacs-directory) nil t)))
  (let ((file (expand-file-name file)))
    (unless (and (file-readable-p file)
                 (equal (downcase (or (file-name-extension file) "")) "md"))
      (user-error "Not a readable Markdown document: %s" file))
    (let ((buffer (find-file-read-only file)))
      (with-current-buffer buffer
        (when (or title actions)
          (setq-local header-line-format
                      (cons (list :literal (or title ""))
                            (cl-loop for action in actions
                                     for label = (aaron-ui-docs--action-field action :label)
                                     for command = (aaron-ui-docs--action-field action :command)
                                     when (and label (commandp command))
                                     collect
                                     (let ((map (make-sparse-keymap)))
                                       (define-key map [header-line mouse-1]
                                                   (lambda () (interactive) (call-interactively command)))
                                       (propertize (concat "   " label) 'face 'link
                                                   'mouse-face 'highlight 'keymap map)))))))
      buffer)))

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
  (aaron-ui-document-panel
   (expand-file-name "docs/guide/documentation-center.md" user-emacs-directory)
   "Emacs · Noema 文档"
   (list (list :label "Ask · 询问配置" :keep-open t
               :command (lambda () (interactive) (call-interactively #'+config/ask-agent)))
         (cons "Emacs 官方手册" #'info-emacs-manual))))

(provide 'aaron-ui-docs)
;;; aaron-ui-docs.el ends here
