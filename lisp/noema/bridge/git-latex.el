;;; git-latex.el --- Import Git LaTeX changes into Noema -*- lexical-binding: t; -*-

(require 'button)
(require 'cl-lib)

(declare-function +noema--current-note-file "noema/bridge/config" ())
(declare-function +noema--host-file "noema/bridge/config" (file))
(declare-function +noema--ensure-server "noema/bridge/config" (&optional callback))
(declare-function +noema-api-call "noema/bridge/config" (channel args callback &optional timeout))
(declare-function remote-gateway-defer "remote-gateway" (&optional timeout))
(declare-function remote-gateway-resolve "remote-gateway" (deferred result))

(defvar +noema--git-latex-reviews (make-hash-table :test #'equal))

(defun +noema--git-latex-request (file source scope &optional output)
  "Start a Git import of FILE from SOURCE for SCOPE, with optional OUTPUT."
  (+noema-api-call
   "noema:api:latex:git-import"
   (vector (append (list (cons 'file file) (cons 'source source) (cons 'scope scope))
                   (and output (list (cons 'outputPath output)))))
   (lambda (result problem)
     (cond
      (problem (message "Noema Git: %s" (or (alist-get 'message problem) problem)))
      ((eq (alist-get 'needsTarget result) t)
       (if output
           (message "Noema Git: choose an existing Git-tracked .tex file")
         (run-at-time
          0 nil
          (lambda ()
            (let ((path (read-file-name "Git-tracked TeX for this note: " (file-name-directory file)
                                        nil t nil
                                        (lambda (candidate)
                                          (or (file-directory-p candidate)
                                              (string-match-p "\\.tex\\'" candidate))))))
              (+noema--git-latex-request file source scope (+noema--host-file path)))))))
      (t (message "%s queued" (if (equal source "local") "Noema Git merge" "Noema Git update")))))
   30))

(defun +noema--git-latex-start (source scope)
  "Import LaTeX for SCOPE from the Git SOURCE selected by the command."
  (let ((file (+noema--current-note-file)))
    (unless file (user-error "Open a saved Noema Markdown note first"))
    (when (and buffer-file-name (buffer-modified-p))
      (user-error "Save this Markdown buffer before importing Git changes"))
    (let ((target (+noema--host-file file)))
      (+noema--ensure-server
       (lambda () (+noema--git-latex-request target source scope))))))

;;;###autoload
(defun noema-git-update-note ()
  "Fetch the configured upstream and import LaTeX changes for this note."
  (interactive)
  (+noema--git-latex-start "upstream" "note"))

;;;###autoload
(defun noema-git-update-project ()
  "Fetch the configured upstream once and import LaTeX changes for linked notes."
  (interactive)
  (+noema--git-latex-start "upstream" "project"))

;;;###autoload
(defun noema-git-merge (project)
  "Import LaTeX changes from local Git HEAD.
With prefix PROJECT, import changes for all linked notes in the repository."
  (interactive "P")
  (+noema--git-latex-start "local" (if project "project" "note")))

;;;###autoload
(defun noema-git-update-cancel ()
  "Cancel an active Noema Git update or Git merge."
  (interactive)
  (+noema-api-call
   "noema:api:tasks:list" [((kind . "latex-git-import") (activeOnly . t))]
   (lambda (result problem)
     (let ((choices
             (mapcar (lambda (task)
                       (let ((id (alist-get 'id task))
                             (file (alist-get 'file (alist-get 'metadata task))))
                         (cons (format "%s · %s · %s" (alist-get 'title task) file (substring id 0 8)) id)))
                     (append (alist-get 'tasks result) nil))))
       (cond
        (problem (message "Noema Git: %s" (or (alist-get 'message problem) problem)))
        ((null choices) (message "No active Noema Git imports"))
        (t
         (run-at-time
          0 nil
          (lambda ()
            (let ((id (if (cdr choices)
                          (cdr (assoc (completing-read "Cancel Git import: " choices nil t) choices))
                        (cdar choices))))
              (+noema-api-call
               "noema:api:tasks:cancel" (vector (list (cons 'id id)))
               (lambda (_result error)
                 (if error (message "Noema Git cancellation failed")
                   (message "Noema Git cancellation requested")))))))))))))

(defun +noema--git-latex-review (params _client)
  "Show the Git export diff from PARAMS and wait for a decision."
  (let* ((id (alist-get 'id params))
         (output (alist-get 'outputPath params))
         (diff (alist-get 'diff params))
         (conflicts (eq (alist-get 'conflicts params) t))
         (can-apply (eq (alist-get 'canApply params) t)))
    (unless (and (stringp id) (stringp output) (stringp diff)
                 (not (gethash id +noema--git-latex-reviews)))
      (error "Invalid Git export review"))
    (let ((decision (remote-gateway-defer 1800))
          (buffer (generate-new-buffer "*Noema Git Export Review*"))
          answered)
      (cl-labels ((finish (accepted)
                    (unless answered
                      (setq answered t)
                      (remhash id +noema--git-latex-reviews)
                      (ignore-errors
                        (remote-gateway-resolve decision (list (cons 'accepted (if accepted t :json-false))))))))
        (puthash id buffer +noema--git-latex-reviews)
        (with-current-buffer buffer
          (insert output "\n\n")
          (when can-apply
            (insert-text-button (if conflicts "Keep current versions of conflicted files" "Apply export") 'follow-link t
                                'action (lambda (_) (finish t) (kill-buffer buffer)))
            (insert "    "))
          (insert-text-button (if can-apply "Discard" "Close") 'follow-link t
                              'action (lambda (_) (kill-buffer buffer)))
          (insert "\n\n" diff)
          (goto-char (point-min))
          (special-mode)
          (add-hook 'kill-buffer-hook (lambda () (finish nil)) nil t))
        (run-at-time 0 nil (lambda () (when (buffer-live-p buffer) (pop-to-buffer buffer)))))
      decision)))

(defun +noema--git-latex-review-cancel (params _client)
  "Close the review canceled by the host."
  (when-let* ((buffer (gethash (alist-get 'id params) +noema--git-latex-reviews))
              ((buffer-live-p buffer)))
    (run-at-time 0 nil #'kill-buffer buffer))
  '((ok . t)))

(provide 'noema/bridge/git-latex)
;;; git-latex.el ends here
