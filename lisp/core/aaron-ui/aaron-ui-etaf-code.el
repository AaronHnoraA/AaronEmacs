;;; aaron-ui-etaf-code.el --- Bounded ETAF Doc code blocks -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'aaron-ui-etaf)
(require 'etaf-doc)

(defconst aaron-ui-etaf-code-page-lines 40)
(defconst aaron-ui-etaf-code-page-characters 4096)

(defun aaron-ui-etaf-code--ranges (source)
  "Return contiguous code page ranges in SOURCE, preferring line boundaries."
  (let ((start 0) (length (length source)) ranges)
    (while (< start length)
      (let* ((limit (min length (+ start aaron-ui-etaf-code-page-characters)))
             (chunk (substring source start limit))
             (line 0)
             (cursor 0)
             newline)
        (while (and (< line aaron-ui-etaf-code-page-lines)
                    (setq newline (string-search "\n" chunk cursor)))
          (setq cursor (1+ newline)
                line (1+ line)))
        (let ((end (if (and (> cursor 0)
                            (or (= line aaron-ui-etaf-code-page-lines)
                                (< limit length)))
                       (+ start cursor)
                     limit)))
          (push (cons start end) ranges)
          (setq start end))))
    (vconcat (nreverse ranges))))

(defun aaron-ui-etaf-code--page-info (info source offset)
  "Adjust the first displayed line number in INFO for OFFSET into SOURCE."
  (if (not (string-match ":line-numbers\\(?:=\\([0-9]+\\)\\)?\\_>" info))
      info
    (let ((start (match-beginning 0))
          (end (match-end 0))
          (number (if (match-beginning 1) (string-to-number (match-string 1 info)) 1)))
      (concat (substring info 0 start)
              (format ":line-numbers=%d" (+ number (cl-count ?\n source :end offset)))
              (substring info end)))))

(etaf-define-component aaron-ui-etaf-code-pages (&key block environment ranges)
  "Lay out only the current code page and copy the complete source on request."
  :bindings ((page-ref (etaf-ref 0)))
  :render
  (let* ((page (etaf-value page-ref))
         (count (length ranges))
         (range (aref ranges page))
         (source (plist-get block :text))
         (info (or (plist-get block :info) ""))
         (slice (copy-sequence block))
         (env (plist-put (copy-sequence environment) :render-code-block nil))
         (label (or (plist-get block :lang) "Code")))
    (setq slice (plist-put slice :text (substring source (car range) (cdr range)))
          slice (plist-put slice :info (aaron-ui-etaf-code--page-info
                                        info source (car range)))
          slice (plist-put slice :header nil)
          slice (plist-put slice :frame nil))
    (etaf-view
     (column :width 'stretch
             :bgcolor (aaron-ui-color 'bg-code)
             :border (list '(px 1) 'solid (aaron-ui-color 'border-subtle))
       (flex :flex-flow '(row wrap) :gap '((lh 0) (ch 1)) :padding '((lh 0) (ch 2))
         (text :color (aaron-ui-color 'fg-muted) (expr label))
         (etaf-button :label "Copy code" :variant 'ghost
                      :on-press (lambda () (kill-new source))))
       (expr (etaf-doc-markdown-view-blocks (list slice) env t))
       (flex :flex-flow '(row wrap) :gap '((lh 0) (ch 1)) :padding '((lh 0) (ch 2))
         (etaf-button :label "Previous code page" :variant 'ghost :disabled (zerop page)
                      :on-press (lambda () (etaf-set-value page-ref (1- page))))
         (text :color (aaron-ui-color 'fg-muted) (expr (format "%d/%d" (1+ page) count)))
         (etaf-button :label "Next code page" :variant 'ghost :disabled (= (1+ page) count)
                      :on-press (lambda () (etaf-set-value page-ref (1+ page)))))))))

(defun aaron-ui-etaf-render-code-block (block environment)
  "Paginate large ordinary code BLOCK, using its original ENVIRONMENT."
  (let ((language (plist-get block :lang))
        (info (or (plist-get block :info) ""))
        (source (plist-get block :text)))
    ;; Other renderers and whole-fence decoration retain their original input.
    (unless (or (and language (assoc-string language etaf-doc-markdown-code-renderers t))
                (string-match-p "[{/]\\|:collapsed-lines\\b" info)
                (string-match-p (regexp-quote "[!code focus") (or source "")))
      (let ((ranges (aaron-ui-etaf-code--ranges source)))
        (when (> (length ranges) 1)
          (etaf-view (aaron-ui-etaf-code-pages :block block :environment environment
                                              :ranges ranges)))))))

(provide 'aaron-ui-etaf-code)

;;; aaron-ui-etaf-code.el ends here
