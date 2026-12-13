;;; agent-shell-render-benchmark.el --- Existing Markdown render baseline -*- lexical-binding: t; -*-

;; emacs --batch -Q -L site-lisp/agent-shell -l test/agent-shell-render-benchmark.el

(require 'cl-lib)
(require 'agent-shell-markdown)

(defconst aaron-agent-render-benchmark--block
  (concat "## 检查结果\n\n"
          "A **bold** check with `inline` code and a [link](https://example.org).\n\n"
          "- First result\n- 第二项\n\n"
          "| 名称 | Count |\n| --- | ---: |\n| Check | 2 |\n\n"
          "```emacs-lisp\n(message \"done\")\n```\n\n"))

(defun aaron-agent-render-benchmark--live-heap ()
  "Estimate live bytes across Lisp object classes after GC."
  (cl-loop for (_type size live) in (garbage-collect)
           sum (* size live)))

(defun aaron-agent-render-benchmark--case (history chunks)
  "Measure the same CHUNKS after HISTORY completed blocks in one message."
  (let ((heap-before (aaron-agent-render-benchmark--live-heap))
        elapsed source-bytes heap-open overlays index)
    (with-temp-buffer
      (dotimes (_ history)
        (insert aaron-agent-render-benchmark--block))
      (setq source-bytes (+ (string-bytes (buffer-string))
                            (cl-loop for chunk in chunks
                                     sum (string-bytes chunk))))
      (agent-shell-markdown-replace-markup :render-images nil)
      (dolist (chunk chunks)
        (let ((start (current-time)))
          (goto-char (point-max))
          (insert chunk)
          (agent-shell-markdown-replace-markup :render-images nil)
          (push (* 1000 (float-time (time-subtract (current-time) start)))
                elapsed)))
      (agent-shell-markdown-replace-markup :complete t :render-images nil)
      (setq heap-open (aaron-agent-render-benchmark--live-heap)
            overlays (length (overlays-in (point-min) (point-max)))))
    (setq elapsed (sort elapsed #'<)
          index (1- (ceiling (* 0.95 (length elapsed)))))
    (list :history-blocks history :source-bytes source-bytes
          :samples (length elapsed) :p95-ms (nth index elapsed)
          :max-ms (car (last elapsed)) :overlays overlays
          :live-heap-open-delta (- heap-open heap-before)
          :live-heap-closed-delta
          (- (aaron-agent-render-benchmark--live-heap) heap-before))))

(let* ((suffix (apply #'concat (make-list 8 aaron-agent-render-benchmark--block)))
       (chunks (cl-loop for start from 0 below (length suffix) by 18
                        collect (substring suffix start
                                           (min (+ start 18) (length suffix))))))
  (aaron-agent-render-benchmark--case 2 chunks)
  (dolist (history '(16 256 1024))
    (prin1 (aaron-agent-render-benchmark--case history chunks))
    (terpri)))
