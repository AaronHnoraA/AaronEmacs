;;; +agent-render.el --- Bounded hidden agent rendering -*- lexical-binding: t; -*-

;;; Commentary:
;; Keep raw output in Agent Shell and let the presentation paint its prose.
;; The adapter uses Agent Shell's state, fragment and Markdown render contracts.
;; Transport, events, permissions and process lifetime are never intercepted.

;;; Code:
(require 'cl-lib)
(require 'map)
(require 'agent-shell)
(require 'tools/agent/views)

(defgroup +agent-render nil "Agent display performance." :group 'applications)
(defcustom +agent-render-policy 'always
  "Render output always, only when visible, or never (headless).
Managed sessions use a buffer-local `visible' policy."
  :type '(choice (const always) (const visible) (const never)) :group '+agent-render)
(defcustom +agent-render-cache-max-bytes (* 4 1024 1024)
  "Maximum approximate deferred bytes per buffer; discard oldest first."
  :type 'natnum :group '+agent-render)
(defvar-local +agent-render--pending nil "FIFO of pending render operations.")
(defvar-local +agent-render--tail nil)
(defvar-local +agent-render--bytes 0)
(defvar +agent-render--replaying nil)
(defvar-local +agent-render--projected-prose nil
  "Non-nil while the WebView owns the rendering of this session's agent replies.")
(defvar +agent-render--bounded-copy nil
  "Keep transcript copies within their requested range.")
(defvar-local +agent-render--native-labels-pending nil)

(defun +agent-render--arm-stream (original state)
  "Batch replies until a transcript boundary while only the projection is shown."
  (unless (when-let* ((buffer (map-elt state :buffer))
                      ((buffer-live-p buffer))
                      ((buffer-local-value '+agent-render--projected-prose buffer))
                      (pending (map-elt state :stream-render-pending)))
            (and (not (map-elt pending :above-last-prompt))
                 (string-suffix-p "-agent_message_chunk" (map-elt pending :block-id))
                 (not (get-buffer-window buffer 'visible))))
    (funcall original state)))

(defun +agent-render--stream-waiting-p ()
  "Return non-nil when the projection has parked a native stream batch."
  (and +agent-render--projected-prose
       (map-elt agent-shell--state :stream-render-pending)
       (not (map-elt agent-shell--state :stream-render-timer))))

(defun +agent-render--relabel (original)
  "Defer native chat labels when a hidden shell is projected into a WebView."
  (if (and +agent-render--projected-prose
           (not (get-buffer-window (current-buffer) 'visible)))
      (setq +agent-render--native-labels-pending t)
    (setq +agent-render--native-labels-pending nil)
    (funcall original)))

(defun +agent-render-native-labels (buffer)
  "Refresh BUFFER's deferred transcript after mounting its native presentation."
  (with-current-buffer buffer
    (when (or +agent-render--pending (+agent-render--stream-waiting-p))
      (+agent-render-flush))
    (when (and +agent-render--native-labels-pending
               (bound-and-true-p agent-shell-chat-mode))
      (agent-shell-chat--relabel))))

(defun +agent-render--markdown (original &rest arguments)
  "Preserve source Markdown for replies shown in the WebView conversation."
  (if (and +agent-render--projected-prose
           (eq (get-text-property (point-min) 'agent-shell-ui-section) 'body)
           (when-let* ((state (get-text-property (point-min) 'agent-shell-ui-state))
                       (id (map-elt state :qualified-id)))
             (string-suffix-p "-agent_message_chunk" id))
           (not (get-buffer-window (current-buffer) t)))
      (when-let* ((start (text-property-not-all (point-min) (point-max)
                                                '+agent-render-source t)))
        (with-silent-modifications
          (put-text-property start (point-max) '+agent-render-source t)))
    (when (text-property-any (point-min) (point-max) '+agent-render-source t)
      (with-silent-modifications
        (remove-text-properties (point-min) (point-max) '(+agent-render-source nil))))
    (apply original arguments)))

(with-eval-after-load 'agent-shell-chat-mode
  (advice-add 'agent-shell-chat--relabel :around #'+agent-render--relabel))

(defun +agent-render--with-styled-copy (function beg end)
  "Call FUNCTION on a scratch copy of BEG through END with native Markdown styling."
  (let* ((start (if (and (> beg (point-min)) (get-text-property beg '+agent-render-source)
                         (get-text-property (1- beg) '+agent-render-source))
                    (previous-single-property-change beg '+agent-render-source nil (point-min))
                  beg))
         (finish (if (get-text-property end '+agent-render-source)
                     (next-single-property-change end '+agent-render-source nil (point-max))
                   end))
         (source (buffer-substring start finish))
         (chrome (seq-filter (lambda (overlay) (overlay-get overlay 'agent-shell-chat--tag))
                             (overlays-in start finish)))
         (origin-state agent-shell--state))
    (with-temp-buffer
      (let ((agent-shell--state origin-state)
            (+agent-render--projected-prose nil)
            (inhibit-read-only t))
        (insert source)
        (dolist (overlay chrome)
          (let ((copy (make-overlay (1+ (- (max start (overlay-start overlay)) start))
                                    (1+ (- (min finish (overlay-end overlay)) start)))))
            (cl-loop for (k v) on (overlay-properties overlay) by #'cddr
                     do (overlay-put copy k v))))
        (let ((first (copy-marker (1+ (- beg start))))
              (last (copy-marker (1+ (- end start)) t))
              match)
          (goto-char (point-min))
          (while (setq match (text-property-search-forward '+agent-render-source t #'eq))
            (save-restriction
              (narrow-to-region (prop-match-beginning match) (prop-match-end match))
              (agent-shell--render-markdown :complete t :render-images nil
                                            :external-renderers nil :highlight-blocks nil)
              (goto-char (point-max))))
          (funcall function (marker-position first) (marker-position last)))))))

(defun +agent-render--copy-markdown (original beg end)
  "Preserve native transcript heading nesting in the copied Markdown."
  (if (and (not +agent-render--bounded-copy)
           (text-property-any beg end '+agent-render-source t))
      (+agent-render--with-styled-copy original beg end)
    (funcall original beg end)))

(defun +agent-render--copy-output (original &rest arguments)
  "Preserve the native command for copying rendered output."
  (let* ((filter filter-buffer-substring-function)
         (filter-buffer-substring-function
          (lambda (beg end delete)
            (if (and (not delete) (text-property-any beg end '+agent-render-source t))
                (+agent-render--with-styled-copy
                 (lambda (start finish) (funcall filter start finish nil)) beg end)
              (funcall filter beg end delete)))))
    (apply original arguments)))

(defun +agent-render--dispatch (original arguments)
  "Render ORIGINAL with ARGUMENTS, or enqueue it in bounded O(1) FIFO storage."
  (let* ((state (plist-get arguments :state))
         (buffer (map-elt state :buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (if (or +agent-render--replaying
                (eq +agent-render-policy 'always)
                (and (eq +agent-render-policy 'visible) (+agent-view-visible-p buffer t)))
            (apply original arguments)
          ;; Queue the older reply before the fragment that supersedes it.
          (agent-shell--flush-stream-render state)
          (let* (;; STATE remains live while hidden.  Pin the turn namespace
                 ;; now so later submissions cannot move earlier output.
                 (arguments (if (plist-get arguments :namespace-id) arguments
                              (plist-put (copy-sequence arguments) :namespace-id
                                         (map-elt state :request-count))))
                 (bytes (+ 64 (cl-loop for value in arguments when (stringp value)
                                     sum (string-bytes value))))
                 (cell (list (list bytes original arguments))))
            (if +agent-render--tail (setcdr +agent-render--tail cell)
              (setq +agent-render--pending cell))
            (setq +agent-render--tail cell)
            (cl-incf +agent-render--bytes bytes)
            (while (> +agent-render--bytes (max 0 +agent-render-cache-max-bytes))
              (cl-decf +agent-render--bytes (caar +agent-render--pending))
              (setq +agent-render--pending (cdr +agent-render--pending)))
            (unless +agent-render--pending (setq +agent-render--tail nil))
            nil))))))

(defun +agent-render--fragment (original &rest arguments)
  "Defer expensive fragment rendering when appropriate."
  (+agent-render--dispatch original arguments))
(defun +agent-render--text (original &rest arguments)
  "Defer text rendering without deferring ACP notifications."
  (+agent-render--dispatch original arguments))

(defun +agent-render-flush (&optional buffer)
  "Replay BUFFER's pending output and its current stream batch in arrival order."
  (interactive)
  (with-current-buffer (or buffer (current-buffer))
    (let ((operations +agent-render--pending)
          (state agent-shell--state)
          (+agent-render--replaying t))
      (setq +agent-render--pending nil +agent-render--tail nil
            +agent-render--bytes 0)
      (let ((stream (map-elt state :stream-render-pending)))
        ;; The old operations call the stream flush themselves. Keep the
        ;; newer batch out of reach until the old operations have landed.
        (when stream (map-put! state :stream-render-pending nil))
        (unwind-protect
            (dolist (operation operations)
              (condition-case err
                  (apply (nth 1 operation) (nth 2 operation))
                (error (display-warning '+agent-render (error-message-string err) :warning))))
          (when stream (map-put! state :stream-render-pending stream)))
        (agent-shell--flush-stream-render state)))))

(defun +agent-render--visible (frame)
  "Flush the agent buffers FRAME's windows now show.
The global value of `window-buffer-change-functions' receives the frame; only
a buffer-local entry is passed a window."
  (dolist (window (window-list frame 'nomini))
    (let ((displayed (window-buffer window)))
      (with-current-buffer (+agent-view-session displayed)
        (when (or (and +agent-render--pending (eq +agent-render-policy 'visible))
                  (and (eq displayed (current-buffer)) (+agent-render--stream-waiting-p)))
          (+agent-render-flush))))))

(define-minor-mode +agent-render-mode
  "Enable the optional hidden rendering adapter globally.
Disabling flushes queued output and leaves normal upstream behavior."
  :global t :group '+agent-render
  (if +agent-render-mode
      (progn
        (advice-add 'agent-shell--update-fragment :around #'+agent-render--fragment)
        (advice-add 'agent-shell--update-text :around #'+agent-render--text)
        (advice-add 'agent-shell--arm-stream-render-timer :around #'+agent-render--arm-stream)
        (advice-add 'agent-shell--render-markdown :around #'+agent-render--markdown)
        (advice-add 'agent-shell--buffer-markdown-substring :around #'+agent-render--copy-markdown)
        (advice-add 'agent-shell-copy-last-output :around #'+agent-render--copy-output)
        (add-hook 'window-buffer-change-functions #'+agent-render--visible))
    (advice-remove 'agent-shell--update-fragment #'+agent-render--fragment)
    (advice-remove 'agent-shell--update-text #'+agent-render--text)
    (advice-remove 'agent-shell--arm-stream-render-timer #'+agent-render--arm-stream)
    (advice-remove 'agent-shell--render-markdown #'+agent-render--markdown)
    (advice-remove 'agent-shell--buffer-markdown-substring #'+agent-render--copy-markdown)
    (advice-remove 'agent-shell-copy-last-output #'+agent-render--copy-output)
    (remove-hook 'window-buffer-change-functions #'+agent-render--visible)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (or +agent-render--pending (+agent-render--stream-waiting-p))
          (+agent-render-flush))))))

(provide 'tools/agent/render)
;;; +agent-render.el ends here
