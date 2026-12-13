;;; tools/agent/appearance.el --- Agent theme and submission cues -*- lexical-binding: t; -*-

;;; Code:
(require 'aaron-ui)
(require 'agent-shell)
(require 'map)
(require 'subr-x)

(defvar +agent-acp-changed-functions)
(defvar +agent-acp--held-prompts)
(declare-function +agent-acp-busy-p "tools/agent/acp" (buffer))
(declare-function +agent-acp-input-frozen-p "tools/agent/acp" (buffer))
(declare-function +agent-acp-can-steer-p "tools/agent/acp" (&optional buffer))
(declare-function +agent-acp-client-exited-p "tools/agent/acp" (buffer))
(declare-function +agent-acp-held-prompt-count "tools/agent/acp" (buffer))
(declare-function +agent-acp-pending-prompt-count "tools/agent/acp" (buffer))
(declare-function +agent-shell-busy-submit-steer-or-queue "tools/agent/config" (prompt))
(declare-function +agent-gpu-chat--refresh-chrome "tools/agent/gpu-chat" (buffer))
(defvar +agent-chat--welcome-enabled nil)

(defun +agent-chat--start (original &rest arguments)
  "Start a session whose presentation is supplied by the Aaron chat UI."
  (let ((+agent-chat--welcome-enabled (or +agent-chat--welcome-enabled agent-shell-show-welcome-message))
        (agent-shell-show-welcome-message nil)
        (agent-shell-header-style nil))
    (apply original arguments)))

(defconst +agent-chat--bootstrap-chrome
  '("starting" "agent_capabilities" "available_commands_update"
    "available_config_options" "available_models" "available_modes")
  "Native bootstrap blocks displayed only in the chat's startup log.")

(defvar-local +agent-chat--startup-log nil
  "Native bootstrap sections by block ID, capped per section.")

(defun +agent-chat--bootstrap-fragment (original &rest arguments)
  "Record Agent Shell's startup text for the chat and render other blocks normally."
  (let* ((id (plist-get arguments :block-id))
         (buffer (map-elt (plist-get arguments :state) :buffer))
         (record (and (stringp id) (buffer-live-p buffer))))
    (when record
      (with-current-buffer buffer
        (let* ((previous (alist-get id +agent-chat--startup-log nil nil #'equal))
               (body (plist-get arguments :body))
               (title (or (plist-get arguments :label-left) (car previous) id))
               (prefix (and (not (plist-get arguments :create-new))
                            (or (not body) (plist-get arguments :append))
                            (cdr previous)))
               (text (concat prefix (and body (substring-no-properties
                                                body 0 (min (- 6000 (length prefix)) (length body)))))))
          (when (or previous (< (length +agent-chat--startup-log) 24))
            (setf (alist-get id +agent-chat--startup-log nil nil #'equal)
                  (cons (substring-no-properties title) text))
            (when (fboundp '+agent-gpu-chat--refresh-chrome)
              (+agent-gpu-chat--refresh-chrome buffer))))))
    (unless (and record (member id +agent-chat--bootstrap-chrome))
      (apply original arguments))))

(defun +agent-appearance-apply-faces-h (&rest _)
  "Apply Aaron's current palette to native agent faces."
  (dolist (entry '((agent-shell-prompt accent-teal semi-bold)
                   (agent-shell-chat-me-label accent-teal semi-bold)
                   (agent-shell-chat-agent-label role-faded normal)
                   (agent-shell-section-heading role-strong semi-bold)
                   (agent-shell-section-annotation role-faded normal)
                   (agent-shell-thought-body role-faded normal)
                   (agent-shell-secondary role-faded normal)
                   (agent-shell-pending role-faded normal)
                   (agent-shell-success accent-green normal)
                   (agent-shell-warning accent-yellow semi-bold)
                   (agent-shell-error role-critical semi-bold)))
    (aaron-ui-set-face (car entry) :foreground (nth 1 entry)
                      :background 'unspecified :weight (nth 2 entry)
                      :box nil :inverse-video nil :extend nil))
  ;; Authored text keeps the normal body face; emphasis belongs to the prompt.
  (aaron-ui-set-face 'agent-shell-input :inherit 'default
                    :foreground 'unspecified :background 'unspecified
                    :weight 'normal :box 'unspecified :extend nil))

(defun +agent-input--submission (function)
  "Describe the actual busy submission FUNCTION without invoking it."
  (cond
   ((eq function #'+agent-shell-busy-submit-steer-or-queue)
    (if (+agent-acp-can-steer-p) "steer" "queue"))
   ((memq function '(agent-shell-busy-submit-queue agent-shell-prompt-queue)) "queue")
   ((eq function 'agent-shell-busy-submit-steer)
    (if (agent-shell-steering-supported-p) "steer" "queue"))
   (t "send")))

(defun +agent-input--hint ()
  "Return a bounded input hint using only this session's in-memory state."
  (let* ((buffer (current-buffer))
         (busy (+agent-acp-busy-p buffer))
         (count (+agent-acp-pending-prompt-count buffer))
         (held (+agent-acp-held-prompt-count buffer))
         (next (or (car +agent-acp--held-prompts)
                   (car (map-elt agent-shell--state :pending-prompts))))
         (hint (cond
                ((+agent-acp-client-exited-p buffer) " Client exited · /restart to reconnect")
                ((not (map-elt agent-shell--state :init-finished)) " Connecting · draft stays editable")
                ((and busy (+agent-acp-input-frozen-p buffer))
                 " Cmd-RET queue (this turn's input is frozen) · C-c C-c stop")
                (busy
                 (format " Cmd-RET %s · Cmd-S-RET %s · C-c C-c stop"
                         (+agent-input--submission agent-shell-busy-submit-default-function)
                         (+agent-input--submission agent-shell-busy-submit-override-function)))
                (t " Cmd-RET send · RET newline · / commands · C-c C-z actions"))))
    (concat
     (propertize hint 'face 'agent-shell-secondary)
     (when (> count 0)
       (concat
        "\n"
        (propertize (format " Queue %d%s · /queue" count
                            (if (> held 0) (format " (%d held)" held) ""))
                    'face (if (> held 0) 'agent-shell-warning 'agent-shell-secondary))
        (when (stringp next)
          (propertize
           (format " · %s: %s" (if (> held 0) "held" "next")
                   (truncate-string-to-width
                    (string-trim (replace-regexp-in-string
                                  "[\n\r\t ]+" " " (substring next 0 (min 160 (length next)))))
                    40 nil nil "…"))
           'face 'agent-shell-secondary))))
     "\n")))

(defun +agent-input-beginning-of-line (arg)
  "Move ARG lines as usual, stopping at the editable input's boundary."
  (interactive "p")
  (let* ((start (and (derived-mode-p 'agent-shell-mode) (agent-shell--prompt-input-start)))
         (input (and start (>= (point) (marker-position (car comint-last-prompt))))))
    (move-beginning-of-line arg)
    (when (and input (< (point) start)) (goto-char start))))

(defvar +agent-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap move-beginning-of-line] #'+agent-input-beginning-of-line)
    map))

(define-minor-mode +agent-input-mode
  "Show submission and queue cues in the current conversation."
  :lighter nil :keymap +agent-input-mode-map
  (let ((session (+agent-acp-command-buffer))
        (enabled +agent-input-mode))
    (with-current-buffer session
      (setq-local +agent-input-mode enabled)
      (run-hook-with-args '+agent-acp-changed-functions session))))

(defun +agent-input-enable-h ()
  "Start Agent Shell sessions with their composer cues enabled."
  (setq-local +agent-input-mode t))

(+agent-appearance-apply-faces-h)
(add-hook 'enable-theme-functions #'+agent-appearance-apply-faces-h)
(add-hook 'agent-shell-mode-hook #'+agent-input-enable-h)
(advice-add 'agent-shell--start :around #'+agent-chat--start)
(advice-add 'agent-shell--update-bootstrapping-fragment :around #'+agent-chat--bootstrap-fragment)

(provide 'tools/agent/appearance)
;;; tools/agent/appearance.el ends here
