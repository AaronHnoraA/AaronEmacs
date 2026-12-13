;;; agent-shell-viewport.el --- Compatibility commands for the presentation -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The local presentation owns the composer and transcript. Keep the upstream
;; command names for user bindings and integrations using the previous API.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function agent-shell--shell-buffer "agent-shell" (&rest arguments))

(defvar agent-shell-viewport-display-function nil
  "Function that presents the session and optionally inserts a draft.")

(defvar agent-shell-viewport-command-function nil
  "Function that dispatches the old interactive commands to the presentation.")

(defconst agent-shell-viewport--suffix " [viewport]"
  "Suffix used to recognize a viewport buffer left over after upgrading.")

(defvar-local agent-shell-viewport--compose-snapshot nil
  "Saved draft read if a viewport from before the upgrade is still open.")

(defun agent-shell-viewport--shell-buffer (&optional viewport-buffer)
  "Return the shell for a legacy VIEWPORT-BUFFER, if still live."
  (when-let* ((name (buffer-name (or viewport-buffer (current-buffer))))
              ((string-suffix-p agent-shell-viewport--suffix name)))
    (get-buffer (string-remove-suffix agent-shell-viewport--suffix name))))

(cl-defun agent-shell-viewport--buffer (&key shell-buffer existing-only)
  "Look up an old buffer for SHELL-BUFFER without creating a viewport.
EXISTING-ONLY is accepted for callers using the previous signature."
  (ignore existing-only)
  (when-let* ((shell (or shell-buffer (agent-shell--shell-buffer :no-create t)))
              (name (buffer-name shell)))
    (get-buffer (concat name agent-shell-viewport--suffix))))

(defun agent-shell-viewport--show-buffer (&rest arguments)
  "Forward the existing composer request ARGUMENTS to the presentation."
  (unless agent-shell-viewport-display-function
    (user-error "No Agent Shell presentation is configured"))
  (apply agent-shell-viewport-display-function arguments))

(defun agent-shell-viewport--command (action &rest arguments)
  "Forward ACTION and ARGUMENTS to the presentation."
  (unless agent-shell-viewport-command-function
    (user-error "No Agent Shell presentation is configured"))
  (apply agent-shell-viewport-command-function action arguments))

(defmacro agent-shell-viewport--define-command (name doc action &rest arguments)
  "Define public compatibility command NAME to invoke ACTION with ARGUMENTS."
  `(defun ,name ()
     ,doc
     (interactive)
     (agent-shell-viewport--command ',action ,@arguments)))

(defun agent-shell-viewport-compose-send (&optional keep-composing)
  "Submit the active draft. KEEP-COMPOSING leaves input open."
  (interactive "P")
  (agent-shell-viewport--command 'send nil
                                 (and (not keep-composing)
                                      (bound-and-true-p agent-shell-viewport-dismiss-on-send))))

(defun agent-shell-viewport-compose-send-override (&optional keep-composing)
  "Submit via the override route. KEEP-COMPOSING leaves input open."
  (interactive "P")
  (agent-shell-viewport--command 'send t
                                 (and (not keep-composing)
                                      (bound-and-true-p agent-shell-viewport-dismiss-on-send))))

(cl-defun agent-shell-viewport-next-page (&key backwards start-at-top n)
  "Move N history pages forward, or BACKWARDS when requested.
START-AT-TOP aligns the resulting page at its start."
  (interactive (list :n (prefix-numeric-value current-prefix-arg)))
  (agent-shell-viewport--command 'page (if backwards (- (or n 1)) (or n 1))
                                 start-at-top))

(defun agent-shell-viewport-previous-page (&optional n)
  "Move N pages backward in the current conversation."
  (interactive "p")
  (agent-shell-viewport-next-page :backwards t :start-at-top t :n n))

(defun agent-shell-viewport-next-item (&optional leave-table)
  "Focus the next item in the current conversation.
LEAVE-TABLE is accepted for compatibility with the old keymap."
  (interactive "P")
  (ignore leave-table)
  (agent-shell-viewport--command 'item 1))

(defun agent-shell-viewport-previous-item (&optional leave-table)
  "Focus the previous item in the current conversation.
LEAVE-TABLE is accepted for compatibility with the old keymap."
  (interactive "P")
  (ignore leave-table)
  (agent-shell-viewport--command 'item -1))

(agent-shell-viewport--define-command agent-shell-viewport-compose-send-and-dismiss
  "Submit the draft and hide its view." send nil t)
(agent-shell-viewport--define-command agent-shell-viewport-compose-send-and-wait-for-response
  "Submit the draft and show the response as it arrives." send nil nil)
(defalias 'agent-shell-viewport-compose-send-and-kill #'agent-shell-viewport-compose-send-and-dismiss)
(agent-shell-viewport--define-command agent-shell-viewport-compose-cancel
  "Leave the editor and return to the latest conversation." cancel)
(agent-shell-viewport--define-command agent-shell-viewport-view-last
  "Read the latest conversation in the presentation." latest)
(defalias 'agent-shell-viewport-compose-peek-last #'agent-shell-viewport-view-last)
(defalias 'agent-shell-viewport-refresh #'agent-shell-viewport-view-last)
(agent-shell-viewport--define-command agent-shell-viewport-reply
  "Compose a reply, quoting the selected conversation text when present." quote nil)
(agent-shell-viewport--define-command agent-shell-viewport-quote-reply
  "Compose a reply quoting the latest response." quote t)
(agent-shell-viewport--define-command agent-shell-viewport-previous-history
  "Recall the preceding prompt." prompt-history 1)
(agent-shell-viewport--define-command agent-shell-viewport-next-history
  "Recall the following prompt." prompt-history -1)
(agent-shell-viewport--define-command agent-shell-viewport-search-history
  "Pick a prompt from history." search-prompts)
(agent-shell-viewport--define-command agent-shell-viewport-help-menu
  "Open the conversation's actions." actions)
(defalias 'agent-shell-viewport-compose-help-menu #'agent-shell-viewport-help-menu)

(agent-shell-viewport--define-command agent-shell-viewport-reply-yes "Reply yes." reply "yes")
(agent-shell-viewport--define-command agent-shell-viewport-reply-1 "Reply 1." reply "1")
(agent-shell-viewport--define-command agent-shell-viewport-reply-2 "Reply 2." reply "2")
(agent-shell-viewport--define-command agent-shell-viewport-reply-3 "Reply 3." reply "3")
(agent-shell-viewport--define-command agent-shell-viewport-reply-4 "Reply 4." reply "4")
(agent-shell-viewport--define-command agent-shell-viewport-reply-5 "Reply 5." reply "5")
(agent-shell-viewport--define-command agent-shell-viewport-reply-6 "Reply 6." reply "6")
(agent-shell-viewport--define-command agent-shell-viewport-reply-7 "Reply 7." reply "7")
(agent-shell-viewport--define-command agent-shell-viewport-reply-8 "Reply 8." reply "8")
(agent-shell-viewport--define-command agent-shell-viewport-reply-9 "Reply 9." reply "9")
(agent-shell-viewport--define-command agent-shell-viewport-reply-more "Reply more." reply "more")
(agent-shell-viewport--define-command agent-shell-viewport-reply-again "Reply again." reply "again")
(agent-shell-viewport--define-command agent-shell-viewport-reply-continue "Reply continue." reply "continue")

(defalias 'agent-shell-viewport-interrupt #'agent-shell-interrupt)
(defalias 'agent-shell-viewport-set-session-model #'agent-shell-set-session-model)
(defalias 'agent-shell-viewport-set-session-mode #'agent-shell-set-session-mode)
(defalias 'agent-shell-viewport-set-session-thought-level #'agent-shell-set-session-thought-level)
(defalias 'agent-shell-viewport-cycle-session-mode #'agent-shell-cycle-session-mode)
(defalias 'agent-shell-viewport-view-traffic #'agent-shell-view-traffic)
(defalias 'agent-shell-viewport-save-traffic #'agent-shell-save-traffic)
(defalias 'agent-shell-viewport-view-acp-logs #'agent-shell-view-acp-logs)
(defalias 'agent-shell-viewport-prompt-queue #'agent-shell-prompt-queue)
(defalias 'agent-shell-viewport-prompt-queue-resume #'agent-shell-prompt-queue-resume)
(defalias 'agent-shell-viewport-prompt-queue-remove #'agent-shell-prompt-queue-remove)
(defalias 'agent-shell-viewport-copy-session-id #'agent-shell-copy-session-id)
(defalias 'agent-shell-viewport-open-transcript #'agent-shell-open-transcript)

(provide 'agent-shell-viewport)

;;; agent-shell-viewport.el ends here
