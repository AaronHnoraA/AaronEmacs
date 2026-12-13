;;; tools/agent/chat-ui.el --- ETAF presentation for Agent Shell -*- lexical-binding: t; -*-

(require 'aaron-ui-etaf)
(require 'map)
(require 'subr-x)

(declare-function +agent-acp-busy-p "tools/agent/acp" (buffer))
(declare-function +agent-acp-client-exited-p "tools/agent/acp" (buffer))
(declare-function +agent-acp-pending-prompt-count "tools/agent/acp" (buffer))
(declare-function +agent-input--refresh "tools/agent/appearance" (&optional buffer))
(declare-function agent-shell-get-model-name "agent-shell" (state))
(defvar agent-shell--state)

(defvar-local +agent-chat--header nil)
(defvar-local +agent-chat--header-key nil)
(defvar-local +agent-chat--composer nil)
(defvar-local +agent-chat--composer-key nil)

(defun +agent-chat--paint (view)
  "Return VIEW's display string without retaining its Ebox layout tree."
  (let ((text (ebox-render (etaf-render view))))
    (remove-list-of-text-properties 0 (length text) '(ebox-node) text)
    text))

(etaf-define-component +agent-chat-header (&key agent workspace status model queued)
  "Show the owning provider, workspace and session status."
  :view
  (row :width 'stretch :padding '((px 0) (ch 1)) :item-gap '(ch 2)
       :bgcolor (aaron-ui-color 'bg-panel)
    (etaf-label :text agent :variant 'strong :color (aaron-ui-color 'fg-main))
    (etaf-label :text status
                :color (aaron-ui-color (if (equal status "Ready") 'accent-green
                                         'accent-yellow)))
    (etaf-label :if queued :text queued :color (aaron-ui-color 'fg-muted))
    (etaf-label :if model :text model :color (aaron-ui-color 'fg-muted))
    (etaf-label :if workspace :text workspace :color (aaron-ui-color 'fg-muted))))

(etaf-define-component +agent-chat-composer (&key lines)
  "Render the current native prompt's actions and queue summary."
  :view
  (column :width 'stretch :padding '((px 0) (ch 1))
          :bgcolor (aaron-ui-color 'bg-panel)
    (expr (mapcar (lambda (line)
                    (etaf-view (etaf-label :text line :color (aaron-ui-color 'fg-muted))))
                  lines))))

(defun +agent-chat--render-header (session columns)
  "Render SESSION at COLUMNS using a detached ETAF View."
  (let* ((agent (truncate-string-to-width (plist-get session :agent) 18 nil nil "…"))
         (status (plist-get session :status))
         (workspace (plist-get session :workspace))
         (model (plist-get session :model))
         (queued (plist-get session :queued))
         (workspace (and workspace (>= columns 32)
                         (truncate-string-to-width workspace
                                                   (max 10 (min 32 (- columns 24)))
                                                   nil nil "…")))
         (model (and model (>= columns 72)
                     (truncate-string-to-width model 16 nil nil "…")))
         (queued (and queued (> queued 0) (>= columns 55)
                      (format "Queue %d" queued))))
    (+agent-chat--paint
     (etaf-view
      (+agent-chat-header :agent agent :workspace workspace :status status
                          :model model :queued queued)))))

(defun +agent-chat--session ()
  "Read only the current session's in-memory presentation state."
  (let ((buffer (current-buffer)))
    (list :agent (or (map-nested-elt agent-shell--state '(:agent-config :mode-line-name))
                     "Agent")
          :workspace (abbreviate-file-name (directory-file-name default-directory))
          :status (cond ((+agent-acp-client-exited-p buffer) "Disconnected")
                        ((not (map-elt agent-shell--state :init-finished)) "Connecting")
                        ((+agent-acp-busy-p buffer) "Running")
                        (t "Ready"))
          :model (agent-shell-get-model-name agent-shell--state)
          :queued (+agent-acp-pending-prompt-count buffer))))

(defun +agent-chat--refresh (&optional buffer)
  "Refresh the header of a visible chat BUFFER when its status changes."
  (with-current-buffer (or buffer (current-buffer))
    (when (derived-mode-p 'agent-shell-mode)
      (when-let* ((window (get-buffer-window (current-buffer) t)))
        (let* ((columns (window-body-width window))
               (session (+agent-chat--session))
               (key (list session columns aaron-ui-current-variant)))
          (unless (equal key +agent-chat--header-key)
            (let ((ebox-viewport-width (window-body-width window t)))
              (setq +agent-chat--header
                    (replace-regexp-in-string
                     "%" "%%" (+agent-chat--render-header session columns) t t)
                    +agent-chat--header-key key))
            (setq header-line-format '(:eval +agent-chat--header))
            (force-mode-line-update)))))))

(defun +agent-chat--window-change-h (window)
  "Update presentation when a chat WINDOW is shown or changes size."
  (with-current-buffer (window-buffer window)
    (+agent-chat--refresh)
    (+agent-input--refresh)))

(defun +agent-chat-composer-string (hint window)
  "Render HINT for WINDOW once per distinct prompt state."
  (let* ((width (window-body-width window t))
         (key (list hint width aaron-ui-current-variant)))
    (unless (equal key +agent-chat--composer-key)
      (let* ((lines (split-string (substring-no-properties hint) "\n" t " +"))
             ;; Keep each action or queue summary intact. Emacs wraps the
             ;; resulting display string separately for each window.
             (line-columns (+ 4 (apply #'max 1 (mapcar #'string-width lines))))
             (ebox-viewport-width
              (max width (* line-columns (frame-char-width (window-frame window))))))
        (setq +agent-chat--composer
              (concat (+agent-chat--paint (etaf-view (+agent-chat-composer :lines lines)))
                      "\n")
              +agent-chat--composer-key key)))
    +agent-chat--composer))

(defun +agent-chat-ui-enable-h ()
  "Attach the new front end to the current Agent Shell buffer."
  (add-hook 'window-buffer-change-functions #'+agent-chat--window-change-h nil t)
  (add-hook 'window-size-change-functions #'+agent-chat--window-change-h nil t)
  (+agent-chat--refresh))

(provide 'tools/agent/chat-ui)
;;; tools/agent/chat-ui.el ends here
