;;; noema/bridge/portal.el --- Portal Web host for Noema -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(declare-function +portal--ensure "term/portal/config" ())
(declare-function portal-web--open "portal-web" (url options))
(declare-function portal--web-load "portal-web" (target url))
(declare-function portal-input-focus "portal-input" ())
(declare-function +portal--focus-selected-window
                  "term/portal/config" (frame &optional selection-changed))
(declare-function +noema--buffer-for-client "noema/bridge/config" (client))
(declare-function +noema--buffer-for-file "noema/bridge/config" (file))
(declare-function +noema--split-client-p "noema/bridge/config" (client))
(declare-function +noema--split-client-ordinal "noema/bridge/config" (client))
(declare-function +noema--split-buffer-display-name "noema/bridge/config" (file ordinal))
(declare-function +noema--buffer-display-name "noema/bridge/config" (file))
(declare-function +noema--url-with-client "noema/bridge/config" (url client))
(declare-function +noema--app-url "noema/bridge/config" (file client))
(declare-function +noema--track-app-buffer "noema/bridge/config" (buffer &optional file client))
(declare-function +noema--canonical-file "noema/bridge/config" (file))
(declare-function +noema--xwidget-session-id "noema/bridge/config" (file))
(declare-function +noema--setup-portal-chrome "noema/bridge/config" ())
(declare-function +noema/command "noema/bridge/config" (command &optional detail))
(declare-function +noema--notify-client-closed "noema/bridge/config" (&optional client file))
(declare-function +noema--server-url "noema/bridge/config" (&optional path))
(declare-function +browser-egfx-ensure "app/browser/egfx" ())
(declare-function +browser-egfx-open "app/browser/egfx" (url &optional private))
(declare-function egfx-browser-eval-js "egfx-browser" (script &optional callback))
(declare-function egfx-browser-focus-web "egfx-browser" ())
(declare-function egfx-browser-goto "egfx-browser" (url))
(declare-function portal-web-send "portal-web" (plist))
(defvar +noema-backend)
(defvar egfx-browser--url)
(defvar +noema--app-buffer)
(defvar +noema--split-counter)
(defvar +noema--client-id)
(defvar +noema-buffer-file-name)
(defvar portal-web--target)
(defvar portal-web--url)
(defvar +portal--explicitly-unfocused)

(defun +noema-portal--focus-gained ()
  "Tell the selected Noema page to focus its editor after native focus."
  (when (and (+noema-portal-buffer-p (current-buffer))
             (fboundp '+noema/command))
    (+noema/command "focus")))

(add-hook '+portal-focus-gained-hook #'+noema-portal--focus-gained)

(defun +noema-portal-buffer-p (buffer)
  "Return non-nil when BUFFER is a native Noema WebView page.
A nil BUFFER is no page: lookups that found nothing pass nil, and must
not be answered for whatever buffer happens to be current, such as the
Wiki surface that asked to open a note."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (memq major-mode '(portal-web-mode egfx-browser-mode))
              (or +noema--client-id +noema-buffer-file-name)))))

(defun +noema-portal--session-buffer (client)
  "Return the live Portal page for CLIENT."
  (let ((buffer (+noema--buffer-for-client client)))
    (and (+noema-portal-buffer-p buffer) buffer)))

(defun +noema-portal--load (buffer url)
  "Load URL into the native Noema WebView in BUFFER."
  (with-current-buffer buffer
    (if (eq major-mode 'egfx-browser-mode)
        (progn
          (+noema-portal--check-egfx-url url)
          (unless (equal egfx-browser--url url) (egfx-browser-goto url)))
      (unless (and (stringp url) (string-prefix-p "http://127.0.0.1:" url))
        (user-error "Noema Portal accepts only its local web host"))
      (unless (equal portal-web--url url)
        (portal--web-load portal-web--target url)
        (setq portal-web--url url))))
  buffer)

(defun +noema-portal--check-egfx-url (url)
  "Check that URL belongs to the running Noema web host."
  (unless (and (stringp url) (string-prefix-p (+noema--server-url "/") url))
    (user-error "The Noema WebView accepts only its local web host")))

(defun +noema-portal--egfx-buffer-name-a (original)
  "Leave the name of a Noema page to its existing buffer registry."
  (unless (+noema-portal-buffer-p (current-buffer)) (funcall original)))

(with-eval-after-load 'egfx-browser
  (advice-add 'egfx-browser--update-buffer-name :around #'+noema-portal--egfx-buffer-name-a))

(defun +noema-portal--open-view (url name)
  "Create the native WebView for URL in a buffer named NAME."
  (if (or (eq +noema-backend 'egfx) (featurep 'portal-ghostty))
      (progn
        (+noema-portal--check-egfx-url url)
        (require 'app/browser/egfx)
        (+browser-egfx-ensure)
        (let ((buffer (+browser-egfx-open url t)))
          (with-current-buffer buffer (rename-buffer name t))
          buffer))
    (require 'term/portal/config)
    (+portal--ensure)
    (require 'portal-web)
    (let ((buffer (generate-new-buffer name)) ready)
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (portal-web-mode)
            (portal-web--open url '(:hosted t))
            (setq ready t)
            buffer)
        (unless ready (kill-buffer buffer))))))

(defun +noema-portal--new (url id file)
  "Open URL for Noema CLIENT ID and FILE in the selected pane."
  (let* ((name (if file
                   (if (+noema--split-client-p id)
                       (+noema--split-buffer-display-name
                        file (or (+noema--split-client-ordinal id) 0))
                     (+noema--buffer-display-name file))
                 (format "*Noema:%s*" id)))
         (buffer (+noema-portal--open-view url name))
         ready)
    (unwind-protect
        (progn
          (+noema--track-app-buffer buffer file id)
          (with-current-buffer buffer (+noema--setup-portal-chrome))
          (+noema-portal-focus buffer)
          (setq ready t)
          buffer)
      (unless ready (kill-buffer buffer)))))

(defun +noema-portal-open-client (url id &optional file)
  "Open URL for a fresh Noema Portal page with client ID and FILE."
  (+noema-portal--new url id file))

(defun +noema-portal-open (url &optional file)
  "Open Noema URL and optional FILE in Portal, reusing its live page."
  (let* ((file (+noema--canonical-file file))
         (nominal-id (if file (+noema--xwidget-session-id file)
                       "noema:surface"))
         (nominal-buffer (+noema-portal--session-buffer nominal-id))
         (existing (or (and file (+noema--buffer-for-file file))
                       (and (+noema-portal-buffer-p nominal-buffer)
                            (equal (buffer-local-value '+noema-buffer-file-name
                                                       nominal-buffer)
                                   file)
                            nominal-buffer)))
         (id (if (and (not existing) nominal-buffer)
                 (format "%s:visit:%d" nominal-id
                         (cl-incf +noema--split-counter))
               nominal-id))
         (url (if file (+noema--app-url file id)
                (+noema--url-with-client url id))))
    (if existing
        (progn
          (if-let* ((window (get-buffer-window existing 'visible)))
              (select-window window)
            (switch-to-buffer existing))
          (unless file (+noema-portal--load existing url))
          (+noema--track-app-buffer existing file id)
          existing)
      (+noema-portal--new url id file))))

(defun +noema-portal-focus (&optional buffer)
  "Give Noema Portal BUFFER's page, by default the current one, the keyboard."
  (let ((buffer (or buffer (current-buffer))))
    (when (+noema-portal-buffer-p buffer)
      (let* ((selected (selected-window))
             (window (if (eq (window-buffer selected) buffer)
                         selected
                       (get-buffer-window buffer 'visible))))
        (when window
          (select-window window)
          (if (eq (buffer-local-value 'major-mode buffer) 'egfx-browser-mode)
              (with-current-buffer buffer
                (egfx-browser-focus-web)
                (+noema/command "focus"))
            (with-current-buffer buffer
              (setq-local +portal--explicitly-unfocused nil))
            (+portal--focus-selected-window (selected-frame) t)))))))

(declare-function noema--xwidget-recovery-detail "noema-xwidget-keys" (event))
(declare-function noema--forward-recovery-key "noema-xwidget-keys" (buffer detail))

(defun +noema-portal/deliver-key (event)
  "Give this Noema page the keyboard back and deliver EVENT to it.
A Noema pane's keys reach Emacs only while Emacs holds the keyboard (after
a forwarded chord, a prompt, an input-method switch).  `portal-web-mode'
then read them as browser commands: g reloaded the page, l and r went back
and forward, q closed the window, b prompted for a bookmark, and Escape
became the Meta prefix.  In a Noema page they are document keys (Vim's gg,
l, r, q, Escape...), so they go to the page, as an xwidget pane's recovery
map does."
  (interactive (list last-command-event))
  (let ((buffer (current-buffer)))
    (when-let* ((detail (noema--xwidget-recovery-detail event)))
      (run-at-time 0 nil #'noema--forward-recovery-key buffer detail))
    (+noema-portal-focus buffer)))

(defun +noema-portal/enter ()
  "Give this Noema page the keyboard, as RET does in any Portal page."
  (interactive)
  (+noema-portal-focus (current-buffer)))

(defvar-keymap +noema-portal-keys-mode-map
  :doc "Plain keys of a Noema Portal pane while Emacs holds the keyboard.
Modifier chords stay with Emacs: the page forwards those on purpose."
  "RET" #'+noema-portal/enter
  "<return>" #'+noema-portal/enter)

(dotimes (offset 95)
  (keymap-set +noema-portal-keys-mode-map
              (key-description (char-to-string (+ 32 offset)))
              #'+noema-portal/deliver-key))
;; Only the GUI Escape key: binding ESC itself would take the Meta prefix and
;; hide every M- chord (M-x included).
(dolist (key '("<escape>" "TAB" "<tab>" "<backtab>" "DEL" "<backspace>"
               "<delete>" "<left>" "<right>" "<up>" "<down>" "<home>" "<end>"
               "<prior>" "<next>"))
  (keymap-set +noema-portal-keys-mode-map key #'+noema-portal/deliver-key))

(define-minor-mode +noema-portal-keys-mode
  "Deliver a Noema Portal pane's plain keys to the page, not to Portal's browser keys."
  :init-value nil
  :lighter nil)

(defvar +noema-portal--keys-emulation-alist
  `((+noema-portal-keys-mode . ,+noema-portal-keys-mode-map))
  "Precede Evil and Portal's own maps in a Noema Portal pane.")

;; Evil's state maps are emulation maps too and outrank minor-mode maps, so
;; g, l, q and Escape would still reach Evil commands.  As the xwidget
;; recovery map does, this map goes first, only while its buffer-local mode
;; is on.
(add-to-list 'emulation-mode-map-alists '+noema-portal--keys-emulation-alist)

(defun +noema-portal-send (buffer message)
  "Send MESSAGE to the Noema page in native WebView BUFFER."
  (when (+noema-portal-buffer-p buffer)
    (with-current-buffer buffer
      (if (eq major-mode 'egfx-browser-mode)
          (progn
            (+noema-portal--check-egfx-url egfx-browser--url)
            (when-let* ((script
                         (pcase (plist-get message :type)
                           ("core-ready" "void window.noemaApi?.connection?.reconnect('focus');")
                           ("jupyter-open"
                            (format "const p = %s; window.noemaJupyterOpenDocument?.(p); if (p.view) window.noemaJupyterOpenView?.(p.view);"
                                    (json-serialize (plist-get message :payload)
                                                    :null-object nil :false-object :json-false))))))
              ;; WebKit can commit a navigation after the Lisp-side URL check.
               (egfx-browser-eval-js
               (format "(() => { if (location.origin !== %s) return; %s })()"
                       (json-serialize (string-remove-suffix "/" (+noema--server-url "/")))
                       script))))
        (portal-web-send message)))))

(provide 'noema/bridge/portal)
;;; noema/bridge/portal.el ends here
