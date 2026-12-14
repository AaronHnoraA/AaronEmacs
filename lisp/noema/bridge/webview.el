;;; noema/bridge/webview.el --- Scoped Noema agent access to embedded web apps -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'ewv-agent)
(require 'remote-gateway)

(defconst +noema--webview-grant-seconds (* 20 60))
(defconst +noema--webview-observe '(view.list view.state view.inspect))
(defconst +noema--webview-interact '(view.click view.type view.press view.scroll))
(defconst +noema--webview-dom-errors
  '("stale_snapshot" "stale_element" "invalid_target" "invalid_params" "not_interactable"
    "outside_origin" "operation_failed" "view_loading" "view_failed"))

(cl-defstruct (+noema-webview-grant (:constructor +noema--webview-grant-create))
  capability expires timer)
(defvar +noema--webview-grants (make-hash-table :test #'equal))

(defun +noema--webview-token ()
  (with-temp-buffer
    (let ((default-directory temporary-file-directory)
          (exec-path (remote-client-exec-path))
          (process-environment (remote-client-process-environment))
          (program (executable-find "openssl")))
      (unless (and program (equal 0 (call-process program nil t nil "rand" "-hex" "32")))
        (user-error "WebView permission requires a local OpenSSL random generator"))
      (let ((value (string-trim (buffer-string))))
        (unless (string-match-p "\\`[a-f0-9]\\{64\\}\\'" value)
          (user-error "The random generator returned an invalid token"))
        value))))

(defun +noema--webview-drop-grant (token)
  (when-let* ((grant (gethash token +noema--webview-grants)))
    (remhash token +noema--webview-grants)
    (cancel-timer (+noema-webview-grant-timer grant))
    (ewv-agent-revoke (+noema-webview-grant-capability grant))))

(defun +noema--webview-add-grant (token view scope)
  (let* ((operations (append +noema--webview-observe
                             (when (eq scope 'interact) +noema--webview-interact)))
         (capability (ewv-agent-grant view operations (lambda () (+noema--webview-drop-grant token))))
         (expires (+ (float-time) +noema--webview-grant-seconds)))
    (puthash token
             (+noema--webview-grant-create
              :capability capability :expires expires
              :timer (run-at-time +noema--webview-grant-seconds nil #'+noema--webview-drop-grant token))
             +noema--webview-grants)))

(defun +noema-webview-grant ()
  "Copy a 20-minute Agent permission for one embedded WebView."
  (interactive)
  (let* ((views (mapcar (lambda (view) (cons (buffer-name (ewv-buffer view)) view)) (ewv-list)))
         (current (and (ewv-current) (buffer-name)))
         (name (if views (completing-read "Authorize WebView buffer: " views nil t nil nil current)
                 (user-error "No application WebView is open")))
         (view (cdr (assoc name views)))
         (origin (ewv--origin (ewv-view-url view)))
         (scope (completing-read (format "Agent access to %s: " origin)
                                 '("observe" "interact") nil t nil nil "observe"))
         (token (+noema--webview-token)))
    (unless (and origin (not (ewv-view-closed view)) (not (ewv-view-loading view))
                 (not (ewv-view-failure view))
                 (equal origin (ewv--origin (ewv-view-url view)))
                 (equal origin (ewv--origin (ewv--call-native view 'url))))
      (user-error "The selected WebView changed pages. Grant access when its page is ready"))
    (+noema--webview-add-grant token view (intern scope))
    (kill-new token)
    (message "Copied a %s WebView grant for %s, valid for 20 minutes" scope name)))

(defun +noema-webview-revoke ()
  "Revoke all active Noema Agent permissions for embedded WebViews."
  (interactive)
  (mapc #'+noema--webview-drop-grant (hash-table-keys +noema--webview-grants))
  (message "Revoked all Noema Agent WebView grants"))

(defun +noema--webview-failure (code message)
  (list :ok :json-false :code code :message message))

(defun +noema--webview-object-p (value)
  (and (proper-list-p value) (cl-every #'consp value)))

(defun +noema--webview-params (operation params)
  "Return normalized PARAMS for OPERATION, or :invalid."
  (if (not (+noema--webview-object-p params))
      :invalid
    (pcase operation
      ((or 'view.list 'view.state 'view.inspect) (if params :invalid nil))
      ((or 'view.click 'view.type 'view.press)
       (let ((snapshot (alist-get 'snapshot params))
             (index (alist-get 'index params))
             (text (alist-get 'text params))
             (key (alist-get 'key params)))
         (if (and (stringp snapshot) (string-match-p "\\`[a-f0-9]\\{32\\}\\'" snapshot)
                  (integerp index) (<= 1 index 80)
                  (equal (sort (mapcar #'car params) #'string<)
                         (pcase operation
                           ('view.type '(index snapshot text))
                           ('view.press '(index key snapshot))
                           (_ '(index snapshot))))
                  (or (not (eq operation 'view.type)) (and (stringp text) (<= (string-bytes text) 8192)))
                  (or (not (eq operation 'view.press)) (and (stringp key) (<= 1 (length key) 32))))
             (append (list :snapshot snapshot :index index)
                     (pcase operation ('view.type (list :text text)) ('view.press (list :key key))))
           :invalid)))
      ('view.scroll
       (let ((x (alist-get 'x params 0))
             (y (alist-get 'y params 0)))
         (if (and params (cl-every (lambda (entry) (memq (car entry) '(x y))) params)
                  (integerp x) (integerp y) (<= -3000 x 3000) (<= -3000 y 3000)
                  (not (and (zerop x) (zerop y))))
             (list :x x :y y)
           :invalid))))))

(defun +noema--webview-json-value (value)
  (cond ((eq value :false) :json-false)
        ((consp value) (mapcar #'+noema--webview-json-value value))
        ((vectorp value) (vconcat (mapcar #'+noema--webview-json-value value)))
        (t value)))

(defun +noema--webview-result (value error)
  (if (not error) (list :ok t :value (+noema--webview-json-value value))
    (let* ((split (and (stringp error) (string-match "\\`\\([a-z_]+\\): \\(.*\\)\\'" error)))
           (code (and split (match-string 1 error))))
      (cond
       ((member code +noema--webview-dom-errors)
        (+noema--webview-failure code (match-string 2 error)))
       ((equal error "View authorization ended")
        (+noema--webview-failure "grant_unavailable" "WebView permission ended"))
       ((member error '("WebView closed" "WebView document changed" "WebView document restored"))
        (+noema--webview-failure "document_changed" "Read view.state and inspect the current document"))
       (t (+noema--webview-failure "operation_failed" "WebView operation did not complete"))))))

(defun +noema--webview-api (body client)
  "Run one authorized WebView operation for Noema's connected CLIENT."
  (let* ((object (+noema--webview-object-p body))
         (token (and object (alist-get 'grant body)))
         (name (and object (alist-get 'operation body)))
         (operation (and (stringp name) (intern-soft name)))
         (grant (and (stringp token) (= (length token) 64) (gethash token +noema--webview-grants)))
         (capability (and grant (+noema-webview-grant-capability grant))))
    (cond
     ((not client) (+noema--webview-failure "transport_unavailable" "Use the Noema API connection"))
     ((or (not grant) (>= (float-time) (+noema-webview-grant-expires grant))
          (ewv-agent-capability-revoked capability))
      (+noema--webview-failure "grant_unavailable" "A current WebView permission is required"))
     ((not (memq operation (ewv-agent-capability-operations capability)))
      (+noema--webview-failure "operation_denied" "The grant does not include this operation"))
     ((not (ewv-agent-authorized-p capability operation))
      (+noema--webview-failure "grant_unavailable" "The WebView is outside the authorized origin"))
     (t
      (let ((params (+noema--webview-params operation (alist-get 'params body))))
        (if (eq params :invalid)
            (+noema--webview-failure "invalid_params" "Use the documented parameters and a current snapshot")
          (let ((reply (remote-gateway-defer 7)))
            (condition-case nil
                (ewv-agent-call capability operation params
                                (lambda (value error)
                                  (remote-gateway-resolve reply (+noema--webview-result value error))))
              (error (remote-gateway-resolve
                      reply (+noema--webview-failure "operation_failed" "WebView operation did not complete"))))
            reply)))))))

(provide 'noema/bridge/webview)
;;; webview.el ends here
