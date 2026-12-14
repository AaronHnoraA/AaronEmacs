;;; egfx-browser-route-live.el --- Real WKWebView browser route -*- lexical-binding: t; -*-

(require 'ert)
(require 'aaron-open)
(require 'app/browser/egfx)

(defvar egfx-browser-profile-directory)
(declare-function egfx-browser-eval-js "egfx-browser" (script &optional callback))
(declare-function egfx-browser-state "egfx-browser" (&optional buffer))

(ert-deftest egfx-browser-route-live-loads-a-page-in-native-webkit ()
  (should (eq window-system 'ns))
  (let* ((directory (make-temp-file "egfx-browser-route-" t))
         (egfx-browser-profile-directory (expand-file-name "profile" directory))
         (file (expand-file-name "fixture.html" directory))
         (page nil)
         (result nil))
    (unwind-protect
        (save-window-excursion
          (write-region "<!doctype html><title>EGFX fixture</title><button>Test</button>"
                        nil file nil 'silent)
          (setq page (aaron-open-url-with-backend (concat "file://" file) 'egfx t))
          (should (eq (window-buffer (selected-window)) page))
          (with-current-buffer page
            (should (eq (keymap-lookup (current-local-map) "M-w") '+windows/close-window))
            (should (eq (keymap-lookup (current-local-map) "s-f") '+browser-egfx/find))
            (when (eq mac-command-modifier 'meta)
              (should (eq (keymap-lookup (current-local-map) "M-f") '+browser-egfx/find))
              (should (eq (keymap-lookup (current-local-map) "M-t") 'egfx-browser-open)))
            (let ((deadline (+ (float-time) 10)))
              (while (and (< (float-time) deadline)
                          (not (equal (plist-get (egfx-browser-state) :title) "EGFX fixture")))
                (accept-process-output nil 0.03)
                (redisplay t))
              (should (equal (plist-get (egfx-browser-state) :title) "EGFX fixture")))
            (egfx-browser-eval-js "document.querySelector('button').textContent"
                                  (lambda (ok value) (setq result (cons ok value))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (null result) (< (float-time) deadline))
                (accept-process-output nil 0.03))
              (should (equal result '(t . "Test"))))))
      (when (buffer-live-p page) (kill-buffer page))
      (delete-directory directory t))))

(defun egfx-browser-route-live--wait-title (page title)
  "Wait until native PAGE reports TITLE."
  (with-current-buffer page
    (let ((deadline (+ (float-time) 5))
          (read-title (if (derived-mode-p 'ewv-mode)
                          (lambda () (ewv--call-native (ewv-current) 'title))
                        (lambda () (plist-get (egfx-browser-state) :title)))))
      (while (and (< (float-time) deadline) (not (equal (funcall read-title) title)))
        (accept-process-output nil 0.03)
        (redisplay t))
      (should (equal (funcall read-title) title)))))

(ert-deftest egfx-browser-route-live-keeps-noema-in-a-private-view-with-its-name ()
  (should (eq window-system 'ns))
  (require 'noema/bridge/config)
  (let* ((body "<!doctype html><title>Private fixture</title><input autofocus><script>
      const keys = [];
      addEventListener('keydown', (event) => {
        if (!event.isTrusted || !event.metaKey) return;
        keys.push(event.code);
        document.title = keys.join(',');
        event.preventDefault();
      });
      </script>")
         (server (make-network-process
                  :name "egfx-noema-fixture" :server t :host "127.0.0.1"
                  :service t :family 'ipv4 :noquery t
                  :filter (lambda (connection _)
                            (process-send-string
                             connection (format "HTTP/1.1 200 OK\r\nContent-Type: text/html\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                                (string-bytes body) body))
                            (process-send-eof connection))))
         (+noema-backend 'egfx)
         (+noema--port (process-contact server :service))
         (client "noema:egfx-fixture")
         page)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function '+noema/command) #'ignore))
            (setq page (+noema-portal-open-client
                        (+noema--server-url "/?client=noema%3Aegfx-fixture") client)))
          (egfx-browser-route-live--wait-title page "Private fixture")
          (with-current-buffer page
            (if (derived-mode-p 'ewv-mode)
                (should (ewv-current))
              (should (plist-get (egfx-browser-state page) :private))))
          (should (eq (+noema-portal--session-buffer client) page))
          (should (equal (buffer-name page) "*Noema*"))
          (redisplay t)
          (should (= (window-header-line-height (selected-window)) 0))
          (should (> (window-tab-line-height (selected-window)) 0))
          (with-current-buffer page
            (should (= (length +tab-line-controls) 5)))
          (should (portal-view--with-frame-title (selected-frame) #'portal-test-native-target-frame))
          (select-frame-set-input-focus (selected-frame))
          (cl-letf (((symbol-function '+noema/command) #'ignore))
            (+noema-portal-focus page))
          (dolist (key (list (list 30 "]") (list 30 "」") (list 33 "[")
                             (list 3 "f") (list 15 "r") (list 19 "2")))
            (should (portal-test-native-key (car key) (ash 1 20) (cadr key))))
          (egfx-browser-route-live--wait-title
           page "BracketRight,BracketRight,BracketLeft,KeyF,KeyR,Digit2"))
      (portal-test-native-target-frame nil)
      (when (buffer-live-p page)
        (cl-letf (((symbol-function '+noema--notify-client-closed) #'ignore))
          (kill-buffer page)))
      (delete-process server))))


(ert-deftest egfx-browser-route-live-html-preview-reuses-its-view ()
  (should (eq window-system 'ns))
  (let* ((directory (make-temp-file "egfx-html-preview-" t))
         (egfx-browser-profile-directory (expand-file-name "profile" directory))
         (file (expand-file-name "preview.html" directory))
         page)
    (unwind-protect
        (save-window-excursion
          (write-region "<title>Preview fixture</title>" nil file nil 'silent)
          (setq page (portal-render-html file))
          (should (eq page (portal-render-html file)))
          (should (eq (window-buffer (selected-window)) page))
          (let ((deadline (+ (float-time) 10)))
            (while (and (< (float-time) deadline)
                        (not (equal (plist-get (egfx-browser-state page) :title) "Preview fixture")))
              (accept-process-output nil 0.03)
              (redisplay t))
            (should (equal (plist-get (egfx-browser-state page) :title) "Preview fixture"))))
      (when (buffer-live-p page) (kill-buffer page))
      (delete-directory directory t))))

(ert-deftest egfx-browser-route-live-hands-keyboard-between-webkit-and-emacs ()
  (should (eq window-system 'ns))
  (let* ((directory (make-temp-file "egfx-keyboard-owner-" t))
         (egfx-browser-profile-directory (expand-file-name "profile" directory))
         first second)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (setq first (portal-open-url "data:text/html,<title>First focus</title><input>"))
          (let* ((left (selected-window))
                 (right (split-window-right)))
            (select-window right)
            (setq second (portal-open-url "data:text/html,<title>Second focus</title><input>"))
            (redisplay t)
            (should (egfx-browser-focus-web))
            (should (plist-get (egfx-browser-state second) :web-focused))
            (should (egfx-browser-focus-emacs))
            (should-not (plist-get (egfx-browser-state second) :web-focused))
            (select-window left)
            (redisplay t)
            (should (egfx-browser-focus-web))
            (should (plist-get (egfx-browser-state first) :web-focused))
            (should (egfx-browser-focus-emacs))
            (should-not (plist-get (egfx-browser-state first) :web-focused))))
      (dolist (page (list first second))
        (when (buffer-live-p page) (kill-buffer page)))
      (delete-directory directory t))))

(ert-deftest egfx-browser-route-live-delivers-escape-to-a-focused-page ()
  (should (eq window-system 'ns))
  (let* ((directory (make-temp-file "egfx-native-escape-" t))
         (egfx-browser-profile-directory (expand-file-name "profile" directory))
         (file (expand-file-name "escape.html" directory))
         page)
    (unwind-protect
        (save-window-excursion
          (write-region
           "<title>Waiting for Escape</title><input autofocus><script>
             addEventListener('keydown', (event) => {
               if (event.key === 'Escape' && event.isTrusted) document.title = 'Received Escape';
             });
            </script>" nil file nil 'silent)
          (setq page (portal-open-url (browse-url-file-url file)))
          (let ((deadline (+ (float-time) 5)))
            (while (and (< (float-time) deadline)
                        (not (equal (plist-get (egfx-browser-state page) :title) "Waiting for Escape")))
              (accept-process-output nil 0.03)
              (redisplay t))
            (should (equal (plist-get (egfx-browser-state page) :title) "Waiting for Escape")))
          (should (portal-view--with-frame-title (selected-frame) #'portal-test-native-target-frame))
          (select-frame-set-input-focus (selected-frame))
          (should (egfx-browser-focus-web))
          (redisplay t)
          (should (portal-test-native-key 53 0 (string 27)))
          (let ((deadline (+ (float-time) 3)))
            (while (and (< (float-time) deadline)
                        (not (equal (plist-get (egfx-browser-state page) :title) "Received Escape")))
              (accept-process-output nil 0.03))
            (should (equal (plist-get (egfx-browser-state page) :title) "Received Escape")))
          (should (plist-get (egfx-browser-state page) :web-focused))
          (should (portal-test-native-key 47 (ash 1 20) "."))
          (let ((deadline (+ (float-time) 3)))
            (while (and (< (float-time) deadline)
                        (plist-get (egfx-browser-state page) :web-focused))
              (accept-process-output nil 0.03))
            (should-not (plist-get (egfx-browser-state page) :web-focused))))
      (portal-test-native-target-frame nil)
      (when (buffer-live-p page) (kill-buffer page))
      (delete-directory directory t))))

(ert-deftest egfx-browser-route-live-command-left-selects-the-emacs-pane ()
  (should (eq window-system 'ns))
  (let* ((directory (make-temp-file "egfx-native-pane-key-" t))
         (egfx-browser-profile-directory (expand-file-name "profile" directory))
         (mac-command-modifier 'meta)
         page)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((left (selected-window))
                 (right (split-window-right)))
            (select-window right)
            (setq page (portal-open-url "data:text/html,<title>Pane keys</title><input>"))
            (should (portal-view--with-frame-title (selected-frame) #'portal-test-native-target-frame))
            (select-frame-set-input-focus (selected-frame))
            (redisplay t)
            (should (egfx-browser-focus-web))
            (should (portal-test-native-post-key 123 (ash 1 20) (string #xf702)))
            (let* ((sequence (with-timeout (3 (ert-fail "Cmd+Left did not reach Emacs"))
                               (read-key-sequence-vector nil)))
                   (command (key-binding sequence)))
              (should (equal sequence (kbd "<M-left>")))
              (should (eq command 'windmove-left))
              (call-interactively command)
              (should (eq (selected-window) left)))))
      (portal-test-native-target-frame nil)
      (when (buffer-live-p page) (kill-buffer page))
      (delete-directory directory t))))
