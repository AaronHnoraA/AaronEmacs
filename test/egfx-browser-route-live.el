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
            (should (eq (keymap-lookup (current-local-map) "s-f") 'egfx-browser-find))
            (when (eq mac-command-modifier 'meta)
              (should (eq (keymap-lookup (current-local-map) "M-f") 'egfx-browser-find))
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

(ert-deftest egfx-browser-route-live-keeps-noema-in-a-private-view-with-its-name ()
  (should (eq window-system 'ns))
  (require 'noema/bridge/config)
  (let* ((body "<!doctype html><title>Private fixture</title><p>Noema fixture</p>")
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
          (let ((deadline (+ (float-time) 10)))
            (while (and (< (float-time) deadline)
                        (not (equal (plist-get (egfx-browser-state page) :title) "Private fixture")))
              (accept-process-output nil 0.03)
              (redisplay t)))
          (let ((state (egfx-browser-state page)))
            (should (equal (plist-get state :title) "Private fixture"))
            (should (plist-get state :private)))
          (should (eq (+noema-portal--session-buffer client) page))
          (should (equal (buffer-name page) "*Noema*")))
      (when (buffer-live-p page)
        (cl-letf (((symbol-function '+noema--notify-client-closed) #'ignore))
          (kill-buffer page)))
      (delete-process server))))
