;;; app/browser/egfx.el --- EGFX browser integration -*- lexical-binding: t; -*-

(require 'aaron-packages)
(require 'bookmark)
(require 'remote-core)
(require 'seq)

(declare-function egfx-browser-available-p "egfx-browser" (&optional frame))
(declare-function egfx-browser-goto "egfx-browser" (url))
(declare-function egfx-browser-open "egfx-browser" (&optional url other-window))
(declare-function egfx-browser-open-private "egfx-browser" (&optional url other-window))
(declare-function egfx-browser-state "egfx-browser" (&optional buffer))
(declare-function egfx-available-p "egfx-core" (&optional backend frame))
(declare-function egfx-install-native "egfx-install" (package &optional force expected-sha256))
(defvar egfx-browser-mode-map)
(defvar mac-command-modifier)
(defvar mac-option-modifier)
(defvar +buffer-single-instance)

;; Configure the browser before it creates any tabs.  Embedded applications
;; use the WebView Canvas host directly and need none of these services.
(defvar egfx-browser-auto-save-session nil)
(defvar egfx-browser-restore-session-on-startup nil)
(defvar egfx-browser-server-policy 'disabled)
(defvar egfx-browser-show-header-line nil)
(defvar egfx-browser-dark-reader nil)
(defvar egfx-browser-color-scheme
  (or (bound-and-true-p portal-web-appearance) 'auto))
(defvar egfx-browser-search-url-format
  (or (bound-and-true-p portal-web-search-url) "https://www.google.com/search?q=%s"))
(defvar egfx-browser-download-directory
  (expand-file-name (or (bound-and-true-p portal-web-download-directory) "~/Downloads/")))
(defvar egfx-browser-profile-directory
  (expand-file-name "var/egfx-browser/profile" user-emacs-directory))

(defun +browser-egfx-ensure ()
  "Prepare the graphical EGFX URL backend on demand."
  (unless (display-graphic-p)
    (user-error "EGFX WebKit needs a graphical Emacs frame"))
  (let ((default-directory temporary-file-directory)
        (process-environment (remote-client-process-environment))
        (exec-path (remote-client-exec-path))
        (remote-current-adapter-id nil)
        (remote-current-route nil)
        (remote-current-workspace nil))
    (aaron-package-ensure-vc 'egfx-browser "https://github.com/emacs-gfx/egfx-browser.git"
                             "9478c0d30e5f0392ca5ab77fccab5882a3035752")
    (require 'egfx-browser)
    (unless (egfx-available-p 'native-container)
      (require 'egfx-install)
      (egfx-install-native 'egfx))
    (unless (egfx-browser-available-p)
      (require 'egfx-install)
      (egfx-install-native 'egfx-browser))
    (unless (egfx-browser-available-p)
      (user-error "EGFX native WebKit is unavailable. Run M-x egfx-browser-doctor"))))

(defun +browser-egfx-open (url &optional private)
  "Mount a WebView for URL and return its buffer. PRIVATE uses an ephemeral view."
  (let* ((window (selected-window))
         (source (window-buffer window))
         page mounted)
    (unwind-protect
        (progn
          (setq page (if private (egfx-browser-open-private url) (egfx-browser-open url)))
          (let ((state (egfx-browser-state page)))
            (unless (and (plist-get state :live)
                         (eq (plist-get state :backend) 'native-container))
              (user-error "Could not mount the native WebView")))
          (setq mounted t)
          page)
      (unless mounted
        (when (and (window-live-p window) (buffer-live-p source))
          (set-window-buffer window source))
        (when (and (buffer-live-p page) (not (eq page source)))
          (kill-buffer page))))))

(defun +browser-egfx--read-bookmark (prompt)
  "Read a Portal or EGFX URL bookmark with PROMPT."
  (bookmark-maybe-load-default-file)
  (let* ((records (seq-filter
                   (lambda (record)
                     (memq (bookmark-get-handler record)
                           '(portal-web-bookmark-jump egfx-browser-bookmark-jump)))
                   bookmark-alist))
         (_ (unless records (user-error "No web pages are bookmarked")))
         (name (completing-read prompt records nil t nil 'bookmark-history))
         (record (assoc name records)))
    (or (bookmark-prop-get record 'location)
        (bookmark-prop-get record 'url)
        (user-error "No URL for bookmark %s" name))))

(defun +browser-egfx/load-bookmark (url)
  "Load a web bookmark's URL in this pane."
  (interactive (list (+browser-egfx--read-bookmark "Load bookmark: ")))
  (egfx-browser-goto url))

(defun +browser-egfx/open-bookmark (url)
  "Open a web bookmark's URL in a separate buffer."
  (interactive (list (+browser-egfx--read-bookmark "Open bookmark: ")))
  (+browser-egfx-open url))

(defun +browser-egfx--mode-setup-h ()
  "Mark an EGFX buffer as a single native view for window commands."
  (setq-local +buffer-single-instance t))

(with-eval-after-load 'egfx-browser
  (add-hook 'egfx-browser-mode-hook #'+browser-egfx--mode-setup-h)
  (dolist (binding '(("<return>" . egfx-browser-focus-web)
                     ("g" . egfx-browser-reload)
                     ("s-r" . egfx-browser-reload) ("s-l" . egfx-browser-goto)
                     ("s-t" . egfx-browser-open) ("s-d" . bookmark-set)
                     ("b" . +browser-egfx/load-bookmark) ("M-s-b" . +browser-egfx/load-bookmark)
                     ("B" . +browser-egfx/open-bookmark) ("s-B" . +browser-egfx/open-bookmark)
                     ("l" . egfx-browser-back) ("s-[" . egfx-browser-back)
                     ("r" . egfx-browser-forward) ("s-]" . egfx-browser-forward)
                     ("C-s" . egfx-browser-find) ("s-f" . egfx-browser-find)
                     ("C-r" . egfx-browser-find-backward) ("s-g" . egfx-browser-find-next)
                     ("s-G" . egfx-browser-find-previous) ("s-w" . +windows/close-window)
                     ("s-." . egfx-browser-focus-emacs) ("s-p" . egfx-browser-print)
                     ("s-=" . egfx-browser-zoom-in) ("s-+" . egfx-browser-zoom-in)
                     ("s--" . egfx-browser-zoom-out) ("s-0" . egfx-browser-zoom-reset)
                     ("q" . quit-window)
                     ("<remap> <ns-print-buffer>" . egfx-browser-print)
                     ("<remap> <print-buffer>" . egfx-browser-print)))
    (let ((key (car binding)) (command (cdr binding)))
      (keymap-set egfx-browser-mode-map key command)
      (when (and (eq system-type 'darwin)
                 (eq (bound-and-true-p mac-command-modifier) 'meta)
                 (string-prefix-p "s-" key))
        (keymap-set egfx-browser-mode-map (concat "M-" (substring key 2)) command))))
  (when (and (eq (bound-and-true-p mac-command-modifier) 'meta)
             (eq (bound-and-true-p mac-option-modifier) 'hyper))
    (keymap-set egfx-browser-mode-map "H-M-b" #'+browser-egfx/load-bookmark))
  (keymap-set egfx-browser-mode-map "M-w" #'+windows/close-window)
  (keymap-set egfx-browser-mode-map "M-r" #'+browser/refresh-current-content))

(provide 'app/browser/egfx)
;;; app/browser/egfx.el ends here
