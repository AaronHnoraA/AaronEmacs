;;; app/browser/egfx.el --- EGFX browser integration -*- lexical-binding: t; -*-

(require 'aaron-open)
(require 'aaron-packages)
(require 'browse-url)
(require 'bookmark)
(require 'remote-core)
(require 'seq)

(declare-function egfx-browser--native-capabilities "egfx-browser-webview" ())
(declare-function egfx-browser-available-p "egfx-browser" (&optional frame))
(declare-function +noema-portal-buffer-p "noema/bridge/portal" (buffer))
(declare-function egfx-browser-find "egfx-browser" (query &optional backward))
(declare-function egfx-browser-goto "egfx-browser" (url))
(declare-function egfx-browser-open "egfx-browser" (&optional url other-window))
(declare-function egfx-browser-open-private "egfx-browser" (&optional url other-window))
(declare-function egfx-browser-state "egfx-browser" (&optional buffer))
(declare-function egfx-available-p "egfx-core" (&optional backend frame))
(declare-function package-vc--clone "package-vc" (pkg-desc pkg-spec dir rev))
(defvar package-vc-register-as-project)
(declare-function egfx-install-native "egfx-install" (package &optional force expected-sha256))
(defvar egfx-browser-mode-map)
(defvar mac-command-modifier)
(defvar mac-option-modifier)
(defvar +buffer-single-instance)
(defvar egfx-browser--web-focused)
(defvar egfx-browser--native-module-file)
(defvar egfx-browser--loaded-module-file nil)
(defvar-local +browser-egfx--preview-url nil)

(defconst +browser-egfx-package-url "https://github.com/emacs-gfx/egfx-browser.git")
(defconst +browser-egfx-package-revision "9478c0d30e5f0392ca5ab77fccab5882a3035752")

(aaron-package-register-vc
 'egfx-browser `(:url ,+browser-egfx-package-url :rev ,+browser-egfx-package-revision))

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

(defun +browser-egfx--pinned-checkout-p (directory)
  "Return whether DIRECTORY is the pinned EGFX Browser checkout."
  (and directory
       (file-readable-p (expand-file-name "egfx-browser.el" directory))
       (file-exists-p (expand-file-name ".git" directory))
       (equal (aaron-package--git-result directory "rev-parse" "HEAD")
              (cons 0 +browser-egfx-package-revision))))

(defun +browser-egfx--ensure-package ()
  "Make the pinned EGFX Browser Lisp and its matching native source available."
  (unless (featurep 'egfx-browser)
    (let* ((cached (expand-file-name "var/egfx-browser/source" user-emacs-directory))
           (pinned (expand-file-name
                    (concat "var/egfx-browser/source-" +browser-egfx-package-revision)
                    user-emacs-directory))
           (library (locate-library "egfx-browser")))
      (when (+browser-egfx--pinned-checkout-p pinned)
        (setq cached pinned))
      (unless (or library (+browser-egfx--pinned-checkout-p cached))
        (aaron-package-ensure-vc 'egfx-browser +browser-egfx-package-url
                                 +browser-egfx-package-revision)
        (setq library (locate-library "egfx-browser")))
      (unless (+browser-egfx--pinned-checkout-p (and library (file-name-directory library)))
        (unless (+browser-egfx--pinned-checkout-p cached)
          ;; Leave other installations alone when their revision differs.
          (require 'package-vc)
          (let ((parent (file-name-directory cached)))
            (make-directory parent t)
            (let* ((temporary (make-temp-file (expand-file-name ".source-" parent) t))
                   (checkout (expand-file-name "checkout" temporary))
                   (spec `(:url ,+browser-egfx-package-url :vc-backend Git))
                   (package-vc-register-as-project nil))
              (unwind-protect
                  (progn
                    (package-vc--clone (package-desc-create :name 'egfx-browser :kind 'vc)
                                       spec checkout +browser-egfx-package-revision)
                    (unless (+browser-egfx--pinned-checkout-p checkout)
                      (user-error "EGFX Browser checkout is missing the pinned revision"))
                    (condition-case err
                        (rename-file checkout pinned)
                      (file-already-exists
                       (unless (+browser-egfx--pinned-checkout-p pinned)
                         (signal (car err) (cdr err)))))
                    (setq cached pinned))
                (delete-directory temporary t)))))
        (add-to-list 'load-path cached)))))

(defun +browser-egfx--application-shortcuts-p ()
  "Return non-nil when the loaded provider supports application shortcuts."
  (and (fboundp 'egfx-browser--native-capabilities)
       (member "application-shortcuts"
               (split-string (egfx-browser--native-capabilities) "," t))))

(defun +browser-egfx--macos-module ()
  "Build or reuse the macOS WebKit module with the Emacs keyboard policy."
  (cond
   ((+browser-egfx--application-shortcuts-p)
    ;; Canvas and EGFX Browser share the native WebView provider in a process.
    (bound-and-true-p egfx-browser--loaded-module-file))
   ((fboundp 'egfx-browser--native-capabilities)
    (user-error "Restart Emacs to load the WebKit keyboard update"))
   (t
    (let* ((source (expand-file-name "native" (file-name-directory (locate-library "egfx-browser"))))
           (headers (expand-file-name "native/include" (file-name-directory (locate-library "egfx"))))
           (script (expand-file-name "scripts/build-aaron-egfx-browser" user-emacs-directory))
           (patch (expand-file-name "config/egfx-browser-macos-input.patch" user-emacs-directory))
           (module (expand-file-name
                    (format "var/egfx-browser/%s/egfx-browser-webview.dylib"
                            +browser-egfx-package-revision)
                    user-emacs-directory)))
      (when (or (not (file-exists-p module))
                (file-newer-than-file-p script module)
                (file-newer-than-file-p patch module))
        (with-current-buffer (get-buffer-create "*EGFX WebKit build*")
          (let ((inhibit-read-only t))
            (erase-buffer))
          (message "Building EGFX WebKit for macOS…")
          (unless (eq 0 (process-file "/bin/sh" nil (current-buffer) t
                                      script source headers module
                                      (expand-file-name invocation-name invocation-directory)))
            (user-error "EGFX WebKit build failed. See %s" (buffer-name)))))
      module))))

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
    (+browser-egfx--ensure-package)
    (when (eq system-type 'darwin)
      (require 'egfx)
      (setq egfx-browser--native-module-file (+browser-egfx--macos-module)))
    (require 'egfx-browser)
    (unless (egfx-available-p 'native-container)
      (require 'egfx-install)
      (egfx-install-native 'egfx))
    (unless (or (eq system-type 'darwin) (egfx-browser-available-p))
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

(defun portal-open-url (url)
  "Open URL in a new EGFX WebKit buffer in the selected window."
  (interactive (browse-url-interactive-arg "Open URL: "))
  (aaron/open-egfx-url url t))

(defun portal-web-bookmark-open (bookmark)
  "Open web BOOKMARK using its saved location."
  (interactive (list (bookmark-completing-read "Open bookmark: ")))
  (bookmark-jump bookmark))

(defun portal-web-bookmark-load (bookmark)
  "Load the web BOOKMARK in this browser pane."
  (interactive (list (bookmark-completing-read "Load bookmark: ")))
  (unless (derived-mode-p 'egfx-browser-mode)
    (user-error "No WebView in this buffer"))
  (if (and (fboundp '+noema-portal-buffer-p)
           (+noema-portal-buffer-p (current-buffer)))
      (portal-web-bookmark-open bookmark)
    (let ((record (bookmark-get-bookmark bookmark)))
      (egfx-browser-goto
       (or (bookmark-prop-get record 'location)
           (bookmark-prop-get record 'url)
           (user-error "No URL for bookmark %s" bookmark))))))

(defun portal-render-html (file-or-url)
  "Preview FILE-OR-URL with EGFX WebKit, reusing its preview buffer."
  (interactive
   (list (if (and (not current-prefix-arg) buffer-file-name
                  (let ((case-fold-search t))
                    (string-match-p "\\.html?\\'" buffer-file-name)))
             buffer-file-name
           (read-string "Open HTML file or URL: "))))
  (when (string-empty-p file-or-url)
    (user-error "Enter a local HTML path or URL"))
  (let* ((url (if (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" file-or-url)
                  file-or-url
                (let ((file (expand-file-name file-or-url)))
                  (when (file-remote-p file)
                    (user-error "Choose a local HTML file or an HTTP(S) URL"))
                  (unless (and (file-regular-p file) (file-readable-p file))
                    (user-error "Choose a readable regular file: %s" file))
                  (browse-url-file-url file))))
         (preview (seq-find
                   (lambda (buffer)
                     (equal (buffer-local-value '+browser-egfx--preview-url buffer) url))
                   (buffer-list))))
    (+browser-egfx-ensure)
    (if preview
        (progn
          (if-let* ((window (get-buffer-window preview 'visible)))
              (select-window window)
            (pop-to-buffer-same-window preview))
          (egfx-browser-goto url)
          preview)
      (setq preview (+browser-egfx-open url))
      (with-current-buffer preview
        (setq-local +browser-egfx--preview-url url))
      preview)))

(defun +browser-egfx--keyboard-owner ()
  "Show whether the page or Emacs owns the keyboard."
  (let ((focused (bound-and-true-p egfx-browser--web-focused)))
    (propertize (if focused " ● " " ○ ")
                'face (if focused 'success 'shadow)
                'help-echo (if focused "WebKit has the keyboard"
                             "Emacs has the keyboard. Press RET to enter the page."))))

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

(defun +browser-egfx/goto ()
  "Read an address and keep a Noema page in its current pane."
  (interactive)
  (call-interactively
   (if (and (fboundp '+noema-portal-buffer-p)
            (+noema-portal-buffer-p (current-buffer)))
       #'aaron/open-egfx-url
     #'egfx-browser-goto)))

(defun +browser-egfx/load-bookmark (url)
  "Load a web bookmark's URL in this pane."
  (interactive (list (+browser-egfx--read-bookmark "Load bookmark: ")))
  (if (and (fboundp '+noema-portal-buffer-p)
           (+noema-portal-buffer-p (current-buffer)))
      (aaron/open-egfx-url url)
    (egfx-browser-goto url)))

(defun +browser-egfx/open-bookmark (url)
  "Open a web bookmark's URL in a separate buffer."
  (interactive (list (+browser-egfx--read-bookmark "Open bookmark: ")))
  (+browser-egfx-open url))

(defun +browser-egfx--mode-setup-h ()
  "Mark an EGFX buffer as a single native view for window commands."
  (setq-local +buffer-single-instance t
              mode-line-process '(:eval (+browser-egfx--keyboard-owner))))

(defconst +browser-egfx-bracket-keys
  '(("[" "「" "【" "［" "〔")
    ("]" "」" "】" "］" "〕"))
  "ASCII and input-method variants of the two physical bracket keys.")

(defvar-local +browser-egfx--find-origin nil
  "WebView buffer searched by the current minibuffer.")

(defun +browser-egfx--find-step (backward)
  "Search for the minibuffer text, backward when BACKWARD is non-nil."
  (let ((origin +browser-egfx--find-origin)
        (query (minibuffer-contents-no-properties)))
    (when (and (buffer-live-p origin) (not (string-empty-p query)))
      (with-current-buffer origin (egfx-browser-find query backward)))))

(defun +browser-egfx/find-next ()
  "Find the next occurrence of the text in the search prompt."
  (interactive)
  (+browser-egfx--find-step nil))

(defun +browser-egfx/find-previous ()
  "Find the previous occurrence of the text in the search prompt."
  (interactive)
  (+browser-egfx--find-step t))

(defun +browser-egfx--find (backward)
  "Read a query for the WebView and keep find keys active in the prompt."
  (let* ((origin (current-buffer))
         (map (make-sparse-keymap))
         (history-add-new-input (not (bound-and-true-p egfx-browser--private))))
    (set-keymap-parent map minibuffer-local-map)
    (dolist (key '("C-s" "s-g" "M-g")) (keymap-set map key #'+browser-egfx/find-next))
    (dolist (key '("C-r" "s-G" "M-G")) (keymap-set map key #'+browser-egfx/find-previous))
    (let ((query (minibuffer-with-setup-hook
                     (lambda () (setq-local +browser-egfx--find-origin origin))
                   (read-from-minibuffer (if backward "Find backward: " "Find in page: ")
                                         (bound-and-true-p egfx-browser--find-query) map nil
                                         (and history-add-new-input 'egfx-browser--find-history)))))
      (with-current-buffer origin (egfx-browser-find query backward)))))

(defun +browser-egfx/find ()
  "Find text in the current WebView."
  (interactive)
  (+browser-egfx--find nil))

(defun +browser-egfx/find-backward ()
  "Find text backward in the current WebView."
  (interactive)
  (+browser-egfx--find t))

(defun +browser-egfx--install-portal-keys (map)
  "Install the legacy Portal browser shortcuts in MAP."
  (dolist (binding '(("RET" . egfx-browser-focus-web)
                     ("<return>" . egfx-browser-focus-web)
                     ("g" . egfx-browser-reload)
                     ("s-r" . +browser/refresh-current-content) ("s-l" . +browser-egfx/goto)
                     ("s-t" . egfx-browser-open) ("s-d" . bookmark-set)
                     ("b" . +browser-egfx/load-bookmark) ("M-s-b" . +browser-egfx/load-bookmark)
                     ("B" . +browser-egfx/open-bookmark) ("s-B" . +browser-egfx/open-bookmark)
                     ("l" . egfx-browser-back)
                     ("r" . egfx-browser-forward)
                     ("C-s" . +browser-egfx/find) ("s-f" . +browser-egfx/find)
                     ("C-r" . +browser-egfx/find-backward) ("s-g" . egfx-browser-find-next)
                     ("s-G" . egfx-browser-find-previous) ("s-w" . +windows/close-window)
                     ("s-." . egfx-browser-focus-emacs) ("s-p" . egfx-browser-print)
                     ("+" . egfx-browser-zoom-in) ("=" . egfx-browser-zoom-in)
                     ("-" . egfx-browser-zoom-out) ("0" . egfx-browser-zoom-reset)
                     ("s-=" . egfx-browser-zoom-in) ("s-+" . egfx-browser-zoom-in)
                     ("s--" . egfx-browser-zoom-out) ("s-0" . egfx-browser-zoom-reset)
                     ("q" . quit-window)
                     ("<remap> <ns-print-buffer>" . egfx-browser-print)
                     ("<remap> <print-buffer>" . egfx-browser-print)
                     ("<remap> <ps-print-buffer>" . egfx-browser-print)
                     ("<remap> <ps-print-buffer-with-faces>" . egfx-browser-print)))
    (let ((key (car binding)) (command (cdr binding)))
      (keymap-set map key command)
      (when (and (eq system-type 'darwin)
                 (eq (bound-and-true-p mac-command-modifier) 'meta)
                 (string-prefix-p "s-" key))
        (keymap-set map (concat "M-" (substring key 2)) command))))
  (cl-mapc (lambda (keys command)
             (dolist (key keys)
               (keymap-set map (concat "s-" key) command)
               (when (eq (bound-and-true-p mac-command-modifier) 'meta)
                 (keymap-set map (concat "M-" key) command))))
           (list (append (car +browser-egfx-bracket-keys) '("{"))
                 (append (cadr +browser-egfx-bracket-keys) '("}")))
           '(egfx-browser-back egfx-browser-forward))
  (when (and (eq (bound-and-true-p mac-command-modifier) 'meta)
             (eq (bound-and-true-p mac-option-modifier) 'hyper))
    (keymap-set map "H-M-b" #'+browser-egfx/load-bookmark))
  (keymap-set map "M-w" #'+windows/close-window)
  (keymap-set map "M-r" #'+browser/refresh-current-content))

(with-eval-after-load 'egfx-browser
  (add-hook 'egfx-browser-mode-hook #'+browser-egfx--mode-setup-h)
  (+browser-egfx--install-portal-keys egfx-browser-mode-map))

(provide 'app/browser/egfx)
;;; app/browser/egfx.el ends here
