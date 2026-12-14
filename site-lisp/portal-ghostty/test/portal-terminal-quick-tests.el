;;; portal-terminal-quick-tests.el --- Quick terminal behavior -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'portal-fake-native
         (expand-file-name "portal-fake-native"
                           (file-name-directory
                            (or load-file-name
                                (bound-and-true-p byte-compile-current-file)
                                buffer-file-name))))
(require 'portal-terminal)

;; Tests kill live shells without asking; the prompt has its own tests.
(setq portal-terminal-confirm-kill nil)

;; Exercise real Emacs buffers/windows/project detection against the fake
;; native module.  PTY and keyboard checks live in the GUI suite.
(defmacro portal-quick-test--environment (&rest body)
  (declare (indent 0))
  `(let ((directory (make-temp-file "portal-quick-" t))
         (parameters (mapcar (lambda (key) (cons key (frame-parameter nil key)))
                             '(portal-project-context
                               portal-terminal-quick-return-window
                               portal-terminal-quick-height)))
         (initial-buffers (buffer-list)))
     (portal-fake-native-reset)
     (save-window-excursion
       (unwind-protect
           (progn
             (dolist (parameter parameters) (set-frame-parameter nil (car parameter) nil))
             (delete-other-windows)
             (switch-to-buffer (generate-new-buffer "quick-test-source"))
             (setq buffer-file-name (expand-file-name "source.el" directory)
                   default-directory (file-name-as-directory directory))
             ,@body)
         (portal-terminal-quick-dismiss)
         (dolist (buffer (cl-set-difference (buffer-list) initial-buffers))
           (when (buffer-live-p buffer) (kill-buffer buffer)))
         (dolist (parameter parameters)
           (set-frame-parameter nil (car parameter) (cdr parameter)))
         (delete-directory directory t)))))

(defun portal-quick-test--opened ()
  "Return how many views have been opened."
  (length (portal-fake-native-calls 'portal--open)))

(defun portal-quick-test--closed ()
  "Return the targets closed so far, oldest first."
  (mapcar #'car (portal-fake-native-calls 'portal--close)))

(ert-deftest portal-quick-toggle-preserves-session-layout-and-editor-position ()
  (portal-quick-test--environment
    (insert "first\nsecond\nthird\n")
    (goto-char 8)
    (let* ((source (current-buffer)) (origin (selected-window))
           (right (split-window-right))
           (point (point)))
      (portal-terminal-toggle)
      (let ((quick (current-buffer)) (target (portal-view-target))
            (panel (selected-window)))
        (should (eq (window-parameter panel 'window-side) 'bottom))
        (should (= (window-total-width panel) (frame-width)))
        (should-not (portal-terminal-buffers))
        (should-error (portal-terminal-new) :type 'user-error)
        (should-error (portal-terminal-rename "server") :type 'user-error)
        ;; Selecting source must not dismiss. Toggling from there must dismiss.
        (select-window origin)
        (should (window-live-p panel))
        (portal-terminal-toggle)
        (should-not (window-live-p panel))
        (should (eq (current-buffer) source))
        (should (= (point) point))
        (should (window-live-p right))
        (should-not (portal-quick-test--closed))
        (should-not (plist-get (portal--inspect target) :visible))
        (portal-terminal-toggle)
        (should (eq (current-buffer) quick))
        (should (equal (portal-view-target) target))
        (should (= (portal-quick-test--opened) 1))))))

(ert-deftest portal-quick-project-context-and-auxiliary-buffers ()
  (portal-quick-test--environment
    (make-directory (expand-file-name ".git" directory))
    (make-directory (expand-file-name "src" directory))
    (setq default-directory (expand-file-name "src/" directory))
    (let ((root (file-name-as-directory (file-truename directory))))
      (portal-terminal-toggle)
      (should (equal portal-terminal--quick-root root))
      (should (equal default-directory root))
      (let ((first (current-buffer)))
        (portal-terminal-quick-dismiss)
        (switch-to-buffer (generate-new-buffer "*quick-test-help*"))
        (special-mode)
        (setq default-directory "/")
        (portal-terminal-toggle)
        (should (eq (current-buffer) first))
        (portal-terminal-quick-dismiss)
        (switch-to-buffer (generate-new-buffer "quick-test-other"))
        (setq buffer-file-name (expand-file-name "other/file.el" directory)
              default-directory (expand-file-name "other/" directory))
        (make-directory default-directory)
        (make-directory (expand-file-name ".git" default-directory))
        (portal-terminal-toggle)
        (should-not (eq (current-buffer) first))
        (should (= (length (portal-view-buffers 'terminal)) 2))
        (should-not (portal-quick-test--closed))))))

(ert-deftest portal-quick-reset-forget-and-cancel ()
  (portal-quick-test--environment
    (portal-terminal-toggle)
    (let ((first (current-buffer)) (target (portal-view-target)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (portal-terminal-quick-reset)
        (should (eq (current-buffer) first))
        (should-not (portal-quick-test--closed)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (portal-terminal-quick-reset)
        (should-not (buffer-live-p first))
        (should-not (equal (portal-view-target) target))
        (should (equal (portal-quick-test--closed) (list target)))
        (portal-terminal-quick-dismiss)
        (portal-terminal-quick-forget)
        (should-not (portal-view-buffers 'terminal))
        (should-not (portal-terminal-quick--window))
        (portal-terminal-toggle)
        (should (= (portal-quick-test--opened) 3))))))

(ert-deftest portal-quick-resize-and-layout-edits-survive-dismissal ()
  (portal-quick-test--environment
    (let ((origin (selected-window)))
      (portal-terminal-toggle)
      (window-resize nil -2)
      (let ((height (window-total-height)))
        (select-window origin)
        (let ((new-window (split-window-right)))
          (portal-terminal-quick-dismiss)
          (should (window-live-p new-window))
          (portal-terminal-toggle)
          (should (= (window-total-height) height)))))))

(ert-deftest portal-quick-remote-context-and-failed-creation ()
  (portal-quick-test--environment
    (let ((origin (selected-window)))
      (setq default-directory "/ssh:example:/work/")
      (should-error (portal-terminal-toggle) :type 'user-error)
      (should (= (portal-quick-test--opened) 0))
      (setq default-directory (file-name-as-directory directory))
      (dolist (failure '(portal--open portal--place))
        (let ((portal-fake-native-failures (list failure)))
          (should-error (portal-terminal-toggle)))
        (should-not (portal-terminal-quick--window))
        (should (eq (selected-window) origin))
        (should-not (portal-view-buffers 'terminal))
        (should-not (portal-view-buffers))
        (should-not (portal-fake-native-targets))))))

(ert-deftest portal-quick-hidden-kill-does-not-dismiss-another-project ()
  (portal-quick-test--environment
    (portal-terminal-toggle)
    (let ((first (current-buffer)))
      (portal-terminal-quick-dismiss)
      (setq default-directory (expand-file-name "other/" directory)
            buffer-file-name (expand-file-name "file" default-directory))
      (make-directory default-directory)
      (portal-terminal-toggle)
      (let ((second (current-buffer)))
        (kill-buffer first)
        (should (eq (window-buffer (portal-terminal-quick--window)) second))))))

(ert-deftest portal-quick-one-terminal-per-project-in-every-frame ()
  (skip-unless (display-graphic-p))
  (portal-quick-test--environment
    (let ((source (current-buffer)) (frame (selected-frame)))
      (portal-terminal-toggle)
      (let ((quick (current-buffer)) (target (portal-view-target)))
        (portal-fake-native-with-frame other
          (select-frame other)
          (switch-to-buffer source)
          ;; The other frame's panel shows the same shell while this one stays open.
          (portal-terminal-toggle)
          (should (eq (current-buffer) quick))
          (should (window-parameter nil 'portal-terminal-quick))
          (should (equal (portal-view-target) target))
          (should (eq (plist-get (portal--inspect target) :frame) other))
          (should (= (portal-quick-test--opened) 1))
          ;; Dismissing there hides only that frame's panel.
          (portal-terminal-quick-dismiss)
          (should-not (portal-terminal-quick--window))
          (select-frame frame)
          (should (portal-terminal-quick--window))
          (portal-view-sync)
          (should (equal (portal-view-target (portal-terminal-quick--window)) target))
          (should (eq (plist-get (portal--inspect target) :frame) frame)))
        (should-not (portal-quick-test--closed))))))
