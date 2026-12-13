;;; package-patches-tests.el --- VC patch lifecycle tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'aaron-packages)

(ert-deftest aaron-package-vendored-agent-shell-replaces-legacy-descriptors ()
  (let* ((package-user-dir (make-temp-file "aaron-package-user-" t))
         (legacy (expand-file-name "agent-shell" package-user-dir))
         (package-alist nil)
         (package-directory-list nil)
         (package-activated-list nil)
         (package-archive-contents nil)
         (package--compatibility-table nil)
         (package-pinned-packages nil)
         (package-quickstart-file (expand-file-name "quickstart.el" package-user-dir))
         (package--initialized nil)
         (after-init-time (current-time))
         (package-vc-selected-packages '((agent-shell :url "legacy"))))
    (unwind-protect
        (progn
          (make-directory legacy)
          (with-temp-file (expand-file-name "agent-shell-pkg.el" legacy)
            (insert "(define-package \"agent-shell\" \"900\" \"Legacy\" nil :kind vc)"))
          (cl-letf (((symbol-function 'package-activate-all) #'ignore))
            (aaron-package-initialize-once))
          (let ((descs (alist-get 'agent-shell package-alist)))
            (should (= (length descs) 1))
            (should (file-equal-p (package-desc-dir (car descs))
                                 (expand-file-name "site-lisp/agent-shell"
                                                   user-emacs-directory)))
            (should (package-installed-p 'agent-shell '(0 87 10))))
          (should (equal (aaron-package-vc-install-order
                          '((acp) (agent-shell-fork-tree) (markdown-mode) (shell-maker)))
                         '((acp) (markdown-mode) (shell-maker) (agent-shell-fork-tree))))
          (should-not (memq 'agent-shell (aaron-package--current-package-list)))
          (should-not (assq 'agent-shell (aaron-package--current-vc-package-list))))
      (delete-directory package-user-dir t))))

(ert-deftest +package-vc-patch-applies-once-and-suspends-for-update ()
  "The updater sees a clean checkout and restores its patch afterwards."
  (let* ((directory (make-temp-file "package-patch-" t))
         (source (expand-file-name "message.txt" directory))
         (patch (expand-file-name "change.patch" directory))
         (aaron-package-vc-patches `((fixture . ,patch))))
    (unwind-protect
        (progn
          (with-temp-file source (insert "original\n"))
          (with-temp-file patch
            (insert "diff --git a/message.txt b/message.txt\n"
                    "--- a/message.txt\n+++ b/message.txt\n"
                    "@@ -1 +1 @@\n-original\n+patched\n"))
          (should (zerop (call-process "git" nil nil nil "-C" directory "init" "-q")))
          (should (zerop (call-process "git" nil nil nil "-C" directory "add" "message.txt")))
          (should (zerop (call-process "git" nil nil nil "-C" directory
                                       "-c" "user.name=Test" "-c" "user.email=test@example.invalid"
                                       "commit" "-qm" "base")))
          (cl-letf (((symbol-function 'aaron-package-vc-source-directory)
                     (lambda (_package) directory))
                    ((symbol-function 'package-installed-p)
                     (lambda (package &rest _) (eq package 'fixture))))
            (should (eq (aaron-package-apply-vc-patch 'fixture) 'applied))
            (should (eq (aaron-package-apply-vc-patch 'fixture) 'already))
            (aaron-package-with-vc-patches-suspended
             (lambda ()
               (should (equal (with-temp-buffer
                                (insert-file-contents source) (buffer-string))
                              "original\n"))
               (should (zerop (car (aaron-package--git-result
                                    directory "diff" "--quiet" "HEAD" "--"))))))
            (should (equal (with-temp-buffer
                             (insert-file-contents source) (buffer-string))
                           "patched\n"))
            (with-temp-file source (insert "conflict\n"))
            (should-error (aaron-package-apply-vc-patch 'fixture))))
      (delete-directory directory t))))

(provide 'package-patches-tests)
;;; package-patches-tests.el ends here
