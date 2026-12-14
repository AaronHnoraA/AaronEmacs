;;; aaron-ui-flutter.el --- Flutter apps in Aaron UI -*- lexical-binding: t; -*-

(require 'aaron-ui)

(declare-function emacs-flutter-open "emacs-flutter")
(declare-function emacs-flutter-egfx-available-p "emacs-flutter-egfx" (&optional frame))

(defcustom aaron-ui-flutter-host-directory
  (expand-file-name "var/emacs-flutter/backend-bundle" user-emacs-directory)
  "Directory containing the prebuilt Flutter host and its framework."
  :type 'directory :group 'aaron-ui)

(defcustom aaron-ui-flutter-assets-directory
  (expand-file-name "var/emacs-flutter/aaron-panels/assets" user-emacs-directory)
  "Directory containing the compiled Aaron Flutter app assets."
  :type 'directory :group 'aaron-ui)

(defun aaron-ui-flutter--release-icu ()
  (expand-file-name "FlutterMacOS.framework/Resources/icudtl.dat"
                    aaron-ui-flutter-host-directory))

(defun aaron-ui-flutter--release-runner ()
  (let ((runner (expand-file-name "emacs-flutter-host-aot" aaron-ui-flutter-host-directory))
        (snapshot (expand-file-name "app_elf_snapshot.so" aaron-ui-flutter-assets-directory))
        (kernel (expand-file-name "kernel_blob.bin" aaron-ui-flutter-assets-directory)))
    (when (and (file-executable-p runner) (file-readable-p (aaron-ui-flutter--release-icu))
               (file-readable-p snapshot) (not (file-newer-than-file-p kernel snapshot)))
      runner)))

(defun aaron-ui-flutter--runner ()
  (or (aaron-ui-flutter--release-runner)
      (expand-file-name "emacs-flutter-host" aaron-ui-flutter-host-directory)))

(defun aaron-ui-flutter--icu ()
  (if (aaron-ui-flutter--release-runner)
      (aaron-ui-flutter--release-icu)
    (expand-file-name "FlutterEmbedder.framework/Resources/icudtl.dat"
                      aaron-ui-flutter-host-directory)))

(defun aaron-ui-flutter--load-path ()
  (append (list (expand-file-name "site-lisp/emacs-flutter/lisp" user-emacs-directory)
                aaron-ui-flutter-host-directory)
          load-path))

(defun aaron-ui-flutter-available-p ()
  "Return non-nil when the built Flutter app can run in the selected frame."
  (and (display-graphic-p)
       (file-executable-p (aaron-ui-flutter--runner))
       (file-readable-p (aaron-ui-flutter--icu))
       (or (aaron-ui-flutter--release-runner)
           (file-readable-p (expand-file-name "kernel_blob.bin" aaron-ui-flutter-assets-directory)))
       (let ((load-path (aaron-ui-flutter--load-path)))
         (and (locate-library "egfx") (require 'emacs-flutter nil t)
              (require 'emacs-flutter-egfx nil t)
              (emacs-flutter-egfx-available-p)))))

(defun aaron-ui-flutter-open (name methods display-function &optional exit-function appearance-buffer
                                  &rest options)
  "Open the Aaron Flutter app in NAME with METHODS and DISPLAY-FUNCTION.
EXIT-FUNCTION can handle an unexpected engine exit.
OPTIONS are additional keywords for `emacs-flutter-open'."
  (let ((load-path (aaron-ui-flutter--load-path)))
    (apply #'emacs-flutter-open :name name :runner (aaron-ui-flutter--runner)
           :icu (aaron-ui-flutter--icu) :assets aaron-ui-flutter-assets-directory
           :methods methods :display-function display-function
           :exit-function exit-function :appearance-buffer appearance-buffer options)))

(provide 'aaron-ui-flutter)
;;; aaron-ui-flutter.el ends here
