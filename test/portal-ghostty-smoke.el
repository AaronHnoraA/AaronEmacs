;;; portal-ghostty-smoke.el --- Contract for the standalone native module -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest portal-ghostty-smoke-exports-a-terminal-without-a-browser ()
  (should (require 'portal-ghostty nil t))
  (should (fboundp 'portal-terminal-start))
  (should (commandp 'portal-rex-connect))
  (should (fboundp 'portal-rex-bookmark-jump))
  (should (commandp 'portal-terminal-embark-mode))
  (portal-build-load-module)
  (should (featurep 'portal-native-module))
  (should (fboundp 'portal--terminal-paste))
  (should (fboundp 'portal--terminal-text))
  (should (fboundp 'portal--input))
  (should-not (fboundp 'portal--web-load))
  (should-not (featurep 'portal-web))
  (should-not (featurep 'egfx))
  (should-not (file-exists-p (portal-build-file "portal-host")))
  (should-error (portal--open "web" nil)))

(provide 'portal-ghostty-smoke)
