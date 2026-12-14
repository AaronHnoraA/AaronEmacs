;;; portal-ghostty.el --- Native Ghostty terminals for Emacs -*- lexical-binding: t; -*-

;; Author: Xiaoxing Hu <hi@xiaoxing.dev>
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(defconst portal-ghostty--directory
  (file-name-directory (or (macroexp-file-name) buffer-file-name)))

;; The Ghostty fork preserves Portal's terminal commands and its native ABI.
;; Select the package before any Portal feature initializes that ABI.
(when (and (featurep 'portal-build)
           (not (equal (file-truename portal-ghostty--directory)
                       (file-truename (symbol-value 'portal-build-root)))))
  (user-error "Restart Emacs to switch from Portal to Portal-Ghostty"))

(add-to-list 'load-path portal-ghostty--directory)
(require 'portal-terminal)
(require 'portal-rex)

(autoload 'portal-terminal-embark-mode "portal-terminal-embark" nil t)

(defcustom portal-terminal-consult-auto-enable t
  "Whether loading Portal-Ghostty and Consult enables their integration."
  :type 'boolean
  :group 'portal-terminal)

(declare-function portal-terminal-consult-mode "portal-terminal-consult" (&optional arg))

(with-eval-after-load 'consult
  (when portal-terminal-consult-auto-enable
    (require 'portal-terminal-consult)
    (portal-terminal-consult-mode 1)))

(provide 'portal-ghostty)
;;; portal-ghostty.el ends here
