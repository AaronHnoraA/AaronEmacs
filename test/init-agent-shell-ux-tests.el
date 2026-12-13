;;; init-agent-shell-ux-tests.el --- Agent panel details taken from neo-emacs -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Remote images in agent replies are links, not downloads; a session does
;; not take the line at point; every agent picker offers the same agents.  Run with the full configuration loaded.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require 'term/portal/popup)
(require 'tools/agent/acp)
(require 'tools/agent/config)

(ert-deftest agent-shell-ux-remote-images-are-links-not-downloads ()
  (should (eq agent-shell-markdown-render-function #'+agent-shell-render-markdown))
  (cl-letf (((symbol-function 'agent-shell-markdown--fetch-remote-image)
             (lambda (_url directory)
               (when directory (error "Must not download"))
               nil)))
    (with-temp-buffer
      (insert "see ![chart](https://example.com/a.png) here\n")
      (+agent-shell-render-markdown :render-images t :complete t
                                    :image-cache-directory temporary-file-directory)
      (goto-char (point-min))
      (search-forward "chart")
      (should (eq (get-text-property (1- (point)) 'face) 'agent-shell-markdown-link)))))

(ert-deftest agent-shell-ux-remote-images-can-be-turned-back-on ()
  (let ((+agent-shell-fetch-remote-images t)
        seen)
    (cl-letf (((symbol-function 'agent-shell-markdown-replace-markup)
               (lambda (&rest args) (setq seen (plist-get args :image-cache-directory)))))
      (+agent-shell-render-markdown :image-cache-directory "/cache/"))
    (should (equal seen "/cache/"))))

(ert-deftest agent-shell-ux-etaf-image-requests-respect-remote-download-option ()
  (require 'tools/agent/gpu-chat)
  (with-temp-buffer
    (let ((backend (current-buffer))
          (+agent-shell-fetch-remote-images nil)
          requests)
      (cl-letf (((symbol-function 'agent-shell--dot-subdir)
                 (lambda (_) "/cache"))
                ((symbol-function 'agent-shell-markdown--resolve-image-url)
                 (lambda (url &rest args)
                   (should (eq (current-buffer) backend))
                   (push (cons url (plist-get args :image-cache-directory)) requests)
                   "/resolved")))
        (let ((chat (make-+agent-gpu-chat :backend backend))
              (url "https://example.invalid/plot.png"))
          (should-not (+agent-gpu-chat--image-file chat url))
          (should-not requests)
          (should (equal (+agent-gpu-chat--image-file chat "./plot.png") "/resolved"))
          (should (equal (caar requests) "./plot.png"))
          (let ((+agent-shell-fetch-remote-images t))
            (should (equal (+agent-gpu-chat--image-file chat url) "/resolved"))
            (should (equal (car requests) (cons url "/cache")))))))))

(ert-deftest agent-shell-ux-etaf-diagnostics-and-recovery-use-backend ()
  (let ((backend (generate-new-buffer " *agent-shell-ux-backend*"))
        (replacement (generate-new-buffer " *agent-shell-ux-replacement*")))
    (unwind-protect
        (progn
          (with-current-buffer backend
            (setq major-mode 'agent-shell-mode)
            (setq-local agent-shell--state (agent-shell--make-state :buffer backend
                                                                    :agent-config '((:identifier . codex)))
                        +agent-shell--task-busy 'external
                        +agent-shell--requested-session-id "retry-codex"))
          (with-temp-buffer
            (setq-local +agent-view-session-buffer backend)
            (should (string-match-p "ACP process: not started" (+agent-shell/health)))
            (cl-letf (((symbol-function '+agent-shell--dead-client-p)
                       (lambda (_state) (eq (current-buffer) backend)))
                      ((symbol-function '+agent-acp-restart-native)
                       (lambda (buffer) (should (eq buffer backend)) buffer)))
              (should (eq (+agent-shell/reconnect) backend)))
            (cl-letf (((symbol-function 'agent-shell--start)
                       (lambda (&rest arguments)
                         (should (eq (current-buffer) backend))
                         (should (equal (plist-get arguments :session-id) "retry-codex"))
                         replacement)))
              (should (eq (+agent-shell/retry-task) replacement)))
            (should-not (buffer-live-p backend))))
      (when (buffer-live-p backend) (kill-buffer backend))
      (when (buffer-live-p replacement) (kill-buffer replacement)))))

(ert-deftest agent-shell-ux-etaf-view-follows-session-in-treemacs ()
  (require 'tools/agent/gpu-chat)
  (require 'tools/project/config)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local default-directory user-emacs-directory
                  agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
      (let ((view (+agent-gpu-chat-open (current-buffer))))
        (unwind-protect
            (with-current-buffer view
              (should (+treemacs-source-buffer-p))
              (should (equal (+treemacs-follow-path) (+treemacs-project-path user-emacs-directory))))
          (kill-buffer view))))))

(ert-deftest agent-shell-ux-etaf-completes-when-typing-command-or-file-trigger ()
  (require 'tools/agent/gpu-chat)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer))
                  agent-shell-completion-mode t)
      (map-put! agent-shell--state :available-commands
                '(((name . "help") (description . "Show help"))))
      (let* ((backend (current-buffer))
             (view (+agent-gpu-chat-open backend))
             (runtime (etaf-runtime-for-buffer view))
             (chat (buffer-local-value '+agent-gpu-chat--session backend))
             calls)
        (unwind-protect
            (cl-letf (((symbol-function 'agent-shell--project-files)
                       (lambda () '("file-one" "file-two"))))
              (let ((completion-in-region-function
                     (lambda (start _end _table _predicate)
                       (should-not (eq (current-buffer) view))
                       (should (eq (window-buffer +agent-gpu-chat--completion-window) view))
                       (push (char-before start) calls)
                       t)))
                (with-current-buffer view
                  (etaf-text-input-begin runtime 'composer)
                  (execute-kbd-macro "/")
                  (should (equal calls '(?/)))
                  (execute-kbd-macro (kbd "C-a C-k"))
                  (execute-kbd-macro "try@")
                  (should (equal calls '(?/)))
                  (execute-kbd-macro " @")
                  (should (equal calls '(?@ ?/)))
                  (with-current-buffer backend
                    (setq-local agent-shell-file-completion-enabled nil))
                  (execute-kbd-macro " @")
                  (should (equal calls '(?@ ?/)))
                  (execute-kbd-macro (kbd "M-TAB"))
                  (should (equal calls '(?@ ?@ ?/)))
                  (should (equal (etaf-value (+agent-gpu-chat-draft chat)) "try@ @ @"))
                  (should-not (bound-and-true-p company-mode)))))
          (kill-buffer view))))))

(ert-deftest agent-shell-ux-etaf-session-id-and-usage-respect-settings ()
  (require 'tools/agent/gpu-chat)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer))
                  agent-shell-show-session-id t
                  agent-shell-show-cost-indicator t
                  agent-shell-show-context-usage-indicator 'detailed)
      (setf (alist-get :session agent-shell--state) '((:id . "example-id-1234567890"))
            (alist-get :usage agent-shell--state)
            '((:cost-amount . 0.42) (:cost-currency . "USD")
              (:context-used . 1024) (:context-size . 10240)))
      (let* ((backend (current-buffer))
             (view (+agent-gpu-chat-open backend))
             (runtime (etaf-runtime-for-buffer view)))
        (unwind-protect
            (progn
              (etaf-runtime-refit runtime (* 180 (frame-char-width)) 50)
              (etaf-runtime-flush runtime)
              (should (etaf-runtime-host-node runtime 'session-id))
              (should (string-match-p "example-id-1234567890"
                                      (prin1-to-string (etaf-runtime-host-tree runtime))))
              (should (etaf-runtime-host-node runtime 'session-context-usage))
              (should (etaf-runtime-host-node runtime 'session-cost))
              (with-current-buffer backend
                (setq-local agent-shell-show-session-id nil
                            agent-shell-show-cost-indicator nil
                            agent-shell-show-context-usage-indicator nil)
                (+agent-gpu-chat--refresh-chrome backend))
              (etaf-runtime-flush runtime)
              (should-not (etaf-runtime-host-node runtime 'session-id))
              (should-not (etaf-runtime-host-node runtime 'session-context-usage))
              (should-not (etaf-runtime-host-node runtime 'session-cost)))
          (kill-buffer view))))))

(ert-deftest agent-shell-ux-session-does-not-take-the-line-at-point ()
  (should (equal agent-shell-context-sources '(files region error))))

(ert-deftest agent-shell-ux-pickers-offer-the-same-agents ()
  (should (equal (mapcar (lambda (item) (aref item 0)) (+portal-popup--agent-menu-items))
                 (mapcar #'cdr +agent-shell-agents)))
  (dolist (item (+portal-popup--agent-menu-items))
    (should (commandp (aref item 1))))
  (dolist (agent +agent-shell-agents)
    (should (+agent-acp-config-for (car agent))))
  (should-error (+agent-shell--check-agent 'nonsense) :type 'user-error))

(ert-deftest agent-shell-ux-config-question-uses-hidden-acp-and-echo ()
  "Docs Ask calls the existing ACP backend without displaying its shell."
  (let ((+config-ask-model "gpt-6-luna")
        started configured submitted callback finished)
    (cl-letf (((symbol-function '+agent-acp-config-for)
               (lambda (_agent) '((:identifier . codex))))
              ((symbol-function 'noema-agent-export-config)
               (lambda (config model)
                 (setq configured model)
                 config))
              ((symbol-function '+agent-acp-start)
               (lambda (&rest args)
                 (setq started args)
                 (get-buffer-create " *config-question-test*")))
              ((symbol-function '+agent-acp-subscribe)
               (lambda (&rest args)
                 (setq callback (plist-get args :callback))
                 17))
              ((symbol-function 'agent-shell-insert)
               (lambda (&rest args) (setq submitted args)))
              ((symbol-function '+config--ask-finish)
               (lambda (_buffer _subscription answer)
                 (setq finished answer))))
      (unwind-protect
          (progn
            (+config/ask-agent "配置值从哪里读取？")
            (should (equal configured "gpt-6-luna"))
            (should (eq (plist-get started :focus) nil))
            (should (eq (plist-get started :render-policy) 'never))
            (should (eq (plist-get started :origin) 'side))
            (should (equal (plist-get started :directory)
                           (file-name-as-directory
                            (file-truename user-emacs-directory))))
            (should (eq (plist-get submitted :submit) t))
            (should (eq (plist-get submitted :no-focus) t))
            (should (string-match-p "docs/guide/documentation-center.md"
                                    (plist-get submitted :text)))
            (funcall callback '((:event . agent-message-chunk)
                                (:data . ((:text-chunk . "从 store 读取。")))))
            (funcall callback '((:event . turn-complete)))
            (should (equal finished "从 store 读取。")))
        (when-let* ((buffer (get-buffer " *config-question-test*")))
          (kill-buffer buffer))))))

(ert-deftest agent-shell-ux-config-ask-shows-only-final-answer ()
  "A one-call Ask reply omits any ACP preamble from the echo area."
  (should (equal (+config--ask-final-answer
                  "我会先检查。\n<answer>按 C-x C-f 打开文件。</answer>")
                 "按 C-x C-f 打开文件。"))
  (should (equal (+config--ask-final-answer "直接回复。") "直接回复。")))

(ert-deftest agent-shell-ux-config-ask-permissions-stay-headless ()
  "The quick answer only authorizes reads and never opens permission UI."
  (let (selected)
    (should (+config--ask-permission
             `((:tool-call . ((:kind . "read")))
               (:options . (((:kind . "allow_once") (:option-id . "read"))))
               (:respond . ,(lambda (id) (setq selected id))))))
    (should (equal selected "read"))
    (should (+config--ask-permission
             `((:tool-call . ((:kind . "edit")))
               (:options . (((:kind . "reject_once") (:option-id . "deny"))))
               (:respond . ,(lambda (id) (setq selected id))))))
    (should (equal selected "deny"))))

(ert-deftest agent-appearance-c53-busy-hints-follow-provider ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'agent-shell-steering-supported-p) (lambda () t)))
      (should (equal (+agent-input--submission #'+agent-shell-busy-submit-steer-or-queue) "steer")))
    (cl-letf (((symbol-function 'agent-shell-steering-supported-p) (lambda () nil)))
      (should (equal (+agent-input--submission #'+agent-shell-busy-submit-steer-or-queue) "queue")))))

(ert-deftest agent-c56-return-writes-cmd-return-steers-cmd-shift-queues ()
  (dolist (key '("RET" "<return>"))
    (should (eq (keymap-lookup agent-shell-mode-map key) #'+agent-shell/newline)))
  (dolist (key '("M-RET" "M-<return>"))
    (should (eq (keymap-lookup agent-shell-mode-map key) #'agent-shell-submit)))
  (dolist (key '("M-S-RET" "M-S-<return>"))
    (should (eq (keymap-lookup agent-shell-mode-map key) #'agent-shell-submit-override)))
  (dolist (key '("S-RET" "S-<return>"))
    (should-not (memq (keymap-lookup agent-shell-mode-map key)
                      '(agent-shell-submit agent-shell-submit-override))))
  (should (eq (keymap-lookup agent-shell-mode-map "C-v") #'+agent-shell/paste))
  (should-not (eq (keymap-lookup agent-shell-mode-map "M-v") #'+agent-shell/paste))
  (should (eq agent-shell-busy-submit-default-function #'+agent-shell-busy-submit-steer-or-queue))
  (should (eq agent-shell-busy-submit-override-function #'agent-shell-busy-submit-queue)))

(ert-deftest agent-c56-ctrl-v-pastes-text-unless-the-clipboard-is-only-an-image ()
  (should (eq (+agent-shell--clipboard-kind [TARGETS application/rtf STRING]) 'text))
  (should (eq (+agent-shell--clipboard-kind [TARGETS image/tiff public.utf8-plain-text]) 'text))
  (should (eq (+agent-shell--clipboard-kind [TARGETS image/png image/tiff]) 'image))
  (should (eq (+agent-shell--clipboard-kind [TARGETS public.jpeg]) 'image))
  (should-not (+agent-shell--clipboard-kind nil))
  (with-temp-buffer
    (let (pasted)
      (cl-letf (((symbol-function 'gui-get-selection) (lambda (&rest _) [TARGETS image/png]))
                ((symbol-function '+agent-shell/insert-clipboard-image)
                 (lambda () (interactive) (setq pasted 'image)))
                ((symbol-function 'clipboard-yank) (lambda () (interactive) (setq pasted 'text))))
        (+agent-shell/paste)
        (should (eq pasted 'image))
        (cl-letf (((symbol-function 'gui-get-selection) (lambda (&rest _) [TARGETS STRING image/png])))
          (+agent-shell/paste)
          (should (eq pasted 'text)))))))

(ert-deftest agent-c56-return-in-input-breaks-the-line ()
  (with-temp-buffer
    (insert "> notes\n- first")
    (let (submitted)
      (cl-letf (((symbol-function 'agent-shell--prompt-input-start) (lambda () 3))
                ((symbol-function 'agent-shell-submit)
                 (lambda (&rest _) (interactive) (setq submitted t))))
        (+agent-shell/newline)
        (should (equal (buffer-string) "> notes\n- first\n- "))
        (should-not submitted)
        ;; Outside the input, RET keeps the native submit action.
        (goto-char 1)
        (+agent-shell/newline)
        (should submitted)))))

(ert-deftest agent-c57-last-reply-opens-as-a-page-beside-the-chat ()
  (require 'tools/agent/menu)
  (should (eq (nth 2 (assoc "o" (+agent-actions--rows +agent-actions))) #'+agent-menu-page))
  (let* ((+agent-menu-reply-directory (make-temp-file "agent-replies" t "/"))
         (+agent-menu-reply-limit 2)
         (reply "Energy $E = mc^2$.\n\n$$\\int_0^1 x\\,dx$$")
         opened)
    (unwind-protect
        (with-temp-buffer
          (rename-buffer "*Agent · demo*" t)
          (cl-letf (((symbol-function '+agent-menu--last-reply) (lambda (_) reply))
                    ((symbol-function 'aaron-open-place)
                     (lambda (file placement) (push (cons file placement) opened))))
            (+agent-menu--page (current-buffer))
            (+agent-menu--page (current-buffer))
            (should (equal (cdar opened) 'other))
            (should (equal (caar opened) (caadr opened)))
            (should (equal (with-temp-buffer (insert-file-contents (caar opened)) (buffer-string))
                           (concat reply "\n")))
            (dolist (text '("second" "third"))
              (setq reply text)
              (+agent-menu--page (current-buffer)))
            (should (= (length (directory-files +agent-menu-reply-directory nil "\\.md\\'")) 2))
            (setq reply "  ")
            (should-error (+agent-menu--page (current-buffer)) :type 'user-error)))
      (delete-directory +agent-menu-reply-directory t))))

(ert-deftest agent-c57-the-page-holds-only-the-final-message ()
  (require 'tools/agent/menu)
  (with-temp-buffer
    (dolist (part '(("thinking hard\n" "1-agent_thought_chunk")
                    ("Checking first.\n" "1-msg_a-agent_message_chunk")
                    ("ls output\n" "1-toolu_1")
                    ("The answer is $x^2$\n" "1-msg_b-agent_message_chunk")
                    ("and $$y$$.\n" "1-msg_b-agent_message_chunk")))
      (insert (propertize (car part) 'agent-shell-ui-section 'body
                          'agent-shell-ui-state `((:qualified-id . ,(cadr part))))))
    (should (equal (+agent-menu--reply-in (point-min) (point-max))
                   "The answer is $x^2$\nand $$y$$."))))

(ert-deftest agent-c58-a-reply-files-into-the-wiki-through-the-node-workbench ()
  (require 'tools/agent/menu)
  (require 'noema/roam/config)
  (should (eq (nth 2 (assoc "F" (+agent-actions--rows +agent-actions)))
              #'+noema-roam/file-agent-reply))
  ;; A leading heading names the page and leaves the body; the template
  ;; writes the title itself.
  (let ((draft (+noema-roam--reply-draft "## Graph isomorphism\n\nIt is in **NP**.")))
    (should (equal (plist-get draft :title) "Graph isomorphism"))
    (should (equal (plist-get draft :body) "It is in **NP**."))
    (should (equal (plist-get draft :node-type) "roam")))
  (let ((draft (+noema-roam--reply-draft "**Short** answer: yes.\nMore.")))
    (should (equal (plist-get draft :title) "Short answer: yes."))
    (should (string-prefix-p "**Short**" (plist-get draft :body))))
  ;; The command only opens the workbench; nothing is written until `c'.
  (let (opened)
    (cl-letf (((symbol-function '+agent-last-reply) (lambda (&rest _) "# T\nbody"))
              ((symbol-function '+noema-roam-new)
               (lambda (directory draft) (setq opened (list directory draft)))))
      (+noema-roam/file-agent-reply))
    (should (equal (car opened) ""))
    (should (equal (plist-get (cadr opened) :body) "body")))
  (cl-letf (((symbol-function '+agent-last-reply) (lambda (&rest _) nil)))
    (should-error (+noema-roam/file-agent-reply) :type 'user-error))
  ;; The runtime receives the body in the create request and writes it once.
  (let* ((root (make-temp-file "noema-file-reply" t))
         (file (expand-file-name "t.md" root)))
    (unwind-protect
        (cl-letf (((symbol-function '+noema-roam--runtime-call)
                   (lambda (_action _option json)
                     (let ((payload (json-parse-string json :object-type 'hash-table)))
                       (should (equal (gethash "appendContent" payload) "Body $x^2$.")))
                     (with-temp-file file
                       (insert "#+begin meta\nid: x\n#+end meta\n\n# T\n\nBody $x^2$.\n"))
                     (let ((table (make-hash-table :test #'equal)))
                       (puthash "file" file table)
                       table)))
                  ((symbol-function '+noema-roam--clear-runtime-cache) #'ignore)
                  ((symbol-function '+noema-roam-new--visit-created-file) #'identity))
          (with-temp-buffer
            (setq-local +noema-roam-new--base-directory "")
            (+noema-roam-new--create-draft
             (list :node-type "roam" :title "T" :path "t.md" :kind "note"
                   :template-key "roam" :tags nil :body "Body $x^2$.")))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         "#+begin meta\nid: x\n#+end meta\n\n# T\n\nBody $x^2$.\n")))
      (delete-directory root t))))

(ert-deftest agent-chat-is-a-treemacs-source-by-its-directory ()
  (require 'tools/project/config)
  (should (memq '+agent-shell-treemacs-source-h agent-shell-mode-hook))
  (should (memq 'agent-shell-mode +evil-editing-modes))
  (with-temp-buffer
    (setq default-directory user-emacs-directory)
    (should-not (+treemacs-source-buffer-p))
    (should-not (+treemacs-find-current-user-project-a (lambda () "/root")))
    (+agent-shell-treemacs-source-h)
    (should (+treemacs-source-buffer-p))
    (should (+treemacs-find-current-user-project-a (lambda () user-emacs-directory)))
    (should (+treemacs-follow-path))))

(ert-deftest agent-appearance-c53-palette-follows-all-aaron-themes ()
  (let ((variant aaron-ui-current-variant))
    (unwind-protect
        (dolist (theme '(wave dragon lotus))
          (aaron-ui-load-theme theme)
          (should (equal (face-foreground 'agent-shell-prompt) (aaron-ui-color 'accent-teal)))
          (should (equal (face-foreground 'agent-shell-thought-body) (aaron-ui-color 'role-faded)))
          (should (equal (face-foreground 'agent-shell-chat-me-label) (aaron-ui-color 'accent-teal)))
          (should-not (face-attribute 'agent-shell-chat-me-label :inverse-video))
          (should-not (face-attribute 'agent-shell-chat-me-label :box))
          (should (eq (face-attribute 'agent-shell-prompt :background) 'unspecified))
          (should (eq (face-attribute 'agent-shell-input :inherit) 'default)))
      (aaron-ui-load-theme variant))))

(ert-deftest agent-appearance-c53-toggling-cues-keeps-the-draft ()
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:init-finished . t)))
    (insert "Fixture> draft")
    (setq-local comint-last-prompt (cons (copy-marker 1) (copy-marker 10)))
    (let ((text (buffer-string)) (position (point)) (undo buffer-undo-list))
      (+agent-input-mode 1)
      (should +agent-input-mode)
      (+agent-input-mode -1)
      (should-not +agent-input-mode)
      (should (equal (buffer-string) text))
      (should (= (point) position))
      (should (eq buffer-undo-list undo)))))

(provide 'init-agent-shell-ux-tests)
(ert-deftest agent-shell-ux-mentions-are-relative-to-the-session-folder ()
  (let* ((root (file-name-as-directory (make-temp-file "vault-" t)))
         (cwd (file-name-as-directory (expand-file-name "project/LCE(1)" root))))
    (unwind-protect
        (with-temp-buffer
          (setq default-directory cwd)
          (cl-letf (((symbol-function '+agent-shell--project-root) (lambda () root)))
            ;; Files under the session's folder, by their path from there.
            (should (equal (+agent-shell--session-files-a
                            (lambda () '(".gitignore" "project/LCE(1)/SAI.md" "project/LCE(1)/a/b.md")))
                           '("SAI.md" "a/b.md")))
            ;; None under it: every file, relative.
            (should (equal (+agent-shell--session-files-a (lambda () '("x.md")))
                           '("../../x.md")))))
      (delete-directory root t))))

(ert-deftest agent-shell-ux-dot-mentions-walk-folders ()
  (let ((root (file-name-as-directory (make-temp-file "mention-" t))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "LCE(1)/meeting" root) t)
          (write-region "" nil (expand-file-name "LCE(1)/SAI.md" root))
          (write-region "" nil (expand-file-name "top.md" root))
          (with-temp-buffer
            (setq default-directory (expand-file-name "LCE(1)/" root))
            (cl-letf (((symbol-function 'agent-shell-completion--source-buffer)
                       (lambda () (current-buffer))))
              (insert "see @./")
              (let* ((capf (+agent-shell--file-completion-a (lambda () (error "Not a path"))))
                     (table (nth 2 capf)))
                (should (= (nth 0 capf) 6))
                (should (eq (plist-get (nthcdr 3 capf) :category) 'file))
                (should (member "meeting/" (all-completions "./" table)))
                (should (member "SAI.md" (all-completions "./" table)))
                (should (member "top.md" (all-completions "../" table))))
              ;; A folder keeps completing; a file becomes a mention.
              (let (again)
                (cl-letf (((symbol-function 'run-at-time) (lambda (_ _ fn) (funcall fn)))
                          ((symbol-function 'completion-at-point) (lambda () (setq again t))))
                  (+agent-shell--mention-path-exit "./meeting/" 'finished))
                (should again))
              ;; Parentheses stay inside a plain mention.
              (erase-buffer)
              (insert "@LCE(1")
              (let ((agent-shell--project-files-cache '("LCE(1)/SAI.md")))
                (should (= (nth 0 (+agent-shell--file-completion-a #'ignore)) 2))))))
      (delete-directory root t))))

(ert-deftest agent-shell-ux-ctrl-shift-t-switches-like-cmd-t ()
  (should (eq (lookup-key global-map (kbd "C-S-t")) #'+agent/switcher))
  (should (eq (lookup-key global-map (kbd "M-T")) #'+agent/switcher))
  (let ((shown (generate-new-buffer " *agent-a*"))
        (hidden (generate-new-buffer " *agent-b*"))
        (worker (generate-new-buffer " *agent-w*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) shown)
          (cl-letf (((symbol-function '+agent-acp-project-root) (lambda (&rest _) "/p/"))
                    ((symbol-function '+agent-pool-sessions)
                     (lambda (&rest _)
                       (list (list :buffer shown :agent "claude" :root "/p/" :last-used 3)
                             (list :buffer hidden :agent "codex" :root "/p/" :last-used 2 :busy t)
                             (list :buffer worker :agent "codex" :root "/p/" :background t)))))
            (let ((candidates (+agent-switcher-candidates)))
              ;; On screen and background sessions are left out; new ones and history follow.
              (should (equal (cdar candidates) hidden))
              (should (string-match-p "codex · .*● working" (caar candidates)))
              (should-not (rassq shown candidates))
              (should-not (rassq worker candidates))
              (should (rassoc '(new . claude) candidates))
              (should (eq (cdar (last candidates)) 'history)))
            ;; Shift-Return splits right and embeds the chosen session there.
            (let (embedded)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (&rest _) (setq +agent-switcher--placement 'right)
                           (caar (+agent-switcher-candidates))))
                        ((symbol-function '+agent-view-embed)
                         (lambda (buffer window) (setq embedded (list buffer window))))
                        ((symbol-function '+agent-acp-touch) #'ignore)
                        ((symbol-function '+agent-acp-clear-attention) #'ignore)
                        ((symbol-function '+agent-render-flush) #'ignore))
                (let ((windows (length (window-list))))
                  (+agent/switcher)
                  (should (= (length (window-list)) (1+ windows)))
                  (should (eq (car embedded) hidden)))))))
      (mapc #'kill-buffer (list shown hidden worker)))))

(ert-deftest agent-shell-ux-option-t-reaches-the-switcher-in-native-terminals ()
  "Option-T must publish a native Option chord, retaining Hyper for dispatch."
  (require 'portal-terminal-bindings)
  (should (eq (key-binding (kbd "H-t")) #'+agent/panel))
  ;; Native bindings describe physical keys, including after a modifier swap.
  (dolist (mac-option-modifier '(hyper meta))
    (let* ((compiled (portal-terminal--compile-native-map portal-terminal-native-map))
           (entry (seq-find (lambda (item)
                              (and (equal (alist-get 'character item) "t")
                                   (= (alist-get 'modifiers item) 4)))
                            (cdr compiled))))
      (should entry)
      (should (equal (vector (alist-get 'event entry)) (kbd "H-t")))
      (should (eq (lookup-key (car compiled) (vector (alist-get 'event entry)))
                  #'+agent/switcher))
      (should-not (seq-find (lambda (item)
                             (and (equal (alist-get 'character item) "[")
                                  (= (alist-get 'modifiers item) 2)))
                           (cdr compiled))))))

;;; init-agent-shell-ux-tests.el ends here
