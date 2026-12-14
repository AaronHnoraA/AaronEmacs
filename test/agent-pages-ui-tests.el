;;; agent-pages-ui-tests.el --- Agent page presentation contracts -*- lexical-binding: t; -*-
(require 'ert)
(require 'tools/agent/manager-flutter)
(require 'tools/agent/queue)
(require 'tools/agent/selection)

(ert-deftest agent-pages-c54-usage-renders-reported-metrics ()
  (let* ((usage (+agent-manager-flutter--usage
                '(:name "Parser review" :agent "codex" :root "/tmp/project/"
                  :usage (:model "Fixture model" :context-used 144000 :context-size 200000
                          :input 5200 :output 2800 :cached-read 10000 :cached-write 400
                          :cost 0 :currency "USD" :turns 3 :compactions 1))))
         (metrics (append (plist-get usage :metrics) nil)))
    (should (= 0.72 (plist-get usage :fraction)))
    (dolist (metric '(["Input tokens" "5.2k"] ["Output tokens" "2.8k"] ["Cache read" "10.0k"]
                      ["Reported cost" "USD 0.00"]))
      (should (member metric metrics)))))

(ert-deftest agent-pages-c54-missing-usage-does-not-render-a-zero-meter ()
  (let ((usage (+agent-manager-flutter--usage
                '(:name "Waiting for usage"
                  :usage (:context-used 0 :context-size 0 :input 0 :output 0)))))
    (should-not (plist-get usage :fraction))
    (should (string-match-p "not reported" (plist-get usage :context)))
    (should (member ["Input tokens" "—"] (append (plist-get usage :metrics) nil)))))

(ert-deftest agent-pages-c54-queue-snapshot-and-text-keep-every-prompt ()
  (let ((items (cl-loop for index below 20 collect (format "Follow-up %02d" index))))
    (with-temp-buffer
      (+agent-queue-mode)
      (setq +agent-queue--session (current-buffer) +agent-queue--selected 19)
      (cl-letf (((symbol-function '+agent-queue--session-live) #'current-buffer)
                ((symbol-function '+agent-queue-items) (lambda (_) items))
                ((symbol-function '+agent-acp-held-prompt-count) (lambda (_) 2))
                ((symbol-function '+agent-acp--tab-label) (lambda (_) "Fixture session"))
                ((symbol-function '+agent-queue--state-line) (lambda (_) "Working")))
        (let ((snapshot (+agent-queue--snapshot)))
          (should (equal (append (plist-get snapshot :items) nil) items))
          (should (equal (plist-get snapshot :revision) (plist-get (+agent-queue--snapshot) :revision)))
          (+agent-queue--render-text snapshot)
          (should (looking-at-p "20 .*Follow-up 19"))
          (should (string-match-p "20 pending · 2 held" (buffer-string)))
          (setq items (cdr items))
          (should (> (plist-get (+agent-queue--snapshot) :revision) (plist-get snapshot :revision)))
          (should (= +agent-queue--selected 18)))))))

(ert-deftest agent-pages-queue-small-payload-for-large-prompts ()
  (let* ((prompt (make-string 9000 ?中))
         (items (make-list 205 prompt)))
    (with-temp-buffer
      (setq +agent-queue--selected 150)
      (cl-letf (((symbol-function '+agent-queue--session-live) #'current-buffer)
                ((symbol-function '+agent-queue-items) (lambda (_) items))
                ((symbol-function '+agent-acp-held-prompt-count) (lambda (_) 0))
                ((symbol-function '+agent-acp--tab-label) (lambda (_) "Fixture session"))
                ((symbol-function '+agent-queue--state-line) (lambda (_) "Working")))
        (let ((snapshot (+agent-queue--snapshot)))
          (should (= (plist-get snapshot :count) 205))
          (should (= (plist-get snapshot :start) 100))
          (should (= (length (plist-get snapshot :items)) 100))
          (should (< (string-bytes (json-serialize snapshot)) 100000))
          (setcar items (copy-sequence prompt))
          (should (> (plist-get (+agent-queue--snapshot) :revision) (plist-get snapshot :revision))))))))

(ert-deftest agent-pages-c54-native-context-has-an-empty-state-and-keeps-ids ()
  (with-temp-buffer
    (+agent-selection-review-mode)
    (let ((+agent-selection nil))
      (+agent-selection-review-refresh)
      (should (string-match-p "No context selected" (buffer-string))))
    (let ((+agent-selection '(("/tmp/context.md"))))
      (+agent-selection-review-refresh)
      (goto-char (point-min))
      (while (and (not (eobp)) (not (tabulated-list-get-id))) (forward-line 1))
      (should (equal (tabulated-list-get-id) "/tmp/context.md"))
      (should (string-match-p "1 references" (mapconcat #'identity header-line-format ""))))))

(provide 'agent-pages-ui-tests)
