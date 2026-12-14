;;; agent-entry-gui-e2e.el --- Agent Shell through the graphical host -*- lexical-binding: t; -*-

(require 'agent-flutter-chat-tests)

(defun agent-entry-gui-e2e-run ()
  "Verify the graphical Agent Shell entry with a live ACP fixture."
  (unless (display-graphic-p) (error "This probe requires a GUI frame"))
  (let ((stats (ert-run-tests "agent-flutter-chat-cocoa-routes-live-acp-and-approval"
                             #'ignore)))
    (unless (= (ert-stats-completed-expected stats) 1)
      (error "The graphical Agent Shell test did not pass"))
    '(:passed t :host flutter :native-draft t)))

(provide 'agent-entry-gui-e2e)
;;; agent-entry-gui-e2e.el ends here
