;;; portal-fake-native.el --- In-memory Portal native module for batch tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Stands in for the native terminal module so tests can drive buffers,
;; windows and frames without starting terminal sessions.

(require 'cl-lib)
(require 'subr-x)

(defvar portal-fake-native--views (make-hash-table :test #'equal)
  "Open views: target to a plist of :options, :frame, :edges, :visible
and :focused.")
(defvar portal-fake-native--next-id 0 "Last view ID.  IDs are never reused.")
(defvar portal-fake-native-log nil "Lifecycle calls, newest first, as (NAME ARGS...).")
(defvar portal-fake-native-channel nil
  "The pipe process that `portal--channel' connected; feed it records.")
(defvar portal-fake-native-failures nil
  "Exports that signal an error, such as `portal--open' or `portal--place'.")

(defun portal-fake-native-reset ()
  "Forget every view and logged call."
  (clrhash portal-fake-native--views)
  (setq portal-fake-native-log nil))

(defun portal-fake-native-calls (name)
  "Return the argument lists of each logged call to NAME, oldest first."
  (mapcar #'cdr (reverse (cl-remove name portal-fake-native-log :key #'car :test-not #'eq))))

(defun portal-fake-native-targets ()
  "Return the targets of the open views."
  (hash-table-keys portal-fake-native--views))

(defun portal-fake-native--call (name &rest arguments)
  "Log a call to NAME with ARGUMENTS, and fail when the test asks."
  (push (cons name arguments) portal-fake-native-log)
  (when (memq name portal-fake-native-failures)
    (error "Fake %s failure" name)))

(defun portal-fake-native--view (target)
  "Return TARGET's state, or signal as the native module does."
  (or (gethash target portal-fake-native--views)
      (error "No Portal view %s" target)))

(defmacro portal-fake-native-with-frame (frame &rest body)
  "Run BODY with FRAME bound to a second graphical frame."
  (declare (indent 1))
  `(let ((original (selected-frame))
         (,frame (make-frame '((width . 160) (height . 50)))))
     (unwind-protect
         (progn
           (select-frame original)
           ,@body)
       (select-frame original)
       (when (frame-live-p ,frame)
         (delete-frame ,frame)))))

(defun portal-fake-native--points (points)
  "POINTS clamped to a terminal's sizes, as the native module does."
  (max 6 (min 72 points)))

(defun portal--open (kind options)
  (portal-fake-native--call 'portal--open kind options)
  (unless (equal kind "terminal") (error "Unknown terminal view kind: %s" kind))
  (let ((target (format "%s:%d" kind (cl-incf portal-fake-native--next-id)))
        (points (plist-get options :points)))
    (puthash target (append (list :options options :frame nil :edges nil :visible nil)
                            (and (equal kind "terminal") (numberp points)
                                 (list :points (portal-fake-native--points points))))
             portal-fake-native--views)
    target))

(defun portal--place (target edges title)
  (portal-fake-native--call 'portal--place target edges title)
  (let ((view (portal-fake-native--view target))
        (frame (cl-find title (frame-list)
                        :key (lambda (frame) (frame-parameter frame 'title)) :test #'equal)))
    (unless frame (error "Cannot find the requested native Emacs frame"))
    (setq view (plist-put view :frame frame))
    (setq view (plist-put view :edges (append edges nil)))
    (puthash target (plist-put view :visible t) portal-fake-native--views)
    t))

(defun portal--hide (target)
  (portal-fake-native--call 'portal--hide target)
  (let ((view (portal-fake-native--view target)))
    (portal-fake-native--focus target nil)
    (puthash target (plist-put (plist-put view :edges nil) :visible nil)
             portal-fake-native--views)
    t))

(defun portal--close (target)
  (portal-fake-native--call 'portal--close target)
  (remhash target portal-fake-native--views)
  t)

(defun portal--inspect (target)
  (copy-sequence (gethash target portal-fake-native--views)))

(defun portal-fake-native-report (target &rest facts)
  "Set FACTS, such as :title, :pwd and :exited, in terminal TARGET's state.
Then send its `terminal' record, as the native module does for a change."
  (let ((view (portal-fake-native--view target)))
    (while facts (setq view (plist-put view (pop facts) (pop facts))))
    (puthash target view portal-fake-native--views))
  (portal-fake-native-send (format "terminal %s\n" target)))

(defun portal--channel (process)
  (setq portal-fake-native-channel process)
  t)

(defun portal-fake-native-send (&rest reads)
  "Send each of READS to the connected pipe as one read, as the OS may split it."
  (unless (process-live-p portal-fake-native-channel) (error "No pipe is connected"))
  (dolist (text reads)
    (funcall (process-filter portal-fake-native-channel) portal-fake-native-channel text)))

;; Input exports, so terminal commands run unchanged.  Focus needs a shown
;; view, and only one view has it at a time.  Each change sends the focus
;; record, as the native module does, where a pipe is connected.
(defun portal-fake-native--focus (target focused)
  "Note whether TARGET's view has the keyboard, sending its record on a change."
  (let ((view (gethash target portal-fake-native--views)))
    (unless (eq (and (plist-get view :focused) t) focused)
      (puthash target (plist-put view :focused focused) portal-fake-native--views)
      (when (process-live-p portal-fake-native-channel)
        (portal-fake-native-send (format "focus %s %d\n" target (if focused 1 0)))))))

(defun portal--input (target action &optional _serial)
  (let ((view (gethash target portal-fake-native--views)))
    (pcase action
      ("focus"
       (when (plist-get view :visible)
         (dolist (other (portal-fake-native-targets))
           (unless (equal other target) (portal-fake-native--focus other nil)))
         (portal-fake-native--focus target t)
         t))
      ("unfocus"
       (when view (portal-fake-native--focus target nil))
       t))))
(defun portal--input-escape-key (character modifiers)
  (portal-fake-native--call 'portal--input-escape-key character modifiers)
  t)
(defun portal--input-double-escape (milliseconds)
  (portal-fake-native--call 'portal--input-double-escape milliseconds)
  t)

(defun portal--terminal-bindings (_json) t)
(defun portal--terminal-theme (_theme) t)
(defun portal--terminal-text-size (target points)
  "Show TARGET's text at POINTS, clamped: its state gets :points."
  (portal-fake-native--call 'portal--terminal-text-size target points)
  (unless (string-prefix-p "terminal:" target) (error "No Portal view %s" target))
  (unless (numberp points) (signal 'wrong-type-argument (list 'numberp points)))
  (puthash target (plist-put (portal-fake-native--view target)
                             :points (portal-fake-native--points points))
           portal-fake-native--views)
  t)
(provide 'portal-native-module)
(provide 'portal-fake-native)
;;; portal-fake-native.el ends here
