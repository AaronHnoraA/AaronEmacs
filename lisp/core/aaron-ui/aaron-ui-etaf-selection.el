;;; aaron-ui-etaf-selection.el --- Select painted ETAF transcript text -*- lexical-binding: t; -*-

(require 'etaf-gpu)

(defvar-local aaron-ui-etaf-selection-scope nil
  "Function returning the Host reference whose GPU text can be selected.")
(defvar-local aaron-ui-etaf-selection--drag nil)
(defvar-local aaron-ui-etaf-selection--text nil)
(defvar-local aaron-ui-etaf-selection--boxes nil)
(defconst aaron-ui-etaf-selection--layer #x71000000)

(defun aaron-ui-etaf-selection--remove-ops ()
  "Return operations to retire this buffer's selection from its GPU scene."
  (append (mapcar (lambda (id) (list :remove id)) aaron-ui-etaf-selection--boxes)
          (list (list :remove-group aaron-ui-etaf-selection--layer))))

(defun aaron-ui-etaf-selection--clear (state)
  "Clear the current selection from STATE's surface."
  (when (and aaron-ui-etaf-selection--boxes (egfx-live-p (etaf--gpu-state-canvas state)))
    (egfx-scene-apply (etaf--gpu-state-canvas state) (aaron-ui-etaf-selection--remove-ops)))
  (setq aaron-ui-etaf-selection--drag nil aaron-ui-etaf-selection--text nil
        aaron-ui-etaf-selection--boxes nil))

(defun aaron-ui-etaf-selection--position (groups parent scope x y)
  "Map X and Y though visible GROUPS with SCOPE in PARENT's ancestry."
  (let (inside)
    (while (and parent (> parent 0))
      (setq inside (or inside (eql parent scope)))
      (pcase (gethash parent groups)
        (`(,outer ,_ ,visible ,tx ,ty ,scale ,_ ,_)
         (if visible
             (setq x (+ tx (* x scale)) y (+ ty (* y scale)) parent outer)
           (setq inside nil parent nil)))
        (_ (setq inside nil parent nil))))
    (and inside (cons x y))))

(defun aaron-ui-etaf-selection--spans (state node top bottom)
  "Collect STATE's visible text spans inside NODE between TOP and BOTTOM."
  (let ((group (etaf--gpu-node-gid (plist-get (ebox-paint-node-info node) :id)))
        (groups (etaf--gpu-state-group-cache state))
        (height (etaf--gpu-state-line-height state))
        spans)
    (maphash
     (lambda (_ op)
       (when-let* (((eq (car op) :text))
                   (props (cddr op))
                   (point (aaron-ui-etaf-selection--position groups (plist-get props :group) group
                                                             (plist-get props :x) (plist-get props :y)))
                   (row (floor (- (cdr point) top) height))
                   ((and (>= row 0) (< (cdr point) bottom))))
         (push (list row (car point) props) spans)))
     (etaf--gpu-state-item-cache state))
    (vconcat (sort spans (lambda (a b) (if (= (car a) (car b)) (< (cadr a) (cadr b))
                                        (< (car a) (car b))))))))

(defun aaron-ui-etaf-selection--width (props length)
  "Measure the first LENGTH characters of a GPU text span PROPS."
  (if (zerop length) 0.0
    (or (plist-get (egfx-measure-text (substring (plist-get props :text) 0 length)
                                     :size (plist-get props :size) :font (plist-get props :font)
                                     :weight (plist-get props :weight) :italic (plist-get props :italic))
                   :width)
        0.0)))

(defun aaron-ui-etaf-selection--hit (spans row x)
  "Return (SPAN-INDEX . CHARACTER) at ROW and X in ordered SPANS."
  (let ((index 0) span)
    (while (and (< index (length spans)) (< (car (aref spans index)) row))
      (cl-incf index))
    (if (= index (length spans))
        (cons (1- index) (length (plist-get (nth 2 (aref spans (1- index))) :text)))
      (setq span (aref spans index))
      (while (and (< (1+ index) (length spans))
                  (= (car (aref spans (1+ index))) (car span))
                  (<= (cadr (aref spans (1+ index))) x))
        (setq index (1+ index) span (aref spans index)))
      (let* ((props (nth 2 span)) (target (- x (cadr span)))
             (low 0) (high (length (plist-get props :text))))
        (while (< low high)
          (let* ((mid (/ (+ low high) 2))
                 (threshold (/ (+ (aaron-ui-etaf-selection--width props mid)
                                  (aaron-ui-etaf-selection--width props (1+ mid))) 2.0)))
            (if (< target threshold) (setq high mid) (setq low (1+ mid)))))
        (cons index low)))))

(defun aaron-ui-etaf-selection--paint (state bounds spans a b)
  "Highlight and retain the text between positions A and B in SPANS."
  (when (or (> (car a) (car b)) (and (= (car a) (car b)) (> (cdr a) (cdr b))))
    (cl-rotatef a b))
  (pcase-let* ((`(,x ,y ,width ,height) bounds)
               (lh (etaf--gpu-state-line-height state))
               (layer aaron-ui-etaf-selection--layer)
               (canvas (etaf--gpu-state-canvas state))
               (ops (nreverse (aaron-ui-etaf-selection--remove-ops)))
               (last-row nil) (last-end nil) (parts nil))
    (setq aaron-ui-etaf-selection--boxes nil)
    (push (list :group layer :parent 0 :z 1000000 :visible t :clip (list x y width height)) ops)
    (cl-loop for i from (car a) to (car b)
             for (row left props) = (aref spans i)
             for text = (plist-get props :text)
             for start = (if (= i (car a)) (cdr a) 0)
             for stop = (if (= i (car b)) (cdr b) (length text))
             when (< start stop)
             do (let* ((from (+ left (aaron-ui-etaf-selection--width props start)))
                       (to (+ left (aaron-ui-etaf-selection--width props stop))))
                  (when last-row
                    (cond ((/= last-row row) (push "\n" parts))
                          ((> (- from last-end) 2) (push " " parts))))
                  (push (substring text start stop) parts)
                  (setq last-row row last-end to)
                  (push (+ layer i 1) aaron-ui-etaf-selection--boxes)
                  (push (list :box (+ layer i 1) :group layer :x from :y (+ y (* row lh))
                              :w (- to from) :h lh :fill (or (etaf--gpu-state-region-color state) "#7799ee55"))
                        ops)))
    (setq aaron-ui-etaf-selection--text (and parts (apply #'concat (nreverse parts))))
    (egfx-scene-apply canvas (nreverse ops))))

(defun aaron-ui-etaf-selection--begin (state x y)
  "Start a selection in STATE at viewport position X and Y, when allowed."
  (when-let* ((runtime (etaf-runtime-for-buffer (current-buffer)))
              (scope (funcall aaron-ui-etaf-selection-scope runtime))
              (node (etaf-runtime-host-node runtime scope))
              (hit (ebox-node-at-pixel (current-buffer) x (+ y (etaf--gpu-state-scroll-y state))))
              ((not (etaf--gpu-find-drag-ref runtime hit)))
              (geometry (ebox-node-geometry node))
              (left (plist-get geometry :x))
              (width (plist-get geometry :width))
              (lh (etaf--gpu-state-line-height state))
              (top (- (* lh (plist-get geometry :y)) (etaf--gpu-state-scroll-y state)))
              (height (* lh (plist-get geometry :height)))
              ((and (<= left x (+ left width)) (<= top y (+ top height))))
              (spans (aaron-ui-etaf-selection--spans state node top (+ top height)))
              ((> (length spans) 0)))
    (when-let* ((window (etaf--gpu-display-window (current-buffer)))) (select-window window))
    (when (etaf-text-input-active-p runtime) (etaf-text-input-end 'blur))
    (setq aaron-ui-etaf-selection--drag
          (list (list left top width height) spans
                (aaron-ui-etaf-selection--hit spans (floor (- y top) lh) x)))))

(defun aaron-ui-etaf-selection--drag (original state event)
  "Route a PRIMARY drag EVENT to STATE's transcript selection or ORIGINAL."
  (let ((buffer (etaf--gpu-state-buffer state)))
    (if (not (and (buffer-live-p buffer) (buffer-local-value 'aaron-ui-etaf-selection-scope buffer)))
        (funcall original state event)
      (with-current-buffer buffer
        (let ((x (plist-get event :x)) (y (plist-get event :y)))
          (pcase (plist-get event :type)
            ('drag-start
             (aaron-ui-etaf-selection--clear state)
             (unless (and (memq (plist-get event :button) '(nil 1 left))
                          (aaron-ui-etaf-selection--begin state x y))
               (funcall original state event)))
            ((or 'drag-move 'drag-end)
             (pcase aaron-ui-etaf-selection--drag
               (`(,bounds ,spans ,start)
                (let ((end (aaron-ui-etaf-selection--hit
                            spans (floor (- y (cadr bounds)) (etaf--gpu-state-line-height state)) x)))
                  (aaron-ui-etaf-selection--paint state bounds spans start end))
                (when (eq (plist-get event :type) 'drag-end)
                  (setq aaron-ui-etaf-selection--drag nil)))
               (_ (funcall original state event))))
            (_ (funcall original state event))))))))

(defun aaron-ui-etaf-selection--pointer-moved-away (state _event)
  "Remove STATE's snapshot when clicking or scrolling its surface."
  (when-let* ((buffer (etaf--gpu-state-buffer state)) ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (or aaron-ui-etaf-selection--drag aaron-ui-etaf-selection--text)
        (aaron-ui-etaf-selection--clear state)))))

(defun aaron-ui-etaf-copy-selection ()
  "Copy the selected GPU text to the Emacs kill ring and clipboard."
  (interactive)
  (when (stringp aaron-ui-etaf-selection--text)
    (kill-new aaron-ui-etaf-selection--text)
    (message "Copied selection")))

(defvar aaron-ui-etaf-selection--keys
  (let ((keys (make-sparse-keymap)))
    (dolist (key '("M-w" "s-c" "M-c" "y" "<remap> <kill-ring-save>" "<remap> <ns-copy-including-secondary>"))
      (define-key keys (kbd key) #'aaron-ui-etaf-copy-selection))
    (list (cons 'aaron-ui-etaf-selection--text keys))))

(defun aaron-ui-etaf-enable-selection (scope)
  "Allow mouse selection of GPU text within the Host returned by SCOPE."
  (setq-local aaron-ui-etaf-selection-scope scope)
  (setq-local emulation-mode-map-alists
              (cons 'aaron-ui-etaf-selection--keys
                    (delq 'aaron-ui-etaf-selection--keys (copy-sequence emulation-mode-map-alists)))))

(advice-add 'etaf--gpu-handle-drag :around #'aaron-ui-etaf-selection--drag)
(advice-add 'etaf--gpu-handle-click :before #'aaron-ui-etaf-selection--pointer-moved-away)
(advice-add 'etaf--gpu-handle-wheel :before #'aaron-ui-etaf-selection--pointer-moved-away)

(provide 'aaron-ui-etaf-selection)
;;; aaron-ui-etaf-selection.el ends here
