;;; aaron-ui-etaf-scroll.el --- Precise EGFX wheel scrolling -*- lexical-binding: t; -*-

;;; Code:

(require 'aaron-ui)
(require 'etaf-gpu)

(defcustom aaron-ui-etaf-trackpad-scroll-speed 1.0
  "Multiplier for precise native scroll deltas measured in logical pixels.
Mouse wheel clicks and native Emacs buffers use their own settings."
  :group 'aaron-ui
  :type 'number)

(cl-defstruct aaron-ui-etaf-scroll--view node group line pixels)

(defvar aaron-ui-etaf-scroll--views (make-hash-table :test #'eq :weakness 'key)
  "Fractional scroll position of the last scroller in each GPU surface.")

(defvar aaron-ui-etaf-scroll--precise nil
  "Non-nil while a wheel event also advances the logical Ebox scroll.")

(defvar-local aaron-ui-etaf-scroll-retained-refs nil
  "Host refs whose wheel scroll only moves retained graphics and hit geometry.")

(defun aaron-ui-etaf-scroll--paint (state group &optional ty)
  "Move GROUP to its Ebox Y coordinate TY, including the pixel remainder."
  (when-let* ((signature (gethash group (etaf--gpu-state-group-cache state)))
              (canvas (etaf--gpu-state-canvas state))
              ((egfx-live-p canvas)))
    (pcase-let* ((`(,parent ,z ,visible ,tx ,old-ty ,scale ,opacity ,clip) signature)
                 (ops (list nil)))
      (etaf--gpu-emit-group state ops group parent z visible tx (or ty old-ty)
                            scale opacity clip)
      (when (car ops)
        (egfx-scene-apply canvas (car ops))))))

(defun aaron-ui-etaf-scroll--emit (emit state ops group parent z visible tx ty scale opacity clip)
  "Keep the sub-line translation after an ETAF scene update."
  (let ((view (gethash state aaron-ui-etaf-scroll--views)))
    (when (and view (eql group (aaron-ui-etaf-scroll--view-group view)))
      (let ((node (aaron-ui-etaf-scroll--view-node view)))
        (if (and (ebox--scrollable-p node)
                 (= (ebox-node-scroll-offset node) (aaron-ui-etaf-scroll--view-line view))
                 (< (ebox-node-scroll-offset node)
                    (- (ebox-geo-ch (ebox-node-layout node))
                       (ebox-geo-vh (ebox-node-layout node)))))
            (setq ty (- ty (aaron-ui-etaf-scroll--view-pixels view)))
          (remhash state aaron-ui-etaf-scroll--views))))
    (funcall emit state ops group parent z visible tx ty scale opacity clip)))

(defun aaron-ui-etaf-scroll--paint-node (state node group)
  "Update NODE's GPU content GROUP from its current logical scroll offset."
  (let ((geo (ebox-node-layout node)))
    (when geo
      (aaron-ui-etaf-scroll--paint
       state group (* (- (ebox-geo-pt geo) (ebox-node-scroll-offset node))
                      (etaf--gpu-state-line-height state))))))

(defun aaron-ui-etaf-scroll--reset (state view)
  "End STATE's fractional movement for VIEW."
  (remhash state aaron-ui-etaf-scroll--views)
  (aaron-ui-etaf-scroll--paint-node state (aaron-ui-etaf-scroll--view-node view)
                                   (aaron-ui-etaf-scroll--view-group view)))

(defun aaron-ui-etaf-scroll--set-lines (set-lines node offset)
  "Apply a keyboard or application scroll to NODE."
  (let* ((mount (and (not aaron-ui-etaf-scroll--precise) (ebox--mount-of node)))
         (state (and mount (gethash (ebox-mount-buffer mount) etaf--gpu-states)))
         (view (and state (gethash state aaron-ui-etaf-scroll--views))))
    (when (and view (eq node (aaron-ui-etaf-scroll--view-node view)))
      (aaron-ui-etaf-scroll--reset state view))
    (funcall set-lines node offset)))

(defun aaron-ui-etaf-scroll--hit (hit-test buffer x y)
  "Resolve pointer coordinates against the fractional content translation."
  (let* ((hit (funcall hit-test buffer x y))
         (state (gethash (if buffer (get-buffer buffer) (current-buffer)) etaf--gpu-states))
         (view (and state (gethash state aaron-ui-etaf-scroll--views)))
         (node (and view (aaron-ui-etaf-scroll--view-node view))))
    (if (and hit node (or (eq hit node) (ebox-node-ancestor-p node hit)))
        (let* ((translated-y (+ y (aaron-ui-etaf-scroll--view-pixels view)))
               (height (etaf--gpu-state-line-height state))
               (translated (if (= (floor y height) (floor translated-y height))
                               hit
                             (funcall hit-test buffer x translated-y))))
          (if (and translated (ebox-node-ancestor-p node translated))
              translated
            node))
      hit)))

(defun aaron-ui-etaf-scroll--retained-line (state node group offset)
  "Advance the clean retained scroller NODE in STATE to line OFFSET."
  (let ((buffer (etaf--gpu-state-buffer state)))
    (when-let* ((refs (buffer-local-value 'aaron-ui-etaf-scroll-retained-refs buffer))
                (runtime (etaf-runtime-for-buffer buffer))
                ((memq (etaf-runtime-node-host-ref runtime node) refs))
                (mount (ebox--mount-of node))
                ((not (or ebox--flushing (ebox-mount-queued mount) (ebox-mount-report mount)
                          (plist-get (ebox-node-inter node) :scroll))))
                ((zerop (logand (ebox-node-dirty (ebox-mount-root mount)) 15)))
                ((gethash group (etaf--gpu-state-group-cache state)))
                (context (gethash (ebox--paint-id node) (etaf--gpu-state-node-ctx state)))
                (geo (ebox-node-layout node)))
      ;; Pure scrolling leaves every child layout intact. Keep hit-testing,
      ;; follow-at-end and the next ETAF paint in sync with the moved group.
      (setf (ebox-node-scroll node) offset
            (ebox-geo-scroll geo) offset
            (ebox-node-pinned node) (= offset (- (ebox-geo-ch geo) (ebox-geo-vh geo)))
            (plist-get context :scroll) offset)
      (ebox--uncache node)
      t)))

(defun aaron-ui-etaf-scroll--pan (state node pixels)
  "Move NODE by native scroll PIXELS and return the unused delta."
  (let* ((line-height (etaf--gpu-state-line-height state))
         (view (gethash state aaron-ui-etaf-scroll--views))
         (group (etaf--gpu-content-gid (ebox--paint-id node)))
         (geo (ebox-node-layout node))
         (before (ebox-node-scroll-offset node))
         (same (and view (eq (aaron-ui-etaf-scroll--view-node view) node)))
         (current (+ (* before line-height)
                     (if (and same (= before (aaron-ui-etaf-scroll--view-line view)))
                         (aaron-ui-etaf-scroll--view-pixels view)
                       0.0)))
         (limit (* (- (ebox-geo-ch geo) (ebox-geo-vh geo)) line-height))
         (position (max 0.0 (min (+ current pixels) limit)))
         (line (floor position line-height))
         (remainder (- position (* line line-height))))
    (unless (= current position)
      (when (and view (not same))
        (aaron-ui-etaf-scroll--reset state view))
      (if (> remainder 0.0)
          (puthash state (make-aaron-ui-etaf-scroll--view :node node :group group
                                                         :line line :pixels remainder)
                   aaron-ui-etaf-scroll--views)
        (remhash state aaron-ui-etaf-scroll--views))
      (unless (= before line)
        (unless (aaron-ui-etaf-scroll--retained-line state node group line)
          (let ((aaron-ui-etaf-scroll--precise t))
            (ebox-node-set-scroll node line))))
      (aaron-ui-etaf-scroll--paint-node state node group))
    (- pixels (- position current))))

(defun aaron-ui-etaf-scroll--wheel (original state event)
  "Track precise EVENT deltas in logical pixels using the EGFX scene."
  (let ((buffer (etaf--gpu-state-buffer state))
        (canvas (etaf--gpu-state-canvas state)))
    (if (and (plist-get event :precise) (buffer-live-p buffer)
             canvas (egfx-live-p canvas))
        (let* ((pixels (* (- (or (plist-get event :dy) 0))
                          (max 0 aaron-ui-etaf-trackpad-scroll-speed)))
               (root-y (etaf--gpu-state-scroll-y state))
               (node (and (/= pixels 0)
                          (ebox-node-at-pixel buffer (or (plist-get event :x) 0)
                                              (+ root-y (or (plist-get event :y) 0))))))
          (while (and node (/= pixels 0))
            (when (ebox--scrollable-p node)
              (setq pixels (aaron-ui-etaf-scroll--pan state node pixels)))
            (setq node (ebox--clip-parent node)))
          (unless (zerop pixels)
            (setf (etaf--gpu-state-scroll-y state) (+ root-y pixels))
            (let ((next (etaf--gpu-clamp-scroll state)))
              (unless (= next root-y)
                (aaron-ui-etaf-scroll--paint state etaf--gpu-root-group-id (- next))))))
      (funcall original state event))))

(advice-add 'etaf--gpu-handle-wheel :around #'aaron-ui-etaf-scroll--wheel)
(advice-add 'etaf--gpu-emit-group :around #'aaron-ui-etaf-scroll--emit)
(advice-add 'ebox-node-at-pixel :around #'aaron-ui-etaf-scroll--hit)
(advice-add 'ebox-node-set-scroll :around #'aaron-ui-etaf-scroll--set-lines)

(provide 'aaron-ui-etaf-scroll)
;;; aaron-ui-etaf-scroll.el ends here
