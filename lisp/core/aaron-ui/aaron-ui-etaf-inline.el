;;; aaron-ui-etaf-inline.el --- Inline ETAF interaction -*- lexical-binding: t; -*-

;;; Commentary:
;; Ebox 3.1.19 gives inline text to a paragraph instead of laying it out
;; as a box. Use those composed lines for link focus and pixel hit testing.

;;; Code:

(require 'ebox)

(defun aaron-ui-etaf-inline--x (owner paragraph)
  "Return the pixel origin of PARAGRAPH inside OWNER."
  (let ((geometry (ebox-node-layout owner)))
    (+ (car (ebox--root-xy owner)) (ebox-geo-ml geometry)
       (ebox-geo-bl geometry) (ebox-geo-pl geometry) (ebox-para-x paragraph))))

(defun aaron-ui-etaf-inline--run (node paragraph)
  "Return the first painted run (LINE TEXT START END) for NODE."
  (let ((lines (ebox-para-lines paragraph)))
    (catch 'run
      (dotimes (line (length lines))
        (let* ((row (aref lines line))
               (start (text-property-any 0 (length row) 'ebox-node node row)))
          (when start
            (throw 'run
                   (list line row start
                         (next-single-property-change start 'ebox-node row
                                                      (length row))))))))))

(defun aaron-ui-etaf-inline--geometry (original node)
  "Report NODE's ordinary geometry or its first interactive inline run."
  (or (funcall original node)
      (when-let* (((ebox-node-text-p node))
                  ((plist-get (ebox-node-inter node) :keymap))
                  (mount (ebox--mount-of node))
                  (layout (ebox--input-para node))
                  (run (aaron-ui-etaf-inline--run node (cdr layout))))
        (pcase-let* ((`(,line ,row ,start ,end) run)
                     (ebox--measure-buffer (ebox-mount-buffer mount))
                     (target (ebox-mount-paint-target mount))
                     (ebox--measure-override (plist-get target :measure-fn))
                     (ebox--measure-tag (plist-get target :metric-tag)))
          (list :x (+ (aaron-ui-etaf-inline--x (car layout) (cdr layout))
                      (ebox--part-width (substring row 0 start)))
                :y (+ (ebox--item-top-in-root (cdr layout)) line)
                :width (ebox--part-width (substring row start end))
                :height 1)))))

(defun aaron-ui-etaf-inline--pixel (original buffer x y)
  "Return the interactive inline node at (X, Y) over ORIGINAL's hit box."
  (let ((hit (funcall original buffer x y)))
    (or (when-let* ((geometry (and hit (ebox-node-layout hit)))
                    ((eq (ebox-geo-kind geometry) 'stack))
                    (mount (ebox-buffer-mount buffer))
                    (ebox--measure-buffer (ebox-mount-buffer mount))
                    (line-height (plist-get (ebox-display-metrics buffer) :line-height))
                    (content-line (- (floor y line-height)
                                     (ebox--item-top-in-root hit)
                                     (ebox-geo-mt geometry) (ebox-geo-pt geometry)))
                    ((and (>= content-line 0) (< content-line (ebox-geo-vh geometry))))
                    (paragraph (ebox--find-item geometry
                                                (+ content-line (ebox-geo-scroll geometry))))
                    ((ebox-para-p paragraph))
                    (row (aref (ebox-para-lines paragraph)
                               (- (floor y line-height) (ebox--item-top-in-root paragraph))))
                    (column (- x (aaron-ui-etaf-inline--x hit paragraph)))
                    ((>= column 0))
                    (target (ebox-mount-paint-target mount))
                    (ebox--measure-override (plist-get target :measure-fn))
                    (ebox--measure-tag (plist-get target :metric-tag))
                    (index (car (ebox--px-cut row column 0 0)))
                    ((< index (length row)))
                    (inline (get-text-property index 'ebox-node row)))
          (and (ebox-node-inter inline) inline))
        hit)))

(defun aaron-ui-etaf-inline--reveal (original node &optional align)
  "Reveal the painted row of inline NODE within its enclosing scrollers."
  (let ((rect (and (ebox-node-text-p node)
                   (not (ebox-node-layout node))
                   (ebox-node-geometry node))))
    (if rect
        (progn
          (dolist (scroller (ebox--scroll-chain-for-node node))
            (let* ((geo (ebox-node-layout scroller))
                   (offset (ebox-geo-scroll geo))
                   (height (ebox-geo-vh geo))
                   (row (+ offset
                           (- (plist-get (ebox-node-geometry node) :y)
                              (ebox--item-top-in-root scroller)
                              (ebox-geo-mt geo) (ebox-geo-pt geo)))))
              (cond ((or (eq align 'start) (< row offset))
                     (ebox-node-set-scroll scroller row))
                    ((or (eq align 'end) (>= row (+ offset height)))
                     (ebox-node-set-scroll scroller (1+ (- row height)))))))
          node)
      (funcall original node align))))

(advice-add 'ebox-node-geometry :around #'aaron-ui-etaf-inline--geometry)
(advice-add 'ebox-node-at-pixel :around #'aaron-ui-etaf-inline--pixel)
(advice-add 'ebox-node-scroll-into-view :around #'aaron-ui-etaf-inline--reveal)

(provide 'aaron-ui-etaf-inline)
;;; aaron-ui-etaf-inline.el ends here
