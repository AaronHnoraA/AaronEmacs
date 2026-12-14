;;; egfx-atlas-tests.el --- Metal retained text readback regression -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'egfx)

(defun aaron-egfx-atlas-test--label-visible-p (pixels width row pitch left)
  "Check the first digits of a test label in the RGBA PIXELS."
  (cl-loop for y from (+ (* row pitch) 2) below (* (1+ row) pitch)
           thereis (cl-loop for x from left below (+ left 65)
                            thereis (> (aref pixels (* 4 (+ (* y width) x))) 16))))

(ert-deftest aaron-egfx-retained-atlas-keeps-wide-text-during-scroll ()
  (skip-unless (and (eq system-type 'darwin) (egfx-available-p 'native-gpu)))
  (let* ((width 3300) (height 1760) (pitch 44)
         (canvas (egfx-canvas :in 'detached :width width :height height
                              :backend 'native-gpu :background "#000000"))
         (left (apply #'concat (make-list 5 "量子态的谱隙与左侧和右侧矩阵")))
         (right (apply #'concat (make-list 4 "子空间的投影与线性变换")))
         ops frames holes)
    (unwind-protect
        (progn
          (should (eq (egfx-surface-backend (egfx-canvas-surface canvas)) 'native-gpu))
          (dotimes (row 49)
            (push (list :text (+ 100 (* row 2)) :group 2 :x 10 :y (* row pitch)
                        :text (format "%02d %s" row left) :size 30 :color "#ffffff") ops)
            (push (list :text (+ 101 (* row 2)) :group 2 :x 2300 :y (* row pitch)
                        :text (format "%02d %s" row right) :size 30 :color "#ffffff") ops))
          ;; Retain the labels and leave the viewport clip fixed as the content moves.
          (egfx-scene-apply canvas (nreverse ops))
          (dolist (offset (list 0 pitch (* 2 pitch) pitch 0))
            (egfx-scene-apply canvas (list (list :group 2 :visible t :ty (- offset)
                                               :clip (list 0 0 width height))))
            (let* ((pixels (egfx-snapshot canvas :width width :height height :format 'rgba8))
                   (previous (alist-get offset frames)))
              (should (= (length pixels) (* width height 4)))
              (dotimes (row 39)
                (dolist (x '(20 2310))
                  (unless (aaron-egfx-atlas-test--label-visible-p pixels width row pitch x)
                    (push (list offset row x) holes))))
              (let ((digest (secure-hash 'sha1 pixels)))
                (if previous
                    (should (or holes (equal previous digest)))
                  (push (cons offset digest) frames)))))
          (should-not holes))
      (egfx-close canvas))))
