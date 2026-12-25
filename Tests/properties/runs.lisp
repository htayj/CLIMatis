(cl:in-package #:clim3-properties)

;;; What a font remembers about a string, against the glyphs one after the other.

(defun clamped-mask (mask)
  "MASK with elements that are not greater than 1. Those of Camfer can be."
  (let ((result (make-array (array-dimensions mask) :element-type 'double-float)))
    (dotimes (i (array-total-size mask) result)
      (setf (row-major-aref result i) (min 1d0 (row-major-aref mask i))))))

(defun reference-run (font text)
  "A list of the masks with ink and their positions, and the width of TEXT."
  (let ((masks '()) (width 0))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin pen)
       (let ((mask (clim3-fonts:glyph-mask glyph)))
         (when (plusp (array-total-size mask))
           (push (list (clamped-mask mask)
                       (+ origin (clim3-fonts:glyph-x-offset glyph))
                       (clim3-fonts:glyph-y-offset glyph))
                 masks)))
       (setf width pen))
     font text)
    (list (nreverse masks) width)))

(defun remembered-run (font text)
  (let ((run (clim3-fonts:glyph-run font text)))
    (list (map 'list #'list
               (clim3-fonts:run-masks run)
               (clim3-fonts:run-lefts run)
               (clim3-fonts:run-tops run))
          (clim3-fonts:run-width run))))

(defproperty runs.equal-the-glyphs
    ((texts (list (gen-mixed-text) :min-length 1 :max-length 5))
     (style (gen-text-style)) (limit (gen-integer-in 0 20)))
    (:suite :clim3.properties.runs)
  (let ((clim3-fonts::*maximum-run-characters* limit)
        (style (aref *text-styles* style)))
    (flet ((check ()
             (let ((font (clim3-fonts:text-style-to-font style)))
               (dolist (text (append texts texts))
                 (let ((copy (copy-seq text)))
                   (holds (equalp (remembered-run font copy)
                                  (reference-run font text))
                          "~S" text)
                   ;; The client can do this.
                   (fill copy #\x))))))
      (check)
      ;; The same texts with other fonts.
      (with-test-fonts ()
        (check)))))

(defproperty runs.parts-equal-the-whole
    ((text (gen-mixed-text)) (style (gen-text-style))
     (hpos (gen-integer-in -20 20)) (areas (gen-damaged-areas))
     (ink (gen-integer-in 0 5)) (scale (gen-member 1 2 3/2)))
    (:suite :clim3.properties.runs)
  (with-test-fonts ()
    (call-with-damage-window
     (clim3:wrap
      (clim3:bboard* (placed-zone hpos -4
                                  (clim3-text:text text (aref *text-styles* style)
                                                   (aref *damage-inks* ink)))))
     32 32 scale
     (lambda (entry)
       (clim3-framebuffer:update-entry entry)
       (let ((whole (complete-repaint entry)))
         (map-over-areas-inside
          (lambda (area)
            (let ((part (pixels-of-area entry area)))
              (dotimes (row 32)
                (dotimes (column 32)
                  (holds (= (aref part row column)
                            (if (damaged-pixel-p (list area) row column)
                                (aref whole row column)
                                +poison+))
                         "~S, at row ~D, column ~D" area row column)))))
          areas 32 32))))))

;;; The arithmetic of glyphs. The old value of a channel is the only thing that is
;;; looked up in a table.

;;; The function is inline, and a planted defect must be seen.
(declaim (notinline clim3-framebuffer::blend))

(defun reference-channel (old component opacity)
  (let ((sum (+ (* component opacity)
                (* (/ old 255d0) (- 1d0 opacity)))))
    (round (* 255 (max 0d0 (min 1d0 sum))))))

(defproperty runs.blended-like-the-formula
    ((numerator (gen-integer-in 0 4096)) (denominator (gen-member 4096 4095 4097 6000))
     (component (gen-integer-in 0 1000)))
    (:suite :clim3.properties.runs)
  (let ((opacity (coerce (/ numerator denominator) 'double-float))
        (component (coerce (coerce (/ component 1000) 'single-float) 'double-float)))
    (when (<= opacity 1)
      (dotimes (old 256)
        (let ((channel (reference-channel old component opacity)))
          (holds (= (clim3-framebuffer::blend (* old #x10101) component component
                                              component opacity)
                    (* channel #x10101))
                 "~D" old))))))
