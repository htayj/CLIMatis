(cl:in-package #:clim3-properties)

;;; What a font remembers about a string, against the glyphs one after the other.

(defun reference-run (font text)
  "A list of the masks with ink and their positions, and the width of TEXT."
  (let ((masks '()) (width 0))
    (clim3-fonts:map-over-glyphs
     (lambda (glyph origin pen)
       (let ((mask (clim3-fonts:glyph-mask glyph)))
         (when (plusp (array-total-size mask))
           (push (list mask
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
