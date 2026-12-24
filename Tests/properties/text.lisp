(cl:in-package #:clim3-properties)

;;; Text is measured the way it is painted. The reference is written in terms of
;;; the glyphs of the font and the kerning between them.

(defparameter *text-styles*
  (vector (clim3:text-style :free :sans :roman 12)
          (clim3:text-style :free :serif :italic 20)
          (clim3:text-style :free :sans '(:bold :oblique) 14)
          (clim3:text-style :free :fixed :roman 9)
          (clim3:text-style :camfer :sans :roman 12)))

(defparameter *text-characters* "a fjgyAVWTo.,|Qx_i")

(define-generator gen-text-style () (lambda (value) (typep value '(integer 0 4)))
  (gen-integer-in 0 4))

(define-generator gen-text () #'stringp
  (map (lambda (indices)
         (map 'string (lambda (index) (char *text-characters* index)) indices))
       (list (gen-integer-in 0 (1- (length *text-characters*))) :max-length 12)))

(defun text-font (style)
  (clim3-fonts:text-style-to-font (aref *text-styles* style)))

(defun text-kerning (style a b)
  (if (or (string= a "") (string= b ""))
      0
      (clim3-fonts:kerning (text-font style)
                           (char a (1- (length a))) (char b 0))))

;;; Not CLIM3-FONTS:GLYPH-X-OFFSET, which the code under test calls.
(defun reference-x-offset (glyph)
  (if (typep glyph 'clim3-truetype:glyph-instance)
      (clim3-truetype:x-offset glyph)
      0))

(defun reference-text (pixels text style hpos vpos)
  "Paint TEXT into PIXELS with its left edge at HPOS and the top of the text
style at VPOS, one glyph after the other. Return the left, right, top and bottom
edge of what was modified, or NIL if nothing was."
  (let ((font (text-font style))
        (pen hpos)
        (columns '())
        (rows '()))
    (loop for previous = nil then char
          for char across text
          for glyph = (clim3-fonts:find-glyph font char)
          for mask = (clim3-fonts:glyph-mask glyph)
          do (when previous
               (incf pen (clim3-fonts:kerning font previous char)))
             (dotimes (row (array-dimension mask 0))
               (dotimes (column (array-dimension mask 1))
                 (let ((h (+ pen (reference-x-offset glyph) column))
                       (v (+ vpos (clim3-fonts:ascent font)
                             (clim3-fonts:glyph-y-offset glyph) row))
                       (alpha (aref mask row column)))
                   (unless (< alpha 0.002)
                     (push h columns)
                     (push v rows)
                     (setf (aref pixels v h)
                           (reference-blend (aref pixels v h) (aref *zone-colors* 0)
                                            (if (> alpha 0.998) 1d0 alpha)))))))
             (incf pen (clim3-fonts:glyph-advance font char)))
    (if (null columns)
        nil
        (list (reduce #'min columns) (1+ (reduce #'max columns))
              (reduce #'min rows) (1+ (reduce #'max rows))))))

(defun white-pixels (width height)
  (make-array (list height width) :element-type '(unsigned-byte 32)
                                  :initial-element #xffffff))

(defproperty text.positions-are-widths-of-prefixes
    ((style (gen-text-style)) (text (gen-text)))
    (:suite :clim3.properties.text)
  (let* ((port (make-instance 'test-port))
         (style (aref *text-styles* style))
         (positions (clim3:text-positions port style text)))
    (holds (= (length positions) (1+ (length text))))
    (dotimes (i (length positions))
      (holds (= (aref positions i)
                (clim3:text-width port style (subseq text 0 i)))))
    (holds (apply #'<= 0 (coerce positions 'list)))))

(defproperty text.widths-add-up
    ((style (gen-text-style)) (a (gen-text)) (b (gen-text)))
    (:suite :clim3.properties.text)
  (let ((port (make-instance 'test-port)))
    (flet ((width (text)
             (clim3:text-width port (aref *text-styles* style) text)))
      (holds (= (width (concatenate 'string a b))
                (+ (width a) (width b) (text-kerning style a b)))))))

(defproperty text.prefix-is-the-longest-that-fits
    ((style (gen-text-style)) (text (gen-text)) (width (gen-integer-in -5 200)))
    (:suite :clim3.properties.text)
  (let* ((port (make-instance 'test-port))
         (style (aref *text-styles* style))
         (positions (clim3:text-positions port style text))
         (length (clim3:text-prefix-length port style text width)))
    (holds (= length
              (or (position-if (lambda (position) (<= position width)) positions
                               :from-end t)
                  0)))
    (holds (<= length (clim3:text-prefix-length port style text (1+ width))))))

(defproperty text.painting-does-not-clip
    ((style (gen-text-style)) (text (gen-text)))
    (:suite :clim3.properties.text)
  (let* ((port (make-instance 'test-port))
         (zone (clim3-text:text text (aref *text-styles* style)
                                (aref *zone-colors* 0)))
         (root (clim3:bboard* zone))
         (width 600)
         (height 60))
    (clim3:connect root port)
    (let ((entry (clim3-framebuffer:find-zone-entry port root)))
      (setf (clim3:hpos zone) 20 (clim3:vpos zone) 10)
      (set-test-entry-size entry width height)
      (clim3-framebuffer:update-entry entry)
      (multiple-value-bind (left right top bottom)
          (clim3:text-ink-extents port (aref *text-styles* style) text)
        (let* ((pixels (white-pixels width height))
               (origin (- 20 (min 0 left)))
               (baseline (+ 10 (clim3-fonts:ascent (text-font style))))
               (ink (reference-text pixels text style origin 10)))
          (holds (null (first-difference (shown-pixels entry) pixels)))
          (holds (equal (list left right top bottom)
                        (if (null ink)
                            '(0 0 0 0)
                            (mapcar #'- ink
                                    (list origin origin baseline baseline)))))
          (holds (<= (- (clim3-fonts:ascent (text-font style))) top))
          ;; Some fonts have glyphs that reach one pixel below their descent.
          ;; There is room for it, because the zone is one pixel higher than
          ;; the ascent and the descent together.
          (holds (<= bottom (1+ (clim3-fonts:descent (text-font style)))))
          (holds (= (clim3:text-ascent port (aref *text-styles* style) text)
                    (max 0 (- top))))
          (holds (= (clim3:text-descent port (aref *text-styles* style) text)
                    (max 0 bottom)))
          (holds (>= (clim3:width zone)
                     (clim3:text-width port (aref *text-styles* style) text))))))
    (clim3:disconnect root port)))
