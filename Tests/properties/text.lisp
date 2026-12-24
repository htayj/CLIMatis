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

(defun reference-text (pixels text font color hpos vpos)
  "Paint TEXT into PIXELS with its left edge at HPOS and the top of the text
style at VPOS, one glyph after the other. Return the left, right, top and bottom
edge of what was modified, or NIL if nothing was."
  (let ((pen hpos)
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
                           (reference-blend (aref pixels v h) color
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
               (ink (reference-text pixels text (text-font style)
                                    (aref *zone-colors* 0) origin 10)))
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

;;; Text styles. A partial style is a list of a family, a face and a size.

(defparameter *style-families* '(nil :sans :serif :fixed "Camfer" "FreeSerif"))

(defparameter *style-faces*
  '(nil :roman :bold :oblique :italic (:bold :oblique) (:italic :bold)))

(defparameter *style-sizes* '(nil :smaller :larger 12 5 11/2 200 3 250 13.7))

(defun style-list-p (list full)
  (destructuring-bind (family face size) list
    (and (member family *style-families* :test #'equal)
         (member face *style-faces* :test #'equal)
         (member size *style-sizes*)
         (or (not full) (and family face (realp size)))
         t)))

(define-generator gen-partial-style () (lambda (value) (style-list-p value nil))
  (tuple (apply #'gen-member *style-families*) (apply #'gen-member *style-faces*)
         (apply #'gen-member *style-sizes*)))

(define-generator gen-full-style () (lambda (value) (style-list-p value t))
  (tuple (apply #'gen-member (remove nil *style-families*))
         (apply #'gen-member (remove nil *style-faces*))
         (apply #'gen-member (remove-if-not #'realp *style-sizes*))))

(defun make-style (list)
  (apply #'clim3:make-text-style list))

(defun style-list (style)
  (list (clim3:family style) (clim3:face style) (clim3:size style)))

(defproperty text.merging-styles
    ((partial (gen-partial-style)) (default (gen-full-style)))
    (:suite :clim3.properties.text)
  (let* ((style (make-style partial))
         (default (make-style default))
         (merged (clim3:merge-text-styles style default)))
    (holds (every #'identity (style-list merged)))
    (holds (realp (clim3:size merged)))
    (holds (eq merged (clim3:merge-text-styles merged default)))
    (holds (eq default (clim3:merge-text-styles default merged)))
    (loop for component in (style-list style)
          for default in (style-list default)
          for result in (style-list merged)
          do (holds (cond ((null component) (equal result default))
                          ((eq component :smaller) (<= result default))
                          ((eq component :larger) (<= default result))
                          (t (equal result component)))))))

(defproperty text.merging-with-a-partial-style-is-idempotent
    ((a (gen-partial-style)) (b (gen-partial-style)))
    (:suite :clim3.properties.text)
  (let* ((default (make-style b))
         (merged (clim3:merge-text-styles (make-style a) default)))
    (holds (eq merged (clim3:merge-text-styles merged default)))))

(defproperty text.smaller-and-larger-are-inverses
    ((points (gen-integer-in 6 166)) (thirds (gen-integer-in 0 2)))
    (:suite :clim3.properties.text)
  (let ((style (clim3:make-text-style :sans :roman (+ points (/ thirds 3)))))
    (flet ((resize (style how)
             (clim3:merge-text-styles (clim3:make-text-style nil nil how) style)))
      (holds (< (clim3:size (resize style :smaller)) (clim3:size style)
                (clim3:size (resize style :larger))))
      (holds (eq style (resize (resize style :smaller) :larger)))
      (holds (eq style (resize (resize style :larger) :smaller))))))

(defproperty text.equal-styles-are-identical
    ((a (gen-partial-style)) (b (gen-partial-style)))
    (:suite :clim3.properties.text)
  (let ((style-a (make-style a)) (style-b (make-style b)))
    (holds (eq (eq style-a style-b) (clim3:text-style-equal style-a style-b)))
    (holds (eq (equal (style-list style-a) (style-list style-b))
               (eq style-a style-b)))
    (holds (eq style-a (make-style (copy-tree a))))))

(defproperty text.every-style-has-a-font
    ((style (gen-partial-style)) (default (gen-full-style)))
    (:suite :clim3.properties.text)
  (let* ((port (make-instance 'test-port))
         (style (make-style style))
         (clim3:*default-text-style* (make-style default))
         (font (clim3-ext:text-style-font port style)))
    (holds (eq font (clim3-ext:text-style-font
                     port (clim3:merge-text-styles style))))
    (holds (plusp (clim3:text-width port style "a")))))

(defproperty text.missing-family-is-replaced
    ((generic (gen-member :sans :serif :fixed)) (face (gen-integer-in 1 6)))
    (:suite :clim3.properties.text)
  (let ((port (make-instance 'test-port))
        (face (elt *style-faces* face))
        (clim3-fonts::*font-families* clim3-fonts::*font-families*))
    (clim3-ext:register-font-family port "No Such Font" :generic generic
                                    :files '((:roman "no-such-font.ttf")))
    (unwind-protect
         (flet ((width (family)
                  (clim3:text-width port (clim3:make-text-style family face 12)
                                    "The quick brown fox")))
           (holds (= (width "no such font") (width generic)))
           (holds (handler-case (progn (width "Not Registered") nil)
                    (error () t))))
      (clrhash clim3-fonts::*fonts*))))
