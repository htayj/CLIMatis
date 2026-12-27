(cl:in-package #:clim3-properties)

;;; Reading font files. The files are written by the tests, so it is known what is
;;; in them, and then octets of them are changed at random.

(defparameter *font-formats* '(:truetype :cff :cff-subroutines :cff2 :cff2-subroutines))

(defun glyph-shape-p (shape)
  (and (consp shape) (member (first shape) '(:box :blob)) t))

(define-generator gen-glyph-shape () #'glyph-shape-p
  (map (lambda (shape)
         (destructuring-bind (kind x y width height) shape
           (list kind (* 6 x) (* 6 y) (* 6 width) (* 6 height))))
       (tuple (gen-member :box :blob) (gen-integer-in -40 200) (gen-integer-in -60 150)
              (gen-integer-in 1 200) (gen-integer-in 1 250))))

(define-generator gen-font-glyphs () #'listp
  (map (lambda (glyphs)
         (loop for (gap . rest) in glyphs
               for code = (+ 33 gap) then (+ code 1 gap)
               collect (list* code (first rest) (second rest) (third rest))))
       (list (tuple (gen-member 0 0 1 7 300 20000) (gen-integer-in 0 2000)
                    (gen-integer-in -90 90)
                    (list (gen-glyph-shape) :max-length 4))
             :min-length 1 :max-length 6)))

(defun without-closing-line (contour)
  "CONTOUR without a line at its end that goes back to its start."
  (if (equal (last contour) (list (list (first contour) (second contour))))
      (butlast contour)
      contour))

(defun close-contours-p (contours expected)
  (and (= (length contours) (length expected))
       (every (lambda (a b)
                (let ((a (alexandria:flatten (without-closing-line a)))
                      (b (alexandria:flatten b)))
                  (and (= (length a) (length b))
                       (every (lambda (x y) (< (abs (- x y)) 1/100)) a b))))
              contours expected)))

(5am:def-test outlines.only-collections-have-a-second-face (:suite :clim3.properties.outlines)
  (with-font-octets (file (font-file-octets :truetype *foreign-glyphs*))
    (5am:is (not (null (clim3-outline:open-font file))))
    (5am:is (null (clim3-outline:open-font file :index 1)))))

(defproperty outlines.are-those-in-the-file
    ((format (apply #'gen-member *font-formats*)) (glyphs (gen-font-glyphs))
     (weight (gen-member 100 400 700 900 1000)))
    (:suite :clim3.properties.outlines)
  (with-font-octets (pathname (font-file-octets format glyphs))
    (let ((font (clim3-outline:open-font pathname :weight weight))
          (factor (if (member format '(:cff2 :cff2-subroutines))
                      (max 0 (/ (- (min weight 900) 400) 500))
                      0)))
      (holds font)
      (holds (= 1000 (clim3-outline:units/em font)))
      (loop for (code width shift . shapes) in glyphs
            for index = (clim3-outline:glyph-index font (code-char code))
            for outline = (clim3-outline:glyph-outline font index)
            do (holds outline)
               (holds (= width (clim3-outline:outline-advance outline)))
               (holds (close-contours-p
                       (clim3-outline:outline-contours outline)
                       (loop for shape in shapes
                             collect (shape-contour shape (* factor shift))))))
      (loop for code in '(32 34 300 5000 #x10000 #x10ffff)
            do (holds (eq (null (clim3-outline:glyph-index font (code-char code)))
                          (null (assoc code glyphs))))))))

;;; Damaged files

(defun outline-or-nothing-p (outline)
  (or (null outline)
      (and (typep (clim3-outline:outline-advance outline) '(integer 0 16000000))
           (every (lambda (contour)
                    (every (lambda (number) (typep number 'double-float))
                           (alexandria:flatten contour)))
                  (clim3-outline:outline-contours outline)))))

(defun cpu-seconds (function)
  (let ((start (get-internal-run-time)))
    (funcall function)
    (/ (- (get-internal-run-time) start) internal-time-units-per-second)))

(defun check-unreliable-font (octets glyphs)
  "Whatever is in the file, a glyph has an outline or is missing, and it does not
take long to find out. A text with it can be measured and painted."
  (let ((seconds
          (cpu-seconds
           (lambda ()
             (with-font-octets (pathname octets)
               (let ((font (clim3-outline:open-font pathname)))
                 (classify (if font :opened :refused))
                 (when font
                   (loop for index from 0 to (length glyphs)
                         do (holds (outline-or-nothing-p
                                    (clim3-outline:glyph-outline font index)))))))
             (with-fonts (octets)
               (let* ((text (map 'string (lambda (glyph) (code-char (first glyph))) glyphs))
                      (style (aref *text-styles* 0))
                      (port (make-instance 'test-port))
                      (extents (multiple-value-list
                                (clim3:text-ink-extents port style text))))
                 (holds (every #'integerp extents))
                 (holds (<= 0 (clim3:text-width port style text)))
                 (clim3:zone-pixels (clim3-text:text text style clim3:+black+)
                                    :width 30 :height 30)))))))
    (holds (< seconds 5) "~D seconds" seconds)))

(defparameter *damaged-glyphs*
  '((#x4e00 1000 30 (:box 60 0 600 600))
    (#x4e01 900 -30 (:blob 0 -60 600 300) (:box 60 300 60 60))
    (#x4e08 500 0)
    (#x4e09 700 60 (:blob 0 0 60 60))))

(defproperty outlines.damaged-files-do-no-harm
    ((format (apply #'gen-member *font-formats*))
     (changes (list (tuple (gen-natural) (gen-integer-in 0 100000)
                           (gen-member 0 1 2 10 29 127 128 254 255))
                    :min-length 1 :max-length 12))
     (cut (gen-member nil nil nil nil 1/3 9/10)))
    (:suite :clim3.properties.outlines)
  "The numbers in a change are a position and a value."
  (let ((octets (copy-seq (font-file-octets format *damaged-glyphs*))))
    (loop for (small large value) in changes
          do (setf (aref octets (mod (+ (* 31 large) small) (length octets))) value))
    (check-unreliable-font
     (if cut (subseq octets 0 (floor (* cut (length octets)))) octets)
     *damaged-glyphs*)))

(defproperty outlines.any-program-ends
    ((variable (gen-boolean))
     (programs (list (list (frequency (4 (gen-member 10 29 11 14 21 5 8 16 19 20 28 12 34
                                                     26 27 30 31 24 25 1 22 4))
                                      (6 (gen-integer-in 32 246))
                                      (1 (gen-integer-in 0 255)))
                           :max-length 30)
                     :min-length 1 :max-length 4)))
    (:suite :clim3.properties.outlines)
  "The first program is that of a glyph, and all of them are subroutines."
  (let ((programs (mapcar #'octets programs)))
    (check-unreliable-font
     (cff-font '((#x4e00 1000 0)) :variable-p variable
                                  :programs (list (octets) (first programs))
                                  :subroutines programs)
     '((#x4e00 1000 0)))))

(defun compound-description (&rest glyphs)
  "A glyph that consists of GLYPHS, which can include itself."
  (octets '(:u16 65535 0 0 0 0)
          (loop for (glyph . rest) on glyphs
                collect (list :u16 (if rest #x23 #x3) glyph 0 0))))

(defproperty outlines.any-components-end
    ((components (list (list (gen-integer-in 0 6) :min-length 1 :max-length 8)
                       :min-length 1 :max-length 5)))
    (:suite :clim3.properties.outlines)
  (let ((glyphs (loop for nil in components
                      for code from #x4e00
                      collect (list code 1000 0))))
    (check-unreliable-font
     (truetype-font glyphs (list* (glyf-description '((:box 0 0 60 60)))
                                  (loop for list in components
                                        collect (apply #'compound-description list))))
     glyphs)))

;;; A font that others have made: a collection of variable CFF2 fonts, each with many
;;; font dictionaries and thousands of subroutines

(defun contours-area (contours)
  "The area inside CONTOURS, with a polygon instead of each curve."
  (abs (loop for (x0 y0 . segments) in contours
             sum (loop with x1 = x0 with y1 = y0
                       for (x y) in (append (mapcar (lambda (segment) (last segment 2))
                                                    segments)
                                            (list (list x0 y0)))
                       sum (/ (- (* x1 y) (* x y1)) 2)
                       do (setf x1 x y1 y)))))

(defproperty outlines.of-a-large-font
    ((codes (list (frequency (4 (gen-integer-in #x4e00 #x9fa0)) (1 (gen-integer-in #x3041 #x3093))
                             (1 (gen-integer-in #xac00 #xd7a3)))
                  :min-length 1 :max-length 12))
     (index (gen-integer-in 0 4)))
    (:suite :clim3.properties.outlines
     :skip-when (if (uiop:getenv "CLIM3_TEST_CJK_FONT") nil "there is no CLIM3_TEST_CJK_FONT"))
  "Characters are inside their squares, and become bolder with the weight."
  (let ((fonts (loop for weight in '(100 400 700 900)
                     collect (clim3-outline:open-font (uiop:getenv "CLIM3_TEST_CJK_FONT")
                                                      :index index :weight weight))))
    (holds (every #'identity fonts))
    (dolist (code codes)
      (let ((outlines (loop for font in fonts
                            collect (clim3-outline:glyph-outline
                                     font (clim3-outline:glyph-index font (code-char code))))))
        (holds (every #'identity outlines))
        (dolist (outline outlines)
          (holds (= (clim3-outline:outline-advance outline)
                    (if (>= code #xac00) 920 1000)))
          (destructuring-bind (left bottom right top) (clim3-outline:outline-bounds outline)
            (holds (< -100 left right 1100))
            (holds (< -220 bottom top 980))))
        (holds (apply #'< (loop for outline in outlines
                                collect (contours-area
                                         (clim3-outline:outline-contours outline)))))))
    (holds (null (clim3-outline:open-font (uiop:getenv "CLIM3_TEST_CJK_FONT") :index 99)))))
