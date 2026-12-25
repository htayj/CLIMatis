(cl:in-package #:clim3-properties)

;;; Fonts that the tests write themselves, so that nothing depends on the fonts of
;;; the machine.
;;;
;;; A glyph is a list of a character code, a width, a distance that it moves to the
;;; right by when the weight goes from 400 to 900, and shapes. A shape is (:box x y
;;; width height) or (:blob x y width height), which has curves. The sizes are
;;; multiples of 6, so that the control points have integer coordinates. There are
;;; 1000 units in an em.

(defun octets (&rest parts)
  "PARTS are octets, lists or vectors of octets, and lists (:u16 number...) or
(:u32 number...)."
  (let ((result (make-array 64 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0)))
    (labels ((add (number size)
               (loop for shift from (* 8 (1- size)) downto 0 by 8
                     do (vector-push-extend (ldb (byte 8 shift) number) result)))
             (put (part)
               (cond ((integerp part) (add part 1))
                     ((and (consp part) (member (first part) '(:u16 :u32)))
                      (dolist (number (rest part))
                        (add number (if (eq (first part) :u16) 2 4))))
                     (t (map nil #'put part)))))
      (mapc #'put parts)
      (coerce result '(simple-array (unsigned-byte 8) (*))))))

(defun shape-corners (shape)
  (destructuring-bind (kind x y width height) shape
    (declare (ignore kind))
    (list (list x y) (list (+ x width) y)
          (list (+ x width) (+ y height)) (list x (+ y height)))))

(defun shape-contour (shape &optional (shift 0))
  "The contour that a reader should find, with a curve around each corner of a blob."
  (destructuring-bind (kind x y width height) shape
    (let ((x (+ x shift))
          (w (/ width 6)) (h (/ height 6)))
      (flet ((at (i j) (list (+ x (* i w)) (+ y (* j h)))))
        (ecase kind
          (:box (append (at 0 0) (list (at 6 0) (at 6 6) (at 0 6))))
          (:blob (append (at 0 3)
                         (list (append (at 0 1) (at 1 0) (at 3 0))
                               (append (at 5 0) (at 6 1) (at 6 3))
                               (append (at 6 5) (at 5 6) (at 3 6))
                               (append (at 1 6) (at 0 5) (at 0 3))))))))))

(defun font-tables (tables &optional (type #x00010000))
  "A font file. TABLES is a list of names and octets."
  (let ((position (+ 12 (* 16 (length tables)))))
    (octets (list :u32 type) (list :u16 (length tables) 0 0 0)
            (loop for (name data) in tables
                  collect (octets (map 'list #'char-code name)
                                  (list :u32 0 position (length data)))
                  do (incf position (length data)))
            (mapcar #'second tables))))

(defun character-map-table (codes)
  "Format 12, with a group for each of CODES."
  (octets '(:u16 0 1 3 10) '(:u32 12)
          '(:u16 12 0) (list :u32 (+ 16 (* 12 (length codes))) 0 (length codes))
          (loop for (code glyph) in (sort (loop for code in codes
                                                for glyph from 1
                                                collect (list code glyph))
                                          #'< :key #'first)
                collect (list :u32 code code glyph))))

(defun common-tables (glyphs)
  "The first glyph is that of a missing character."
  (let ((count (1+ (length glyphs))))
    (list (list "head" (octets '(:u32 #x10000 0 0 #x5f0f3cf5) '(:u16 0 1000)
                               '(:u32 0 0 0 0) '(:u16 0 0 1000 1000 0 8 2 1 0)))
          (list "maxp" (octets '(:u32 #x10000) (list :u16 count)))
          (list "hhea" (octets '(:u32 #x10000) '(:u16 800 #.(- 65536 200))
                               (loop repeat 26 collect 0) (list :u16 count)))
          (list "hmtx" (octets '(:u16 500 0)
                               (loop for (nil width) in glyphs
                                     collect (list :u16 width 0))))
          (list "cmap" (character-map-table (mapcar #'first glyphs))))))

(defun glyf-description (shapes)
  (if (null shapes)
      (octets)
      (let ((points (loop for shape in shapes append (shape-corners shape))))
        (flet ((differences (positions)
                 (loop for previous = 0 then position
                       for position in positions
                       collect (list :u16 (ldb (byte 16 0) (- position previous))))))
          (octets (list :u16 (length shapes) 0 0 0 0)
                  (loop for i from 1 to (length shapes) collect (list :u16 (1- (* 4 i))))
                  '(:u16 0)
                  (loop for (kind) in shapes
                        append (make-list 4 :initial-element (if (eq kind :box) 1 0)))
                  (differences (mapcar #'first points))
                  (differences (mapcar #'second points)))))))

(defun truetype-font (glyphs &optional descriptions)
  "DESCRIPTIONS replace those that are made from the shapes."
  (let ((descriptions (or descriptions
                          (cons (octets)
                                (loop for (nil nil nil . shapes) in glyphs
                                      collect (glyf-description shapes))))))
    (font-tables
     (append (common-tables glyphs)
             (list (list "loca" (octets (description-positions descriptions)))
                   (list "glyf" (apply #'octets descriptions)))))))

(defun description-positions (descriptions)
  (let ((position 0))
    (cons (list :u32 0)
          (loop for description in descriptions
                collect (list :u32 (incf position (length description)))))))

;;; CFF

(defun program-number (number)
  (cond ((<= -107 number 107) (list (+ number 139)))
        ((<= 108 number 1131)
         (multiple-value-bind (high low) (floor (- number 108) 256)
           (list (+ 247 high) low)))
        (t (list 28 (ldb (byte 8 8) number) (ldb (byte 8 0) number)))))

(defun dictionary-number (number)
  (octets 29 (list :u32 (ldb (byte 32 0) number))))

(defun octets-index (elements count-size)
  (if (null elements)
      (octets (make-list count-size :initial-element 0))
      (octets (list (if (= count-size 2) :u16 :u32) (length elements))
              4
              (loop with position = 1
                    for (element . rest) on (cons (octets) elements)
                    do (incf position (length element))
                    collect (list :u32 position))
              elements)))

(defun shapes-program (shapes shift variable-p)
  "SHIFT is added to the position of the first shape, and so to that of the others."
  (let ((x 0) (y 0) (first-p t))
    (flet ((move (to-x to-y)
             (prog1 (append (program-number (- to-x x)) (program-number (- to-y y)))
               (setf x to-x y to-y))))
      (append
       (loop for shape in shapes
             for (start-x start-y . segments) = (shape-contour shape)
             append (move start-x start-y)
             append (if (and variable-p first-p)
                        (append (program-number shift) (program-number 0)
                                (program-number 2) (list 16))
                        '())
             append (list 21)
             do (setf first-p nil)
             append (loop for segment in segments
                          append (loop for (to-x to-y) on segment by #'cddr
                                       append (move to-x to-y))
                          append (list (if (cddr segment) 8 5))))
       (if variable-p '() (list 14))))))

(defun cff-table (programs subroutines)
  (let* ((names (octets-index (list (octets 65)) 2))
         (start (+ 4 (length names) (+ 2 1 8 17) 2 2))
         (index (octets-index programs 2))
         (private (octets (dictionary-number 6) 19)))
    (octets '(1 0 4 4) names
            (octets-index (list (octets (dictionary-number start) 17
                                        (dictionary-number (length private))
                                        (dictionary-number (+ start (length index))) 18))
                          2)
            (octets-index '() 2) (octets-index '() 2)
            index private (octets-index subroutines 2))))

(defun cff2-table (programs subroutines)
  "The numbers of the only region are multiplied with 1 for the weight 900."
  (let* ((private (octets (dictionary-number 6) 19))
         (index (octets-index programs 4))
         (start (+ 5 (+ 6 7 6) 4))
         (private-start (+ start (length index)))
         (locals (octets-index subroutines 4))
         (fonts-start (+ private-start (length private) (length locals)))
         (fonts (octets-index (list (octets (dictionary-number (length private))
                                            (dictionary-number private-start) 18))
                              4))
         (store (octets '(:u16 1) '(:u32 12) '(:u16 1) '(:u32 22)
                        '(:u16 1 1 0 16384 16384) '(:u16 0 0 1 0))))
    (octets '(2 0 5) '(:u16 19)
            (dictionary-number start) 17
            (dictionary-number fonts-start) 12 36
            (dictionary-number (+ fonts-start (length fonts))) 24
            (octets-index '() 4)
            index private locals fonts (list :u16 (length store)) store)))

(defun cff-font (glyphs &key variable-p subroutines programs)
  "If SUBROUTINES is true, then each program only calls a subroutine. If it is a
list, that is the subroutines. PROGRAMS replace those that are made from the shapes."
  (let* ((made (loop for (nil nil shift . shapes) in glyphs
                     collect (shapes-program shapes shift variable-p)))
         (called-p (eq subroutines t))
         (programs (or programs
                       (cons (if variable-p (octets) (octets 14))
                             (if called-p
                                 (loop for i from 0 below (length made)
                                       collect (octets (program-number (- i 107)) 10))
                                 (mapcar #'octets made)))))
         (subroutines (if called-p (mapcar #'octets made) subroutines)))
    (font-tables
     (append (common-tables glyphs)
             (if variable-p
                 (list (list "CFF2" (cff2-table programs subroutines))
                       (list "fvar" (octets '(:u16 1 0 16 2 1 20 0 0)
                                            (map 'list #'char-code "wght")
                                            (list :u32 (ash 100 16) (ash 400 16)
                                                  (ash 900 16))
                                            '(:u16 0 256))))
                 (list (list "CFF " (cff-table programs subroutines)))))
     #x4f54544f)))

(defun font-file-octets (format glyphs)
  (ecase format
    (:truetype (truetype-font glyphs))
    (:cff (cff-font glyphs))
    (:cff-subroutines (cff-font glyphs :subroutines t))
    (:cff2 (cff-font glyphs :variable-p t))
    (:cff2-subroutines (cff-font glyphs :variable-p t :subroutines t))))

(defun call-with-font-file (function octets)
  (uiop:with-temporary-file (:pathname pathname :stream stream :type "font"
                             :element-type '(unsigned-byte 8))
    (write-sequence octets stream)
    (finish-output stream)
    (funcall function pathname)))

(defmacro with-font-octets ((pathname octets) &body body)
  `(call-with-font-file (lambda (,pathname) ,@body) ,octets))

;;; Text with characters that FreeFont does not have

(defparameter *foreign-glyphs*
  (flet ((glyphs (string width &rest shapes)
           (loop for char across string
                 for i from 0
                 collect (list* (char-code char) width 0
                                (list :box (* 6 i) 0 60 (+ 300 (* 6 i)))
                                shapes))))
    (append (glyphs "漢字語" 1000 '(:blob 60 -102 840 900))
            (glyphs "かなカ" 1000 '(:blob 120 0 600 600))
            (glyphs "。、" 1000)
            (glyphs "「" 1000 '(:box 600 0 60 840))
            (glyphs "한" 900 '(:box 60 -60 780 840))))
  "The glyphs of the first test font.")

(defparameter *tall-glyphs*
  '((#x9b31 1000 0 (:box 60 -600 840 1800))
    (#x9f8d 1000 0 (:box 60 -60 840 600))
    ;; The first font has this one, too.
    (#x6f22 1000 0 (:box 60 -60 600 600))
    (#xe000 1000 0 (:blob 60 -900 840 3000))
    (#x1f600 1200 0 (:blob 0 -120 1200 1200)))
  "The glyphs of the second test font, the letters of which are too high.")

(defparameter *known-families*
  (remove "Ubuntu" clim3-fonts::*font-families*
          :key #'clim3-fonts::name :test (lambda (a b) (eql (search a b) 0))))

(defun call-with-fonts (function fonts)
  "FONTS is a list of vectors of octets."
  (let ((pathnames '())
        (clim3-fonts::*font-families* *known-families*)
        (clim3-fonts::*fonts* (make-hash-table :test #'eq))
        (clim3-fonts::*scaled-fonts* (make-hash-table :test #'equal))
        (clim3-fonts::*questions* (make-hash-table :test #'equal))
        (clim3-fonts::*candidates* (make-hash-table :test #'equal))
        (clim3-fonts::*found-glyphs* (make-hash-table :test #'equal))
        (clim3-fonts::*letter-extents* (make-hash-table :test #'eq)))
    (unwind-protect
         (progn
           (dolist (font fonts)
             (uiop:with-temporary-file (:pathname pathname :stream stream :type "font"
                                        :keep t :element-type '(unsigned-byte 8))
               (write-sequence font stream)
               (push pathname pathnames)))
           (setf pathnames (reverse pathnames))
           (let ((clim3-fonts::*candidate-source*
                   (lambda (generic face patient-p)
                     (declare (ignore generic face patient-p))
                     (loop for pathname in pathnames
                           collect (clim3-fonts::make-candidate :pathname pathname)))))
             (funcall function)))
      (mapc #'uiop:delete-file-if-exists pathnames))))

(defmacro with-fonts ((&rest fonts) &body body)
  "Search only the registered families and FONTS for characters that are missing."
  `(call-with-fonts (lambda () ,@body) (list ,@fonts)))

(defvar *test-fonts*
  (list (font-file-octets :truetype *foreign-glyphs*)
        (font-file-octets :cff *tall-glyphs*)))

(defmacro with-test-fonts (() &body body)
  `(call-with-fonts (lambda () ,@body) *test-fonts*))
