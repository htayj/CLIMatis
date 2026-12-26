(cl:in-package #:clim3-outline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Fonts.

(defclass font ()
  ((%pathname :initarg :pathname :reader pathname-of)
   (%index :initarg :index :reader index)
   (%units/em :initarg :units/em :reader units/em)
   ;; The octets of the subtable of CMAP that is used, and its format.
   (%character-map :initarg :character-map :reader character-map)
   (%map-format :initarg :map-format :reader map-format)
   (%glyph-count :initarg :glyph-count :reader glyph-count)
   (%widths :initarg :widths :reader widths)
   ;; The number of glyphs that have a width of their own.
   (%width-count :initarg :width-count :reader width-count)
   (%outlines :initarg :outlines :reader outlines)))

(defstruct (outline (:copier nil))
  (advance 0) contours)

;;; Wrong data can violate any assumption, not only those that are checked.
;;; Memory can run out as well.
(defmacro nil-if-bad (&body body)
  `(handler-case (progn ,@body)
     ((or error storage-condition) () nil)))

;;; Return the font with the number INDEX in a file, or NIL if there is none
;;; that can be used.  A variable font is used with the weight WEIGHT if it
;;; has CFF outlines, and with its default weight otherwise.
(defun open-font (pathname &key (index 0) (weight 400))
  (nil-if-bad (with-font-file (pathname)
		(read-font pathname index weight))))

(defun read-font (pathname index weight)
  (let ((directory (read-table-directory index)))
    (labels ((entry (name)
	       (rest (assoc name directory :test #'string=)))
	     (table (name)
	       (let ((entry (entry name)))
		 (if (null entry)
		     nil
		     (read-octets (first entry) (second entry)))))
	     (needed (name)
	       (or (table name) (bad-font "it has no table ~a" name))))
      (let* ((head (needed "head"))
	     (units/em (unsigned head 18))
	     (glyph-count (unsigned (needed "maxp") 4))
	     (cff2 (entry "CFF2"))
	     (cff (or cff2 (entry "CFF "))))
	(unless (<= 16 units/em 16384)
	  (bad-font "its unit is wrong"))
	(multiple-value-bind (map format) (find-character-map (needed "cmap"))
	  (make-instance 'font
	    :pathname pathname
	    :index index
	    :units/em units/em
	    :character-map map
	    :map-format format
	    :glyph-count glyph-count
	    :widths (needed "hmtx")
	    :width-count (unsigned (needed "hhea") 34)
	    :outlines
	    (cond ((not (null cff))
		   (read-cff-outlines
		    (first cff) (second cff)
		    (if (null cff2)
			'()
			(normalized-position (table "fvar") (table "avar")
					     weight))))
		  ((not (null (entry "glyf")))
		   (make-instance 'glyf-outlines
		     :start (first (entry "glyf"))
		     :size (second (entry "glyf"))
		     :loca (needed "loca")
		     :long-p (= 1 (unsigned head 50))))
		  (t (bad-font "it has no outlines")))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Characters.

;;; Return a subtable for Unicode and its format, preferably one that is not
;;; limited to 16 bits.
(defun find-character-map (cmap)
  (let ((candidates
	  (loop for i from 0 below (unsigned cmap 2)
		for entry = (+ 4 (* 8 i))
		for platform = (unsigned cmap entry)
		for encoding = (unsigned cmap (+ entry 2))
		for offset = (unsigned cmap (+ entry 4) 4)
		when (or (and (= platform 0) (<= encoding 6) (/= encoding 5))
			 (and (= platform 3) (member encoding '(1 10))))
		  collect (list (unsigned cmap offset) offset))))
    (destructuring-bind (format offset)
	(or (assoc 12 candidates) (assoc 4 candidates)
	    (bad-font "it has no character map"))
      (values (subseq cmap offset) format))))

;;; Return the index of the first of COUNT numbers that is not less than
;;; VALUE.  They are supposed to be sorted.
(defun find-end (octets start step size count value)
  (let ((low 0) (high count))
    (loop while (< low high)
	  do (let ((middle (floor (+ low high) 2)))
	       (if (< (unsigned octets (+ start (* step middle)) size) value)
		   (setf low (1+ middle))
		   (setf high middle))))
    low))

(defun mapped-glyph (map format code)
  (if (= format 12)
      (let* ((count (unsigned map 12 4))
	     (group (find-end map 20 12 4 count code))
	     (start (+ 16 (* 12 group))))
	(if (or (= group count) (< code (unsigned map start 4)))
	    0
	    (+ (unsigned map (+ start 8) 4) (- code (unsigned map start 4)))))
      (let* ((size (unsigned map 6))
	     (segment (find-end map 14 2 2 (floor size 2) code))
	     (end (+ 14 (* 2 segment)))
	     (start (+ end size 2))
	     (delta (+ start size))
	     (range (+ delta size)))
	(if (or (> code #xffff) (= segment (floor size 2))
		(< code (unsigned map start)))
	    0
	    (let* ((offset (unsigned map range))
		   (glyph (if (zerop offset)
			      code
			      (unsigned map (+ range offset
					       (* 2 (- code (unsigned map start))))))))
	      (if (and (plusp offset) (zerop glyph))
		  0
		  (ldb (byte 16 0) (+ glyph (unsigned map delta)))))))))

;;; Return the index of the glyph for CHAR, or NIL if FONT does not have
;;; one.
(defun glyph-index (font char)
  (nil-if-bad
    (let ((glyph (mapped-glyph (character-map font) (map-format font)
			       (char-code char))))
      (if (< 0 glyph (glyph-count font)) glyph nil))))

;;; No glyph is larger than this many times the size of its font.
(defparameter *maximum-extent* 16)

;;; Return the outline of the glyph with the index GLYPH, or NIL if there is
;;; something wrong with it.
(defun glyph-outline (font glyph)
  (nil-if-bad
    (let* ((widths (widths font))
	   (limit (* *maximum-extent* (units/em font)))
	   (sink (make-sink :limit limit))
	   (advance (unsigned widths (* 4 (min glyph (1- (width-count font)))))))
      (unless (<= advance limit)
	(bad-font "a glyph is too wide"))
      (with-font-file ((pathname-of font))
	(read-outline (outlines font) glyph sink))
      (make-outline :advance advance :contours (sink-result sink)))))

;;; Call FUNCTION, which reads several outlines of FONT, while its file is open.
;;; Return NIL if it can not be opened.
(defun call-with-open-font (function font)
  (nil-if-bad (with-font-file ((pathname-of font))
		(funcall function))))

;;; Return the left, the bottom, the right and the top edge of a rectangle
;;; that contains OUTLINE, or NIL if it is empty.
(defun outline-bounds (outline)
  (let ((min-x nil) (min-y 0d0) (max-x 0d0) (max-y 0d0))
    (flet ((include (x y)
	     (if (null min-x)
		 (setf min-x x min-y y max-x x max-y y)
		 (setf min-x (min min-x x)
		       min-y (min min-y y)
		       max-x (max max-x x)
		       max-y (max max-y y)))))
      (loop for (x y . segments) in (outline-contours outline)
	    do (include x y)
	       (dolist (segment segments)
		 (loop for (sx sy) on segment by #'cddr
		       do (include sx sy)))))
    (if (null min-x)
	nil
	(list min-x min-y max-x max-y))))
