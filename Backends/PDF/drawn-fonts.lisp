(cl:in-package #:clim3-pdf)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Drawn fonts.
;;;
;;; Characters that the font of a text style does not have are shown with
;;; glyphs of other fonts.  Their files can be very large, and some have a
;;; format that PDF does not know.  So the document has fonts of type 3, the
;;; glyphs of which are drawn by operators of PDF, and which contain only the
;;; glyphs that are used.  A character that no font has is a glyph as well, so
;;; that it can be copied.

(defclass drawn-font ()
  ((%object :initarg :object :reader object)
   ;; What the glyphs come from, and the number of its units in the size of
   ;; the text.  A font that has been made smaller to fit on the line has more
   ;; of them than usual.  So all glyphs on a line have the same nominal size,
   ;; which programs that extract text rely on.
   (%source :initarg :source :reader source)
   (%units/em :initarg :units/em :reader units/em)
   ;; A list of a width and contours for each code.  See CLIM3-OUTLINE.  The
   ;; first glyph is not used.  It is called m, and has the width from which
   ;; Poppler concludes that the font has its nominal size.  Otherwise words
   ;; in wide characters would seem to be larger than their neighbors, and
   ;; the text of a line would not be extracted in the right order.
   (%glyphs :initform (make-array 16 :adjustable t :fill-pointer 0)
	    :reader glyphs)
   ;; Maps codes to characters.
   (%characters :initform (make-hash-table) :reader characters)))

(defparameter *maximum-drawn-glyphs* 256)

(defmethod initialize-instance :after ((font drawn-font) &key)
  (vector-push-extend (list (* 6/10 (units/em font)) '()) (glyphs font)))

(defun drawn-glyph-name (code)
  (if (zerop code) "m" (format nil "g~d" code)))

;;; Return the contours of a TrueType glyph.
(defun loader-contours (glyph)
  (let ((result '()))
    (zpb-ttf:do-contours (contour glyph (nreverse result))
      (let ((segments '())
	    (first nil))
	(zpb-ttf:do-contour-segments (start control end) contour
	  (let ((x0 (zpb-ttf:x start)) (y0 (zpb-ttf:y start))
		(x (zpb-ttf:x end)) (y (zpb-ttf:y end)))
	    (when (null first)
	      (setf first (list x0 y0)))
	    (push (if (null control)
		      (list x y)
		      (flet ((between (a b) (+ a (* 2/3 (- b a)))))
			(let ((x1 (zpb-ttf:x control))
			      (y1 (zpb-ttf:y control)))
			  (list (between x0 x1) (between y0 y1)
				(between x x1) (between y y1)
				x y))))
		  segments)))
	(unless (null first)
	  (push (append first (reverse segments)) result))))))

;;; Return a drawn font, a code, and the width in thousandths of the size.
(defun drawn-glyph (port instance glyph char)
  (multiple-value-bind (source unit width contours)
      (if (clim3-fonts:foreign-p glyph)
	  (let ((font (clim3-truetype:font glyph))
		(outline (clim3-truetype:outline glyph)))
	    (values font
		    (/ (* (clim3-outline:units/em font)
			  (clim3-truetype:pixel-size instance))
		       (clim3-truetype:pixel-size glyph))
		    (clim3-outline:outline-advance outline)
		    (clim3-outline:outline-contours outline)))
	  (let ((loader (clim3-truetype:font-loader instance))
		(own (clim3-truetype:glyph glyph)))
	    (values loader
		    (zpb-ttf:units/em loader)
		    (zpb-ttf:advance-width own)
		    (loader-contours own))))
    (destructuring-bind (font . code)
	(ensure-resource
	 (drawn-glyphs port) (list source unit char)
	 (lambda ()
	   (let ((font (or (find-if (lambda (font)
				      (and (eq (source font) source)
					   (= (units/em font) unit)
					   (< (length (glyphs font))
					      *maximum-drawn-glyphs*)))
				    (drawn-fonts port))
			   (first (push (make-instance 'drawn-font
					  :object (allocate-object (objects port))
					  :source source
					  :units/em unit)
					(drawn-fonts port))))))
	     (let ((code (vector-push-extend (list width contours)
					     (glyphs font))))
	       (setf (gethash code (characters font)) char)
	       (cons font code)))))
      (values font code (/ (* 1000 width) unit)))))

(defun contours-bounds (contours)
  (mapcar #'round
	  (or (clim3-outline:outline-bounds
	       (clim3-outline:make-outline :contours contours))
	      '(0 0 0 0))))

;;; Return the octets of the operators that draw a glyph.  With the operator
;;; d1, it has the color of the text.
(defun glyph-procedure (width contours)
  (string-octets
   (with-output-to-string (stream)
     (destructuring-bind (left bottom right top) (contours-bounds contours)
       (format stream "~a 0 ~d ~d ~d ~d d1~%" (decimal width)
	       (1- left) (1- bottom) (1+ right) (1+ top)))
     (loop for (x y . segments) in contours
	   do (format stream "~a m~%" (decimals (list x y)))
	      (dolist (segment segments)
		(format stream "~a ~:[c~;l~]~%"
			(decimals segment) (null (cddr segment))))
	      (format stream "h~%"))
     (unless (null contours)
       (format stream "f~%")))))

(defun define-drawn-font (port font)
  (let* ((objects (objects port))
	 (glyphs (coerce (glyphs font) 'list))
	 (codes (loop for code from 0 below (length glyphs) collect code))
	 (names (mapcar #'drawn-glyph-name codes))
	 (procedures (loop for (width contours) in glyphs
			   collect (add-stream
				    objects (glyph-procedure width contours) "")))
	 (bounds (loop for (nil contours) in glyphs
		       collect (contours-bounds contours)))
	 (characters (add-stream
		      objects
		      (string-octets
		       (character-map (rest codes) (characters font) 2))
		      "")))
    (define-object objects (object font)
      "<< /Type /Font /Subtype /Type3 /FontBBox [~{~d~^ ~}] ~
       /FontMatrix [~a 0 0 ~:*~a 0 0] /FirstChar 0 /LastChar ~d ~
       /Widths [~{~a~^ ~}] ~
       /Encoding << /Type /Encoding /Differences [0~{ /~a~}] >> ~
       /CharProcs << ~{~{/~a ~d 0 R~}~^ ~} >> /Resources << >> ~
       /ToUnicode ~d 0 R >>"
      (list (reduce #'min bounds :key #'first)
	    (reduce #'min bounds :key #'second)
	    (reduce #'max bounds :key #'third)
	    (reduce #'max bounds :key #'fourth))
      (exact-decimal (/ (units/em font)))
      (1- (length glyphs))
      (loop for (width) in glyphs collect (decimal width))
      names
      (mapcar #'list names procedures)
      characters)))
