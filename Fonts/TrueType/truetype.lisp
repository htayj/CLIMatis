(cl:in-package #:clim3-truetype)

;;; The largest distance in pixels between a curve and the lines that replace it.
;;; In a small round dot, there are several such lines in each pixel, so that
;;; much larger distances are visible.
(defparameter *largest-distance* 0.02d0)
(declaim (type (double-float (0d0)) *largest-distance*))

;;; Return the number of lines of equal parts of a curve that are needed.  The
;;; distance between a quadratic curve and a line is a quarter of the length of
;;; (DX, DY), and N lines divide it by the square of N.
(defun lines-per-curve (dx dy)
  (declare (type double-float dx dy))
  (max 1 (ceiling (sqrt (/ (sqrt (+ (* dx dx) (* dy dy)))
			   (* 4 *largest-distance*))))))

;;; Add the edges of a contour of a TrueType glyph to OUTLINE.  Vertical
;;; positions grow downward there.
(defun add-contour (outline contour factor)
  (declare (type double-float factor))
  (let ((start-p t)
	(first-x 0d0) (first-y 0d0)
	(last-x 0d0) (last-y 0d0))
    (declare (type double-float first-x first-y last-x last-y))
    (labels ((x (point)
	       (* (coerce (zpb-ttf:x point) 'double-float) factor))
	     (y (point)
	       (* (- (coerce (zpb-ttf:y point) 'double-float)) factor))
	     (add-point (x y)
	       (declare (type double-float x y))
	       (cond (start-p
		      (setf first-x x first-y y start-p nil))
		     (t
		      (clim3-rendering:add-edge outline last-x last-y x y)))
	       (setf last-x x last-y y))
	     ;; Add the points of a curve except for the last one.
	     (add-curve (xa ya xb yb xc yc)
	       (declare (type double-float xa ya xb yb xc yc))
	       (let ((count (lines-per-curve (+ xa (* -2 xb) xc)
					     (+ ya (* -2 yb) yc))))
		 (declare (type fixnum count))
		 (dotimes (i count)
		   (let* ((u (/ (float i 1d0) count))
			  (v (- 1 u))
			  (a (* v v))
			  (b (* 2 u v))
			  (c (* u u)))
		     (add-point (+ (* a xa) (* b xb) (* c xc))
				(+ (* a ya) (* b yb) (* c yc))))))))
      (zpb-ttf:do-contour-segments (start control end) contour
	(if (null control)
	    (add-point (x start) (y start))
	    (add-curve (x start) (y start) (x control) (y control)
		       (x end) (y end))))
      (add-point first-x first-y))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Creating instances of a TrueType font at a particular size.

(defparameter +points-per-inch+ 72)

;;; The concept of screen resolution is a tricky one.
;;; Here, we just estimate it in terms of the number of
;;; pixels per inch in a typical monitor.
(defparameter *screen-resolution* 100)

(defclass glyph-instance ()
  (;; The distance from the reference point to the left edge of the
   ;; mask.  When positive, the left edge of the mask is to the right
   ;; of the reference point.
   (%x-offset :initarg :x-offset :reader x-offset)
   ;; The distance from the reference point to the top edge of the
   ;; mask.  When positive, the top edge of the mask is below the
   ;; reference point (which almost never happens).
   (%y-offset :initarg :y-offset :reader y-offset)
   ;; The amount to be added to the x value of the reference point to
   ;; get the reference point of the glyph to follow.
   (%advance-width :initarg :advance-width :reader advance-width)
   ;; A 2-dimensional array of double floats, representing opacity
   ;; values between 0 and 1.
   (%mask :initarg :mask :reader mask)
   ;; The glyph of the TrueType font, or NIL if it is from another font.
   (%glyph :initarg :glyph :initform nil :reader glyph)
   ;; The number of pixels to the right and downward that the glyph has been
   ;; moved by.  The offsets above include them.
   (%hshift :initform 0 :reader hshift)
   (%vshift :initform 0 :reader vshift)
   ;; If the glyph shows several characters, the one that they are equivalent
   ;; to, or NIL.
   (%composed :initform nil :accessor composed)))

;;; Return a glyph instance like GLYPH-INSTANCE that is painted HSHIFT pixels
;;; farther to the right and VSHIFT pixels farther down.
(defun shifted-glyph (glyph-instance hshift vshift)
  (let ((result (allocate-instance (class-of glyph-instance))))
    (dolist (slot (closer-mop:class-slots (class-of glyph-instance)))
      (let ((name (closer-mop:slot-definition-name slot)))
	(setf (slot-value result name) (slot-value glyph-instance name))))
    (with-slots (%x-offset %y-offset %hshift %vshift) result
      (incf %x-offset hshift)
      (incf %y-offset vshift)
      (incf %hshift hshift)
      (incf %vshift vshift))
    result))

;;; The smallest opacity that is visible.  A framebuffer port does not
;;; paint anything for an opacity that is smaller than this.
(defparameter *minimum-opacity* 0.002)

;;; Return the first column, the column after the last one, the first
;;; row, and the row after the last one of the smallest rectangle that
;;; contains every visible pixel of MASK, or 0 four times if there are
;;; no visible pixels.
(defun ink-bounds (mask)
  (declare (type (simple-array double-float (* *)) mask))
  (destructuring-bind (height width) (array-dimensions mask)
    (let ((left width) (right 0) (top height) (bottom 0))
      (dotimes (row height)
	(dotimes (column width)
	  (unless (< (aref mask row column) *minimum-opacity*)
	    (setf left (min left column)
		  right (max right (1+ column))
		  top (min top row)
		  bottom (max bottom (1+ row))))))
      (if (zerop right)
	  (values 0 0 0 0)
	  (values left right top bottom)))))

(defun crop-mask (mask left right top bottom)
  (declare (type (simple-array double-float (* *)) mask)
	   (type fixnum left right top bottom))
  (let ((result (make-array (list (- bottom top) (- right left))
			    :element-type 'double-float)))
    (loop for row of-type fixnum from top below bottom
	  do (loop for column of-type fixnum from left below right
		   do (setf (aref result (- row top) (- column left))
			    (aref mask row column))))
    result))

;;; Return the mask of OUTLINE without empty rows and columns, and the
;;; horizontal and the vertical position of its upper-left corner.  What is not
;;; between the rows TOP and BOTTOM is left out.
(defun outline-mask (outline rule
		     &optional (top most-negative-fixnum)
			       (bottom most-positive-fixnum))
  (declare (type fixnum top bottom))
  (multiple-value-bind (outline-left outline-top outline-right outline-bottom)
      (clim3-rendering:outline-extent outline)
    (let* ((left (floor outline-left))
	   (right (ceiling outline-right))
	   (top (max top (floor outline-top)))
	   (bottom (max top (min bottom (ceiling outline-bottom))))
	   (mask (make-array (list (- bottom top) (- right left))
			     :element-type 'double-float
			     :initial-element 0d0)))
      (declare (type fixnum left right top bottom))
      (clim3-rendering:map-coverage
       (lambda (row coverage start end)
	 (declare (type fixnum row start end)
		  (type (simple-array double-float (*)) coverage))
	 (loop for column of-type fixnum from start below end
	       do (setf (aref mask (- row top) (- column left))
			(aref coverage (- column left)))))
       outline left top right bottom :rule rule)
      (multiple-value-bind (ink-left ink-right ink-top ink-bottom)
	  (ink-bounds mask)
	(values (crop-mask mask ink-left ink-right ink-top ink-bottom)
		(+ left ink-left)
		(+ top ink-top))))))

;;; The library reads the outline and the bounding box of a glyph, and the name
;;; of a font, when they are asked for the first time.  The stream for that
;;; belongs to the font loader, which all sizes of a font and all threads share.
(defvar *reading-lock* (bt:make-recursive-lock "TrueType file"))

(defun call-with-reading-lock (function)
  (bt:with-recursive-lock-held (*reading-lock*)
    (funcall function)))

(defun glyph-contours (glyph)
  (call-with-reading-lock (lambda () (zpb-ttf:contours glyph))))

(defun glyph-box (glyph)
  (call-with-reading-lock (lambda () (zpb-ttf:bounding-box glyph))))

(defun postscript-name (font-loader)
  (call-with-reading-lock (lambda () (zpb-ttf:postscript-name font-loader))))

(defun instantiate-glyph (units/em glyph point-size resolution)
  (let ((factor (coerce (/ (* point-size resolution 1/72) units/em) 'double-float))
	(outline (clim3-rendering:make-outline)))
    (loop for contour across (glyph-contours glyph)
	  do (add-contour outline contour factor))
    (multiple-value-bind (mask x-offset y-offset)
	(outline-mask outline :even-odd)
      (make-instance 'glyph-instance
	:x-offset x-offset
	:y-offset y-offset
	:advance-width (round (* factor (zpb-ttf:advance-width glyph)))
	:mask mask
	:glyph glyph))))

(defclass font-instance ()
  ((%font-loader :initarg :font-loader :reader font-loader)
   (%size :initarg :size :reader size)
   (%ascender :initarg :ascender :reader ascender)
   (%descender :initarg :descender :reader descender)
   (%factor :initarg :factor :reader factor)
   ;; A hash table in which the keys are the glyphs of the
   ;; TrueType font, and the values are the glyph instances
   (%glyph-instances :initform (make-hash-table :test #'eq :synchronized t)
		     :reader glyph-instances)
   ;; What CLIM3-FONTS knows about the characters of the font.
   (%known-characters :initform nil :accessor known-characters)))

(defun instantiate-font (font-loader size)
  (let* ((resolution *screen-resolution*)
	 (units/em (zpb-ttf:units/em font-loader))
	 (factor (coerce (/ (* size resolution 1/72) units/em) 'double-float)))
    (make-instance 'font-instance
       :font-loader font-loader
       :size size
       :factor factor
       :ascender (floor (* (- (zpb-ttf:ascender font-loader)) factor))
       :descender (ceiling (* (- (zpb-ttf:descender font-loader)) factor)))))

;;; Return the size of a font instance, or of the font that a foreign glyph
;;; comes from, in pixels.
(defgeneric pixel-size (instance))

(defmethod pixel-size ((font-instance font-instance))
  (/ (* (size font-instance) *screen-resolution*) +points-per-inch+))

;;; Return true if the font has a glyph for CHARACTER.  The library gives the
;;; index 0 for a character that is missing, or 1 if it comes after all those
;;; that the font has.
(defun has-character-p (font-loader character)
  (let* ((code (char-code character))
	 (index (zpb-ttf::code-point-font-index code font-loader)))
    (and (plusp index)
	 (or (> index 1)
	     (<= code (reduce #'max (zpb-ttf::end-codes
				     (zpb-ttf::character-map font-loader))))))))

(defun find-font-glyph (character font-loader)
  (if (has-character-p font-loader character)
      (zpb-ttf:find-glyph character font-loader)
      (zpb-ttf:index-glyph 0 font-loader)))

(defun find-glyph-instance (font-instance character)
  (let* ((font-loader (font-loader font-instance))
	 (glyph (find-font-glyph character font-loader)))
    (or (gethash glyph (glyph-instances font-instance))
	(setf (gethash glyph (glyph-instances font-instance))
	      (instantiate-glyph (zpb-ttf:units/em font-loader)
				 glyph
				 (size font-instance)
				 *screen-resolution*)))))

;;; Return false if the kerning between all glyphs of FONT is 0.
(defun kerned-p (font)
  (plusp (hash-table-count (zpb-ttf::kerning-table (font-loader font)))))

;;; The arguments are glyph instances of FONT.
(defun kerning (font left right)
  (round (* (factor font)
	    (zpb-ttf:kerning-offset (glyph left) (glyph right)
				    (font-loader font)))))

;;; Return the ascent and the descent of FONT as fractions of its size, or
;;; how far the letters among CHARACTERS reach if that is more.
(defun relative-extent (font characters)
  (let* ((loader (font-loader font))
	 (boxes (loop for char across characters
		      when (has-character-p loader char)
			collect (glyph-box
				 (zpb-ttf:find-glyph char loader))))
	 (top (loop for box in boxes maximize (aref box 3)))
	 (bottom (loop for box in boxes minimize (aref box 1)))
	 (unit (zpb-ttf:units/em loader)))
    (values (/ (max (zpb-ttf:ascender loader) (or top 0)) unit)
	    (/ (max (- (zpb-ttf:descender loader)) (- (or bottom 0))) unit))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Glyphs from other fonts.

(defclass foreign-glyph-instance (glyph-instance)
  ((%font :initarg :font :reader font)
   (%index :initarg :index :reader index)
   ;; An instance of CLIM3-OUTLINE:OUTLINE, and its size in pixels.
   (%outline :initarg :outline :reader outline)
   (%pixel-size :initarg :pixel-size :reader pixel-size)))

;;; Add the edges of CONTOUR to OUTLINE.  Vertical positions grow downward
;;; there.  The number of lines that a curve is replaced by depends on how far
;;; it is from being one.
(defun add-foreign-contour (outline contour factor)
  (declare (type double-float factor))
  (destructuring-bind (first-x first-y . segments) contour
    (let* ((x (* factor (the double-float first-x)))
	   (y (* (- factor) (the double-float first-y)))
	   (last-x x) (last-y y))
      (declare (type double-float x y last-x last-y))
      (flet ((add-point (x y)
	       (clim3-rendering:add-edge outline last-x last-y x y)
	       (setf last-x x last-y y)))
	(dolist (segment segments)
	  (if (null (cddr segment))
	      (add-point (* factor (the double-float (first segment)))
			 (* (- factor) (the double-float (second segment))))
	      (destructuring-bind (x1 y1 x2 y2 x3 y3) segment
		(declare (type double-float x1 y1 x2 y2 x3 y3))
		(let* ((x0 last-x) (y0 last-y)
		       (x1 (* factor x1)) (y1 (* (- factor) y1))
		       (x2 (* factor x2)) (y2 (* (- factor) y2))
		       (x3 (* factor x3)) (y3 (* (- factor) y3))
		       (bend (max (abs (+ x0 (* -2 x1) x2))
				  (abs (+ x1 (* -2 x2) x3))
				  (abs (+ y0 (* -2 y1) y2))
				  (abs (+ y1 (* -2 y2) y3))))
		       (count (max 1 (min 32 (ceiling (sqrt (* 16 bend)))))))
		  (declare (type double-float x0 y0))
		  (loop for i of-type fixnum from 1 to count
			do (let* ((u (/ (float i 1d0) count))
				  (v (- 1 u))
				  (a (* v v v))
				  (b (* 3 u v v))
				  (c (* 3 u u v))
				  (d (* u u u)))
			     (add-point
			      (+ (* a x0) (* b x1) (* c x2) (* d x3))
			      (+ (* a y0) (* b y1) (* c y2) (* d y3)))))))))
	(add-point x y)))))

;;; Return a glyph instance for the glyph with the index INDEX in FONT, which
;;; is an instance of CLIM3-OUTLINE:FONT.  What is more than ASCENT pixels
;;; above the baseline or more than DEPTH pixels below its top is left out,
;;; so that a glyph never reaches another line.
(defun instantiate-foreign-glyph (font index outline pixel-size ascent depth)
  (let ((factor (coerce (/ pixel-size (clim3-outline:units/em font))
			'double-float))
	(edges (clim3-rendering:make-outline)))
    (dolist (contour (clim3-outline:outline-contours outline))
      (add-foreign-contour edges contour factor))
    (multiple-value-bind (mask x-offset y-offset)
	(outline-mask edges :nonzero (- ascent) depth)
      (make-instance 'foreign-glyph-instance
	:font font
	:index index
	:outline outline
	:pixel-size pixel-size
	:x-offset x-offset
	:y-offset y-offset
	:advance-width (round (* factor (clim3-outline:outline-advance outline)))
	:mask mask))))
