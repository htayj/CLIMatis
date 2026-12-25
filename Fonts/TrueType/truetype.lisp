(cl:in-package #:clim3-truetype)

(defclass segment ()
  ((%start :initarg :start :reader start)))

(defclass line-segment (segment) ())

(defmethod print-object ((object line-segment) stream)
  (format stream "[line-segment :start ~s]" (start object)))

(defclass spline-segment (segment)
  ((%control :initarg :control :reader control)))

(defmethod print-object ((object spline-segment) stream)
  (format stream "[spline-segment start: ~s :control ~s]"
	  (start object) (control object)))

(defgeneric flip-segment (segment))

(defmethod flip-segment ((segment line-segment))
  (destructuring-bind (x . y) (start segment)
    (make-instance
     'line-segment
     :start (cons x (- y)))))

(defmethod flip-segment ((segment spline-segment))
  (destructuring-bind (xs . ys) (start segment)
    (destructuring-bind (xc . yc) (control segment)
      (make-instance
       'spline-segment
       :start (cons xs (- ys))
       :control (cons xc (- yc))))))

(defun flip-contour (contour)
  (let ((result (loop repeat (element-count contour)
		      for segment in contour
		      collect (flip-segment segment))))
    (setf (cdr (last result)) result)
    result))

(defgeneric scale-segment (segment factor))

(defmethod scale-segment ((segment line-segment) factor)
  (destructuring-bind (x . y) (start segment)
    (make-instance
     'line-segment
     :start (cons (* x factor) (* y factor)))))

(defmethod scale-segment ((segment spline-segment) factor)
  (destructuring-bind (xs . ys) (start segment)
    (destructuring-bind (xc . yc) (control segment)
      (make-instance
       'spline-segment
       :start (cons (* xs factor) (* ys factor))
       :control (cons (* xc factor) (* yc factor))))))

(defun element-count (circular-list)
  (1+ (loop for element in (cdr circular-list)
	    until (eq element (car circular-list))
	    count t)))

(defun create-contour (ttf-contour)
  (let ((result '()))
    (zpb-ttf:do-contour-segments (start control end) ttf-contour
      (push (if (null control)
		(make-instance
		 'line-segment
		 :start (cons (coerce (zpb-ttf:x start) 'double-float)
			      (coerce (zpb-ttf:y start) 'double-float)))
		(make-instance
		 'spline-segment
		 :start (cons (coerce (zpb-ttf:x start) 'double-float)
			      (coerce (zpb-ttf:y start) 'double-float))
		 :control (cons (coerce (zpb-ttf:x control) 'double-float)
				(coerce (zpb-ttf:y control) 'double-float))))
	    result))
    (setf result (nreverse result))
    (setf (cdr (last result)) result)
    result))

(defun create-contours (ttf-contours)
  (loop for contour across ttf-contours
	collect (create-contour contour)))

(defun scale-contour (contour factor)
  (let ((result (loop repeat (element-count contour)
		      for segment in contour
		      collect (scale-segment segment factor))))
    (setf (cdr (last result)) result)
    result))

(defun triangle-area (a b c)
  (destructuring-bind (xa . ya) a
    (destructuring-bind (xb . yb) b
      (destructuring-bind (xc . yc) c
	(* 0.5d0 (abs (- (* (- xa xc) (- yb ya)) (* (- xa xb) (- yc ya)))))))))
    
(defun interpolate-spline (start control end)
  (if (< (triangle-area start control end) 0.1d0)
      (list start)
      (destructuring-bind (xa . ya) start
	(destructuring-bind (xb . yb) control
	  (destructuring-bind (xc . yc) end
	    (let* ((xp1 (+ (* 0.5d0 xa) (* 0.5d0 xb)))
		   (yp1 (+ (* 0.5d0 ya) (* 0.5d0 yb)))
		   (xp2 (+ (* 0.5d0 xb) (* 0.5d0 xc)))
		   (yp2 (+ (* 0.5d0 yb) (* 0.5d0 yc)))
		   (xp3 (+ (* 0.5d0 xp1) (* 0.5d0 xp2)))
		   (yp3 (+ (* 0.5d0 yp1) (* 0.5d0 yp2))))
	      (append (interpolate-spline start (cons xp1 yp1) (cons xp3 yp3))
		      (interpolate-spline (cons xp3 yp3) (cons xp2 yp2) end))))))))

(defun interpolate-contour (contour)
  (let* ((count (element-count contour))
	 (result 
	   (loop repeat count
		 for (segment next) on contour
		 append (if (typep segment 'line-segment)
			    (list (start segment))
			    (interpolate-spline (start segment)
						(control segment)
						(start next))))))
    result))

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
    (dolist (slot (sb-mop:class-slots (class-of glyph-instance)))
      (let ((name (sb-mop:slot-definition-name slot)))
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
  (let ((result (make-array (list (- bottom top) (- right left))
			    :element-type (array-element-type mask))))
    (loop for row from top below bottom
	  do (loop for column from left below right
		   do (setf (aref result (- row top) (- column left))
			    (aref mask row column))))
    result))

(defun instantiate-glyph (units/em glyph point-size resolution)
  (let* ((scale-factor (coerce (/ (* point-size resolution 1/72) units/em) 'double-float))
	 (contours (create-contours (zpb-ttf:contours glyph)))
	 (flipped-contours (mapcar #'flip-contour contours))
	 (scaled-contours (loop for contour in flipped-contours
				collect (scale-contour contour scale-factor)))
	 (polygons (mapcar #'interpolate-contour scaled-contours))
	 (advance-width (round (* scale-factor (zpb-ttf:advance-width glyph)))))
    (multiple-value-bind (mask min-x min-y)
	(if (null polygons)
	    (values (make-array '(0 0)) 0 0)
	    (clim3-rendering:render-polygons polygons))
      (multiple-value-bind (left right top bottom) (ink-bounds mask)
	(make-instance 'glyph-instance
		       :x-offset (+ min-x left)
		       :y-offset (+ min-y top)
		       :advance-width advance-width
		       :mask (crop-mask mask left right top bottom)
		       :glyph glyph)))))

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
			collect (zpb-ttf:bounding-box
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

;;; The number of lines that a curve is replaced by depends on how far it is
;;; from being one.
(defun curve-points (x0 y0 x1 y1 x2 y2 x3 y3)
  (let* ((bend (max (abs (+ x0 (* -2 x1) x2)) (abs (+ x1 (* -2 x2) x3))
		    (abs (+ y0 (* -2 y1) y2)) (abs (+ y1 (* -2 y2) y3))))
	 (count (max 1 (min 32 (ceiling (sqrt (* 16 bend)))))))
    (loop for i from 1 to count
	  for u = (/ (float i 1d0) count)
	  for v = (- 1 u)
	  for a = (* v v v)
	  for b = (* 3 u v v)
	  for c = (* 3 u u v)
	  for d = (* u u u)
	  collect (cons (+ (* a x0) (* b x1) (* c x2) (* d x3))
			(+ (* a y0) (* b y1) (* c y2) (* d y3))))))

;;; Return a list of points.  Vertical positions grow downward.
(defun contour-polygon (contour factor)
  (destructuring-bind (x y . segments) contour
    (let* ((x (* factor x))
	   (y (* (- factor) y))
	   (points (list (cons x y))))
      (dolist (segment segments points)
	(let ((numbers (loop for (x y) on segment by #'cddr
			     collect (* factor x) collect (* (- factor) y))))
	  (dolist (point (if (null (cddr numbers))
			     (list (cons (first numbers) (second numbers)))
			     (apply #'curve-points x y numbers)))
	    (push point points))
	  (setf (values x y) (values-list (last numbers 2))))))))

;;; Return a glyph instance for the glyph with the index INDEX in FONT, which
;;; is an instance of CLIM3-OUTLINE:FONT.  What is more than ASCENT pixels
;;; above the baseline or more than DEPTH pixels below its top is left out,
;;; so that a glyph never reaches another line.
(defun instantiate-foreign-glyph (font index outline pixel-size ascent depth)
  (let* ((factor (coerce (/ pixel-size (clim3-outline:units/em font))
			 'double-float))
	 (polygons (clim3-rendering:polygons-outline
		    (loop for contour in (clim3-outline:outline-contours outline)
			  collect (contour-polygon contour factor)))))
    (multiple-value-bind (left top right bottom)
	(clim3-rendering:outline-extent polygons)
      (let* ((left (floor left))
	     (right (ceiling right))
	     (top (max (- ascent) (floor top)))
	     (bottom (max top (min depth (ceiling bottom))))
	     (mask (make-array (list (- bottom top) (- right left))
			       :element-type 'double-float
			       :initial-element 0d0)))
	(clim3-rendering:map-coverage
	 (lambda (row coverage start end)
	   (loop for column from start below end
		 do (setf (aref mask (- row top) (- column left))
			  (aref coverage (- column left)))))
	 polygons left top right bottom)
	(multiple-value-bind (ink-left ink-right ink-top ink-bottom)
	    (ink-bounds mask)
	  (make-instance 'foreign-glyph-instance
	    :font font
	    :index index
	    :outline outline
	    :pixel-size pixel-size
	    :x-offset (+ left ink-left)
	    :y-offset (+ top ink-top)
	    :advance-width (round (* factor
				     (clim3-outline:outline-advance outline)))
	    :mask (crop-mask mask ink-left ink-right ink-top ink-bottom)))))))
