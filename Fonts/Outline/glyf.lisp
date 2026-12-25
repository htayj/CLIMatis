(cl:in-package #:clim3-outline)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; TrueType outlines.

(defclass glyf-outlines ()
  (;; The position of the table GLYF in the file, and its size.
   (%start :initarg :start :reader start)
   (%size :initarg :size :reader size)
   (%loca :initarg :loca :reader loca)
   (%long-p :initarg :long-p :reader long-p)))

(defun glyf-octets (outlines glyph)
  (let ((loca (loca outlines)))
    (flet ((offset (glyph)
	     (if (long-p outlines)
		 (unsigned loca (* 4 glyph) 4)
		 (* 2 (unsigned loca (* 2 glyph))))))
      (let ((start (offset glyph))
	    (end (offset (1+ glyph))))
	(unless (<= start end (size outlines))
	  (bad-font "a glyph is outside of its table"))
	(read-octets (+ (start outlines) start) (- end start))))))

;;; The number of points of all components of the glyph that is being read.
(defvar *point-count*)

(defparameter *maximum-points* 10000)

;;; Return a list of lists of points.  A point is a list of a horizontal
;;; and a vertical position, and whether it is on the curve.
(defun simple-contours (octets contour-count)
  (let* ((ends (loop for i from 0 below contour-count
		     collect (unsigned octets (+ 10 (* 2 i)))))
	 (count (if (null ends) 0 (1+ (first (last ends)))))
	 (position (+ 10 (* 2 contour-count))))
    (unless (loop for (end next) on ends
		  always (or (null next) (< end next)))
      (bad-font "the contours of a glyph overlap"))
    (when (> (incf *point-count* count) *maximum-points*)
      (bad-font "a glyph has too many points"))
    (incf position (+ 2 (unsigned octets position)))
    (let ((flags (make-array count))
	  (i 0))
      (loop while (< i count)
	    do (let ((flag (unsigned octets position 1))
		     (repeat 1))
		 (incf position)
		 (when (logbitp 3 flag)
		   (incf repeat (unsigned octets position 1))
		   (incf position))
		 (loop repeat repeat
		       while (< i count)
		       do (setf (aref flags i) flag)
			  (incf i))))
      (flet ((read-positions (short-bit same-bit)
	       (loop with value = 0
		     for flag across flags
		     do (cond ((logbitp short-bit flag)
			       (let ((delta (unsigned octets position 1)))
				 (incf value (if (logbitp same-bit flag)
						 delta
						 (- delta))))
			       (incf position))
			      ((not (logbitp same-bit flag))
			       (incf value (signed octets position))
			       (incf position 2)))
		     collect value)))
	(let* ((xs (read-positions 1 4))
	       (ys (read-positions 2 5))
	       (points (loop for x in xs
			     for y in ys
			     for flag across flags
			     collect (list x y (logbitp 0 flag)))))
	  (loop for start = 0 then (1+ end)
		for end in ends
		collect (loop repeat (- (1+ end) start)
			      collect (pop points))))))))

(defun transform-points (contours a b c d dx dy)
  (loop for contour in contours
	collect (loop for (x y on-p) in contour
		      collect (list (+ (* a x) (* c y) dx)
				    (+ (* b x) (* d y) dy)
				    on-p))))

;;; The components of a glyph can consist of components.
(defparameter *maximum-component-depth* 6)

(defparameter *maximum-components* 256)

(defvar *component-count*)

(defun compound-contours (outlines octets depth)
  (loop with position = 10
	with result = '()
	for flags = (unsigned octets position)
	for glyph = (unsigned octets (+ position 2))
	do (when (> (incf *component-count*) *maximum-components*)
	     (bad-font "a glyph has too many components"))
	   (incf position 4)
	   (let ((dx 0) (dy 0) (a 1) (b 0) (c 0) (d 1))
	     (flet ((next-scale ()
		      (prog1 (/ (signed octets position) 16384)
			(incf position 2))))
	       (let ((size (if (logbitp 0 flags) 2 1)))
		 ;; Otherwise two points are to be matched.
		 (when (logbitp 1 flags)
		   (setf dx (signed octets position size)
			 dy (signed octets (+ position size) size)))
		 (incf position (* 2 size)))
	       (cond ((logbitp 3 flags)
		      (setf a (next-scale) d a))
		     ((logbitp 6 flags)
		      (setf a (next-scale) d (next-scale)))
		     ((logbitp 7 flags)
		      (setf a (next-scale) b (next-scale)
			    c (next-scale) d (next-scale)))))
	     (setf result
		   (append result
			   (transform-points
			    (glyf-contours outlines glyph (1+ depth))
			    a b c d dx dy))))
	while (logbitp 5 flags)
	finally (return result)))

(defun glyf-contours (outlines glyph depth)
  (when (> depth *maximum-component-depth*)
    (bad-font "the components of a glyph are nested too deeply"))
  (let ((octets (glyf-octets outlines glyph)))
    (if (zerop (length octets))
	'()
	(let ((count (signed octets 0)))
	  (if (minusp count)
	      (compound-contours outlines octets depth)
	      (simple-contours octets count))))))

;;; Between two points that are not on the curve, there is one that is.
(defun add-quadratic-contour (sink points)
  (let ((start (position-if #'third points)))
    (flet ((middle (a b)
	     (list (/ (+ (first a) (first b)) 2)
		   (/ (+ (second a) (second b)) 2)
		   t)))
      (let ((points (if (null start)
			(cons (middle (first points) (first (last points)))
			      points)
			(append (nthcdr start points)
				(subseq points 0 start)))))
	(destructuring-bind (first-x first-y on-p) (first points)
	  (declare (ignore on-p))
	  (move-to sink first-x first-y)
	  (loop with control = nil
		for point in (append (rest points) (list (first points)))
		for (x y on-p) = point
		do (cond ((and on-p (null control))
			  (line-to sink x y))
			 (on-p
			  (quadratic-to sink (first control) (second control)
					x y)
			  (setf control nil))
			 (t
			  (unless (null control)
			    (let ((middle (middle control point)))
			      (quadratic-to sink
					    (first control) (second control)
					    (first middle) (second middle))))
			  (setf control point)))))))))

(defmethod read-outline ((outlines glyf-outlines) glyph sink)
  (let ((*component-count* 0)
	(*point-count* 0))
    (dolist (contour (glyf-contours outlines glyph 0))
      (when (> (length contour) 1)
	(add-quadratic-contour sink contour)))))
