(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Paths.
;;;
;;; A path is an immutable object that consists of zero or more
;;; subpaths, each of which is a sequence of lines and of cubic Bezier
;;; curves.  A path can be filled, stroked, transformed, and measured.
;;;
;;; The segments of a path are lists of one of the following forms,
;;; where all the numbers are double-floats:
;;;
;;;   (:MOVE x y)                   start a subpath
;;;   (:LINE x y)
;;;   (:CURVE x1 y1 x2 y2 x y)      x1, y1, x2, and y2 are control points
;;;   (:CLOSE)                      go back to the start of the subpath
;;;
;;; The first segment is a :MOVE, and so is one that follows a :CLOSE.

(defclass clim3:path ()
  ((%segments :initarg :segments :reader clim3-ext:path-segments)
   (%subpaths :initform nil :accessor cached-subpaths)
   ;; NIL or a CONS of what the subpaths are aligned with, and the
   ;; subpaths.
   (%aligned-subpaths :initform nil :accessor cached-aligned-subpaths)))

(defmethod print-object ((path clim3:path) stream)
  (print-unreadable-object (path stream :type t :identity t)
    (format stream "~d segments" (length (clim3-ext:path-segments path)))))

;;; The angle that a curve that is part of an arc can cover.  With this
;;; value, the error is less than 1/200000 of the radius.
(defparameter *largest-arc* (/ pi 4))

;;; Return the segments, except the first point, of an arc of an ellipse.
(defun arc-curves (cx cy rx ry start end)
  (let* ((count (max 1 (ceiling (abs (- end start)) *largest-arc*)))
	 (angle (/ (- end start) count))
	 (k (* 4/3 (tan (/ angle 4)))))
    (loop for i from 0 below count
	  for a = (+ start (* i angle))
	  for b = (if (= i (1- count)) end (+ a angle))
	  collect (flet ((x (cos sin factor)
			   (+ cx (* rx (- cos (* factor sin)))))
			 (y (cos sin factor)
			   (+ cy (* ry (+ sin (* factor cos))))))
		    (list :curve
			  (x (cos a) (sin a) k) (y (cos a) (sin a) k)
			  (x (cos b) (sin b) (- k)) (y (cos b) (sin b) (- k))
			  (x (cos b) (sin b) 0) (y (cos b) (sin b) 0))))))

;;; SEGMENTS is a list of segments as above, but the numbers can be any
;;; real numbers, and the following is also accepted:
;;;
;;;   (:ARC cx cy rx ry start end)  a part of an ellipse with an
;;;                                 horizontal and a vertical axis
;;;
;;; The angles START and END are in radians.  They start at the positive
;;; horizontal axis and increase toward the positive vertical axis,
;;; which is clockwise on the screen.  An arc starts with a line from
;;; the current point, if there is one.
(defun clim3:make-path (segments)
  (let ((result '())
	(start nil)
	(current nil))
    (labels ((fail (segment)
	       (error "~s is not a valid segment of a path." segment))
	     (move-if-closed (segment)
	       (cond ((not (null current)))
		     ((null start)
		      (error "The segment ~s does not follow a :MOVE."
			     segment))
		     (t
		      (push (cons :move start) result)
		      (setf current start))))
	     (extend (kind numbers)
	       (move-if-closed (cons kind numbers))
	       (push (cons kind numbers) result)
	       (setf current (last numbers 2)))
	     (move (numbers)
	       (push (cons :move numbers) result)
	       (setf start numbers
		     current numbers)))
      (dolist (segment segments)
	(unless (and (consp segment)
		     (listp (rest segment))
		     (null (cdr (last segment)))
		     (every #'realp (rest segment)))
	  (fail segment))
	(let ((numbers (mapcar (lambda (number) (coerce number 'double-float))
			       (rest segment))))
	  (unless (eql (length numbers)
		       (case (first segment)
			 ((:move :line) 2) ((:curve :arc) 6) (:close 0)))
	    (fail segment))
	  (ecase (first segment)
	    (:move (move numbers))
	    ((:line :curve) (extend (first segment) numbers))
	    (:arc
	     (destructuring-bind (cx cy rx ry from to) numbers
	       (let ((point (list (+ cx (* rx (cos from)))
				  (+ cy (* ry (sin from))))))
		 (cond ((null current) (move point))
		       ((not (equal point current)) (extend :line point))))
	       (loop for (kind . numbers) in (arc-curves cx cy rx ry from to)
		     do (extend kind numbers))))
	    (:close
	     (move-if-closed segment)
	     (push (list :close) result)
	     (setf current nil))))))
    (make-instance 'clim3:path :segments (nreverse result))))

(defun point-segments (points)
  (loop for (x . y) in points
	for kind = :move then :line
	collect (list kind x y)))

(defun clim3:line-path (x1 y1 x2 y2)
  (clim3:make-path `((:move ,x1 ,y1) (:line ,x2 ,y2))))

;;; Each element of POINTS is a CONS of a horizontal and a vertical
;;; position.
(defun clim3:polyline-path (points)
  (clim3:make-path (point-segments points)))

(defun polygons-path (polygons)
  (clim3:make-path
   (loop for points in polygons
	 unless (null points)
	   append (point-segments points)
	   and collect '(:close))))

(defun clim3:polygon-path (points)
  (polygons-path (list points)))

;;; The elements of a trapezoid are the vertical positions of the top
;;; and the bottom, and then the horizontal positions of the left side
;;; at the top and at the bottom, and of the right side at the top and
;;; at the bottom.
(defun trapezoids-path (trapezoids)
  (polygons-path
   (loop for (yt yb xtl xbl xtr xbr) in trapezoids
	 collect `((,xtl . ,yt) (,xbl . ,yb) (,xbr . ,yb) (,xtr . ,yt)))))

;;; Without START and END, the path is an entire ellipse, and it is
;;; closed.  Otherwise it is an open arc.
(defun clim3:ellipse-path (cx cy rx ry &key (start nil start-p) (end nil end-p))
  (clim3:make-path
   (if (or start-p end-p)
       `((:arc ,cx ,cy ,rx ,ry
	       ,(if start-p start 0) ,(if end-p end (* 2 pi))))
       `((:arc ,cx ,cy ,rx ,ry 0 ,(* 2 pi)) (:close)))))

;;; RADIUS is that of the corners.  It is reduced if the rectangle is too
;;; small for it.
(defun clim3:rectangle-path (x1 y1 x2 y2 &key (radius 0))
  (check-type radius (real 0))
  (let* ((left (min x1 x2)) (right (max x1 x2))
	 (top (min y1 y2)) (bottom (max y1 y2))
	 (radius (min radius (/ (- right left) 2) (/ (- bottom top) 2))))
    (if (zerop radius)
	(clim3:polygon-path `((,left . ,top) (,right . ,top)
			      (,right . ,bottom) (,left . ,bottom)))
	(flet ((corner (x y quarter)
		 `(:arc ,x ,y ,radius ,radius
			,(* quarter (/ pi 2)) ,(* (1+ quarter) (/ pi 2)))))
	  (clim3:make-path
	   (list (corner (- right radius) (- bottom radius) 0)
		 (corner (+ left radius) (- bottom radius) 1)
		 (corner (+ left radius) (+ top radius) 2)
		 (corner (- right radius) (+ top radius) 3)
		 '(:close)))))))

;;; Return a path with the subpaths of all of PATHS.
(defun clim3:combine-paths (&rest paths)
  (make-instance 'clim3:path
    :segments (loop for path in paths
		    append (clim3-ext:path-segments path))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Bounds.

(defun cubic (a b c d s)
  (let ((r (- 1 s)))
    (+ (* r r r a) (* 3 r r s b) (* 3 r s s c) (* s s s d))))

;;; Return the parameters between 0 and 1 where the coordinate of a
;;; Bezier curve has an extreme value.
(defun cubic-extremes (a b c d)
  (let* ((p (+ (- d a) (* 3 (- b c))))
	 (q (* 2 (+ a (* -2 b) c)))
	 (r (- b a))
	 (scale (max (abs p) (abs q) (abs r))))
    (remove-if-not
     (lambda (s) (< 0 s 1))
     (cond ((zerop scale) '())
	   ((< (abs p) (* scale 1d-9))
	    (if (zerop q) '() (list (- (/ r q)))))
	   (t
	    (let ((discriminant (- (* q q) (* 4 p r))))
	      (if (minusp discriminant)
		  '()
		  (let ((m (* -1/2 (+ q (if (minusp q)
					    (- (sqrt discriminant))
					    (sqrt discriminant))))))
		    (cons (/ m p)
			  (if (zerop m) '() (list (/ r m))))))))))))

;;; Return four values: the left, the top, the right, and the bottom.
;;; They are all 0 if the path is empty.
(defun clim3:path-bounds (path)
  (let ((xs '())
	(ys '())
	(x 0d0)
	(y 0d0))
    (flet ((visit (new-x new-y)
	     (push new-x xs)
	     (push new-y ys)
	     (setf x new-x
		   y new-y)))
      (loop for (kind . numbers) in (clim3-ext:path-segments path)
	    do (ecase kind
		 ((:move :line) (visit (first numbers) (second numbers)))
		 (:curve
		  (destructuring-bind (x1 y1 x2 y2 x3 y3) numbers
		    (dolist (s (cubic-extremes x x1 x2 x3))
		      (push (cubic x x1 x2 x3 s) xs))
		    (dolist (s (cubic-extremes y y1 y2 y3))
		      (push (cubic y y1 y2 y3 s) ys))
		    (visit x3 y3)))
		 (:close nil))))
    (if (null xs)
	(values 0 0 0 0)
	(values (reduce #'min xs) (reduce #'min ys)
		(reduce #'max xs) (reduce #'max ys)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Subpaths with curves replaced by lines.

;;; POINTS contains a horizontal and a vertical position for each point.
;;; No two consecutive points are the same.  SMOOTH contains 1 for each
;;; point where the lines before and after it approximate a curve, or a
;;; curve and a line that continues in the same direction.  If CLOSED-P is true, there is also a line from the last point to the
;;; first one.  There is only one point if all lines have no length.
(defstruct (subpath (:copier nil))
  (points nil :type coordinates :read-only t)
  (smooth nil :type simple-bit-vector :read-only t)
  (closed-p nil :read-only t))

(defun subpath-length (subpath)
  (length (subpath-smooth subpath)))

(defun subpath-x (subpath index)
  (aref (subpath-points subpath) (* 2 index)))

(defun subpath-y (subpath index)
  (aref (subpath-points subpath) (1+ (* 2 index))))

;;; The largest distance between a curve and the lines that replace it.
(defparameter *flatness* 0.03d0)

(defparameter *maximum-lines-per-curve* 1000)

(defun lines-per-curve (x0 y0 x1 y1 x2 y2 x3 y3)
  (flet ((deviation (a b c)
	   (abs (+ a (* -2 b) c))))
    (let ((size (max (+ (deviation x0 x1 x2) (deviation y0 y1 y2))
		     (+ (deviation x1 x2 x3) (deviation y1 y2 y3)))))
      (max 1 (ceiling (min (sqrt (/ (* 6 size) (* 8 *flatness*)))
			   *maximum-lines-per-curve*))))))

;;; Points that are closer than this are the same.
(defconstant +smallest-distance+ 1d-6)

(defun same-point-p (x1 y1 x2 y2)
  (and (< (abs (- x2 x1)) +smallest-distance+)
       (< (abs (- y2 y1)) +smallest-distance+)))

;;; VERTICES is a list, last one first, of lists of a horizontal and a
;;; vertical position, and an element of SMOOTH.
(defun vertices-subpath (vertices closed-p)
  (when (and closed-p (not (null (rest vertices))))
    (let ((first (first (last vertices)))
	  (last (first vertices)))
      (when (same-point-p (first first) (second first)
			  (first last) (second last))
	(pop vertices))))
  (let ((points (make-array (* 2 (length vertices))
			    :element-type 'double-float))
	(smooth (make-array (length vertices) :element-type 'bit)))
    (loop for (x y smooth-value) in (reverse vertices)
	  for i from 0
	  do (setf (aref points (* 2 i)) x
		   (aref points (1+ (* 2 i))) y
		   (aref smooth i) smooth-value))
    (make-subpath :points points :smooth smooth :closed-p closed-p)))

;;; Return the directions in which a Bezier curve starts and ends, as two
;;; lists of a horizontal and a vertical distance.
(defun curve-directions (x0 y0 x1 y1 x2 y2 x3 y3)
  (flet ((direction (points)
	   (loop with x = (caar points)
		 with y = (cdar points)
		 for (u . v) in (rest points)
		 unless (same-point-p x y u v)
		   return (list (- u x) (- v y))
		 finally (return (list 0d0 0d0)))))
    (values (direction `((,x0 . ,y0) (,x1 . ,y1) (,x2 . ,y2) (,x3 . ,y3)))
	    (mapcar #'- (direction `((,x3 . ,y3) (,x2 . ,y2)
				     (,x1 . ,y1) (,x0 . ,y0)))))))

(defun same-direction-p (a b)
  (destructuring-bind (ax ay) a
    (destructuring-bind (bx by) b
      (let ((lengths (* (sqrt (+ (* ax ax) (* ay ay)))
			(sqrt (+ (* bx bx) (* by by))))))
	(and (plusp lengths)
	     (> (+ (* ax bx) (* ay by)) (* lengths (- 1 1d-6))))))))

(defun compute-subpaths (path)
  (let ((result '())
	(vertices '())
	(line-p nil)
	;; The kinds and the directions of the first segment, at its
	;; start, and of the last one, at its end.
	(first-segment nil)
	(last-segment nil))
    (labels ((finish (closed-p)
	       (when line-p
		 (push (vertices-subpath vertices closed-p) result))
	       (setf vertices '()
		     line-p nil
		     first-segment nil
		     last-segment nil))
	     (smooth-p (a b)
	       (and (not (null a))
		    (not (null b))
		    (or (eq (first a) :curve) (eq (first b) :curve))
		    (same-direction-p (rest a) (rest b))))
	     (extend (x y smooth)
	       (setf line-p t)
	       (unless (same-point-p (first (first vertices))
				     (second (first vertices))
				     x y)
		 (push (list x y smooth) vertices)))
	     ;; Must be called before the vertices of the segment are added.
	     (start-segment (kind start end)
	       (when (smooth-p last-segment (cons kind start))
		 (setf (first vertices)
		       (list (first (first vertices)) (second (first vertices))
			     1)))
	       (when (null first-segment)
		 (setf first-segment (cons kind start)))
	       (setf last-segment (cons kind end)))
	     (line (x y)
	       (destructuring-bind (x0 y0 smooth) (first vertices)
		 (declare (ignore smooth))
		 (let ((direction (list (- x x0) (- y y0))))
		   (unless (same-point-p x0 y0 x y)
		     (start-segment :line direction direction)))
		 (extend x y 0)))
	     (curve (x1 y1 x2 y2 x3 y3)
	       (destructuring-bind (x0 y0 smooth) (first vertices)
		 (declare (ignore smooth))
		 (multiple-value-call #'start-segment :curve
		   (curve-directions x0 y0 x1 y1 x2 y2 x3 y3))
		 (loop with count = (lines-per-curve x0 y0 x1 y1 x2 y2 x3 y3)
		       for i from 1 below count
		       for s = (/ i (coerce count 'double-float))
		       do (extend (cubic x0 x1 x2 x3 s)
				  (cubic y0 y1 y2 y3 s)
				  1))
		 (extend x3 y3 0)))
	     (close-subpath ()
	       (let ((start (first (last vertices))))
		 (line (first start) (second start))
		 (when (smooth-p last-segment first-segment)
		   (setf vertices
			 (append (butlast vertices)
				 (list (list (first start) (second start)
					     1))))))
	       (setf line-p t)
	       (finish t)))
      (loop for (kind . numbers) in (clim3-ext:path-segments path)
	    do (ecase kind
		 (:move
		  (finish nil)
		  (push (list (first numbers) (second numbers) 0) vertices))
		 (:line (apply #'line numbers))
		 (:curve (apply #'curve numbers))
		 (:close (close-subpath))))
      (finish nil))
    (nreverse result)))

(defun path-subpaths (path)
  (or (cached-subpaths path)
      (setf (cached-subpaths path) (compute-subpaths path))))

(defun add-subpath (outline subpath)
  (loop with count = (subpath-length subpath)
	for i from 0 below count
	for next = (if (= i (1- count)) 0 (1+ i))
	do (add-edge outline
		     (subpath-x subpath i) (subpath-y subpath i)
		     (subpath-x subpath next) (subpath-y subpath next))))

;;; Return the outline of the inside of PATH.
(defun path-outline (path)
  (let ((outline (make-outline)))
    (dolist (subpath (path-subpaths path) outline)
      (add-subpath outline subpath))))

(defun render-trapezoids (trapezoids)
  (render-outline (path-outline (trapezoids-path trapezoids))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Containment.

(defun map-edges (function outline)
  (loop with data = (outline-data outline)
	for edge from 0 below (outline-count outline)
	for i = (* 4 edge)
	do (funcall function
		    (aref data i) (aref data (+ i 1))
		    (aref data (+ i 2)) (aref data (+ i 3))
		    (aref (outline-signs outline) edge))))

(defun outline-contains-p (outline x y rule)
  (let ((winding 0))
    (map-edges (lambda (x1 y1 x2 y2 sign)
		 (when (and (<= y1 y) (< y y2)
			    (<= (+ x1 (* (- x2 x1) (/ (- y y1) (- y2 y1))))
				x))
		   (incf winding sign)))
	       outline)
    (if (eq rule :even-odd)
	(oddp winding)
	(/= winding 0))))

(defun distance-to-line (x y x1 y1 x2 y2)
  (let* ((dx (- x2 x1))
	 (dy (- y2 y1))
	 (square (+ (* dx dx) (* dy dy)))
	 (s (if (zerop square)
		0
		(max 0 (min 1 (/ (+ (* (- x x1) dx) (* (- y y1) dy))
				 square))))))
    (sqrt (+ (expt (- x (+ x1 (* s dx))) 2)
	     (expt (- y (+ y1 (* s dy))) 2)))))
