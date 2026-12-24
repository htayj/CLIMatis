(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Alignment of strokes with pixels.
;;;
;;; :EXACT   A stroke is centered on its path.
;;; :PIXEL   A stroke with a thickness that is an odd number is moved by
;;;          1/2 in both directions.
;;; :SNAP    Horizontal and vertical lines are moved so that their left
;;;          and upper edges are between pixels, and curves are moved
;;;          with the lines that they are connected to.

(deftype alignment () '(member :exact :pixel :snap))

;;; What a port that paints pixels uses.  The size of a zone that
;;; contains a stroke depends on it.
(defparameter *line-alignment* :snap)

;;; A node is a point where segments of a subpath meet.  DX and DY are
;;; the distances that it is moved by, or NIL as long as it can move
;;; freely in that direction.
(defstruct (node (:constructor make-node (x y)))
  x y (dx nil) (dy nil))

(defun snapping-distance (position half)
  ;; The small number makes up for rounding, so that the ends of a line
  ;; always move together.
  (- (+ half (ffloor (+ (- position half) 0.5d0 1d-6))) position))

;;; Return a list of lists of segments of PATH, one for each subpath.
(defun split-subpaths (path)
  (let ((result '()))
    (dolist (segment (clim3-ext:path-segments path) (nreverse
						     (mapcar #'reverse result)))
      (if (eq (first segment) :move)
	  (push (list segment) result)
	  (push segment (first result))))))

(defun mark-line (a b half)
  (let ((horizontal-p (< (abs (- (node-y a) (node-y b))) +smallest-distance+))
	(vertical-p (< (abs (- (node-x a) (node-x b))) +smallest-distance+)))
    (unless (and horizontal-p vertical-p)
      (cond (horizontal-p
	     (let ((distance (snapping-distance (node-y a) half)))
	       (setf (node-dy a) distance
		     (node-dy b) distance)))
	    (vertical-p
	     (let ((distance (snapping-distance (node-x a) half)))
	       (setf (node-dx a) distance
		     (node-dx b) distance)))
	    (t
	     (setf (node-dx a) (or (node-dx a) 0d0)
		   (node-dy a) (or (node-dy a) 0d0)
		   (node-dx b) (or (node-dx b) 0d0)
		   (node-dy b) (or (node-dy b) 0d0)))))))
;;; Give a distance to the nodes that can still move freely.  READER and
;;; WRITER access one of the directions.  Element I of CURVES is true if a
;;; curve goes from node I to the next one.  The distances are interpolated
;;; between those of the nearest nodes that are connected by curves.
;;;
;;; Then make sure that no line between two nodes changes to the opposite
;;; direction.  POSITION is the reader for the position of a node in the
;;; same direction.
(defun spread-distances (nodes curves closed-p position reader writer)
  (let* ((count (length nodes))
	 (original (map 'vector reader nodes)))
    (flet ((nearest (index step)
	     (loop for steps from 1 to count
		   for next = (+ index (* step steps))
		   for edge = (if (plusp step) (1- next) next)
		   while (and (or closed-p (< -1 next count))
			      (svref curves (mod edge count)))
		   do (let ((distance (svref original (mod next count))))
			(unless (null distance)
			  (return (values distance steps)))))))
      (dotimes (i count)
	(when (null (svref original i))
	  (multiple-value-bind (before steps-before) (nearest i -1)
	    (multiple-value-bind (after steps-after) (nearest i 1)
	      (funcall writer
		       (cond ((and before after)
			      (/ (+ (* before steps-after)
				    (* after steps-before))
				 (+ steps-before steps-after)))
			     (t (or before after 0d0)))
		       (svref nodes i))))))
      (dotimes (i (if closed-p count (1- count)))
	(unless (svref curves i)
	  (let* ((j (mod (1+ i) count))
		 (a (svref nodes i))
		 (b (svref nodes j))
		 (distance-a (funcall reader a))
		 (distance-b (funcall reader b))
		 (length (- (funcall position b) (funcall position a))))
	    (when (minusp (* length (+ length (- distance-b distance-a))))
	      (let ((distance (or (svref original i)
				  (svref original j)
				  (/ (+ distance-a distance-b) 2))))
		(when (null (svref original i))
		  (funcall writer distance a))
		(when (null (svref original j))
		  (funcall writer distance b))))))))))

(defun snap-segments (segments half)
  (let* ((points (loop for (nil . numbers) in segments
		       unless (null numbers)
			 collect (last numbers 2)))
	 (closed-p (eq (first (first (last segments))) :close))
	 ;; The end of the last segment can be the start of the subpath.
	 (merged-p (and closed-p
			(not (null (rest points)))
			(multiple-value-call #'same-point-p
			  (values-list (first points))
			  (values-list (first (last points))))))
	 (nodes (map 'vector (lambda (point) (apply #'make-node point))
		     (if merged-p (butlast points) points)))
	 (count (length nodes))
	 (curves (make-array count :initial-element nil)))
    (flet ((node (index)
	     (svref nodes (mod index count))))
      (loop for (kind) in (rest segments)
	    for i from 0
	    do (cond ((eq kind :curve)
		      (setf (svref curves (mod i count)) t))
		     ((and (eq kind :close) merged-p))
		     (t
		      (mark-line (node i) (node (1+ i)) half))))
      ;; The ends of an open subpath do not move along it.
      (unless closed-p
	(dolist (node (list (node 0) (node (1- count))))
	  (setf (node-dx node) (or (node-dx node) 0d0)
		(node-dy node) (or (node-dy node) 0d0))))
      (spread-distances nodes curves closed-p #'node-x #'node-dx
			(lambda (distance node)
			  (setf (node-dx node) distance)))
      (spread-distances nodes curves closed-p #'node-y #'node-dy
			(lambda (distance node)
			  (setf (node-dy node) distance)))
      (flet ((moved (numbers node)
	       (list (+ (first numbers) (node-dx node))
		     (+ (second numbers) (node-dy node)))))
	(loop for (kind . numbers) in segments
	      for i from 0
	      collect (cons kind
			    (ecase kind
			      ((:move :line) (moved numbers (node i)))
			      ;; Moving each control point with the node
			      ;; next to it preserves the directions there.
			      (:curve
			       (append (moved (subseq numbers 0 2)
					      (node (1- i)))
				       (moved (subseq numbers 2 4) (node i))
				       (moved (subseq numbers 4) (node i))))
			      (:close '()))))))))

(defun align-path (path thickness alignment)
  (check-type alignment alignment)
  (ecase alignment
    (:exact path)
    (:pixel
     (if (and (= thickness (round thickness)) (oddp (round thickness)))
	 (clim3:transform-path (clim3:translation 1/2 1/2) path)
	 path))
    (:snap
     (make-instance 'clim3:path
       :segments (loop for segments in (split-subpaths path)
		       append (snap-segments segments (/ thickness 2d0)))))))

(defun aligned-subpaths (path thickness alignment)
  (if (eq alignment :exact)
      (path-subpaths path)
      (let ((key (list thickness alignment))
	    (cached (cached-aligned-subpaths path)))
	(if (and (not (null cached)) (equal (car cached) key))
	    (cdr cached)
	    (let ((subpaths (path-subpaths
			     (align-path path thickness alignment))))
	      (setf (cached-aligned-subpaths path) (cons key subpaths))
	      subpaths)))))

;;; Return the lines of PATH where a port that paints pixels has them,
;;; as lists of points.
(defun aligned-lines (path line-style)
  (loop for subpath in (aligned-subpaths
			path
			(coerce (clim3:thickness line-style) 'double-float)
			*line-alignment*)
	when (> (subpath-length subpath) 1)
	  collect (subpath-polygon subpath)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Dashes.

;;; A dash without a length has a direction, which matters for its caps.
(defparameter *shortest-dash* 1d-4)

(defstruct (dash-state (:constructor make-dash-state (lengths)))
  (lengths nil :type simple-vector :read-only t)
  (index 0)
  (remaining (svref lengths 0)))

(defun dash-on-p (state)
  (evenp (dash-state-index state)))

(defun next-dash (state)
  (let ((lengths (dash-state-lengths state)))
    (setf (dash-state-index state)
	  (mod (1+ (dash-state-index state)) (length lengths)))
    (setf (dash-state-remaining state)
	  (svref lengths (dash-state-index state)))))

(defun initial-dash-state (dashes phase)
  (let* ((dashes (loop for length in dashes
		       for i from 0
		       collect (coerce length 'double-float)))
	 (lengths (coerce (if (oddp (length dashes))
			      (append dashes dashes)
			      dashes)
			  'simple-vector)))
    (loop for i from 0 below (length lengths) by 2
	  do (setf (svref lengths i) (max *shortest-dash* (svref lengths i))))
    (let ((state (make-dash-state lengths))
	  (rest (mod (coerce phase 'double-float)
		     (reduce #'+ lengths))))
      (loop while (>= rest (dash-state-remaining state))
	    do (decf rest (dash-state-remaining state))
	       (next-dash state))
      (decf (dash-state-remaining state) rest)
      state)))

;;; AREA is a list of the left, the top, the right, and the bottom of an
;;; area.  Return the distances from the point X, Y to the points where
;;; the line in the direction DX, DY enters and leaves the area.  If it
;;; does not go through the area, then both are LENGTH.
(defun visible-interval (x y dx dy length area)
  (let ((start 0d0)
	(end length))
    (destructuring-bind (left top right bottom) area
      (loop for (position direction low high) in `((,x ,dx ,left ,right)
						   (,y ,dy ,top ,bottom))
	    do (if (< (abs direction) 1d-12)
		   (unless (<= low position high)
		     (setf end -1d0))
		   (let ((a (/ (- low position) direction))
			 (b (/ (- high position) direction)))
		     (setf start (max start (min a b))
			   end (min end (max a b)))))))
    (if (< start end)
	(values start end)
	(values length length))))

;;; Return a list of the subpaths that are the dashes of SUBPATH.  If
;;; AREA is not NIL, then only what is inside it has to be right.
(defun dash-subpath (subpath dashes phase area)
  (let* ((state (initial-dash-state dashes phase))
	 (period (reduce #'+ (dash-state-lengths state)))
	 (count (subpath-length subpath))
	 (closed-p (subpath-closed-p subpath))
	 (initially-on-p (dash-on-p state))
	 (vertices '())
	 (result '()))
    (labels ((add (x y smooth)
	       (unless (and (not (null vertices))
			    (same-point-p (first (first vertices))
					  (second (first vertices)) x y))
		 (push (list x y smooth) vertices)))
	     (finish ()
	       (push vertices result)
	       (setf vertices '()))
	     (dash-line (x y dx dy length smooth)
	       (multiple-value-bind (visible-start visible-end)
		   (if (null area)
		       (values 0d0 length)
		       (visible-interval x y dx dy length area))
		 (let ((position 0d0))
		   (flet ((mark (smooth)
			    (add (+ x (* position dx)) (+ y (* position dy))
				 smooth)))
		     (when (dash-on-p state)
		       (mark 0))
		     (loop while (< (+ position 1d-9) length)
			   do (let* ((invisible-end
				       (cond ((< position visible-start)
					      visible-start)
					     ((>= position visible-end) length)
					     (t position)))
				     (skipped (floor (- invisible-end position)
						     period)))
				(when (plusp skipped)
				  (when (dash-on-p state)
				    (finish))
				  (incf position (* skipped period))
				  (when (dash-on-p state)
				    (mark 0))))
			      (let ((step (min (dash-state-remaining state)
					       (- length position))))
				(incf position step)
				(decf (dash-state-remaining state) step)
				(when (dash-on-p state)
				  (mark (if (< (+ position 1d-9) length)
					    0 smooth)))
				(loop while (< (dash-state-remaining state)
					       1d-9)
				      do (when (dash-on-p state)
					   (finish))
					 (next-dash state)
					 (when (dash-on-p state)
					   (mark 0))))))))))
      (loop for i from 0 below (if closed-p count (1- count))
	    for j = (mod (1+ i) count)
	    for x = (subpath-x subpath i)
	    for y = (subpath-y subpath i)
	    for dx = (- (subpath-x subpath j) x)
	    for dy = (- (subpath-y subpath j) y)
	    for length = (sqrt (+ (* dx dx) (* dy dy)))
	    do (dash-line x y (/ dx length) (/ dy length) length
			  (bit (subpath-smooth subpath) j)))
      (cond ((null vertices))
	    ((not (and closed-p initially-on-p))
	     (finish))
	    ((null result)
	     (return-from dash-subpath (list subpath)))
	    (t
	     ;; The last dash and the first one are the same.
	     (let ((first (first (last result))))
	       (setf result (butlast result))
	       (push (append (butlast first) vertices) result)))))
    (loop for vertices in result
	  unless (null (rest vertices))
	    collect (vertices-subpath vertices nil))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Strokes.
;;;
;;; A stroke is the union of a set of convex polygons, one for each
;;; line, joint, and cap.  All of them have the same orientation.

;;; A joint is not a miter if the length of the miter would be more than
;;; this number of times the thickness.
(defconstant clim3-ext:+miter-limit+ 4)

;;; Return points on the circle with the center X, Y and the radius
;;; RADIUS, from the angle START to the angle END, both included.
(defun arc-points (x y radius start end)
  (let* ((step (* 2 (acos (max 0d0 (- 1 (/ *flatness* (max radius 1d-9)))))))
	 (count (max 1 (ceiling (abs (- end start)) step))))
    (loop for i from 0 to count
	  for angle = (+ start (* (- end start) (/ i count)))
	  collect (cons (+ x (* radius (cos angle)))
			(+ y (* radius (sin angle)))))))

;;; Return the polygon of the joint at the point X, Y between a line in
;;; the direction DX1, DY1 and one in the direction DX2, DY2, or NIL if
;;; there is no gap between these lines.
(defun joint-polygon (x y dx1 dy1 dx2 dy2 half joint)
  (let* ((cross (- (* dx1 dy2) (* dy1 dx2)))
	 (dot (+ (* dx1 dx2) (* dy1 dy2)))
	 ;; The gap is to the left if the path turns to the right.
	 (side (if (minusp cross) (- half) half))
	 (x1 (+ x (* side dy1)))
	 (y1 (- y (* side dx1)))
	 (x2 (+ x (* side dy2)))
	 (y2 (- y (* side dx2)))
	 (polygon
	   (cond ((and (< (abs cross) 1d-9) (plusp dot))
		  nil)
		 ((and (eq joint :round)
		       (or (minusp dot)
			   (> (* half (- 1 dot)) (/ *flatness* 2))))
		  (let* ((start (atan (- y1 y) (- x1 x)))
			 (turn (atan (abs cross) dot)))
		    (cons (cons x y)
			  (arc-points x y half start
				      (if (minusp cross)
					  (- start turn)
					  (+ start turn))))))
		 ;; The ratio between the length of the miter and the
		 ;; thickness is the square root of 2 / (1 + DOT).
		 ((and (eq joint :miter)
		       (<= 2 (* (1+ dot) (expt clim3-ext:+miter-limit+ 2))))
		  (let ((scale (/ side (1+ dot))))
		    (list (cons x y) (cons x1 y1)
			  (cons (+ x (* scale (+ dy1 dy2)))
				(- y (* scale (+ dx1 dx2))))
			  (cons x2 y2))))
		 (t
		  (list (cons x y) (cons x1 y1) (cons x2 y2))))))
    (if (minusp cross) (reverse polygon) polygon)))

;;; Return the polygon of a round cap at the end of a line in the
;;; direction DX, DY.
(defun cap-polygon (x y dx dy half)
  (let ((angle (atan dy dx)))
    (arc-points x y half (- angle (/ pi 2)) (+ angle (/ pi 2)))))

(defun map-dot-polygons (function subpath half cap)
  (let ((x (subpath-x subpath 0))
	(y (subpath-y subpath 0)))
    (ecase cap
      (:butt nil)
      (:round (funcall function (rest (arc-points x y half 0 (* 2 pi)))))
      (:square (funcall function
			(list (cons (- x half) (- y half))
			      (cons (+ x half) (- y half))
			      (cons (+ x half) (+ y half))
			      (cons (- x half) (+ y half))))))))

(defun map-line-polygons (function subpath half joint cap)
  (let* ((count (subpath-length subpath))
	 (closed-p (subpath-closed-p subpath))
	 (line-count (if closed-p count (1- count)))
	 (dxs (make-array line-count))
	 (dys (make-array line-count)))
    (dotimes (i line-count)
      (let* ((j (mod (1+ i) count))
	     (dx (- (subpath-x subpath j) (subpath-x subpath i)))
	     (dy (- (subpath-y subpath j) (subpath-y subpath i)))
	     (length (sqrt (+ (* dx dx) (* dy dy)))))
	(setf (aref dxs i) (/ dx length)
	      (aref dys i) (/ dy length))))
    (dotimes (i line-count)
      (let* ((j (mod (1+ i) count))
	     (dx (aref dxs i))
	     (dy (aref dys i))
	     (x1 (subpath-x subpath i))
	     (y1 (subpath-y subpath i))
	     (x2 (subpath-x subpath j))
	     (y2 (subpath-y subpath j))
	     (first-p (and (not closed-p) (zerop i)))
	     (last-p (and (not closed-p) (= i (1- line-count))))
	     (nx (* half dy))
	     (ny (- (* half dx))))
	(when (eq cap :square)
	  (when first-p
	    (decf x1 (* half dx))
	    (decf y1 (* half dy)))
	  (when last-p
	    (incf x2 (* half dx))
	    (incf y2 (* half dy))))
	(funcall function (list (cons (+ x1 nx) (+ y1 ny))
				(cons (+ x2 nx) (+ y2 ny))
				(cons (- x2 nx) (- y2 ny))
				(cons (- x1 nx) (- y1 ny))))
	(when (eq cap :round)
	  (when first-p
	    (funcall function (cap-polygon x1 y1 (- dx) (- dy) half)))
	  (when last-p
	    (funcall function (cap-polygon x2 y2 dx dy half))))
	(unless last-p
	  (let ((polygon (joint-polygon
			  x2 y2 dx dy
			  (aref dxs (mod (1+ i) line-count))
			  (aref dys (mod (1+ i) line-count))
			  half
			  (if (= 1 (bit (subpath-smooth subpath) j))
			      :round
			      joint))))
	    (unless (null polygon)
	      (funcall function polygon))))))))

;;; Call FUNCTION with each of the polygons of a stroke along PATH.  If
;;; AREA is not NIL, then only what is inside that area has to be right.
(defun map-stroke-polygons (function path line-style
			    &key (alignment :exact) area)
  (let* ((thickness (coerce (clim3:thickness line-style) 'double-float))
	 (half (/ thickness 2))
	 (dashes (clim3:dashes line-style))
	 (margin (1+ (* half clim3-ext:+miter-limit+)))
	 (area (when (not (null area))
		 (mapcar #'+ area
			 (list (- margin) (- margin) margin margin)))))
    (when (plusp thickness)
      (dolist (subpath (aligned-subpaths path thickness alignment))
	(if (= 1 (subpath-length subpath))
	    (map-dot-polygons function subpath half (clim3:cap line-style))
	    (dolist (dash (if (null dashes)
			      (list subpath)
			      (dash-subpath subpath dashes
					    (clim3:dash-phase line-style)
					    area)))
	      (map-line-polygons function dash half
				 (clim3:joint line-style)
				 (clim3:cap line-style))))))))

;;; Return the outline of a stroke along PATH.
(defun stroke-outline (path line-style &rest arguments &key alignment area)
  (declare (ignore alignment area))
  (let ((outline (make-outline)))
    (apply #'map-stroke-polygons
	   (lambda (polygon) (add-polygon outline polygon))
	   path line-style arguments)
    outline))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Containment.

(defun near-polygon-p (x y points distance)
  (loop for ((x1 . y1) . rest) on points
	for (x2 . y2) = (if (null rest) (first points) (first rest))
	  thereis (<= (distance-to-line x y x1 y1 x2 y2) distance)))

(defun subpath-polygon (subpath)
  (loop for i from 0 below (subpath-length subpath)
	collect (cons (subpath-x subpath i) (subpath-y subpath i))))

;;; Without LINE-STYLE, return true if the point X, Y is inside PATH or
;;; at most TOLERANCE away from the inside.  With LINE-STYLE, do the same
;;; for the stroke instead of for the inside.
(defun clim3:path-contains-p (path x y
			      &key line-style (tolerance 0) (rule :nonzero))
  (check-type tolerance (real 0))
  (check-type rule (member :nonzero :even-odd))
  (flet ((near-p (polygon)
	   (and (plusp tolerance)
		(near-polygon-p x y polygon tolerance))))
    (if (null line-style)
	(or (outline-contains-p (path-outline path) x y rule)
	    (some (lambda (subpath) (near-p (subpath-polygon subpath)))
		  (path-subpaths path)))
	(let ((reach (+ 1 tolerance)))
	  (map-stroke-polygons
	   (lambda (polygon)
	     (when (or (near-p polygon)
		       (outline-contains-p
			(add-polygon (make-outline) polygon) x y :nonzero))
	       (return-from clim3:path-contains-p t)))
	   path line-style
	   :area (list (- x reach) (- y reach) (+ x reach) (+ y reach)))
	  nil))))
