(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Regions.
;;;
;;; A region is an immutable set of disjoint horizontal bands, from
;;; top to bottom.  The sides of a band come in pairs, from left to
;;; right.  Each pair bounds a rectangle, or, for sloping sides, a
;;; trapezoid.  Top and left are included, bottom and right are not.
;;;
;;; A side is a pair (slope . intercept).  Keep both rational so that
;;; a side cut in two is still the same side, even at a crossing.

(defclass clim3:region ()
  ((%bands :initarg :bands :reader bands)))

(defstruct (band (:constructor make-band (top bottom sides)) (:copier nil))
  top bottom sides)

(defun side-at (side y)
  (+ (* (car side) y) (cdr side)))

(defun clim3:empty-region ()
  (make-instance 'clim3:region :bands '()))

(defun clim3:rectangle-region (x1 y1 x2 y2)
  (let ((x1 (rational x1)) (x2 (rational x2))
	(y1 (rational y1)) (y2 (rational y2)))
    (if (or (= x1 x2) (= y1 y2))
	(clim3:empty-region)
	(make-instance 'clim3:region
	  :bands (list (make-band (min y1 y2) (max y1 y2)
				  (list (cons 0 (min x1 x2))
					(cons 0 (max x1 x2)))))))))

(defun clim3:region-empty-p (region)
  (null (bands region)))

(defun clim3:region-contains-p (region x y)
  (let ((x (rational x)) (y (rational y)))
    (loop for band in (bands region)
	  while (<= (band-top band) y)
	  when (< y (band-bottom band))
	    return (loop for (left right) on (band-sides band) by #'cddr
			 while (<= (side-at left y) x)
			 thereis (< x (side-at right y))))))

(defun clim3:region-bounds (region)
  (if (clim3:region-empty-p region)
      (values 0 0 0 0)
      (loop for band in (bands region)
	    for top = (band-top band)
	    for bottom = (band-bottom band)
	    for left = (first (band-sides band))
	    for right = (first (last (band-sides band)))
	    minimize (min (side-at left top) (side-at left bottom)) into x1
	    maximize (max (side-at right top) (side-at right bottom)) into x2
	    finally (return (values x1 (band-top (first (bands region)))
				    x2 bottom)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Sweep the directed edges of one outline or of two regions.

(defstruct (region-edge (:constructor make-region-edge
			    (top bottom side sign &optional second-p))
			(:copier nil))
  top bottom side sign second-p)

(defun segment-edge (x1 y1 x2 y2 sign)
  (let ((slope (/ (- x2 x1) (- y2 y1))))
    (make-region-edge (min y1 y2) (max y1 y2)
		      (cons slope (- x1 (* slope y1))) sign)))

;;; At the top of a band, order coincident endpoints by where the
;;; edges go next.  Only neighbors can be the first to cross.
(defun order-edges (edges top)
  (sort edges (lambda (a b)
		(let ((x1 (side-at a top)) (x2 (side-at b top)))
		  (or (< x1 x2) (and (= x1 x2) (< (car a) (car b))))))
	:key #'region-edge-side))

(defun next-band-bottom (edges next-edge)
  (let ((bottom (reduce #'min edges :key #'region-edge-bottom)))
    (when next-edge
      (setf bottom (min bottom (region-edge-top next-edge))))
    (loop for (left right) on edges
	  while right
	  do (let ((a (region-edge-side left)) (b (region-edge-side right)))
	       (when (> (car a) (car b))
		 (setf bottom (min bottom (/ (- (cdr b) (cdr a))
					     (- (car a) (car b))))))))
    bottom))

;;; Apply all the changes at the same side together.  For instance,
;;; where two rectangles meet, their union has no side.
(defun sides-of-band (edges operation)
  (let ((a 0) (b 0) (inside-p nil) (sides '()))
    (loop while edges
	  do (let ((side (region-edge-side (first edges))))
	       (loop while (and edges (equal side (region-edge-side (first edges))))
		     do (let ((edge (pop edges)))
			  (if (region-edge-second-p edge)
			      (incf b (region-edge-sign edge))
			      (incf a (region-edge-sign edge)))))
	       (let ((new (ecase operation
			    (:nonzero (/= a 0))
			    (:even-odd (oddp a))
			    (:union (or (/= a 0) (/= b 0)))
			    (:intersection (and (/= a 0) (/= b 0)))
			    (:difference (and (/= a 0) (= b 0))))))
		 (unless (eq new inside-p)
		   (push side sides)
		   (setf inside-p new)))))
    (nreverse sides)))

(defun sweep-region (edges operation)
  (let ((pending (sort edges #'< :key #'region-edge-top))
	(active '()) (bands '()) (top nil))
    (loop while (or active pending)
	  do (when (null active)
	       (setf top (region-edge-top (first pending))))
	     (loop while (and pending (= (region-edge-top (first pending)) top))
		   do (push (pop pending) active))
	     (setf active (order-edges active top))
	     (let ((bottom (next-band-bottom active (first pending)))
		   (sides (sides-of-band active operation)))
	       (when sides
		 (if (and bands (= top (band-bottom (first bands)))
			  (equal sides (band-sides (first bands))))
		     (setf (band-bottom (first bands)) bottom)
		     (push (make-band top bottom sides) bands)))
	       (setf active (delete bottom active :key #'region-edge-bottom :test #'=)
		     top bottom)))
    (make-instance 'clim3:region :bands (nreverse bands))))

(defun region-edges (region second-p)
  (loop for band in (bands region)
	append (loop for side in (band-sides band)
		     for sign = 1 then (- sign)
		     collect (make-region-edge (band-top band) (band-bottom band)
					       side sign second-p))))

(defun combine-regions (a b operation)
  (sweep-region (nconc (region-edges a nil) (region-edges b t)) operation))

(defun clim3:region-union (a b)
  (combine-regions a b :union))

(defun clim3:region-intersection (a b)
  (combine-regions a b :intersection))

(defun clim3:region-difference (a b)
  (combine-regions a b :difference))

(defun clim3:path-region (path &key (rule :nonzero) line-style)
  (check-type rule (member :nonzero :even-odd))
  (let ((edges '()))
    (map-edges (lambda (x1 y1 x2 y2 sign)
		 (push (segment-edge (rational x1) (rational y1)
				     (rational x2) (rational y2) sign)
		       edges))
	       (if line-style (stroke-outline path line-style) (path-outline path)))
    (sweep-region edges (if line-style :nonzero rule))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Transformations, masks and pointer positions.

(defun map-region-trapezoids (function region)
  (loop for band in (bands region)
	for top = (band-top band)
	for bottom = (band-bottom band)
	do (loop for (left right) on (band-sides band) by #'cddr
		 do (funcall function top bottom
			     (side-at left top) (side-at left bottom)
			     (side-at right top) (side-at right bottom)))))

;;; After a transformation, even the horizontal edges can contribute.
;;; Transform all four exactly so that neighboring trapezoids still fit.
(defun clim3:transform-region (transformation region)
  (destructuring-bind (a b c d e f) (mapcar #'rational (coefficients transformation))
    (let ((edges '()))
      (flet ((point (x y)
	       (cons (+ (* a x) (* c y) e) (+ (* b x) (* d y) f)))
	     (edge (p q)
	       (unless (= (cdr p) (cdr q))
		 (push (segment-edge (car p) (cdr p) (car q) (cdr q)
				     (if (< (cdr p) (cdr q)) 1 -1))
		       edges))))
	(map-region-trapezoids
	 (lambda (top bottom xtl xbl xtr xbr)
	   (let ((tl (point xtl top)) (bl (point xbl bottom))
		 (tr (point xtr top)) (br (point xbr bottom)))
	     (edge tl tr) (edge tr br) (edge br bl) (edge bl tl)))
	 region))
      (sweep-region edges :nonzero))))

;;; Return an array for MASKED or PAINT-MASK, and the position of its
;;; upper-left corner.  Translate before converting to double floats.
(defun clim3:region-mask (region)
  (multiple-value-bind (x1 y1 x2 y2) (clim3:region-bounds region)
    (let ((left (floor x1)) (top (floor y1)) (outline (make-outline)))
      (map-region-trapezoids
       (lambda (yt yb xtl xbl xtr xbr)
	 (add-edge outline (- xtl left) (- yt top) (- xbl left) (- yb top))
	 (add-edge outline (- xbr left) (- yb top) (- xtr left) (- yt top)))
       region)
      (values (outline-mask outline 0 0 (- (ceiling x2) left) (- (ceiling y2) top)
			    :nonzero)
	      left top))))

;;; Return an INSIDE-P function for a VISIT whose origin is at LEFT, TOP.
(defun clim3:region-hit-test (region &optional (left 0) (top 0))
  (let ((x (+ (rational left) 1/2)) (y (+ (rational top) 1/2)))
    (lambda (hpos vpos)
      (clim3:region-contains-p region (+ x (rational hpos)) (+ y (rational vpos))))))
