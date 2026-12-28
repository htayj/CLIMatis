(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Moving pixels.
;;;
;;; When something is scrolled, most of its pixels are in the window already,
;;; at another place.  A MOVE copies the pixels of one area from where they
;;; were.  What is wrong after that is painted as always, and painting more
;;; than that is always right.
;;;
;;; A UNIT is a node that paints something, together with what is below it.
;;; The REPORTS are pairs of the node of a unit before and the one now, for
;;; everything that is different.  Either of them can be NIL.
;;;
;;; Consider a pixel in the area of the move.  What it gets is right if each
;;; unit that painted the pixel where it comes from does the same to this one
;;; now, in the same order.  That is so for a unit that has moved by the same
;;; distance, and for one that has stayed if it is even at both places.

;;; When this is false, all that is different is painted.  The pixels are the
;;; same, so this is for finding errors and for comparing times.
(defparameter *pixels-moved-p* t)

;;; Looking for a move takes time, and fewer pixels are not worth it.
(defparameter *smallest-move* 65536)

;;; The time for moving a pixel, divided by the time for painting one.
(defparameter *cost-of-moving* 1/3)

(defstruct (move (:copier nil))
  area dh dv
  ;; The region to paint after the move.
  damage)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which units have moved.

;;; Return true if a pixel in the area that OLD-PLACE begins with can be in the
;;; one of PLACE after it is moved.  What an application scrolls can be higher
;;; than a FIXNUM, but an area is always inside the window.
(defun keeps-pixels-p (old-place place dh dv)
  (flet ((near-p (distance old-end end)
	   (< (- old-end) distance end)))
    (and (near-p dh (third old-place) (third place))
	 (near-p dv (fourth old-place) (fourth place)))))

;;; Return how far the origin of a unit has moved, as a CONS of two integers,
;;; or NIL if it has not or if that is not an entire number of pixels.
(defun origin-distance (old new)
  (let* ((old-origin (nthcdr 4 (skeleton-place old)))
	 (origin (nthcdr 4 (skeleton-place new)))
	 (dh (- (first origin) (first old-origin)))
	 (dv (- (second origin) (second old-origin))))
    (if (and (integerp dh) (integerp dv)
	     (not (and (zerop dh) (zerop dv)))
	     (keeps-pixels-p (skeleton-place old) (skeleton-place new) dh dv))
	(cons dh dv)
	nil)))

;;; Return true if the zone of a unit paints the same as before, apart from
;;; where it is.
(defun same-but-moved-p (old new)
  (and (eq (skeleton-zone old) (skeleton-zone new))
       (eq (skeleton-kind old) (skeleton-kind new))
       (eq (skeleton-thin-p old) (skeleton-thin-p new))
       (= (skeleton-width old) (skeleton-width new))
       (= (skeleton-height old) (skeleton-height new))
       (= (skeleton-scale old) (skeleton-scale new))
       (= (skeleton-child-scale old) (skeleton-child-scale new))
       (equal (skeleton-appearance old) (skeleton-appearance new))))

(defun place-shifted-p (old-place place dh dv)
  (if (or (null old-place) (null place))
      (eq old-place place)
      (loop for old in old-place
	    for new in place
	    for shift in (list dh dv dh dv dh dv 0 dh dv dh dv)
	    always (= new (+ old shift)))))

;;; Zones are asked with the variables that they are painted with.
(defun independence-in-place (skeleton)
  (in-place-of (skeleton)
    (clim3-paint:known-independence (skeleton-zone skeleton))))

(defun even-part-in-place (skeleton)
  (in-place-of (skeleton)
    (clim3-paint:known-even-part (skeleton-zone skeleton))))

;;; Return true if all of a unit has moved, together with its edges.
(defun entirely-moved-p (old new dh dv)
  (and (place-shifted-p (skeleton-place old) (skeleton-place new) dh dv)
       (same-but-moved-p old new)
       (ecase (skeleton-kind new)
	 (:transparent t)
	 (:known (or (null (skeleton-place new))
		     (not (null (independence-in-place new)))))
	 (:unknown nil))
       (let ((old-children (skeleton-children old))
	     (new-children (skeleton-children new)))
	 (and (= (length old-children) (length new-children))
	      (every (lambda (old new) (entirely-moved-p old new dh dv))
		     old-children new-children)))))

;;; Return true if the part of the unit that is not hidden by the edges of the
;;; zones around it has the center of a pixel.  Otherwise what the unit paints
;;; can get pixels that depend on those edges.
(defun has-center-p (skeleton)
  (destructuring-bind (hstart vstart hend vend) (nthcdr 7 (skeleton-place skeleton))
    (and (/= (edge hstart) (edge hend))
	 (/= (edge vstart) (edge vend)))))

;;; Return true if a unit has moved and is cut in another way.  This is so for
;;; the rows at the edges of what is scrolled.
(defun moved-below-edges-p (old new)
  (and (eq (skeleton-kind new) :known)
       (>= (seventh (skeleton-place new)) 1)
       (null (skeleton-children old))
       (null (skeleton-children new))
       (same-but-moved-p old new)
       (has-center-p old)
       (has-center-p new)
       (eq (independence-in-place new) :clipped)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Areas.  The place of a node can also be given to these functions, because it
;;; begins with the area that the node paints.

(defun shift-area (area dh dv)
  (declare (type fixnum dh dv))
  (with-edges ((hstart vstart hend vend) area)
    (list (+ hstart dh) (+ vstart dv) (+ hend dh) (+ vend dv))))

(defun common-area (area1 area2)
  (with-edges ((hstart1 vstart1 hend1 vend1) area1)
    (with-edges ((hstart2 vstart2 hend2 vend2) area2)
      (list (max hstart1 hstart2) (max vstart1 vstart2)
	    (min hend1 hend2) (min vend1 vend2)))))

(defun common-area-p (area1 area2)
  (with-edges ((hstart1 vstart1 hend1 vend1) area1)
    (with-edges ((hstart2 vstart2 hend2 vend2) area2)
      (and (< (max hstart1 hstart2) (min hend1 hend2))
	   (< (max vstart1 vstart2) (min vend1 vend2))))))

(defun area-inside-p (area1 area2)
  (with-edges ((hstart1 vstart1 hend1 vend1) area1)
    (with-edges ((hstart2 vstart2 hend2 vend2) area2)
      (and (<= hstart2 hstart1) (<= vstart2 vstart1)
	   (<= hend1 hend2) (<= vend1 vend2)))))

;;; Call FUNCTION with areas that together are what HOLE leaves of AREA.
(defun map-over-rest (function area hole)
  (with-edges ((hstart vstart hend vend) area)
    (cond ((area-inside-p area hole)
	   nil)
	  ((not (common-area-p area hole))
	   (funcall function (list hstart vstart hend vend)))
	  (t
	   (with-edges ((hole-hstart hole-vstart hole-hend hole-vend)
			(common-area area hole))
	     (funcall function (list hstart vstart hend hole-vstart))
	     (funcall function (list hstart hole-vend hend vend))
	     (funcall function (list hstart hole-vstart hole-hstart hole-vend))
	     (funcall function (list hole-hend hole-vstart hend hole-vend)))))))

(defparameter *no-area* '(0 0 0 0))

(defun region-size (region)
  (reduce #'+ region :key #'area-size))

;;; Return a single area if it is not larger than the areas in REGION together.
;;; Each area takes a traversal of the zones.
(defun simplify-region (region)
  (if (null (rest region))
      region
      (let ((all (reduce #'join-areas region)))
	(if (<= (area-size all) (region-size region))
	    (list all)
	    region))))

;;; Return the pixels of the unit SKELETON to which it does the same.  Below
;;; the scale 1, what is thinner than a pixel can get one that is outside.
(defun even-area (skeleton)
  (let ((zone (skeleton-zone skeleton))
	(part (if (and (eq (skeleton-kind skeleton) :known)
		       (null (skeleton-children skeleton)))
		  (even-part-in-place skeleton)
		  nil)))
    (destructuring-bind (hpos vpos scale) (subseq (skeleton-place skeleton) 4 7)
      (cond ((null part)
	     *no-area*)
	    ((equal part (clim3-paint:entire-part zone))
	     (painted-area skeleton))
	    ((< scale 1)
	     *no-area*)
	    (t
	     (destructuring-bind (left top right bottom) part
	       (common-area (list (edge (+ hpos (* scale left)))
				  (edge (+ vpos (* scale top)))
				  (edge (+ hpos (* scale right)))
				  (edge (+ vpos (* scale bottom))))
			    (painted-area skeleton))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding a move.

;;; Return the distance by which a unit has moved, or NIL.
(defun unit-distance (old new)
  (if (or (null old) (null new))
      nil
      (let ((distance (origin-distance old new)))
	(if (and (not (null distance))
		 (or (moved-below-edges-p old new)
		     (entirely-moved-p old new (car distance) (cdr distance))))
	    distance
	    nil))))

;;; Return how many of the pixels of a unit are in the window already.
(defun kept-pixel-count (old new distance)
  (let ((area (common-area (shift-area (skeleton-place old)
				       (car distance) (cdr distance))
			   (skeleton-place new))))
    (if (area-empty-p area) 0 (area-size area))))

;;; Return a list of the distance of each report, and the distance that saves
;;; the most, or NIL as the second value if none is worth anything.
(defun find-distances (reports)
  (let* ((counts (make-hash-table :test #'equal))
	 (distances
	   (loop for (old . new) in reports
		 collect (let ((distance (unit-distance old new)))
			   (unless (null distance)
			     (incf (gethash distance counts 0)
				   (kept-pixel-count old new distance)))
			   distance)))
	 (best nil)
	 (best-count 0))
    (loop for distance being the hash-keys of counts using (hash-value count)
	  do (when (> count best-count)
	       (setf best distance
		     best-count count)))
    (values distances
	    (if (>= best-count *smallest-move*) best nil))))

;;; Return a table that has each node in REPORTS as a key.
(defun reported-nodes (reports)
  (let ((table (make-hash-table :test #'eq :size (* 2 (length reports)))))
    (loop for (old . new) in reports
	  do (setf (gethash old table) t
		   (gethash new table) t))
    table))

;;; Return a list that is parallel to REPORTS and has true for each unit that
;;; has moved by DISTANCE.  If a unit has another order among the others, then
;;; there is a second report for that, and it is painted.
(defun find-moved-units (distances distance)
  (loop for other in distances
	collect (equal other distance)))

;;; Return the area that gets its pixels from elsewhere.
(defun area-of-move (reports moved dh dv)
  (let ((from nil)
	(to nil))
    (flet ((join (area1 area2)
	     (if (null area1) area2 (join-areas area1 area2))))
      (loop for (old . new) in reports
	    for moved-p in moved
	    do (when moved-p
		 (setf from (join from (skeleton-place old))
		       to (join to (skeleton-place new))))))
    (common-area to (shift-area from dh dv))))

;;; Call FUNCTION with areas that contain every pixel that is wrong after the
;;; move because of a unit that is different.
(defun map-over-damage-of-report (function old new moved-p area dh dv)
  (let ((before (if (null old) *no-area* (skeleton-place old)))
	(now (if (null new) *no-area* (skeleton-place new))))
    (map-over-rest function before area)
    (map-over-rest function now area)
    (let ((copied (common-area (shift-area before dh dv) area))
	  (wanted (common-area now area)))
      (cond ((not moved-p)
	     (funcall function copied)
	     (funcall function wanted))
	    ((not (equal copied wanted))
	     (map-over-rest function copied wanted)
	     (map-over-rest function wanted copied))))))

;;; The same because of a unit that is where it was.
(defun map-over-damage-of-still-unit (function skeleton area dh dv)
  (let* ((now (painted-area skeleton))
	 (even (even-area skeleton))
	 (hole (common-area even (shift-area even dh dv))))
    (flet ((note (part)
	     (map-over-rest function (common-area part area) hole)))
      (note now)
      (note (shift-area now dh dv)))))

;;; Call FUNCTION with each unit in SKELETON that has pixels in AREA.
(defun map-over-units-in-area (function skeleton area)
  (when (and (not (null (skeleton-place skeleton)))
	     (common-area-p (skeleton-place skeleton) area))
    (if (eq (skeleton-kind skeleton) :transparent)
	(dolist (child (skeleton-children skeleton))
	  (map-over-units-in-area function child area))
	(funcall function skeleton))))

;;; Return what is to be painted after a move.
(defun damage-of-move (reports moved table skeleton area dh dv)
  (let ((region '()))
    (flet ((note (part)
	     (setf region (add-area part region))))
      (loop for (old . new) in reports
	    for moved-p in moved
	    do (map-over-damage-of-report #'note old new moved-p area dh dv))
      (map-over-units-in-area
       (lambda (unit)
	 (unless (gethash unit table)
	   (map-over-damage-of-still-unit #'note unit area dh dv)))
       skeleton
       (join-areas area (shift-area area (- dh) (- dv)))))
    (simplify-region region)))

;;; Return a move that saves time, or NIL.  SKELETON is what the window is going
;;; to look like, and SIZE is the number of pixels to paint without a move.
(defun find-move (reports skeleton size)
  (if (or (not *pixels-moved-p*) (< size *smallest-move*))
      nil
      (multiple-value-bind (distances distance) (find-distances reports)
	(if (null distance)
	    nil
	    (destructuring-bind (dh . dv) distance
	      (let* ((table (reported-nodes reports))
		     (moved (find-moved-units distances distance))
		     (area (area-of-move reports moved dh dv))
		     (damage (if (area-empty-p area)
				 '()
				 (damage-of-move reports moved table skeleton
						 area dh dv))))
		(cond ((and (not (area-empty-p area))
			    (< (+ (region-size damage)
				  (* *cost-of-moving* (area-size area)))
			       size))
		       (make-move :area area :dh dh :dv dv :damage damage))
		      (t
		       (count-work counters-moves-rejected)
		       nil))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Making a move.

;;; The rows are copied in such an order that none is overwritten before it is
;;; copied.  REPLACE takes care of the pixels in a row.
(defun copy-rows (vector width hstart vstart hend vend dh dv)
  (declare (type pixel-vector vector)
	   (type (unsigned-byte 31) width hstart vstart hend vend)
	   (type (signed-byte 32) dh dv))
  (flet ((copy (row)
	   (declare (type (unsigned-byte 31) row))
	   (let ((to (* row width))
		 (from (* (- row dv) width)))
	     (replace vector vector
		      :start1 (+ to hstart) :end1 (+ to hend)
		      :start2 (+ from (- hstart dh)) :end2 (+ from (- hend dh))))))
    (if (plusp dv)
	(loop for row from (1- vend) downto vstart
	      do (copy row))
	(loop for row from vstart below vend
	      do (copy row)))))

(defun move-pixels (pixel-array move)
  (destructuring-bind (hstart vstart hend vend) (move-area move)
    (count-work counters-pixels-moved (area-size (move-area move)))
    (copy-rows (clim3-runtime:storage-vector pixel-array)
	       (array-dimension pixel-array 1)
	       hstart vstart hend vend (move-dh move) (move-dv move))))
