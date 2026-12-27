(cl:in-package #:clim3-rendering)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Outlines.
;;;
;;; An outline is a set of directed line segments that together form
;;; closed curves.  Horizontal segments do not influence what is
;;; inside the curves, and are not stored.
;;;
;;; Each segment is stored from top to bottom, as four consecutive
;;; elements of DATA: the horizontal and the vertical position of the
;;; top, and the horizontal and the vertical position of the bottom.
;;; The corresponding element of SIGNS is 1 if the segment is directed
;;; downward and -1 if it is directed upward.

(deftype coordinates () '(simple-array double-float (*)))

(deftype indices () '(simple-array fixnum (*)))

(defstruct (outline (:constructor make-outline ()) (:copier nil))
  (data (make-array 64 :element-type 'double-float) :type coordinates)
  (signs (make-array 16 :element-type 'fixnum) :type indices)
  (count 0 :type fixnum))

(defun grow (vector)
  (replace (make-array (* 2 (length vector))
		       :element-type (array-element-type vector))
	   vector))

(defun add-edge (outline x1 y1 x2 y2)
  (let ((x1 (coerce x1 'double-float))
	(y1 (coerce y1 'double-float))
	(x2 (coerce x2 'double-float))
	(y2 (coerce y2 'double-float))
	(count (outline-count outline)))
    (unless (= y1 y2)
      (when (= count (length (outline-signs outline)))
	(setf (outline-data outline) (grow (outline-data outline))
	      (outline-signs outline) (grow (outline-signs outline))))
      (setf (aref (outline-signs outline) count) (if (< y1 y2) 1 -1))
      (when (> y1 y2)
	(rotatef x1 x2)
	(rotatef y1 y2))
      (let ((data (outline-data outline))
	    (index (* 4 count)))
	(setf (aref data index) x1
	      (aref data (+ index 1)) y1
	      (aref data (+ index 2)) x2
	      (aref data (+ index 3)) y2))
      (setf (outline-count outline) (1+ count)))
    outline))

;;; POINTS is a list of points of the form (x . y).
(defun add-polygon (outline points)
  (loop for ((x1 . y1) . rest) on points
	for (x2 . y2) = (if (null rest) (first points) (first rest))
	do (add-edge outline x1 y1 x2 y2))
  outline)

;;; Return the left, the top, the right, and the bottom of OUTLINE.  They
;;; are all 0 if OUTLINE is empty.
(defun outline-extent (outline)
  (let ((data (outline-data outline))
	(end (* 4 (outline-count outline))))
    (if (zerop end)
	(values 0 0 0 0)
	(loop for i from 0 below end by 2
	      minimize (aref data i) into left
	      maximize (aref data i) into right
	      minimize (aref data (1+ i)) into top
	      maximize (aref data (1+ i)) into bottom
	      finally (return (values left top right bottom))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Accumulating the coverage of one row of pixels.
;;;
;;; The element of DELTAS for a column is the difference between the
;;; coverage of the pixel in that column and that of the pixel to the
;;; left of it.  A side of a covered area then only modifies the
;;; elements for the columns that it goes through.

;;; Account for the area to the right of a side that goes from X1 to X2
;;; while the vertical position changes by the absolute value of
;;; HEIGHT.  HEIGHT is negative if the area is to be subtracted.  The
;;; row is WIDTH pixels wide.  Return the index of the first and of the
;;; last column after which the coverage no longer changes.
(declaim (inline accumulate-side))
(defun accumulate-side (deltas width x1 x2 height)
  (declare (type coordinates deltas)
	   (type fixnum width)
	   (type double-float x1 x2 height))
  (let ((low (min x1 x2))
	(high (max x1 x2))
	(limit (coerce width 'double-float)))
    (declare (type double-float low high limit))
    (cond ((>= low limit)
	   (values width width))
	  ((<= high 0d0)
	   (incf (aref deltas 0) height)
	   (values 0 0))
	  (t
	   (let* ((slope (if (= low high) 0d0 (/ height (- high low))))
		  (left (max low 0d0))
		  (right (min high limit))
		  (first (truncate left))
		  (last (truncate right)))
	     (declare (type fixnum first last)
		      (type double-float slope left right))
	     (when (< low 0d0)
	       (incf (aref deltas 0) (* slope (- low))))
	     (if (or (= first last) (= low high))
		 (let* ((part (if (and (= left low) (= right high))
				  height
				  (* slope (- right left))))
			(rest (* part (- (* 0.5d0 (+ left right)) first))))
		   (incf (aref deltas first) (- part rest))
		   (incf (aref deltas (1+ first)) rest))
		 (loop for column of-type fixnum from first to last
		       for start of-type double-float
			 = (max left (coerce column 'double-float))
		       for end of-type double-float
			 = (min right (coerce (1+ column) 'double-float))
		       for part of-type double-float = (* slope (- end start))
		       for rest of-type double-float
			 = (* part (- (* 0.5d0 (+ start end)) column))
		       do (incf (aref deltas column) (- part rest))
			  (incf (aref deltas (1+ column)) rest)))
	     (values first (if (> high limit) width (min width (1+ last)))))))))

;;; Round a coverage to a multiple of 2^-30.  The errors of the
;;; arithmetic depend on the position of the outline, and without this,
;;; they could decide how a color that is halfway between two values of
;;; a pixel is rounded.
(declaim (inline without-noise))
(defun without-noise (coverage)
  (declare (type (double-float 0d0 1d0) coverage))
  (min 1d0 (* (scale-float 1d0 -30)
	      (round (* coverage (scale-float 1d0 30))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The sweep.
;;;
;;; Each row of pixels is divided into bands in such a way that inside
;;; a band, no edge starts or ends, and no edges cross.  From left to
;;; right, a band then consists of trapezoids that are either entirely
;;; inside or entirely outside, and the coverage is exact.

;;; When edges cross, a band is at least this high.  The error is a
;;; fraction of this value.
(defconstant +minimum-band-height+ (scale-float 1d0 -20))

;;; A row with more bands than this is divided into strips of equal height
;;; from there on, and the coverage of a strip is that along its center.
;;; The work for a row is then proportional to the number of its edges,
;;; and only outlines that many edges cross in are not exact.
;;;
;;; The error of the coverage of a pixel is then at most the horizontal
;;; distance that all edges together travel inside that pixel, divided by
;;; twice the number of strips in a row.  This is because the center of a
;;; strip is at most half a strip away from the other points in it.  There
;;; is no smaller limit that is the same for all outlines.
(defparameter *maximum-bands* 256)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +strips-per-row+ 128))

(defun order-of-edges (outline xend ystart yend)
  (let ((data (outline-data outline)))
    (sort (coerce (loop for edge of-type fixnum
			  from 0 below (outline-count outline)
			for i of-type fixnum = (* 4 edge)
			when (and (< (aref data (+ i 1)) yend)
				  (> (aref data (+ i 3)) ystart)
				  (or (< (aref data i) xend)
				      (< (aref data (+ i 2)) xend)))
			  collect edge)
		  'indices)
	  #'<
	  :key (lambda (edge) (aref data (1+ (* 4 edge)))))))

;;; Call FUNCTION for each row of pixels in the area from XSTART,
;;; YSTART inclusive to XEND, YEND exclusive that OUTLINE covers a part
;;; of.  The arguments are the vertical position of the row, a vector
;;; of double-floats between 0 and 1, and the horizontal positions of
;;; the first pixel that is covered and of the one after the last one.
;;; Element I of the vector is the covered fraction of the pixel at
;;; XSTART + I.  The vector is reused for the next row.
;;;
;;; RULE is :NONZERO or :EVEN-ODD.  It determines, given how many times
;;; the outline winds around a point, whether that point is inside.
;;;
;;; Return the amount of work, which is how many times an edge was looked
;;; at or moved.
(defun map-coverage (function outline xstart ystart xend yend
		     &key (rule :nonzero))
  (declare (type function function)
	   (type fixnum xstart ystart xend yend))
  (check-type rule (member :nonzero :even-odd))
  (when (or (>= xstart xend) (>= ystart yend)
	    (zerop (outline-count outline)))
    (return-from map-coverage 0))
  (let* ((work 0)
	 (data (outline-data outline))
	 (signs (outline-signs outline))
	 (order (order-of-edges outline xend ystart yend))
	 (next 0)
	 (edge-count (length order))
	 (active (make-array edge-count :element-type 'fixnum))
	 (active-count 0)
	 ;; The edges of the current band, from left to right, and
	 ;; their horizontal positions at the top and at the bottom.
	 (band (make-array edge-count :element-type 'fixnum))
	 (band-count 0)
	 (tops (make-array edge-count :element-type 'double-float))
	 (bottoms (make-array edge-count :element-type 'double-float))
	 (width (- xend xstart))
	 (origin (coerce xstart 'double-float))
	 (deltas (make-array (+ width 2) :element-type 'double-float
					 :initial-element 0d0))
	 (coverage (make-array width :element-type 'double-float))
	 (even-odd-p (eq rule :even-odd))
	 (left width)
	 (right 0))
    (declare (type coordinates data tops bottoms deltas coverage)
	     (type indices signs order active band)
	     (type fixnum next active-count band-count width left right work))
    (labels ((top (edge)
	       (declare (type fixnum edge))
	       (aref data (+ (* 4 edge) 1)))
	     (bottom (edge)
	       (declare (type fixnum edge))
	       (aref data (+ (* 4 edge) 3)))
	     (position-at (edge y)
	       (declare (type fixnum edge) (type double-float y))
	       (let* ((i (* 4 edge))
		      (x1 (aref data i))
		      (y1 (aref data (+ i 1)))
		      (x2 (aref data (+ i 2)))
		      (y2 (aref data (+ i 3))))
		 (cond ((<= y y1) x1)
		       ((>= y y2) x2)
		       (t (let ((x (+ x1 (* (- x2 x1)
					    (/ (- y y1) (- y2 y1))))))
			    (max (min x1 x2) (min (max x1 x2) x)))))))
	     (update-active-edges (row-top row-bottom)
	       (declare (type double-float row-top row-bottom))
	       (let ((kept 0)
		     (previous-next next))
		 (declare (type fixnum kept previous-next))
		 (dotimes (i active-count)
		   (let ((edge (aref active i)))
		     (when (> (bottom edge) row-top)
		       (setf (aref active kept) edge)
		       (incf kept))))
		 (loop while (and (< next edge-count)
				  (< (top (aref order next)) row-bottom))
		       do (setf (aref active kept) (aref order next))
			  (incf kept)
			  (incf next))
		 (setf active-count kept)
		 (when (and (> next previous-next) (> kept 32))
		   (sort-active-edges row-top))))
	     ;; The insertion sort below would be slow if many edges were
	     ;; far from their places.
	     (sort-active-edges (y)
	       (declare (type double-float y))
	       (incf work active-count)
	       (replace active
			(sort (subseq active 0 active-count) #'<
			      :key (lambda (edge) (position-at edge y)))))
	     ;; Return the bottom of the band that starts at Y, provided
	     ;; that no edges cross.
	     (band-bottom (y row-bottom)
	       (declare (type double-float y row-bottom))
	       (let ((result row-bottom))
		 (declare (type double-float result))
		 (dotimes (i active-count result)
		   (let* ((edge (aref active i))
			  (top (top edge))
			  (bottom (bottom edge)))
		     (cond ((> top y) (setf result (min result top)))
			   ((> bottom y)
			    (setf result (min result bottom))))))))
	     ;; An insertion sort, because the edges are almost always in
	     ;; the right order already.  ACTIVE gets the same order, for
	     ;; the next band.
	     (find-band-edges (y1 y2)
	       (declare (type double-float y1 y2))
	       (setf band-count 0)
	       (incf work active-count)
	       (dotimes (i active-count)
		 (let ((edge (aref active i)))
		   (when (and (<= (top edge) y1) (> (bottom edge) y1))
		     (let ((x1 (position-at edge y1))
			   (x2 (position-at edge y2))
			   (j band-count))
		       (declare (type fixnum j))
		       (loop while (and (plusp j)
					(or (> (aref tops (1- j)) x1)
					    (and (= (aref tops (1- j)) x1)
						 (> (aref bottoms (1- j))
						    x2))))
			     do (setf (aref band j) (aref band (1- j))
				      (aref tops j) (aref tops (1- j))
				      (aref bottoms j) (aref bottoms (1- j)))
				(decf j)
				(incf work))
		       (setf (aref band j) edge
			     (aref tops j) x1
			     (aref bottoms j) x2)
		       (incf band-count)))))
	       (let ((j 0))
		 (declare (type fixnum j))
		 (dotimes (i active-count)
		   (let ((edge (aref active i)))
		     (when (and (<= (top edge) y1) (> (bottom edge) y1))
		       (setf (aref active i) (aref band j))
		       (incf j))))))
	     ;; Return the vertical position of the first crossing, or Y2
	     ;; if there is none.  Edges that cross first are neighbors.
	     (first-crossing (y1 y2)
	       (declare (type double-float y1 y2))
	       (let ((result 1d0))
		 (declare (type double-float result))
		 (loop for i of-type fixnum from 1 below band-count
		       for bottom-gap of-type double-float
			 = (- (aref bottoms (1- i)) (aref bottoms i))
		       when (plusp bottom-gap)
			 do (let ((top-gap (- (aref tops i)
					      (aref tops (1- i)))))
			      (setf result
				    (min result
					 (/ top-gap
					    (+ top-gap bottom-gap))))))
		 (if (< result 1d0)
		     (min y2 (max (+ y1 (* result (- y2 y1)))
				  (+ y1 +minimum-band-height+)))
		     y2)))
	     (add-side (i height)
	       (declare (type fixnum i) (type double-float height))
	       (multiple-value-bind (first last)
		   (accumulate-side deltas width
				    (- (aref tops i) origin)
				    (- (aref bottoms i) origin)
				    height)
		 (declare (type fixnum first last))
		 (setf left (min left first)
		       right (max right last))))
	     (add-band (height)
	       (declare (type double-float height))
	       (let ((winding 0)
		     (inside-p nil))
		 (declare (type fixnum winding))
		 (dotimes (i band-count)
		   (incf winding (aref signs (aref band i)))
		   (let ((new-inside-p (if even-odd-p
					   (oddp winding)
					   (/= winding 0))))
		     (unless (eq inside-p new-inside-p)
		       (add-side i (if new-inside-p height (- height)))
		       (setf inside-p new-inside-p))))
		 ;; The edges to the right of the area are missing.
		 (when inside-p
		   (setf right width))))
	     (add-strips (y row-bottom)
	       (declare (type double-float y row-bottom))
	       (let* ((count (ceiling (* +strips-per-row+ (- row-bottom y))))
		      (height (/ (- row-bottom y) count)))
		 (declare (type (integer 1 #.+strips-per-row+) count))
		 (dotimes (i count)
		   (let ((center (+ y (* height (+ i 0.5d0)))))
		     (find-band-edges center center)
		     (add-band height)))))
	     (finish-row (row)
	       (declare (type fixnum row))
	       (when (< left right)
		 (let ((sum 0d0))
		   (declare (type double-float sum))
		   (loop for column of-type fixnum from left below right
			 do (incf sum (aref deltas column))
			    (setf (aref coverage column)
				  (without-noise
				   (max 0d0 (min 1d0 sum))))))
		 (funcall function row coverage
			  (+ xstart left) (+ xstart right)))
	       (when (< left width)
		 (fill deltas 0d0 :start left :end (min (+ (max left right) 2)
							(+ width 2))))
	       (setf left width
		     right 0)))
      (loop with row of-type fixnum = ystart
	    while (< row yend)
	    do (when (zerop active-count)
		 (when (= next edge-count)
		   (return))
		 (setf row (max row (floor (max (top (aref order next))
						(coerce ystart
							'double-float))))))
	       (let* ((y (coerce row 'double-float))
		      (row-bottom (+ y 1d0))
		      (bands-left *maximum-bands*))
		 (declare (type double-float y row-bottom)
			  (type fixnum bands-left))
		 (update-active-edges y row-bottom)
		 (loop while (and (< y row-bottom) (plusp bands-left))
		       do (decf bands-left)
			  (let ((y2 (band-bottom y row-bottom)))
			    (find-band-edges y y2)
			    (let ((crossing (first-crossing y y2)))
			      (when (< crossing y2)
				(setf y2 crossing)
				(dotimes (i band-count)
				  (setf (aref bottoms i)
					(position-at (aref band i) y2)))))
			    (add-band (- y2 y))
			    (setf y y2)))
		 (when (< y row-bottom)
		   (add-strips y row-bottom))
		 (finish-row row)
		 (incf row)))
      work)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Masks.
;;;
;;; Each of the functions below returns a mask and, as a second and a
;;; third value, the horizontal and the vertical position of its
;;; upper-left corner.

(defun outline-mask (outline left top right bottom rule)
  (let ((mask (make-array (list (- bottom top) (- right left))
			  :element-type 'double-float
			  :initial-element 0d0)))
    (map-coverage (lambda (row coverage start end)
		    (loop for column from start below end
			  do (setf (aref mask (- row top) (- column left))
				   (aref coverage (- column left)))))
		  outline left top right bottom :rule rule)
    (values mask left top)))

(defun render-outline (outline &key (rule :nonzero))
  (multiple-value-bind (left top right bottom) (outline-extent outline)
    (if (= left right)
	(values (make-array '(0 0) :element-type 'double-float) 0 0)
	(outline-mask outline (floor left) (floor top)
		      (ceiling right) (ceiling bottom) rule))))

(defun polygons-outline (polygons)
  (let ((outline (make-outline)))
    (dolist (polygon polygons outline)
      (add-polygon outline polygon))))

(defun render-polygons (polygons)
  (render-outline (polygons-outline polygons) :rule :even-odd))
