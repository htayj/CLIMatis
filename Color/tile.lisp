(cl:in-package #:clim3-color)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tile.  An ink that repeats an image horizontally and vertically.
;;;
;;; The upper-left corner of one of the copies is at HPOS, VPOS in the
;;; coordinate system of the zone that is painted, so the copies move
;;; together with the zone.  A tile has neither a color nor an opacity.

(defclass clim3:tile (clim3:ink)
  ((%pixels :initarg :pixels :reader clim3:pixels)
   (%hpos :initarg :hpos :reader tile-hpos)
   (%vpos :initarg :vpos :reader tile-vpos)))

;;; PIXELS is what the function IMAGE accepts, and it is copied.
(defun clim3:tile (pixels &key (hpos 0) (vpos 0))
  (check-type hpos integer)
  (check-type vpos integer)
  (let ((copy (copy-image-array pixels)))
    (when (zerop (array-total-size copy))
      (error "A tile must have at least one pixel."))
    (destructuring-bind (height width) (array-dimensions copy)
      (make-instance 'clim3:tile
	:pixels copy
	:hpos (mod hpos width)
	:vpos (mod vpos height)))))

(defmethod solid-ink-p ((ink clim3:tile))
  nil)

(defmethod ink-appearance ((ink clim3:tile))
  (list (clim3:pixels ink) (tile-hpos ink) (tile-vpos ink)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tiles that are scaled.

;;; Return the number of units after which a tile repeats itself, both
;;; horizontally and vertically.
(defun tile-period (tile)
  (destructuring-bind (height width) (array-dimensions (clim3:pixels tile))
    (values width height)))

;;; Return an image of a part of the plane that is covered with TILE.  The
;;; image has the size WIDTH, HEIGHT, each of its pixels is as large as STEP
;;; units, and its upper-left corner is at LEFT, TOP in the coordinate
;;; system of TILE.
(defgeneric tile-part (tile step left top width height))

;;; Like SCALING-WEIGHTS, for a source that repeats itself.  The first
;;; position is an integer that can be outside the source.
(defun repeating-weights (step start size)
  (let ((result (make-array size)))
    (dotimes (i size result)
      (let ((from (+ start (* i step))))
	(setf (aref result i)
	      (if (>= step 1)
		  (cons (floor from)
			(loop with end = (+ from step)
			      for position from (floor from) below end
			      collect (coerce
				       (/ (- (min end (1+ position))
					     (max from position))
					  step)
				       'double-float)))
		  (multiple-value-bind (position fraction)
		      (floor (- (+ from (/ step 2)) 1/2))
		    (list position
			  (coerce (- 1 fraction) 'double-float)
			  (coerce fraction 'double-float)))))))))

;;; Return weights for the positions from 0 on, and as a second value the
;;; positions of the source that these stand for.
(defun compact-weights (weights source-size)
  (let ((start (reduce #'min weights :key #'first))
	(end (loop for (position . rest) across weights
		   maximize (+ position (length rest)))))
    (values (map 'vector (lambda (element)
			   (cons (- (first element) start) (rest element)))
		 weights)
	    (loop for position from start below end
		  collect (mod position source-size)))))

(defmethod tile-part ((tile clim3:tile) step left top width height)
  (let ((pixels (clim3:pixels tile)))
    (multiple-value-bind (column-weights columns)
	(compact-weights (repeating-weights step left width)
			 (array-dimension pixels 1))
      (multiple-value-bind (row-weights rows)
	  (compact-weights (repeating-weights step top height)
			   (array-dimension pixels 0))
	(let ((source (make-array (list (length rows) (length columns))
				  :element-type '(unsigned-byte 32))))
	  (loop for row in rows
		for i from 0
		do (loop for column in columns
			 for j from 0
			 do (setf (aref source i j) (aref pixels row column))))
	  (resample source column-weights row-weights))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Hatches.

;;; A hatch knows its stripes, so that it is sharp at every scale.
(defclass clim3:hatch (clim3:tile)
  ((%kind :initarg :kind :reader kind)
   (%spacing :initarg :spacing :reader spacing)
   ;; The thickness along the axis that SPACING is measured along.
   (%stripe-size :initarg :stripe-size :reader stripe-size)
   (%stripe-ink :initarg :stripe-ink :reader stripe-ink)
   (%background :initarg :background :reader background)))

;;; Two hatches that have the same pixels at scale 1 can look different at
;;; some other scale.
(defmethod ink-appearance ((ink clim3:hatch))
  (list* (kind ink) (spacing ink) (stripe-size ink)
	 (ink-appearance (stripe-ink ink))
	 (when (background ink) (ink-appearance (background ink)))
	 (call-next-method)))

;;; Return the length of what is covered by the stripes that start at the
;;; multiples of SPACING, between 0 and X.
(defun covered-length (x spacing size)
  (multiple-value-bind (count rest) (floor x spacing)
    (+ (* count size) (min rest size))))

;;; Return the integral of COVERED-LENGTH from 0 to X.
(defun covered-area (x spacing size)
  (flet ((area (rest)
	   (if (<= rest size)
	       (/ (* rest rest) 2)
	       (+ (/ (* size size) 2) (* size (- rest size))))))
    (multiple-value-bind (count rest) (floor x spacing)
      (+ (* size spacing (/ (* count (1- count)) 2))
	 (* count (area spacing))
	 (* count size rest)
	 (area rest)))))

;;; Return the part that the stripes cover of a pixel that is as wide as
;;; STEP and starts at X.
(defun stripe-coverage (x step spacing size)
  (/ (- (covered-length (+ x step) spacing size)
	(covered-length x spacing size))
     step))

;;; The same for diagonal stripes, where X is the smallest sum of the
;;; coordinates of a point in the pixel.  The sum is between X and X + 2
;;; STEP, and the size of a stripe is measured along the same axis.
(defun diagonal-coverage (x step spacing size)
  (/ (+ (covered-area (+ x (* 2 step)) spacing size)
	(* -2 (covered-area (+ x step) spacing size))
	(covered-area x spacing size))
     (* step step)))

(defun hatch-shade (hatch coverage)
  (let* ((ink (stripe-ink hatch))
	 (background (background hatch))
	 (stripe (clim3:make-pixel
		  (clim3:color ink)
		  (max 0 (min 1 (* coverage (clim3:opacity ink)))))))
    (clim3:ink-argb (if (null background)
			stripe
			(compose-over stripe background)))))

;;; What a pixel looks like only depends on a single number: its row, its
;;; column, their sum, or their difference.
(defmethod tile-part ((tile clim3:hatch) step left top width height)
  (let* ((kind (kind tile))
	 (spacing (spacing tile))
	 (size (stripe-size tile))
	 (offset (if (eq kind :falling) (1- height) 0))
	 (start (ecase kind
		  (:horizontal top)
		  (:vertical left)
		  (:rising (+ left top))
		  (:falling (- left top step))))
	 (shades (make-array (+ width height) :element-type '(unsigned-byte 32)))
	 (pixels (make-array (list height width)
			     :element-type '(unsigned-byte 32))))
    (dotimes (i (+ width height))
      (let ((x (mod (+ start (* step (- i offset))) spacing)))
	(setf (aref shades i)
	      (hatch-shade tile
			   (if (member kind '(:rising :falling))
			       (diagonal-coverage x step spacing size)
			       (stripe-coverage x step spacing size))))))
    (dotimes (row height pixels)
      (dotimes (column width)
	(setf (aref pixels row column)
	      (aref shades (ecase kind
			     (:horizontal row)
			     (:vertical column)
			     (:rising (+ row column))
			     (:falling (+ offset (- column row))))))))))

;;; Return a tile with parallel stripes.  KIND is :HORIZONTAL, :VERTICAL,
;;; :RISING, or :FALLING.  SPACING is the distance from one stripe to
;;; the next one, horizontally for diagonal stripes.  Where there is no
;;; stripe, the ink BACKGROUND shows, or nothing if it is NIL.
(defun clim3:hatch (kind ink &key (spacing 8) (thickness 1) background)
  (check-type kind (member :horizontal :vertical :rising :falling))
  (check-type spacing (integer 2))
  (check-type thickness (real 0))
  (let* ((diagonal-p (member kind '(:rising :falling)))
	 (height (if (eq kind :vertical) 1 spacing))
	 (width (if (eq kind :horizontal) 1 spacing))
	 (hatch (make-instance 'clim3:hatch
		  :hpos 0
		  :vpos 0
		  :kind kind
		  :spacing spacing
		  :stripe-size (min spacing
				    (if diagonal-p
					(* thickness (sqrt 2))
					thickness))
		  :stripe-ink ink
		  :background background)))
    (setf (slot-value hatch '%pixels) (tile-part hatch 1 0 0 width height))
    hatch))
