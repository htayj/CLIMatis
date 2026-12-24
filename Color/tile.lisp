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

(defmethod ink-appearance ((ink clim3:tile))
  (list (clim3:pixels ink) (tile-hpos ink) (tile-vpos ink)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Hatches.

;;; Return the part of the pixel in column I of a row that is covered by
;;; the stripes that start at the multiples of SPACING.
(defun stripe-coverage (i spacing thickness)
  (max 0 (- (min (1+ i) thickness) (min i spacing))))

;;; The same for diagonal stripes, where I is the sum of the row and the
;;; column.  The sum of the coordinates of a point in the pixel is
;;; between I and I + 2, and THICKNESS is measured along the same axis.
(defun diagonal-coverage (i spacing thickness)
  (flet ((part-below (sum)
	   (let ((x (max 0 (min 2 (- sum i)))))
	     (if (<= x 1)
		 (/ (* x x) 2)
		 (- 1 (/ (expt (- 2 x) 2) 2))))))
    (loop for start in (list 0 spacing)
	  sum (- (part-below (+ start thickness)) (part-below start)))))

;;; Return a tile with parallel stripes.  KIND is :HORIZONTAL, :VERTICAL,
;;; :RISING, or :FALLING.  SPACING is the distance from one stripe to
;;; the next one, horizontally for diagonal stripes.  Where there is no
;;; stripe, the ink BACKGROUND shows, or nothing if it is NIL.
(defun clim3:hatch (kind ink &key (spacing 8) (thickness 1) background)
  (check-type kind (member :horizontal :vertical :rising :falling))
  (check-type spacing (integer 2))
  (check-type thickness (real 0))
  (let* ((diagonal-p (member kind '(:rising :falling)))
	 (thickness (min spacing
			 (if diagonal-p (* thickness (sqrt 2)) thickness)))
	 (color (clim3:color ink))
	 (shades (make-array spacing :element-type '(unsigned-byte 32)))
	 (height (if (eq kind :vertical) 1 spacing))
	 (width (if (eq kind :horizontal) 1 spacing))
	 (pixels (make-array (list height width)
			     :element-type '(unsigned-byte 32))))
    (dotimes (i spacing)
      (let* ((coverage (if diagonal-p
			   (diagonal-coverage i spacing thickness)
			   (stripe-coverage i spacing thickness)))
	     (stripe (clim3:make-pixel
		      color
		      (max 0 (min 1 (* coverage (clim3:opacity ink)))))))
	(setf (aref shades i)
	      (clim3:ink-argb (if (null background)
				  stripe
				  (compose-over stripe background))))))
    (dotimes (row height)
      (dotimes (column width)
	(setf (aref pixels row column)
	      (aref shades (mod (if (eq kind :falling)
				    (- column row 1)
				    (+ row column))
				spacing)))))
    (clim3:tile pixels)))
