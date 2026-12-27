(cl:in-package #:clim3-graphics)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Figures.
;;;
;;; A figure is a zone that shows a path, either its inside or a stroke
;;; along it.
;;;
;;; The coordinates of a path that is given to a figure are those of the
;;; parent.  The figure is as large as its ink, and its position is such
;;; that the ink is where the coordinates say, provided that the parent
;;; does not move its children, which is the case for BBOARD.  A dashed
;;; rectangle is as large as the rectangle, even if no dash reaches one of
;;; the sides.
;;;
;;; Instead of a path, a figure can have a function.  The figure is then
;;; elastic, and the function is called with a width and a height in
;;; order to obtain a path in the coordinate system of the figure.

(defclass clim3:figure (clim3:monochrome)
  (;; A path in the coordinate system of the zone, or a function.
   (%path :initarg :path :reader path)
   (%filled-p :initarg :filled :reader filled-p)
   (%rule :initarg :rule :reader rule)
   (%line-style :initarg :line-style :reader line-style)
   ;; How far from the ink the pointer can be and still be inside.
   (%tolerance :initarg :tolerance :reader tolerance)
   ;; True if the pointer is inside when it is on the ink, and the client
   ;; has not given a function that says something else.
   (%ink-inside-p :initform nil :accessor ink-inside-p))
  (:default-initargs :ink clim3:+black+
		     :filled t
		     :rule :nonzero
		     :line-style clim3-rendering:*default-line-style*
		     :tolerance nil))

(defmethod clim3-ext:slot-roles append ((zone clim3:figure))
  '((%ink-inside-p :derived)))

(defparameter *stroke-tolerance* 3)

;;; Ink that covers a smaller part of a pixel than this is not visible.
;;; It comes from rounding.
(defparameter *negligible* 1/1000)

;;; Return the smallest rectangle between pixels that contains the ink of
;;; a figure, as four values.
(defun ink-bounds (path filled-p line-style)
  (multiple-value-bind (left top right bottom)
      (if filled-p
	  (clim3:path-bounds path)
	  (clim3-rendering:outline-extent
	   (clim3-rendering:stroke-outline
	    path line-style
	    :alignment clim3-rendering:*line-alignment*)))
    (let ((left (floor (+ left *negligible*)))
	  (top (floor (+ top *negligible*))))
      (values left top
	      (max left (ceiling (- right *negligible*)))
	      (max top (ceiling (- bottom *negligible*)))))))

;;; Give ZONE the size and the position of its ink, or those given by
;;; BOUNDS, a list of integers, if it is not NIL.  A zone that the
;;; pointer can enter has a margin, because the pointer is never inside a
;;; zone when it is outside the rectangle of that zone.
(defun fit-to-ink (zone bounds)
  (multiple-value-bind (left top right bottom)
      (if (null bounds)
	  (ink-bounds (path zone) (filled-p zone) (line-style zone))
	  (values-list bounds))
    (let* ((margin (if (typep zone 'clim3:visit)
		       (ceiling (tolerance zone))
		       0))
	   (hpos (- left margin))
	   (vpos (- top margin))
	   (width (+ (- right left) (* 2 margin)))
	   (height (+ (- bottom top) (* 2 margin))))
      (setf (slot-value zone '%path)
	    (clim3:transform-path (clim3:translation (- hpos) (- vpos))
				  (path zone)))
      (setf (clim3:hpos zone) hpos
	    (clim3:vpos zone) vpos
	    (clim3:hsprawl zone) (clim3-sprawl:sprawl width width width)
	    (clim3:vsprawl zone) (clim3-sprawl:sprawl height height height)))))

(defmethod initialize-instance :after
    ((zone clim3:figure) &key path bounds (inside-p nil inside-p-p))
  (declare (ignore inside-p))
  (check-type path (or clim3:path function))
  (when (null (tolerance zone))
    (setf (slot-value zone '%tolerance)
	  (if (filled-p zone) 0 *stroke-tolerance*)))
  (if (functionp path)
      (setf (clim3:hsprawl zone) (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl zone) (clim3-sprawl:sprawl 0 0 nil))
      (fit-to-ink zone bounds))
  (when (and (typep zone 'clim3:visit) (not inside-p-p))
    (setf (ink-inside-p zone) t)
    (let-in-ink zone)))

;;; Let the pointer be inside ZONE when it is on the ink.
(defun let-in-ink (zone)
  (reinitialize-instance
   zone :inside-p (lambda (hpos vpos)
		    (clim3:figure-contains-p zone hpos vpos))))

;;; The function of the new zone is about the path of the new zone.
(defmethod clim3-ext:take-over ((old clim3:figure) new)
  (setf (ink-inside-p old) (ink-inside-p new))
  (when (ink-inside-p old)
    (let-in-ink old)))

(defun current-path (zone)
  (let ((path (path zone)))
    (if (functionp path)
	(funcall path (clim3:width zone) (clim3:height zone))
	path)))

;;; Return true if the pixel at HPOS, VPOS in the coordinate system of
;;; ZONE, which is a figure, is on the ink or near it.
(defun clim3:figure-contains-p (zone hpos vpos)
  (clim3:path-contains-p (current-path zone) (+ hpos 1/2) (+ vpos 1/2)
			 :line-style (if (filled-p zone) nil (line-style zone))
			 :tolerance (tolerance zone)
			 :rule (rule zone)))

;;; If the path is a function, then it must return the same path whenever
;;; it is given the same size.
(defmethod clim3-ext:appearance ((zone clim3:figure))
  (list* (path zone) (filled-p zone) (rule zone)
	 (if (filled-p zone)
	     nil
	     (clim3-ext:line-style-components (line-style zone)))
	 clim3-rendering:*line-alignment*
	 (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone clim3:figure))
  t)

(defmethod clim3-ext:paint ((zone clim3:figure))
  (if (filled-p zone)
      (clim3:fill-path (current-path zone) (clim3:ink zone) :rule (rule zone))
      (clim3:stroke-path (current-path zone) (clim3:ink zone)
			 (line-style zone))))

(defun clim3:figure (path &rest arguments
		     &key ink filled rule line-style tolerance)
  (declare (ignore ink filled rule line-style tolerance))
  (apply #'make-instance 'clim3:figure :path path arguments))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Lines and polygons.

(defun clim3:line (x1 y1 x2 y2 &rest arguments &key ink line-style tolerance)
  (declare (ignore ink line-style tolerance))
  (apply #'clim3:figure (clim3:line-path x1 y1 x2 y2) :filled nil arguments))

;;; Each element of POINTS is a CONS of a horizontal and a vertical
;;; position.
(defun clim3:polyline (points &rest arguments &key ink line-style tolerance)
  (declare (ignore ink line-style tolerance))
  (apply #'clim3:figure (clim3:polyline-path points) :filled nil arguments))

(defun clim3:polygon (points &rest arguments
		      &key ink filled rule line-style tolerance)
  (declare (ignore ink filled rule line-style tolerance))
  (apply #'clim3:figure (clim3:polygon-path points) arguments))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Rectangles and ellipses.
;;;
;;; When they are not filled, all of the stroke is inside the bounds.

;;; Return a path the inside of which is a stroke along PATH.
(defun stroke-path (path line-style)
  (let ((polygons '()))
    (clim3-rendering:map-stroke-polygons
     (lambda (polygon) (push polygon polygons))
     path line-style)
    (clim3-rendering:polygons-path polygons)))

;;; Return a path that covers the points inside a rectangle that are at
;;; most THICKNESS away from its sides, with the even-odd rule.
(defun rectangle-ring (left top right bottom radius thickness)
  (let ((outer (clim3:rectangle-path left top right bottom :radius radius)))
    (if (< (* 2 thickness) (min (- right left) (- bottom top)))
	(clim3:combine-paths
	 outer
	 (clim3:rectangle-path (+ left thickness) (+ top thickness)
			       (- right thickness) (- bottom thickness)
			       :radius (max 0 (- radius thickness))))
	outer)))

;;; Return a path that covers dashes along the sides of a rectangle.
;;; Square caps on round corners can reach beyond the rectangle; the zone
;;; clips them.
(defun rectangle-dashes (left top right bottom radius line-style)
  (let* ((width (- right left))
	 (height (- bottom top))
	 (thickness (min (clim3:thickness line-style) (/ width 2) (/ height 2)))
	 (half (/ thickness 2)))
    (stroke-path (clim3:rectangle-path (+ left half) (+ top half)
				       (- right half) (- bottom half)
				       :radius (max 0 (- radius half)))
		 (clim3:line-style :thickness thickness
				   :dashes (clim3:dashes line-style)
				   :dash-phase (clim3:dash-phase line-style)
				   :joint (clim3:joint line-style)
				   :cap (clim3:cap line-style)))))

;;; If X2 and Y2 are both NIL, then the rectangle is elastic, and it
;;; fills its zone.
(defun clim3:rectangle (x1 y1 x2 y2
			&key (ink clim3:+black+) (filled t) (radius 0)
			  (tolerance (if filled 0 *stroke-tolerance*))
			  (line-style clim3-rendering:*default-line-style*))
  (let ((dashed-p (and (not filled) (not (null (clim3:dashes line-style))))))
    (flet ((path (x1 y1 x2 y2)
	     (let ((left (min x1 x2)) (top (min y1 y2))
		   (right (max x1 x2)) (bottom (max y1 y2)))
	       (cond (filled
		      (clim3:rectangle-path left top right bottom
					    :radius radius))
		     (dashed-p
		      (rectangle-dashes left top right bottom
					radius line-style))
		     (t
		      (rectangle-ring left top right bottom
				      radius (clim3:thickness line-style)))))))
      (make-instance 'clim3:figure
	:path (if (and (null x2) (null y2))
		  (lambda (width height) (path 0 0 width height))
		  (path x1 y1 x2 y2))
	;; Dashes do not always reach all of the sides.
	:bounds (if (and dashed-p (not (null x2)))
		    (multiple-value-list
		     (ink-bounds (clim3:rectangle-path x1 y1 x2 y2)
				 t line-style))
		    nil)
	:ink ink
	:rule (if dashed-p :nonzero :even-odd)
	:tolerance tolerance))))

(defun clim3:ellipse (cx cy rx ry
		      &key (ink clim3:+black+) (filled t)
			(tolerance (if filled 0 *stroke-tolerance*))
			(line-style clim3-rendering:*default-line-style*))
  (let* ((half (/ (clim3:thickness line-style) 2))
	 (stroke-p (and (not filled) (< half (min rx ry)))))
    (clim3:figure (if stroke-p
		      (clim3:ellipse-path cx cy (- rx half) (- ry half))
		      (clim3:ellipse-path cx cy rx ry))
		  :ink ink
		  :filled (not stroke-p)
		  :line-style line-style
		  :tolerance tolerance)))

(defun clim3:circle (cx cy radius &rest arguments
		     &key ink filled tolerance line-style)
  (declare (ignore ink filled tolerance line-style))
  (apply #'clim3:ellipse cx cy radius radius arguments))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Arrows.
;;;
;;; An arrow is a single filled path, so that a translucent arrow has
;;; the same color everywhere.

;;; Return the path of a head with its tip at the point X, Y of an
;;; arrow with the direction DX, DY.
(defun arrow-head (x y dx dy length width)
  (let ((base-x (- x (* length dx)))
	(base-y (- y (* length dy)))
	(half (/ width 2)))
    (clim3:polygon-path
     (list (cons x y)
	   (cons (- base-x (* half dy)) (+ base-y (* half dx)))
	   (cons (+ base-x (* half dy)) (- base-y (* half dx)))))))

(defun arrow-path (x1 y1 x2 y2 line-style head-length head-width
		       from-head to-head)
  (let* ((dx (- x2 x1))
	 (dy (- y2 y1))
	 (length (sqrt (+ (* dx dx) (* dy dy))))
	 (dx (/ dx length))
	 (dy (/ dy length))
	 (head-count (+ (if from-head 1 0) (if to-head 1 0)))
	 (scale (if (> (* head-count head-length) length)
		    (/ length (* head-count head-length))
		    1))
	 (head-length (* scale head-length))
	 (head-width (* scale head-width))
	 (start (if from-head head-length 0))
	 (end (- length (if to-head head-length 0)))
	 (paths '()))
    (when (< (+ start *negligible*) end)
      (push (stroke-path
	     (clim3:line-path (+ x1 (* start dx)) (+ y1 (* start dy))
			      (+ x1 (* end dx)) (+ y1 (* end dy)))
	     line-style)
	    paths))
    (when to-head
      (push (arrow-head x2 y2 dx dy head-length head-width) paths))
    (when from-head
      (push (arrow-head x1 y1 (- dx) (- dy) head-length head-width) paths))
    (apply #'clim3:combine-paths paths)))

;;; The tip of the head is at X2, Y2.  Heads are made smaller if there is
;;; no space for them.
(defun clim3:arrow (x1 y1 x2 y2
		    &key (ink clim3:+black+)
		      (line-style clim3-rendering:*default-line-style*)
		      (head-length 10) (head-width 8)
		      (from-head nil) (to-head t)
		      (tolerance *stroke-tolerance*))
  (let ((line (first (clim3-rendering:aligned-lines
		      (clim3:line-path x1 y1 x2 y2) line-style))))
    (clim3:figure (if (null line)
		      (clim3:make-path '())
		      (destructuring-bind ((x1 . y1) (x2 . y2)) line
			(arrow-path x1 y1 x2 y2 line-style
				    head-length head-width
				    from-head to-head)))
		  :ink ink
		  :tolerance tolerance)))
