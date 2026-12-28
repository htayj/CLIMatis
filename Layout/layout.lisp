(in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Utilities

(defun coerce-to-list-of-at-most-one-zone (thing)
  (let ((result
	  (cond ((or (null thing) (and (consp thing) (null (cdr thing))))
		 thing)
		((consp thing)
		 (error "The list can have at most one element ~s"
			thing))
		((and (vectorp thing) (< (length thing) 2))
		 (coerce thing 'list))
		((vectorp thing)
		 (error "The vector can have at most one element ~s"
			thing))
		(t
		 (error "A proper sequence of length at most 1 required ~s"
			thing)))))
    (unless (null result)
      (unless (clim3:zone-p (car result))
	(error "A zone was expected ~s" (car result))))
    result))

(defun proper-list-p (object)
  (and (listp object)
       (handler-case (not (null (list-length object)))
	 (type-error () nil))))

(defun coerce-to-list-of-zones (thing)
  (let ((result
	  (cond ((proper-list-p thing)
		 thing)
		((vectorp thing)
		 (coerce thing 'list))
		(t
		 (error "A proper sequence required ~s" thing)))))
    (loop for element in result
	  do (unless (clim3:zone-p element)
	       (error "a zone was expected ~s" element)))
    result))

;;; Return the vertical sprawl of each of CHILDREN when it is as wide as
;;; the corresponding element of WIDTHS.
(defun vsprawls-for-widths (children widths)
  (mapcar #'clim3-ext:vsprawl-for-width children widths))

(defun vsprawls-for-width (children width)
  (loop for child in children
	collect (clim3-ext:vsprawl-for-width child width)))

;;; Return the widths of the children of a row or of the columns of a
;;; grid that is WIDTH pixels wide.
(defun widths-in-series (zones width)
  (mapc #'clim3-ext:ensure-hsprawl-valid zones)
  (clim3-sprawl:sizes-in-series (mapcar #'clim3:hsprawl zones) width))

;;; Make sure that the sprawls of the children of ZONE are valid when
;;; each of them is about to become WIDTH pixels wide.
(defun ensure-child-sprawls-valid (zone width)
  (clim3-ext:map-over-children
   (lambda (child)
     (clim3-ext:ensure-hsprawl-valid child)
     (clim3-ext:vsprawl-for-width child width))
   zone))

(defun height-for-width (zone width)
  (clim3-sprawl:size (clim3-ext:vsprawl-for-width zone width)))

;;; Return the natural size of ZONE.  If its height depends on its
;;; width, then it is not wider than WIDTH, and it has the height that
;;; it needs.
(defun natural-size-within (zone width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (let* ((natural-width (clim3-sprawl:size (clim3:hsprawl zone)))
	 (width (if (clim3-ext:height-depends-on-width-p zone)
		    (min width natural-width)
		    natural-width)))
    (values width (height-for-width zone width))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VBOX.

(defclass clim3:vbox
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:vbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-parallel
	     (mapcar #'clim3:hsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:vbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-series
	     (mapcar #'clim3:vsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:vbox) width)
  (clim3-sprawl:combine-in-series
   (vsprawls-for-width (clim3:children zone) width)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:vbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let* ((width (clim3:width zone))
	 (height (clim3:height zone))
	 (children (clim3:children zone))
	 (vertical-sprawls (vsprawls-for-width children width))
	 (heights (clim3-sprawl:sizes-in-series vertical-sprawls height)))
    (loop for vpos = 0 then (+ vpos height)
	  for height in heights
	  for child in children
	  do (setf (clim3-ext:hpos child) 0)
	     (setf (clim3-ext:vpos child) vpos)
	     (clim3-ext:impose-size child width height))))

(defun clim3:vbox (children)
  (make-instance 'clim3:vbox :children (coerce-to-list-of-zones children)))

(defun clim3:vbox* (&rest children)
  (make-instance 'clim3:vbox :children (coerce-to-list-of-zones children)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HBOX.

(defclass clim3:hbox
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:hbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-series
	     (mapcar #'clim3:hsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:hbox))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-parallel
	     (mapcar #'clim3:vsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:hbox) width)
  (let ((children (clim3:children zone)))
    (clim3-sprawl:combine-in-parallel
     (vsprawls-for-widths children (widths-in-series children width)))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:hbox))
  (let* ((width (clim3:width zone))
	 (height (clim3:height zone))
	 (children (clim3:children zone))
	 (widths (widths-in-series children width)))
    (vsprawls-for-widths children widths)
    (loop for hpos = 0 then (+ hpos width)
	  for width in widths
	  for child in children
	  do (setf (clim3-ext:hpos child) hpos)
	     (setf (clim3-ext:vpos child) 0)
	     (clim3-ext:impose-size child width height))))

(defun clim3:hbox (children)
  (make-instance 'clim3:hbox :children (coerce-to-list-of-zones children)))

(defun clim3:hbox* (&rest children)
  (make-instance 'clim3:hbox :children (coerce-to-list-of-zones children)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PILE.

(defclass clim3:pile
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-significant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:pile))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-parallel
	     (mapcar #'clim3:hsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:pile))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3-sprawl:combine-in-parallel
	     (mapcar #'clim3:vsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:pile) width)
  (clim3-sprawl:combine-in-parallel
   (vsprawls-for-width (clim3:children zone) width)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:pile))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(children (clim3:children zone)))
    (loop for child in children
	  do (setf (clim3-ext:hpos child) 0)
	     (setf (clim3-ext:vpos child) 0)
	     (clim3-ext:impose-size child width height))))

(defun clim3:pile (children)
  (make-instance 'clim3:pile :children (coerce-to-list-of-zones children)))

(defun clim3:pile* (&rest children)
  (make-instance 'clim3:pile :children (coerce-to-list-of-zones children)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class GRID.

(defclass clim3:grid
    (clim3:standard-zone
     clim3-ext:matrix-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%combined-rows :initform nil :accessor combined-rows)
   (%combined-cols :initform nil :accessor combined-cols)))

(defmethod clim3-ext:slot-roles append ((zone clim3:grid))
  '((%combined-rows :derived) (%combined-cols :derived)))

(defun grid-column-hsprawls (children)
  (loop for col from 0 below (array-dimension children 1)
	collect (clim3-sprawl:combine-in-parallel
		 (loop for row from 0 below (array-dimension children 0)
		       collect (clim3:hsprawl (aref children row col))))))

(defun grid-row-vsprawls (children)
  (loop for row from 0 below (array-dimension children 0)
	collect (clim3-sprawl:combine-in-parallel
		 (loop for col from 0 below (array-dimension children 1)
		       collect (clim3:vsprawl (aref children row col))))))

;;; Return the vertical sprawl of each row when the columns have WIDTHS.
;;; COMBINE is the function that combines the sprawls of a row.
(defun row-vsprawls-for-widths (children widths combine)
  (loop for row from 0 below (array-dimension children 0)
	collect (funcall combine
			 (loop for col from 0
			       for width in widths
			       collect (clim3-ext:vsprawl-for-width
					(aref children row col) width)))))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:grid))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((children (clim3:children zone)))
    (if (zerop (array-total-size children))
	(progn (setf (combined-cols zone) '())
	       (setf (clim3-ext:hsprawl zone) (clim3-sprawl:sprawl 0 0 nil)))
	(progn (setf (combined-cols zone) (grid-column-hsprawls children))
	       (setf (clim3-ext:hsprawl zone)
		     (clim3-sprawl:combine-in-series (combined-cols zone)))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:grid))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (let ((children (clim3:children zone)))
    (if (zerop (array-total-size children))
	(progn (setf (combined-rows zone) '())
	       (setf (clim3-ext:vsprawl zone) (clim3-sprawl:sprawl 0 0 nil)))
	(progn (setf (combined-rows zone) (grid-row-vsprawls children))
	       (setf (clim3-ext:vsprawl zone)
		     (clim3-sprawl:combine-in-series (combined-rows zone)))))))

(defun grid-widths (zone width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-sprawl:sizes-in-series (combined-cols zone) width))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:grid) width)
  (clim3-sprawl:combine-in-series
   (setf (combined-rows zone)
	 (row-vsprawls-for-widths (clim3:children zone)
				  (grid-widths zone width)
				  #'clim3-sprawl:combine-in-parallel))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:grid))
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:vsprawl-for-width zone (clim3:width zone))
  (let ((children (clim3:children zone)))
    (unless (zerop (array-total-size children))
      (let ((widths (grid-widths zone (clim3:width zone)))
	    (heights (clim3-sprawl:sizes-in-series
		      (combined-rows zone) (clim3:height zone))))
	(loop for row from 0
	      for height in heights
	      for vpos = 0 then (+ vpos previous-height)
	      for previous-height = height
	      do (loop for col from 0
		       for width in widths
		       for hpos = 0 then (+ hpos previous-width)
		       for previous-width = width
		       do (let ((child (aref children row col)))
			    (setf (clim3-ext:hpos child) hpos)
			    (setf (clim3-ext:vpos child) vpos)
			    (clim3-ext:impose-size child width height))))))))

(defun clim3:grid (children)
  (make-instance 'clim3:grid :children children))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCROLL-MIXIN.
;;;
;;; This class is a superclass of the zones that show a part of their
;;; only child, which can be larger than the zone.  See scrolling.lisp
;;; for the operations.

(defclass clim3-ext:scroll-mixin ()
  (;; The part of a pixel by which the wheel has been turned beyond the
   ;; position of the child, in each dimension.
   (%horizontal-remainder :initform 0 :accessor horizontal-remainder)
   (%vertical-remainder :initform 0 :accessor vertical-remainder)))

(defmethod clim3-ext:slot-roles append ((zone clim3-ext:scroll-mixin))
  '((%horizontal-remainder :derived) (%vertical-remainder :derived)))

;;; An update leaves the child where the user has scrolled it to.
(defmethod clim3-ext:positions-described-p ((zone clim3-ext:scroll-mixin))
  nil)

;;; Return true if CHILD, the child of ZONE, is not where it would be in a new
;;; zone.
(defgeneric view-moved-p (zone child))

(defmethod view-moved-p ((zone clim3-ext:scroll-mixin) child)
  (not (and (zerop (clim3:hpos child))
	    (zerop (clim3:vpos child)))))

(defmethod clim3-ext:stateful-p ((old clim3-ext:scroll-mixin) new)
  (declare (ignore new))
  (or (call-next-method)
      (let ((child (clim3:children old)))
	(and (not (null child)) (view-moved-p old child)))))

(defun wheel-remainder (zone orientation)
  (ecase orientation
    (:horizontal (horizontal-remainder zone))
    (:vertical (vertical-remainder zone))))

(defun (setf wheel-remainder) (remainder zone orientation)
  (ecase orientation
    (:horizontal (setf (horizontal-remainder zone) remainder))
    (:vertical (setf (vertical-remainder zone) remainder))))

;;; Return true if the child can move in the dimension ORIENTATION, which
;;; is :HORIZONTAL or :VERTICAL.
(defgeneric clim3-ext:scrollable-p (zone orientation))

;;; What is in a view that moves by itself does not count.
(defmethod part-at ((zone clim3-ext:scroll-mixin) vpos)
  (declare (ignore vpos))
  (if (clim3-ext:scrollable-p zone :vertical)
      nil
      (call-next-method)))

;;; Return the position closest to POSITION for which nothing outside the
;;; child is visible, or 0 if the child is smaller than the zone.
(defun limit-position (position size available-size)
  (max (min 0 (- available-size size)) (min 0 position)))

;;; The position is limited as part of the layout, because that is when
;;; both sizes are known.
(defun limit-child-position (zone child)
  (setf (clim3-ext:hpos child)
	(limit-position (clim3:hpos child)
			(clim3:width child) (clim3:width zone)))
  (setf (clim3-ext:vpos child)
	(limit-position (clim3:vpos child)
			(clim3:height child) (clim3:height zone))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCROLL.

(defclass clim3:scroll
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:scroll-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ()
  (:default-initargs :hsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :vsprawl (clim3-sprawl:sprawl 0 0 nil)))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:scroll))
  (error "attempt to combine hsprawls of children of a scroll zone"))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:scroll))
  (error "attempt to combine vsprawls of children of a scroll zone"))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:scroll))
  ;; There is either no child or one child, but this is convenient.
  (clim3-ext:map-over-children
   (lambda (child)
     (clim3-ext:ensure-hsprawl-valid child)
     (clim3-ext:ensure-vsprawl-valid child)
     (multiple-value-bind (width height)
	 (clim3:natural-size child)
       (clim3-ext:impose-size child width height))
     (limit-child-position zone child))
   zone))

(defmethod clim3-ext:scrollable-p ((zone clim3:scroll) orientation)
  (declare (ignore orientation))
  t)

(defun clim3:scroll (&optional child)
  (make-instance 'clim3:scroll :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HSCROLL.
;;;
;;; A hscroll is a zone that can have at most one child.  It ignores
;;; the horizontal sprawl of its child, and imposes its own so that it
;;; becomes very elastic horizontally.  It copies the vertical sprawl
;;; of its child, or if it has no child, makes it very elastic
;;; vertically.
;;;
;;; The child always has its natural width.  Client code can set its
;;; horizontal position; see SCROLL-MIXIN for the limits.  The vertical
;;; position and the height of the child are imposed.

(defclass clim3:hscroll
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:scroll-mixin
     clim3-ext:horizontally-very-elastic-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-vsprawl ((zone clim3:hscroll))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone clim3:hscroll))
  nil)

(defmethod clim3-ext:impose-child-layouts ((zone clim3:hscroll))
  (let ((child (clim3:children zone)))
    (unless (null child)
      (clim3-ext:ensure-hsprawl-valid child)
      (clim3-ext:ensure-vsprawl-valid child)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child
			     (clim3:natural-size child)
			     (clim3:height zone))
      (limit-child-position zone child))))

(defmethod clim3-ext:scrollable-p ((zone clim3:hscroll) orientation)
  (eq orientation :horizontal))

(defun clim3:hscroll (&optional child)
  (make-instance 'clim3:hscroll :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VSCROLL.
;;;
;;; A vscroll is a zone that can have at most one child.  It ignores
;;; the vertical sprawl of its child, and imposes its own so that it
;;; becomes very elastic vertically.  It copies the horizontal sprawl
;;; of its child, or if it has no child, makes it very elastic
;;; horizontally.
;;;
;;; The child always has its natural height.  Client code can set its
;;; vertical position; see SCROLL-MIXIN for the limits.  The horizontal position and
;;; the width of the child are imposed.
;;;
;;; When the child gets another width, its lines can be broken differently.
;;; What is at the top of the view stays there.

(defclass clim3:vscroll
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:scroll-mixin
     clim3-ext:vertically-very-elastic-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-hsprawl-mixin
     clim3-ext:changing-child-position-changes-nothing-mixin
     clim3-ext:child-depth-insignificant-mixin)
  (;; What a change of the width has left at the top of the view, or NIL if
   ;; the view has been moved since then.
   (%place :initform nil :accessor place)
   ;; The top after a deletion, before rounding to units of the view.
   (%unrounded-top :initform nil :accessor unrounded-top)))

(defmethod clim3-ext:slot-roles append ((zone clim3:vscroll))
  '((%place :derived) (%unrounded-top :derived)))

(defmethod clim3-ext:notify-child-position-changed :after
    (child (zone clim3:vscroll))
  (declare (ignore child))
  (setf (place zone) nil (unrounded-top zone) nil))

(defmethod call-keeping-place ((zone clim3:vscroll) thunk)
  (let ((place (place zone)))
    (multiple-value-prog1 (funcall thunk)
      (setf (place zone) place))))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:vscroll))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:hsprawl (clim3:children zone)))))

;;; Keep the place also in a view whose child can be wider than the view,
;;; or which gives the child some extra height.
(defun impose-vscroll-layout (zone width minimum-height)
  (let ((child (clim3:children zone)))
    (unless (null child)
      (clim3-ext:ensure-hsprawl-valid child)
      (let ((new-width-p (and (laid-out-p child) (/= (clim3:width child) width))))
	(when new-width-p
	  (setf (place zone) (place-to-keep child (place zone))))
	(clim3-ext:impose-size child width
			       (max minimum-height (height-for-width child width)))
	(when (and new-width-p (not (null (place zone))))
	  ;; A zone can give itself other children for another width.
	  (let ((position (place-position (place zone) child)))
	    (if (null position)
		(setf (place zone) nil)
		(setf (clim3-ext:vpos child) (- position)))))
	(unless (null (place zone))
	  (setf (place-view-height (place zone)) (clim3:height zone))))
      (limit-child-position zone child))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:vscroll))
  (impose-vscroll-layout zone (clim3:width zone) 0))

(defmethod clim3-ext:scrollable-p ((zone clim3:vscroll) orientation)
  (eq orientation :vertical))

(defun clim3:vscroll (&optional child)
  (make-instance 'clim3:vscroll :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FOLLOWING-VSCROLL.
;;;
;;; A vscroll for something that grows at the end, such as a log.  A view
;;; that is at the end goes along with it.  Any other view stays where it
;;; is.  At first, the view is at the end.

;;; Return true if a view of the height HEIGHT is at the end of SCROLLEE, or
;;; beyond it, according to the last layout.  The user then wants to see what
;;; is new.
(defun at-end-p (scrollee height)
  (>= (- (clim3:vpos scrollee)) (- (clim3:height scrollee) height)))

(defclass clim3:following-vscroll (clim3:vscroll)
  (;; A cons of the child and the height of this zone at the last layout, or
   ;; NIL.  The height can have changed since then.
   (%last-layout :initform nil :accessor last-layout)))

(defmethod clim3-ext:slot-roles append ((zone clim3:following-vscroll))
  '((%last-layout :derived)))

;;; A view that is not at the end is one that the user has moved, also if it is
;;; at the start.
(defmethod view-moved-p ((zone clim3:following-vscroll) child)
  (declare (ignore child))
  (destructuring-bind (&optional last-child . last-height) (last-layout zone)
    (not (or (null last-child) (at-end-p last-child last-height)))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:following-vscroll))
  (destructuring-bind (&optional last-child . last-height) (last-layout zone)
    (let* ((child (clim3:children zone))
	   (follow-p (or (not (eq child last-child))
			 (null child)
			 (at-end-p child last-height))))
      (call-next-method)
      (setf (last-layout zone) (cons child (clim3:height zone)))
      (when (and follow-p (not (null child)))
	(setf (clim3-ext:vpos child)
	      (min 0 (- (clim3:height zone) (clim3:height child))))))))

(defun clim3:following-vscroll (&optional child)
  (make-instance 'clim3:following-vscroll :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BBOARD.

(defclass clim3:bboard
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-changes-both-sprawls-mixin
     clim3-ext:child-depth-significant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:bboard))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (clim3-ext:impose-child-layouts zone)
  (let ((max-hpos 0))
    (clim3-ext:map-over-children
     (lambda (child)
       (setf max-hpos (max max-hpos (+ (clim3:hpos child) (clim3:width child)))))
     zone)
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:sprawl max-hpos max-hpos nil))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:bboard))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (clim3-ext:impose-child-layouts zone)
  (let ((max-vpos 0))
    (clim3-ext:map-over-children
     (lambda (child)
       (setf max-vpos (max max-vpos (+ (clim3:vpos child) (clim3:height child)))))
     zone)
    (setf (clim3-ext:vsprawl zone)
	  (clim3-sprawl:sprawl max-vpos max-vpos nil))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone clim3:bboard))
  nil)

(defmethod clim3-ext:impose-child-layouts ((zone clim3:bboard))
  (loop for child in (clim3:children zone)
	do (clim3-ext:ensure-hsprawl-valid child)
	   (clim3-ext:ensure-vsprawl-valid child)
	   (multiple-value-bind (width height)
	       (clim3:natural-size child)
	     (clim3-ext:impose-size child width height))))

(defun clim3:bboard (children)
  (make-instance 'clim3:bboard :children (coerce-to-list-of-zones children)))

(defun clim3:bboard* (&rest children)
  (make-instance 'clim3:bboard :children (coerce-to-list-of-zones children)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SPONGE.
;;;
;;; A sponge is a zone that can have at most one child.  It ignores
;;; the sprawls of its child, and imposes its own so that it becomes
;;; very elastic, both horizontally and vertically.

(defclass clim3:sponge
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:horizontally-very-elastic-mixin
     clim3-ext:vertically-very-elastic-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:sponge))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:sponge (&optional child)
  (make-instance 'clim3:sponge :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HSPONGE.
;;;
;;; A hsponge is a zone that can have at most one child.  It ignores
;;; the horizontal sprawl of its child, and imposes its own so that it
;;; becomes very elastic horizontally.  It copies the vertical sprawl
;;; of its child, or if it has no child, makes it very elastic
;;; vertically.

(defclass clim3:hsponge
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:horizontally-very-elastic-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-vsprawl ((zone clim3:hsponge))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:hsponge) width)
  (clim3-ext:vsprawl-for-width (clim3:children zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:hsponge))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:hsponge (&optional child)
  (make-instance 'clim3:hsponge :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VSPONGE.
;;;
;;; A vsponge is a zone that can have at most one child.  It ignores
;;; the vertical sprawl of its child, and imposes its own so that it
;;; becomes very elastic vertically.  It copies the horizontal sprawl
;;; of its child, or if it has no child, makes it very elastic
;;; horizontally.

(defclass clim3:vsponge
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:vertically-very-elastic-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-hsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:vsponge))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:hsprawl (clim3:children zone)))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:vsponge))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:vsponge (&optional child)
  (make-instance 'clim3:vsponge :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BRICK.
;;;
;;; A brick is a zone that can have at most one child.  It ignores
;;; the sprawls of its child, and imposes its own, which makes it very
;;; rigid, both horizontally and vertically.

(defclass clim3:brick
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-nothing-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:brick))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:brick (width height &optional child)
  (make-instance
   'clim3:brick
   :hsprawl (clim3-sprawl:sprawl width width width)
   :vsprawl (clim3-sprawl:sprawl height height height)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HBRICK.
;;;
;;; A hbrick is a zone that can have at most one child.  It ignores
;;; the horizontal sprawl of its child, and imposes its own, which makes
;;; it very rigid horizontally.  It copies the vertical sprawl of its
;;; child, or if it has no child, makes it very elastic vertically.

(defclass clim3:hbrick
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-vsprawl ((zone clim3:hbrick))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:hbrick) width)
  (clim3-ext:vsprawl-for-width (clim3:children zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:hbrick))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:hbrick (width &optional child)
  (make-instance
   'clim3:hbrick
   :hsprawl (clim3-sprawl:sprawl width width width)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VBRICK.
;;;
;;; A vbrick is a zone that can have at most one child.  It ignores
;;; the vertical sprawl of its child, and imposes its own, which makes
;;; it very rigid vertically.  It copies the horizontal sprawl of its
;;; child, or if it has no child, makes it very elastic horizontally.

(defclass clim3:vbrick
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-hsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:vbrick))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:hsprawl (clim3:children zone)))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:vbrick))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:vbrick (height &optional child)
  (make-instance
   'clim3:vbrick
   :vsprawl (clim3-sprawl:sprawl height height height)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class HFRAME.
;;;
;;; A hframe is a zone that can have at most one child.  It ignores
;;; the horizontal sprawl of its child, and imposes its own.  It
;;; copies the vertical sprawl of its child, or if it has no child,
;;; makes it very elastic vertically.

(defclass clim3:hframe
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-vsprawl ((zone clim3:hframe))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:hframe) width)
  (clim3-ext:vsprawl-for-width (clim3:children zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:hframe))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:hframe (min-width width max-width &optional child)
  (make-instance
   'clim3:hframe
   :hsprawl (clim3-sprawl:sprawl min-width width max-width)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VFRAME.
;;;
;;; A vframe is a zone that can have at most one child.  It ignores
;;; the vertical sprawl of its child, and imposes its own.  It copies
;;; the horizontal sprawl of its child, or if it has no child, makes
;;; it very elastic horizontally.

(defclass clim3:vframe
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-hsprawl-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:compute-hsprawl ((zone clim3:vframe))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:hsprawl (clim3:children zone)))))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:vframe))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:vframe (min-height height max-height &optional child)
  (make-instance
   'clim3:vframe
   :vsprawl (clim3-sprawl:sprawl min-height height max-height)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FRAME.
;;;
;;; A frame is a zone that can have at most one child.  It ignores
;;; the sprawls of its child, and imposes its own, both horizontally
;;; and vertically.

(defclass clim3:frame
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-nothing-mixin
     clim3-ext:changing-child-vsprawl-changes-nothing-mixin
     clim3-ext:changing-children-changes-nothing-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:frame))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

(defun clim3:frame (min-width width max-width
		    min-height height max-height
		    &optional child)
  (make-instance
   'clim3:frame
   :hsprawl (clim3-sprawl:sprawl min-width width max-width)
   :vsprawl (clim3-sprawl:sprawl min-height height max-height)
   :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class WRAP
;;;
;;; A wrap zone is a zone that has at most one child.  If it has a
;;; child, then it acquires the same sprawls as the child.  If not, it
;;; becomes very elastic.
;;;
;;; This class can be subclassed for convenience

(defclass clim3:wrap
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ()
  (:default-initargs :children '()))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:wrap))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:hsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:wrap))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (clim3:vsprawl (clim3:children zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:wrap) width)
  (clim3-ext:vsprawl-for-width (clim3:children zone) width))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:wrap))
  (ensure-child-sprawls-valid zone (clim3:width zone))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (setf (clim3-ext:hpos child) 0)
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width height))))

;;; These constructors would typically not be used.  Instead, client
;;; code would use MAKE-INSTANCE on the subclass of the wrap.

(defun clim3:wrap (&optional child)
  (make-instance 'clim3:wrap :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Classes HSNUG and VSNUG.
;;;
;;; A hsnug zone is a wrap that is rigid horizontally, and that has the
;;; natural width of its child no matter how elastic the child is.  A
;;; vsnug zone is the vertical analogue.

(defun fixed-sprawl (sprawl)
  (let ((size (clim3-sprawl:size sprawl)))
    (clim3-sprawl:sprawl size size size)))

(defclass clim3:hsnug (clim3:wrap) ())

(defmethod clim3-ext:compute-hsprawl :after ((zone clim3:hsnug))
  (setf (clim3-ext:hsprawl zone) (fixed-sprawl (clim3:hsprawl zone))))

(defun clim3:hsnug (&optional child)
  (make-instance 'clim3:hsnug :children child))

(defclass clim3:vsnug (clim3:wrap) ())

(defmethod clim3-ext:compute-vsprawl :after ((zone clim3:vsnug))
  (setf (clim3-ext:vsprawl zone) (fixed-sprawl (clim3:vsprawl zone))))

(defmethod clim3-ext:compute-vsprawl-for-width :around
    ((zone clim3:vsnug) width)
  (declare (ignore width))
  (fixed-sprawl (call-next-method)))

(defun clim3:vsnug (&optional child)
  (make-instance 'clim3:vsnug :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BORDER

(defun add-to-sprawl (sprawl size)
  (clim3-sprawl:combine-in-series
   (list sprawl (clim3-sprawl:sprawl size size size))))

(defclass clim3:border
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%thickness :initarg :thickness :reader thickness))
  (:default-initargs :children '()))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:border))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (add-to-sprawl (clim3:hsprawl (clim3:children zone))
			   (* 2 (thickness zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:border))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (add-to-sprawl (clim3:vsprawl (clim3:children zone))
			   (* 2 (thickness zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:border) width)
  (let ((space (* 2 (thickness zone))))
    (add-to-sprawl (clim3-ext:vsprawl-for-width
		    (clim3:children zone) (max 0 (- width space)))
		   space)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:border))
  (let* ((child (clim3:children zone))
	 (thickness (thickness zone))
	 (width (max 0 (- (clim3:width zone) (* 2 thickness))))
	 (height (max 0 (- (clim3:height zone) (* 2 thickness)))))
    (ensure-child-sprawls-valid zone width)
    (unless (null child)
      (setf (clim3-ext:hpos child) thickness)
      (setf (clim3-ext:vpos child) thickness)
      (clim3-ext:impose-size child width height))))

(defun clim3:border (thickness child)
  (make-instance 'clim3:border
    :thickness thickness
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FIXED-POSITION
;;;
;;; This class is not meant to be instantiated directly.  Instead it
;;; is the superclass of 9 zone classes, each of which positions a
;;; single child in a fixed relative position (top, bottom, left,
;;; right, top-left, top-right, bottom-left, bottom-right, center) and
;;; gives the child its natural size (or the size of the layout zone
;;; if the natural size of the child is too great.

(defclass fixed-position
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ()
  (:default-initargs :children '()))

(defun unlimited-sprawl (sprawl)
  (clim3-sprawl:sprawl (clim3-sprawl:min-size sprawl)
		       (clim3-sprawl:size sprawl)
		       nil))

(defmethod clim3-ext:compute-hsprawl ((zone fixed-position))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (unlimited-sprawl (clim3:hsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl ((zone fixed-position))
  (clim3-ext:map-over-children #'clim3-ext:ensure-vsprawl-valid zone)
  (setf (clim3-ext:vsprawl zone)
	(if (null (clim3:children zone))
	    (clim3-sprawl:sprawl 0 0 nil)
	    (unlimited-sprawl (clim3:vsprawl (clim3:children zone))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone fixed-position) width)
  (let ((child (clim3:children zone)))
    (unlimited-sprawl
     (clim3-ext:vsprawl-for-width child (natural-size-within child width)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class CENTER

(defclass clim3:center (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:center))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (floor (- width child-width) 2)))
	      (vgap (max 0 (floor (- height child-height) 2)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:center (&optional child)
  (make-instance 'clim3:center
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TOP

(defclass clim3:top (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:top))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (floor (- width child-width) 2)))
	      (vgap 0)
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:top (&optional child)
  (make-instance 'clim3:top
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BOTTOM

(defclass clim3:bottom (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:bottom))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (floor (- width child-width) 2)))
	      (vgap (max 0 (- height child-height)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:bottom (&optional child)
  (make-instance 'clim3:bottom
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LEFT

(defclass clim3:left (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:left))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap 0)
	      (vgap (max 0 (floor (- height child-height) 2)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:left (&optional child)
  (make-instance 'clim3:left
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class RIGHT

(defclass clim3:right (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:right))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (- width child-width)))
	      (vgap (max 0 (floor (- height child-height) 2)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:right (&optional child)
  (make-instance 'clim3:right
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TOP-LEFT

(defclass clim3:top-left (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:top-left))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap 0)
	      (vgap 0)
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:top-left (&optional child)
  (make-instance 'clim3:top-left
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TOP-RIGHT

(defclass clim3:top-right (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:top-right))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (- width child-width)))
	      (vgap 0)
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:top-right (&optional child)
  (make-instance 'clim3:top-right
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BOTTOM-LEFT

(defclass clim3:bottom-left (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:bottom-left))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap 0)
	      (vgap (max 0 (- height child-height)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:bottom-left (&optional child)
  (make-instance 'clim3:bottom-left
    :children child))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class BOTTOM-RIGHT

(defclass clim3:bottom-right (fixed-position) ())

(defmethod clim3-ext:impose-child-layouts ((zone clim3:bottom-right))
  (let ((width (clim3:width zone))
	(height (clim3:height zone))
	(child (clim3:children zone)))
    (unless (null child)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(let ((hgap (max 0 (- width child-width)))
	      (vgap (max 0 (- height child-height)))
	      (w (min width child-width))
	      (h (min height child-height)))
	  (setf (clim3-ext:hpos child) hgap)
	  (setf (clim3-ext:vpos child) vgap)
	  (clim3-ext:impose-size child w h))))))

(defun clim3:bottom-right (&optional child)
  (make-instance 'clim3:bottom-right
    :children child))

