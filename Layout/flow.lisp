(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class FLOW.
;;;
;;; A flow shows its children from left to right in as many rows as it
;;; takes for them to fit in its width.  Each child has its natural size,
;;; but it is not wider than the flow.  There is space between the
;;; children of a row, and between the rows.  A row is as high as its
;;; highest child.  In a uniform flow, every child is as wide as the widest
;;; one, so that the children of different rows form columns.

(defclass clim3:flow
    (clim3:standard-zone
     clim3-ext:list-children-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%hspacing :initarg :hspacing :reader hspacing)
   (%vspacing :initarg :vspacing :reader vspacing)
   (%align :initarg :align :reader align)
   (%uniform-p :initarg :uniform-p :initform nil :reader uniform-p)))

(defun natural-width (zone)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-sprawl:size (clim3:hsprawl zone)))

;;; A flow can be as narrow as its widest child, and it prefers to have a
;;; single row.
(defmethod clim3-ext:compute-hsprawl ((zone clim3:flow))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (setf (clim3-ext:hsprawl zone)
	(let* ((widths (mapcar #'natural-width (clim3:children zone)))
	       (widest (reduce #'max widths :initial-value 0)))
	  (clim3-sprawl:sprawl
	   widest
	   (+ (if (uniform-p zone)
		  (* widest (length widths))
		  (reduce #'+ widths))
	      (total-spacing (hspacing zone) (length widths)))
	   nil))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone clim3:flow))
  t)

;;; UNIFORM-WIDTH is the width of the widest child, or NIL if the children
;;; have different widths.
(defun flow-child-size (child width uniform-width)
  (if (null uniform-width)
      (multiple-value-bind (child-width child-height)
	  (natural-size-within child width)
	(values (min width child-width) child-height))
      (let ((child-width (min width uniform-width)))
	(clim3-ext:ensure-hsprawl-valid child)
	(values child-width (height-for-width child child-width)))))

;;; Return a list of the rows when ZONE is WIDTH units wide.  A row is a
;;; list of its height and entries of the form (CHILD WIDTH HEIGHT).
(defun flow-rows (zone width)
  (let ((hspacing (hspacing zone))
	(uniform-width (if (uniform-p zone)
			   (reduce #'max (clim3:children zone)
				   :key #'natural-width :initial-value 0)
			   nil))
	(rows '()) (row '()) (row-width 0) (row-height 0))
    (flet ((finish-row ()
	     (unless (null row)
	       (push (cons row-height (nreverse row)) rows))
	     (setf row '() row-width 0 row-height 0)))
      (loop for child in (clim3:children zone)
	    do (multiple-value-bind (child-width child-height)
		   (flow-child-size child width uniform-width)
		 (when (and (not (null row))
			    (> (+ row-width hspacing child-width) width))
		   (finish-row))
		 (incf row-width (if (null row)
				     child-width
				     (+ hspacing child-width)))
		 (setf row-height (max row-height child-height))
		 (push (list child child-width child-height) row)))
      (finish-row))
    (nreverse rows)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:flow) width)
  (let* ((rows (flow-rows zone width))
	 (height (+ (reduce #'+ rows :key #'first)
		    (total-spacing (vspacing zone) (length rows)))))
    (clim3-sprawl:sprawl height height nil)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:flow))
  (loop with hspacing = (hspacing zone)
	with vspacing = (vspacing zone)
	with align = (align zone)
	for vpos = 0 then (+ vpos row-height vspacing)
	for (row-height . entries) in (flow-rows zone (clim3:width zone))
	do (loop with hpos = 0
		 for (child child-width child-height) in entries
		 do (setf (clim3-ext:hpos child) hpos)
		    (setf (clim3-ext:vpos child)
			  (+ vpos (let ((space (- row-height child-height)))
				    (ecase align
				      (:top 0)
				      (:center (floor space 2))
				      (:bottom space)))))
		    (clim3-ext:impose-size child child-width child-height)
		    (incf hpos (+ child-width hspacing)))))

;;; ALIGN is one of :TOP, :CENTER, and :BOTTOM.  It is the place of a child
;;; that is not as high as its row.  If UNIFORM is true, then the children
;;; are in columns, as many as there is space for.
(defun clim3:flow (children &key (hspacing 4) (vspacing 4) (align :center)
			      uniform)
  (check-type hspacing (integer 0))
  (check-type vspacing (integer 0))
  (check-type align (member :top :center :bottom))
  (make-instance 'clim3:flow
    :hspacing hspacing
    :vspacing vspacing
    :align align
    :uniform-p (not (null uniform))
    :children (coerce-to-list-of-zones children)))

(defun clim3:flow* (&rest children)
  (clim3:flow children))
