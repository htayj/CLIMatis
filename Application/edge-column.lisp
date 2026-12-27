(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class EDGE-COLUMN.
;;;
;;; A typein and a typeout are as wide as the window, which can be much
;;; wider than what the user is looking at.  What is in them is in a column
;;; in the middle.  The column is only wider than *EDGE-COLUMN-WIDTH* if
;;; something in it needs that, such as a table, and never wider than the
;;; window.
;;;
;;; If the zone at the edge is there for an anchor, the column begins where
;;; the anchor does, or as near to that as there is room for it.

(defparameter *edge-column-width* 1100)

(defclass edge-column (clim3:wrap)
  ((%anchored-p :initform nil :initarg :anchored-p :reader anchored-p)))

(defun column-width (zone width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (min width (max *edge-column-width*
		  (clim3-sprawl:min-size (clim3:hsprawl zone)))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone edge-column) width)
  (clim3-ext:vsprawl-for-width (clim3:child zone) (column-width zone width)))

;;; Return the horizontal position of the anchor relative to ZONE.
(defun anchor-start (zone)
  (loop with start = 0
	for ancestor = zone then (clim3-ext:parent ancestor)
	do (when (typep ancestor 'clim3-ext:floating)
	     (return (- (first (clim3-layout::anchor-area ancestor)) start)))
	   (incf start (clim3:hpos ancestor))))

(defmethod clim3-ext:impose-child-layouts ((zone edge-column))
  (let ((child (clim3:child zone)))
    (unless (null child)
      (let* ((width (column-width zone (clim3:width zone)))
	     (room (- (clim3:width zone) width)))
	(clim3-ext:ensure-hsprawl-valid child)
	(clim3-ext:vsprawl-for-width child width)
	(setf (clim3-ext:hpos child)
	      (if (anchored-p zone)
		  (max 0 (min room (anchor-start zone)))
		  (floor room 2)))
	(setf (clim3-ext:vpos child) 0)
	(clim3-ext:impose-size child width (clim3:height zone))))))

(defun edge-column (zone &key anchored-p)
  (make-instance 'edge-column :child zone :anchored-p anchored-p))
