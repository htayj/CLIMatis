(cl:in-package #:clim3-layout)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCALED.
;;;
;;; A scaled zone shows its child larger or smaller.  The zones below it
;;; keep their own units: neither their sizes nor the positions that they
;;; are told change.  A unit of the child is as large as FACTOR units of
;;; the scaled zone, and the factors of nested zones multiply.  Everything
;;; is painted with all of the pixels that there are, so text and lines
;;; are sharp.

(defclass clim3:scaled
    (clim3:standard-zone
     clim3-ext:at-most-one-child-mixin
     clim3-ext:changing-child-hsprawl-changes-hsprawl-mixin
     clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-both-sprawls-mixin
     clim3-ext:changing-child-position-not-allowed-mixin
     clim3-ext:child-depth-insignificant-mixin)
  ((%scale-factor :initarg :scale-factor :reader clim3:scale-factor)))

(defmethod clim3-ext:child-scale ((zone clim3:scaled))
  (clim3:scale-factor zone))

(defun canonical-factor (factor)
  (check-type factor (real (0)))
  (rationalize factor))

(defgeneric (setf clim3:scale-factor) (new-factor zone))

(defmethod (setf clim3:scale-factor) (new-factor (zone clim3:scaled))
  (let ((factor (canonical-factor new-factor))
	(child (clim3:child zone))
	(client (clim3-ext:client zone)))
    (unless (= factor (clim3:scale-factor zone))
      (setf (slot-value zone '%scale-factor) factor)
      (unless (or (null child) (null client))
	(clim3-ext:set-clients child client))
      (setf (clim3:hsprawl zone) nil)
      (setf (clim3:vsprawl zone) nil)))
  new-factor)

(defun scale-sprawl (sprawl factor)
  (flet ((scaled (size)
	   (values (ceiling (* factor size)))))
    (let ((max-size (clim3-sprawl:max-size sprawl)))
      (clim3-sprawl:sprawl (scaled (clim3-sprawl:min-size sprawl))
			   (scaled (clim3-sprawl:size sprawl))
			   (if (null max-size) nil (scaled max-size))))))

(defmethod clim3-ext:compute-hsprawl ((zone clim3:scaled))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:hsprawl zone)
	  (cond ((null child)
		 (clim3-sprawl:sprawl 0 0 nil))
		(t
		 (clim3-ext:ensure-hsprawl-valid child)
		 (scale-sprawl (clim3:hsprawl child)
			       (clim3:scale-factor zone)))))))

(defmethod clim3-ext:compute-vsprawl ((zone clim3:scaled))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:vsprawl zone)
	  (cond ((null child)
		 (clim3-sprawl:sprawl 0 0 nil))
		(t
		 (clim3-ext:ensure-vsprawl-valid child)
		 (scale-sprawl (clim3:vsprawl child)
			       (clim3:scale-factor zone)))))))

;;; Return the size that the child has when the zone has the size SIZE and the
;;; child has SPRAWL.  The child covers the entire zone, and it is less than
;;; one of its units larger.  But if the zone only has this size because it
;;; can not be a part of a unit larger than its child, then the child gets
;;; the largest size that it can have, and not one that is larger still.
(defun scaled-child-size (zone sprawl size)
  (let* ((factor (clim3:scale-factor zone))
	 (max-size (clim3-sprawl:max-size sprawl))
	 (covering-size (values (ceiling size factor))))
    (if (and (not (null max-size))
	     (< max-size covering-size)
	     (= size (ceiling (* factor max-size))))
	max-size
	covering-size)))

(defun scaled-child-width (zone width)
  (let ((child (clim3:child zone)))
    (clim3-ext:ensure-hsprawl-valid child)
    (scaled-child-size zone (clim3:hsprawl child) width)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone clim3:scaled) width)
  (scale-sprawl (clim3-ext:vsprawl-for-width
		 (clim3:child zone) (scaled-child-width zone width))
		(clim3:scale-factor zone)))

(defmethod clim3-ext:impose-child-layouts ((zone clim3:scaled))
  (let ((child (clim3:child zone)))
    (unless (null child)
      (let* ((width (scaled-child-width zone (clim3:width zone)))
	     (vsprawl (clim3-ext:vsprawl-for-width child width)))
	(setf (clim3-ext:hpos child) 0)
	(setf (clim3-ext:vpos child) 0)
	(clim3-ext:impose-size
	 child width
	 (scaled-child-size zone vsprawl (clim3:height zone)))))))

;;; A line of what is scaled is as high as it looks.
(defmethod clim3:scroll-step
    ((scrollee clim3:scaled) orientation (unit (eql :line)))
  (* (clim3:scale-factor scrollee)
     (clim3:scroll-step (clim3:child scrollee) orientation unit)))

;;; FACTOR is a positive real number.  Return a zone that shows ZONE with
;;; that factor, which can be modified by means of (SETF SCALE-FACTOR).
(defun clim3:scaled (factor zone)
  (make-instance 'clim3:scaled
    :scale-factor (canonical-factor factor)
    :child zone))

;;; An update has given ZONE the factor of the new zone.  If it has changed,
;;; then the zones inside do not know about it yet.
(defmethod clim3-ext:take-over ((zone clim3:scaled) new)
  (declare (ignore new))
  (let ((child (clim3:child zone))
	(client (clim3-ext:client zone)))
    (unless (or (null child) (null client))
      (clim3-ext:set-clients child client))))
