(cl:in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function MAP-OVER-CHILDREN-AT-POSITION.
;;;
;;; Call FUNCTION with each child of ZONE that contains the position
;;; HPOS, VPOS, topmost child first.  The position is relative to ZONE.
;;; The arguments of FUNCTION are the child, and the position relative
;;; to the child.
;;;
;;; A method can find the children without looking at all of them, and
;;; it can also call FUNCTION with a zone that is not a child of ZONE.
;;; For example, if the rows and the cells of a table are all children
;;; of the table, then the table can answer with the row, and the row
;;; can answer with the cell.
;;;
;;; The position is the exact place of the pointer.  Below a zone that
;;; scales its child, it need not be an integer.  UNIT-AT returns the unit
;;; that contains it, and that unit is in a child if and only if the
;;; pointer is.

(defgeneric clim3-ext:map-over-children-at-position (function zone hpos vpos))

(defmethod clim3-ext:map-over-children-at-position (function zone hpos vpos)
  (let ((hpos (clim3-port:scale-place hpos (clim3-ext:child-scale zone)))
	(vpos (clim3-port:scale-place vpos (clim3-ext:child-scale zone))))
    (clim3-ext:map-over-children-top-to-bottom
     (lambda (child)
       (let ((hpos (- hpos (clim3:hpos child)))
	     (vpos (- vpos (clim3:vpos child))))
	 (when (and (< -1 (clim3-ext:unit-at hpos) (clim3:width child))
		    (< -1 (clim3-ext:unit-at vpos) (clim3:height child)))
	   (funcall function child hpos vpos))))
     zone)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Function MAP-OVER-ZONES-AT-POSITION.
;;;
;;; Call FUNCTION with each zone of the path at the position HPOS, VPOS
;;; in the hierarchy with the root ZONE, outermost zone first.  The
;;; arguments of FUNCTION are the zone, and the position relative to
;;; the zone.  FUNCTION can modify the hierarchy.
;;;
;;; The path starts at ZONE and leads to the topmost instance of VISIT
;;; that contains the position.  From there, and from ZONE if there is
;;; no such instance, it goes on to the topmost zone inside.  An
;;; instance of VISIT with an INSIDE-P function that returns false is
;;; not in the path, though the zones that it contains can be.  All of
;;; these functions get the exact place of the pointer.

(defun visited-at-position-p (zone hpos vpos)
  (and (typep zone 'clim3:visit)
       (funcall (clim3:inside-p zone) hpos vpos)))

;;; Return the path as a list of steps, outermost step first, and as a
;;; second value true if some zone in it is an instance of VISIT.  Each
;;; step is a list of a zone and the position relative to that zone.
(defun path-at-position (zone hpos vpos)
  (let ((visited-p (visited-at-position-p zone hpos vpos))
	(topmost '()))
    (flet ((steps (inner)
	     (if (and (typep zone 'clim3:visit) (not visited-p))
		 inner
		 (cons (list zone hpos vpos) inner))))
      (clim3-ext:map-over-children-at-position
       (lambda (child hpos vpos)
	 (multiple-value-bind (path child-visited-p)
	     (path-at-position child hpos vpos)
	   (when child-visited-p
	     (return-from path-at-position (values (steps path) t)))
	   (when (null topmost)
	     (setf topmost path))))
       zone hpos vpos)
      (values (steps topmost) visited-p))))

(defun clim3-ext:map-over-zones-at-position (function zone hpos vpos)
  (when (and (< -1 (clim3-ext:unit-at hpos) (clim3:width zone))
	     (< -1 (clim3-ext:unit-at vpos) (clim3:height zone)))
    (loop for step in (path-at-position zone hpos vpos)
	  do (apply function step)))
  nil)
