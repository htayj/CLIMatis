(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCROLLER.
;;;
;;; A scroller shows a part of a zone, together with scrollbars.  The
;;; VIEWPORT is the scroll zone that has the zone as its child.
;;;
;;; A key that moves the view is handled if it is offered to the scroller,
;;; which is the case when the scroller has the focus, or when a zone inside
;;; it has the focus and does not handle the key itself.

(defclass scroller (focus-mixin clim3:pile)
  ((%viewport :initarg :viewport :reader viewport)))

(defun overflows-p (viewport)
  (some (lambda (orientation)
	  (plusp (clim3-ext:scroll-limit viewport orientation)))
	'(:horizontal :vertical)))

(defun accepting-zone-inside-p (zone)
  (clim3-ext:map-over-children
   (lambda (child)
     (when (or (and (typep child 'clim3:focusable)
		    (clim3:accepts-focus-p child))
	       (accepting-zone-inside-p child))
       (return-from accepting-zone-inside-p t)))
   zone)
  nil)

(defun part-of-control-p (zone)
  (loop for ancestor = (clim3-ext:parent zone)
	  then (clim3-ext:parent ancestor)
	while (clim3:zone-p ancestor)
	  thereis (and (typep ancestor 'clim3:focusable)
		       (not (typep ancestor 'scroller)))))

;;; The scroller only needs the focus if there is no other way to have a key
;;; offered to it.
(defmethod clim3:accepts-focus-p ((zone scroller))
  (and (overflows-p (viewport zone))
       (not (part-of-control-p zone))
       (not (accepting-zone-inside-p (viewport zone)))))

;;; Otherwise a click on what a command has written would take the focus from
;;; the field in which the next command is typed.
(defmethod clim3-ext:press-gives-focus-p ((zone scroller) event)
  (declare (ignore event))
  nil)

;;; The mark is in front of the contents, but the pointer is never on it, or
;;; the wheel would not reach the view.
(defmethod clim3-ext:map-over-children-at-position
    (function (zone scroller) hpos vpos)
  (call-next-method (lambda (child hpos vpos)
		      (unless (typep child 'focus-mark)
			(funcall function child hpos vpos)))
		    zone hpos vpos))

(defun scroll-for-key (viewport keystroke)
  (flet ((scroll (orientation unit count)
	   (clim3:scroll-by-units viewport orientation unit count)))
    (cond ((equal keystroke '(:up)) (scroll :vertical :line -1))
	  ((equal keystroke '(:down)) (scroll :vertical :line 1))
	  ((equal keystroke '(:page-up)) (scroll :vertical :page -1))
	  ((equal keystroke '(:page-down)) (scroll :vertical :page 1))
	  ((equal keystroke '(:left)) (scroll :horizontal :line -1))
	  ((equal keystroke '(:right)) (scroll :horizontal :line 1))
	  ((equal keystroke '(:home)) (clim3:scroll-to viewport nil 0))
	  ((equal keystroke '(:end))
	   (clim3:scroll-to viewport nil
			    (clim3-ext:scroll-limit viewport :vertical)))
	  (t nil))))

(defmethod clim3:handle-event
    ((zone scroller) (event clim3:key-press-event))
  (or (scroll-for-key (viewport zone) (clim3:event-keystroke event))
      (call-next-method)))

;;; Return a scroller that shows ZONE.  If there is no scrollbar for some
;;; dimension, then ZONE gets the size of the view in that dimension.
(defun scroller (zone &key (horizontal t) (vertical t))
  (make-scroller (cond ((and horizontal vertical) (clim3:scroll zone))
		       (vertical (clim3:vscroll zone))
		       (horizontal (clim3:hscroll zone))
		       (t (error "A scroller needs at least one scrollbar.")))))

(defun make-scroller (viewport)
  (let* ((horizontal (clim3-ext:scrollable-p viewport :horizontal))
	 (vertical (clim3-ext:scrollable-p viewport :vertical))
	 (contents
	   (cond ((and horizontal vertical)
		  (clim3:grid (make-array
			       '(2 2)
			       :initial-contents
			       (list (list viewport (vscrollbar viewport))
				     (list (hscrollbar viewport)
					   (clim3:sponge))))))
		 (vertical
		  (clim3:hbox* viewport (vscrollbar viewport)))
		 (t
		  (clim3:vbox* viewport (hscrollbar viewport))))))
    (let ((scroller (make-instance 'scroller :viewport viewport)))
      (setf (clim3:children scroller)
	    (list contents (make-instance 'focus-mark :gadget scroller)))
      scroller)))
