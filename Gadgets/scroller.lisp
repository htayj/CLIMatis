(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class SCROLLER.
;;;
;;; A scroller shows a part of a zone, together with scrollbars.  The
;;; VIEWPORT is the scroll zone that has the zone as its child.
;;;
;;; A key that moves the view is handled if it is offered to the scroller,
;;; which is the case when a zone inside the scroller has the focus and
;;; does not handle the key itself.

(defclass scroller (clim3:wrap)
  ((%viewport :initarg :viewport :reader viewport)))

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
    (make-instance 'scroller :viewport viewport :children contents)))
