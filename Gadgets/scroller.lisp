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

;;; With :WHEN-NEEDED, ZONE fills the view and only a dimension in which
;;; it needs more room gets a scrollbar.
(defun scroller (zone &key (horizontal t) (vertical t) (bars :always))
  (unless (or horizontal vertical)
    (error "A scroller needs at least one scrollbar."))
  (ecase bars
    (:always
     (make-scroller (cond ((and horizontal vertical) (clim3:scroll zone))
			  (vertical (clim3:vscroll zone))
			  (t (clim3:hscroll zone)))))
    (:when-needed
     (make-automatic-scroller zone horizontal vertical))))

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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A view that fills the space left by the bars.  Unlike VSCROLL it
;;; passes both sprawls on, because the bars depend on them.

(defclass filling-viewport
    (clim3-ext:changing-child-vsprawl-changes-vsprawl-mixin
     clim3-ext:changing-children-changes-vsprawl-mixin
     clim3:vscroll)
  ((%horizontal :initarg :horizontal :reader horizontal-p)
   (%vertical :initarg :vertical :reader vertical-p))
  (:default-initargs :vsprawl nil))

(defmethod clim3-ext:scrollable-p ((zone filling-viewport) orientation)
  (ecase orientation
    (:horizontal (horizontal-p zone))
    (:vertical (vertical-p zone))))

(defmethod clim3-layout::scrollee-width ((zone filling-viewport) width natural-width)
  (max width (call-next-method)))

(defun filling-width (zone width)
  (clim3-ext:ensure-hsprawl-valid zone)
  (clim3-layout::scrollee-width zone width (clim3-sprawl:size (clim3:hsprawl zone))))

(defmethod clim3-ext:compute-vsprawl ((zone filling-viewport))
  (let ((child (clim3:child zone)))
    (setf (clim3-ext:vsprawl zone)
	  (if (null child)
	      (clim3-sprawl:sprawl 0 0 nil)
	      (progn (clim3-ext:ensure-vsprawl-valid child)
		     (clim3:vsprawl child))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone filling-viewport) width)
  (clim3-ext:vsprawl-for-width (clim3:child zone) (filling-width zone width)))

(defmethod clim3-ext:impose-child-layouts ((zone filling-viewport))
  (let ((child (clim3:child zone))
	(width (filling-width zone (clim3:width zone)))
	(height (clim3:height zone)))
    (cond ((vertical-p zone)
	   (clim3-layout::impose-vscroll-layout zone width height))
	  ((not (null child))
	   (clim3-ext:vsprawl-for-width child width)
	   (clim3-ext:impose-size child width height)
	   (clim3-layout::limit-child-position zone child)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class AUTOMATIC-SCROLLER.

(defclass automatic-scroller (scroller)
  ((%horizontal-bar :initarg :horizontal-bar :reader horizontal-bar)
   (%vertical-bar :initarg :vertical-bar :reader vertical-bar)))

(defun make-automatic-scroller (child horizontal vertical)
  (let* ((view (make-instance 'filling-viewport :child child
		 :horizontal horizontal :vertical vertical))
	 (hbar (and horizontal (hscrollbar view)))
	 (vbar (and vertical (vscrollbar view)))
	 (zone (make-instance 'automatic-scroller :viewport view
		 :horizontal-bar hbar :vertical-bar vbar)))
    (setf (clim3:children zone)
	  (remove nil (list view (make-instance 'focus-mark :gadget zone)
			    hbar vbar)))
    zone))

(defun scroll-sprawl (sprawl bar)
  (if (null bar)
      sprawl
      (clim3-sprawl:sprawl 0 (clim3-sprawl:size sprawl) nil)))

(defmethod clim3-ext:compute-hsprawl ((zone automatic-scroller))
  (clim3-ext:ensure-hsprawl-valid (viewport zone))
  (setf (clim3-ext:hsprawl zone)
	(scroll-sprawl (clim3:hsprawl (viewport zone)) (horizontal-bar zone))))

(defmethod clim3-ext:compute-vsprawl ((zone automatic-scroller))
  (clim3-ext:ensure-vsprawl-valid (viewport zone))
  (setf (clim3-ext:vsprawl zone)
	(scroll-sprawl (clim3:vsprawl (viewport zone)) (vertical-bar zone))))

(defmethod clim3-ext:compute-height-depends-on-width-p ((zone automatic-scroller))
  (or (horizontal-bar zone)
      (clim3-ext:height-depends-on-width-p (viewport zone))))

(defun needed-bar-height (zone width)
  (let ((bar (horizontal-bar zone)))
    (if (and bar (> (filling-width (viewport zone) width) width))
	(clim3-sprawl:size (clim3-ext:vsprawl-for-width bar width))
	0)))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone automatic-scroller) width)
  (scroll-sprawl (add-space (clim3-ext:vsprawl-for-width (viewport zone) width)
			    (needed-bar-height zone width))
		 (vertical-bar zone)))

;;; The client can set the sprawls of the scroller.  Ask the view itself
;;; what it needs at the full width.  If a vertical bar is needed then,
;;; keep it and check once more whether a horizontal one is needed too.
(defun automatic-view-size (zone width height)
  (let ((bar (vertical-bar zone))
	(h (max 0 (- height (needed-bar-height zone width)))))
    (if (and bar (> (clim3-sprawl:size
		     (clim3-ext:vsprawl-for-width (viewport zone) width)) h))
	(let ((w (max 0 (- width (clim3-sprawl:size (clim3:hsprawl bar))))))
	  (values w (max 0 (- height (needed-bar-height zone w)))))
	(values width h))))

(defmethod clim3-ext:impose-child-layouts ((zone automatic-scroller))
  (clim3-ext:map-over-children #'clim3-ext:ensure-hsprawl-valid zone)
  (let ((width (clim3:width zone)) (height (clim3:height zone)))
    (multiple-value-bind (w h) (automatic-view-size zone width height)
      (flet ((place (child x y width height)
	       (when child
		 (clim3-ext:vsprawl-for-width child width)
		 (impose-area child x y width height))))
	(place (viewport zone) 0 0 w h)
	(place (second (clim3:children zone)) 0 0 width height)
	(place (horizontal-bar zone) 0 h w (- height h))
	(place (vertical-bar zone) w 0 (- width w) h)))))
