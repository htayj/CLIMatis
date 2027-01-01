(cl:in-package #:clim3-layout)

;;;; An abstract scrollbar is a zone that has two aspects to it.
;;;;
;;;; The first aspect is that it OBSERVES another zone, called the
;;;; SCROLLER.  The scroller is not a child of the scrollbar zone, but
;;;; the scrollbar zone contains a reference to the scroller.  The
;;;; scrollbar zone observes the relative position and size of the
;;;; single child of the scroller, called the SCROLLEE.
;;;;
;;;; The second aspect has to do with how the relative position and
;;;; size of the SCROLLEE is reflected in the scrollbar zone itself.
;;;; More about this aspect below.
;;;;
;;;; For a scrollbar zone, one dimension is called the VARIABLE
;;;; dimension and the other dimension is called the FIXED dimension,
;;;; even though, of course, no dimension is ever fixed.  In the case
;;;; of a vertical scrollbar, the HEIGHT is the variable dimension and
;;;; the WIDTH is the fixed dimension.  In the horizontal case, it's
;;;; the other way around.
;;;;
;;;; As far as the fixed dimension is concerned, the scrollbar zone
;;;; always imposes a position of 0 and its own size on its child.
;;;;
;;;; In the variable dimension, the scrollbar zone imposes a size and
;;;; position that depends on the analogous position of the scroller.

(defclass clim3:scrollbar (clim3:standard-zone
                           clim3-ext:at-most-one-child-mixin
                           ;; The handle minimum affects its own layout,
                           ;; not the elastic track's requested extent.
                           clim3-ext:changing-child-hsprawl-changes-nothing-mixin
                           clim3-ext:changing-child-vsprawl-changes-nothing-mixin
                           clim3-ext:changing-child-position-not-allowed-mixin
			   clim3-ext:child-depth-insignificant-mixin)
  ((%scroller :initarg :scroller :reader scroller))
  (:default-initargs :vsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :hsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;; Return the position of the bar, given the scroll position, the
;;; largest scroll position, and the largest position of the bar.  The
;;; bar only touches an end of the scrollbar if the scrollee is at the
;;; corresponding end, unless there is no room for that.
(defun bar-position (position limit travel)
  (let ((bar-position (round (* (/ position (max 1 limit)) travel))))
    (if (and (< 0 position limit) (>= travel 2))
	(max 1 (min (1- travel) bar-position))
	bar-position)))

;;; Compute the position and the size of the bar in the variable
;;; dimension, given the position and the size of the scrollee, the
;;; size of the scroller, the size of the scrollbar zone and the
;;; smallest size that the bar is allowed to have, all in the variable
;;; dimension.  Return the position and the size as two values.
(defun bar-geometry (scrollee-pos scrollee-size scroller-size size bar-min-size)
  (flet ((bar-size (visible-size)
	   (min size
		(max bar-min-size
		     (round (* (/ visible-size (max 1 scrollee-size))
			       size))))))
    (cond ((and (>= scrollee-pos 0)
		(<= (+ scrollee-pos scrollee-size)
		    scroller-size))
	   ;; The scrollee is entirely visible.
	   (values 0 size))
	  ((and (<= scrollee-pos 0)
		(>= (+ scrollee-pos scrollee-size)
		    scroller-size))
	   ;; The entire scroller is covered by the scrollee.  We set
	   ;; the bar size so that it has the same fraction of the
	   ;; size of the scrollbar as the scroller size has to the
	   ;; scrollee size, except that we make a limit as to how
	   ;; small it can be.
	   (let ((bar-size (bar-size scroller-size)))
	     (values (bar-position (- scrollee-pos)
				   (- scrollee-size scroller-size)
				   (max 0 (- size bar-size)))
		     bar-size)))
	  ((> scrollee-pos 0)
	   (values 0 (bar-size (- scroller-size scrollee-pos))))
	  (t
	   (let ((bar-size (bar-size (+ scrollee-pos scrollee-size))))
	     (values (- size bar-size) bar-size))))))

;;; Impose the size and the position of the bar.  The scrollbar can be
;;; laid out before the scroller, so we must make sure that the layout of
;;; the scroller is the final one.
(defun impose-bar-layout (zone orientation)
  (let* ((bar (clim3:children zone))
	 (scroller (scroller zone))
	 (scrollee (clim3:children scroller))
	 (size (view-size zone orientation)))
    (clim3-ext:ensure-layout-valid scroller)
    (clim3-ext:ensure-hsprawl-valid bar)
    (clim3-ext:ensure-vsprawl-valid bar)
    (multiple-value-bind (bar-position bar-size)
	(if (null scrollee)
	    (values 0 size)
	    (bar-geometry (scrollee-position scrollee orientation)
			  (view-size scrollee orientation)
			  (view-size scroller orientation)
			  size
			  (clim3-sprawl:min-size
			   (ecase orientation
			     (:horizontal (clim3:hsprawl bar))
			     (:vertical (clim3:vsprawl bar))))))
      (ecase orientation
	(:horizontal
	 (clim3-ext:impose-size bar bar-size (clim3:height zone))
	 (setf (clim3-ext:hpos bar) bar-position))
	(:vertical
	 (clim3-ext:impose-size bar (clim3:width zone) bar-size)
	 (setf (clim3-ext:vpos bar) bar-position))))))

(defclass clim3:vscrollbar (clim3:scrollbar)
  ())

;;; The default method.  It can be overridden.
(defmethod clim3-ext:impose-child-layouts ((zone clim3:vscrollbar))
  (impose-bar-layout zone :vertical))

(defun clim3:vscrollbar (scroller bar-zone)
  (make-instance 'clim3:vscrollbar
    :scroller scroller
    :children bar-zone))

(defclass clim3:hscrollbar (clim3:scrollbar)
  ())

;;; The default method.  It can be overridden.
(defmethod clim3-ext:impose-child-layouts ((zone clim3:hscrollbar))
  (impose-bar-layout zone :horizontal))

(defun clim3:hscrollbar (scroller bar-zone)
  (make-instance 'clim3:hscrollbar
    :scroller scroller
    :children bar-zone))
