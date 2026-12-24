(cl:in-package #:clim3-gadgets-default)

;;; The marks of check boxes and radio boxes.  They are painted by means
;;; of masks that are computed once.

(defparameter *mark-size* 13)

;;; Return a mask in which the opacity of a pixel is the part of it that
;;; is inside, according to the function INSIDE-P.  The arguments of
;;; INSIDE-P are coordinates between -1 and 1.
(defun make-mark-mask (inside-p)
  (let* ((samples 4)
	 (size (* samples *mark-size*))
	 (mask (make-array (list *mark-size* *mark-size*)
			   :element-type 'double-float
			   :initial-element 0d0)))
    (flet ((coordinate (index) (- (/ (+ (* 2 index) 1d0) size) 1)))
      (dotimes (v size mask)
	(dotimes (h size)
	  (when (funcall inside-p (coordinate h) (coordinate v))
	    (incf (aref mask (floor v samples) (floor h samples))
		  (/ 1d0 (* samples samples)))))))))

(defun distance-to-segment (x y x1 y1 x2 y2)
  (let* ((dx (- x2 x1))
	 (dy (- y2 y1))
	 (along (max 0 (min 1 (/ (+ (* (- x x1) dx) (* (- y y1) dy))
				 (+ (* dx dx) (* dy dy)))))))
    (sqrt (+ (expt (- x x1 (* along dx)) 2)
	     (expt (- y y1 (* along dy)) 2)))))

(defparameter *check-mask*
  (make-mark-mask
   (lambda (x y)
     (< (min (distance-to-segment x y -0.5d0 0d0 -0.1d0 0.45d0)
	     (distance-to-segment x y -0.1d0 0.45d0 0.55d0 -0.45d0))
	0.17d0))))

(defun make-disk-mask (radius)
  (make-mark-mask (lambda (x y) (< (+ (* x x) (* y y)) (* radius radius)))))

(defparameter *disk-mask* (make-disk-mask 1d0))

(defparameter *inner-disk-mask* (make-disk-mask 0.83d0))

(defparameter *dot-mask* (make-disk-mask 0.45d0))

(defclass mark (clim3-gadgets:selection-mark)
  ()
  (:default-initargs
   :hsprawl (clim3-sprawl:sprawl *mark-size* *mark-size* *mark-size*)
   :vsprawl (clim3-sprawl:sprawl *mark-size* *mark-size* *mark-size*)))

(defparameter *mark-background* (clim3:make-color 1.0 1.0 1.0))

(defun outline-color ()
  (clim3-gadgets:outline-color clim3-gadgets:*theme*))

(defun mark-color ()
  (clim3-gadgets:gadget-text-color clim3-gadgets:*theme*))

(defclass check-mark (mark) ())

(defmethod clim3-ext:paint ((zone check-mark))
  (clim3:paint-opaque (outline-color))
  (clim3:with-area (1 1 (- *mark-size* 2) (- *mark-size* 2))
    (clim3:paint-opaque *mark-background*))
  (when (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))
    (clim3:paint-mask *check-mask* (mark-color))))

(defclass radio-mark (mark) ())

(defmethod clim3-ext:paint ((zone radio-mark))
  (clim3:paint-mask *disk-mask* (outline-color))
  (clim3:paint-mask *inner-disk-mask* *mark-background*)
  (when (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))
    (clim3:paint-mask *dot-mask* (mark-color))))
