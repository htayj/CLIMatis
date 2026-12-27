(cl:in-package #:clim3-gadgets-default)

;;; The marks of check boxes and radio boxes.

(defparameter *mark-size* 13)

(defparameter *check-path*
  (clim3:polyline-path '((3 . 6.5) (5.5 . 9.5) (10 . 3.5))))

(defparameter *check-line-style*
  (clim3:line-style :thickness 2 :joint :round :cap :round))

;;; Return the path of a disk in the center of a mark.
(defun disk-path (diameter)
  (let ((center (/ *mark-size* 2))
	(radius (/ diameter 2)))
    (clim3:ellipse-path center center radius radius)))

(defparameter *disk-path* (disk-path *mark-size*))

(defparameter *inner-disk-path* (disk-path (- *mark-size* 2)))

(defparameter *dot-path* (disk-path 6))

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

(defmethod clim3-ext:appearance ((zone check-mark))
  (list (outline-color) (mark-color) (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone check-mark))
  t)

(defmethod clim3-ext:paint ((zone check-mark))
  (clim3:paint-opaque *mark-background*)
  (clim3-gadgets::paint-band 1 (outline-color) *mark-size* *mark-size*)
  (when (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))
    (clim3:stroke-path *check-path* (mark-color) *check-line-style*)))

(defclass radio-mark (mark) ())

(defmethod clim3-ext:appearance ((zone radio-mark))
  (list (outline-color) (mark-color) (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone radio-mark))
  t)

(defmethod clim3-ext:paint ((zone radio-mark))
  (clim3:fill-path *disk-path* (outline-color))
  (clim3:fill-path *inner-disk-path* *mark-background*)
  (when (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))
    (clim3:fill-path *dot-path* (mark-color))))
