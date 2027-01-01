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

(defun mark-background ()
  (clim3-gadgets::role-paper 'clim3:editable-field
                             (clim3-gadgets:field-color clim3-gadgets:*theme*)))

(defmethod clim3-ext:appearance :around ((zone mark))
  (list (clim3-gadgets::monochrome-p) (mark-background) (call-next-method)))

(defun outline-color ()
  (clim3-gadgets:outline-color clim3-gadgets:*theme*))

(defun mark-color ()
  (clim3-gadgets::role-ink 'clim3:gadget-label))

(defclass check-mark (mark) ())

(defmethod clim3-ext:appearance ((zone check-mark))
  (list (outline-color) (mark-color) (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone check-mark))
  t)

(defmethod clim3-ext:paint ((zone check-mark))
  (clim3:paint-opaque (mark-background))
  (clim3-gadgets::paint-band 1 (outline-color) *mark-size* *mark-size*)
  (when (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))
    (if (clim3-gadgets::monochrome-p)
        (loop for x from 3 to 9 do
          (clim3:with-area (x x 1 1) (clim3:paint-opaque (mark-color)))
          (clim3:with-area (x (- 12 x) 1 1) (clim3:paint-opaque (mark-color))))
        (clim3:stroke-path *check-path* (mark-color) *check-line-style*))))

(defclass radio-mark (mark) ())

(defmethod clim3-ext:appearance ((zone radio-mark))
  (list (outline-color) (mark-color) (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone radio-mark))
  t)

(defmethod clim3-ext:paint ((zone radio-mark))
  (let ((selected (clim3-gadgets:selected-p (clim3-gadgets:gadget zone))))
    (if (clim3-gadgets::monochrome-p)
        (flet ((disk (radius ink)
                 (loop for y from (- radius) to radius
                       for half = (isqrt (- (* radius radius) (* y y)))
                       do (clim3:with-area ((- 6 half) (+ 6 y) (1+ (* 2 half)) 1)
                            (clim3:paint-opaque ink)))))
          (disk 6 (outline-color)) (disk 5 (mark-background))
          (when selected (disk 3 (mark-color))))
        (progn
          (clim3:fill-path *disk-path* (outline-color))
          (clim3:fill-path *inner-disk-path* (mark-background))
          (when selected (clim3:fill-path *dot-path* (mark-color)))))))
