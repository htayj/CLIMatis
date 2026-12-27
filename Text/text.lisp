(in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Text zone.

(defclass text (clim3:monochrome)
  ((%style :initarg :style :reader style)
   (%chars :initarg :chars
	   :initform (make-array 0 :element-type 'character)
	   :reader chars)))

(defmethod (setf clim3-ext:parent) :after ((new-parent null) (zone text))
  (setf (clim3:hsprawl zone) nil)
  (setf (clim3:vsprawl zone) nil))

;;; The zone is wide enough for all of the ink, so the text starts to
;;; the right of the left edge of the zone if the first character
;;; sticks out to the left.
(defun horizontal-extents (port style chars)
  (multiple-value-bind (left right) (clim3:text-ink-extents port style chars)
    (values (min 0 left)
	    (max right (clim3:text-width port style chars)))))

(defmethod clim3-ext:compute-hsprawl ((zone text))
  (setf (clim3-ext:hsprawl zone)
	(multiple-value-bind (left right)
	    (horizontal-extents (clim3-ext:client zone)
				(style zone)
				(chars zone))
	  (let ((width (- right left)))
	    (clim3-sprawl:sprawl width width width)))))

(defmethod clim3-ext:compute-vsprawl ((zone text))
  (setf (clim3-ext:vsprawl zone)
	(let ((height (+ 1 (clim3:text-style-ascent
                            (clim3-ext:client zone) (style zone))
			 (clim3:text-style-descent
			  (clim3-ext:client zone) (style zone)))))
	  (clim3-sprawl:sprawl height height height))))

;;; STRING is copied, so that it can be modified and then used for another
;;; zone.
(defun text (string style color)
  (make-instance 'text :style style :chars (copy-seq string) :color color))
  
;;; The style can have components that come from the default style.
(defmethod clim3-ext:appearance ((zone text))
  (list* (chars zone) (clim3:merge-text-styles (style zone))
	 (call-next-method)))

(defmethod clim3-ext:looks-the-same-anywhere-p ((zone text))
  :clipped)

(defmethod clim3-ext:paint ((zone text))
  (let ((left (horizontal-extents clim3:*port* (style zone) (chars zone))))
    (clim3:with-position ((- left) 0)
      (clim3:paint-text (chars zone) (style zone) (clim3:ink zone)))))

