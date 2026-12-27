(cl:in-package #:clim3-text)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class INDENTED.
;;;
;;; This is a wrap with a margin on either side.  A transcript puts a block
;;; into one when there are margins.

(defclass indented (clim3:wrap)
  ((%left :initarg :left :reader left)
   (%right :initarg :right :reader right)))

(defun space-between-margins (zone width)
  (max 0 (- width (left zone) (right zone))))

(defmethod clim3-ext:compute-hsprawl ((zone indented))
  (call-next-method)
  (let ((margins (+ (left zone) (right zone))))
    (setf (clim3-ext:hsprawl zone)
	  (clim3-sprawl:combine-in-series
	   (list (clim3:hsprawl zone)
		 (clim3-sprawl:sprawl margins margins margins))))))

(defmethod clim3-ext:compute-vsprawl-for-width ((zone indented) width)
  (call-next-method zone (space-between-margins zone width)))

(defmethod clim3-ext:impose-child-layouts ((zone indented))
  (let ((child (clim3:children zone))
	(width (space-between-margins zone (clim3:width zone))))
    (unless (null child)
      (clim3-ext:ensure-hsprawl-valid child)
      (clim3-ext:vsprawl-for-width child width)
      (setf (clim3-ext:hpos child) (left zone))
      (setf (clim3-ext:vpos child) 0)
      (clim3-ext:impose-size child width (clim3:height zone)))))
