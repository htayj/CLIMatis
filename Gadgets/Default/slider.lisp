(cl:in-package #:clim3-gadgets-default)

;;; The bar and the ditch look like the ones of a scrollbar.

(defclass slider (clim3-gadgets:slider)
  ())

(defmethod clim3-gadgets:slider-parts ((slider slider))
  (ecase (clim3-gadgets:orientation slider)
    (:horizontal
     (values (make-instance 'hbar) (make-instance 'hditch)
	     *scrollbar-thickness*))
    (:vertical
     (values (make-instance 'vbar) (make-instance 'vditch)
	     *scrollbar-thickness*))))
