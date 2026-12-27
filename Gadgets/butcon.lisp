(cl:in-package #:clim3-gadgets)

(defclass butcon (clim3:pile release-action)
  ((%highlight-wrap :accessor highlight-wrap)))
  

;;; BUTCON (subclass of PILE)
;;;   CENTER  
;;;     BORDER (surrounding label)
;;;       label
;;;   BUTTON-EDGES
;;;   WRAP (for highlighting)
;;;   BASE
;;;   FOCUS-MARK
;;;   COVER (for dimming)

(defmethod initialize-instance :after
    ((gadget butcon) &key label &allow-other-keys)
  (let* ((base-color (clim3-gadgets:foreground-color clim3-gadgets:*theme*))
	 (base (clim3:opaque base-color))
	 (wrap (clim3:wrap))
	 (tt (clim3-gadgets:raise-border-thickness clim3-gadgets:*theme*))
	 (b (clim3:border tt label))
	 (c (clim3:center b)))
    (setf (clim3:depth base) 101)
    (setf (clim3:depth wrap) 100)
    (setf (highlight-wrap gadget) wrap)
    (setf (clim3:children gadget)
	  (list c
		(make-instance 'button-edges :gadget gadget :raised-p nil)
		wrap base
		(make-instance 'focus-mark :gadget gadget)
		(make-instance 'cover :gadget gadget)))))

(defmethod clim3:highlight ((zone butcon))
  (let ((color (clim3-gadgets:highlight-color clim3-gadgets:*theme*))
	(opacity (clim3-gadgets:highlight-opacity clim3-gadgets:*theme*)))
    (setf (clim3:children (highlight-wrap zone))
	  (clim3:translucent color opacity))))

(defmethod clim3:unhighlight ((zone butcon))
  (setf (clim3:children (highlight-wrap zone))
	nil))

(defun butcon (label action &key (enabled-p t))
  (make-instance 'butcon
    :label label
    :action action
    :enabled-p enabled-p))
