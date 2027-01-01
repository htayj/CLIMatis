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
  (let* ((base (theme-fill :foreground))
	 (wrap (clim3:wrap))
         (b (metric-border :raise (if (stringp label) (text label) label)))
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
  (setf (clim3:children (highlight-wrap zone))
        (make-instance 'button-feedback :gadget zone)))

(defmethod clim3:unhighlight ((zone butcon))
  (setf (clim3:children (highlight-wrap zone))
	nil))

(defun butcon (label action &key (enabled-p t))
  (make-instance 'butcon
    :label label
    :action action
    :enabled-p enabled-p))
