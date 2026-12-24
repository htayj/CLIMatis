;;; A zone that triggers its action when the button of the mouse is
;;; released, provided that the pointer is inside it then.  Leaving the
;;; zone before that is a way of changing one's mind.

(cl:in-package #:clim3-gadgets)

(defclass release-action (clim3:action)
  ((%armed-p :initform nil :accessor armed-p)))

(defun plain-click-p (event)
  (and (eq (clim3:event-button event) :button-1)
       (null (clim3:event-modifiers event))))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:button-press-event))
  (cond ((and (plain-click-p event) (clim3-ext:attentive-p zone))
	 (setf (armed-p zone) t))
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:button-release-event))
  (cond ((and (armed-p zone) (eq (clim3:event-button event) :button-1))
	 (setf (armed-p zone) nil)
	 (when (and (clim3-ext:attentive-p zone)
		    (null clim3-ext:*input-context*))
	   (throw :accept (clim3:action zone)))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:capture-lost-event))
  (setf (armed-p zone) nil)
  t)
