;;; A zone that triggers its action when the button of the mouse is
;;; released, provided that the pointer is inside it then.  Leaving the
;;; zone before that is a way of changing one's mind.

(cl:in-package #:clim3-gadgets)

(defclass release-action (clim3:action)
  (;; The name of the button that has been pressed, or NIL.
   (%armed-button :initform nil :accessor armed-button)
   (%entered-p :initform nil :accessor entered-p)))

(defmethod clim3:enter progn ((zone release-action))
  (setf (entered-p zone) t))

(defmethod clim3:leave progn ((zone release-action))
  (setf (entered-p zone) nil))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:button-press-event))
  (cond ((and (clim3:event-matches-p event :select)
	      (clim3:sensitive-p zone))
	 (setf (armed-button zone) (clim3:event-button event)))
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:button-release-event))
  (cond ((eq (clim3:event-button event) (armed-button zone))
	 (setf (armed-button zone) nil)
	 (when (and (entered-p zone) (clim3:sensitive-p zone))
	   (throw :accept (clim3:action zone)))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:capture-lost-event))
  (setf (armed-button zone) nil)
  t)
