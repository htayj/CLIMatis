;;; Zones that do something when the button of the mouse is released,
;;; provided that the pointer is inside the zone then.  Leaving the zone
;;; before that is a way of changing one's mind.

(cl:in-package #:clim3-gadgets)

(defclass release-mixin (clim3:visit)
  ((%armed-p :initform nil :accessor armed-p)
   (%entered-p :initform nil :accessor entered-p)))

;;; This function is called when ZONE has been clicked on.  EVENT is the
;;; release of the button.
(defgeneric clicked (zone event))

;;; Return true if the press EVENT is the start of a click on ZONE.
(defgeneric click-start-p (zone event))

(defun plain-click-p (event)
  (and (eq (clim3:event-button event) :button-1)
       (null (clim3:event-modifiers event))))

(defmethod click-start-p ((zone release-mixin) event)
  (plain-click-p event))

(defmethod clim3:sensitive-p ((zone release-mixin))
  (active-p zone))

(defmethod clim3:enter progn ((zone release-mixin))
  (setf (entered-p zone) t))

(defmethod clim3:leave progn ((zone release-mixin))
  (setf (entered-p zone) nil))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:button-press-event))
  (cond ((and (click-start-p zone event) (clim3:sensitive-p zone))
	 (setf (armed-p zone) t))
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:button-release-event))
  (cond ((and (armed-p zone) (eq (clim3:event-button event) :button-1))
	 (setf (armed-p zone) nil)
	 (when (and (entered-p zone) (clim3:sensitive-p zone))
	   (clicked zone event))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:capture-lost-event))
  (setf (armed-p zone) nil)
  t)

;;; A zone that triggers its action when it is clicked on.  The action
;;; is given in the form described in the file protocol.lisp.

(defclass release-action (release-mixin gadget clim3:action)
  ((%action :initarg :action :reader clim3:action)))

(defmethod clim3:command-name ((zone release-action))
  (action-command-name (clim3:action zone)))

(defmethod actions ((zone release-action))
  (list (clim3:action zone)))

(defmethod clicked ((zone release-action) event)
  (declare (ignore event))
  (perform (clim3:action zone) zone))
