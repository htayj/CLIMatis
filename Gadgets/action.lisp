;;; Zones that do something when the button of the mouse is released,
;;; provided that the pointer is inside the zone then.  Leaving the zone
;;; before that is a way of changing one's mind.

(cl:in-package #:clim3-gadgets)

(defclass release-mixin (clim3:visit)
  (;; The name of the button that has been pressed, or NIL, and the name
   ;; of the gesture that the press was.
   (%armed-button :initform nil :accessor armed-button)
   (%armed-gesture :initform nil :accessor armed-gesture)
   (%entered-p :initform nil :accessor entered-p)))

;;; This function is called when ZONE has been clicked on.  GESTURE is
;;; what CLICK-GESTURE returned for the press of the button.
(defgeneric clicked (zone gesture))

;;; Return the name of the gesture if the press EVENT is the start of a
;;; click that ZONE has a use for, or NIL.
(defgeneric click-gesture (zone event))

(defmethod click-gesture ((zone release-mixin) event)
  (if (clim3:event-matches-p event :select) :select nil))

(defmethod clim3:sensitive-p ((zone release-mixin))
  (active-p zone))

(defmethod clim3:enter progn ((zone release-mixin))
  (setf (entered-p zone) t))

(defmethod clim3:leave progn ((zone release-mixin))
  (setf (entered-p zone) nil))

(defmethod clim3-ext:accepts-press-p ((zone release-mixin) event)
  (if (null (click-gesture zone event))
      (call-next-method)
      (clim3:sensitive-p zone)))

;;; The zone acts by itself, so it does not compete with the presentations
;;; around it for a request, even if it is a presentation.
(defmethod clim3-ext:request-rank ((zone release-mixin) gestures)
  (loop for (nil . event) in gestures
	  thereis (and (clim3-ext:accepts-press-p zone event) t)))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:button-press-event))
  (let ((gesture (click-gesture zone event)))
    (cond ((null gesture)
	   (call-next-method))
	  ((clim3:sensitive-p zone)
	   (setf (armed-gesture zone) gesture)
	   (setf (armed-button zone) (clim3:event-button event))
	   t)
	  (t
	   ;; An ACTION would act on the press.
	   nil))))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:button-release-event))
  (cond ((eq (clim3:event-button event) (armed-button zone))
	 (setf (armed-button zone) nil)
	 (when (and (entered-p zone) (clim3:sensitive-p zone))
	   (clicked zone (armed-gesture zone)))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone release-mixin) (event clim3:capture-lost-event))
  (setf (armed-button zone) nil)
  t)

;;; A zone that triggers its action when it is clicked on.  The action
;;; is given in the form described in the file protocol.lisp.
;;;
;;; When the zone has the focus, the space bar and the return key trigger
;;; the action, too.  A click does not give it the focus, so that a zone in
;;; which something is typed or selected keeps it.

(defclass release-action (release-mixin focus-mixin gadget clim3:action)
  ((%action :initarg :action :reader clim3:action)))

(defmethod clim3:command-name ((zone release-action))
  (action-command-name (clim3:action zone)))

(defmethod actions ((zone release-action))
  (list (clim3:action zone)))

(defmethod clicked ((zone release-action) gesture)
  (declare (ignore gesture))
  (perform (clim3:action zone) zone))

(defmethod clim3-ext:press-gives-focus-p ((zone release-action) event)
  (declare (ignore event))
  nil)

(defmethod clim3:handle-event
    ((zone release-action) (event clim3:key-press-event))
  (cond ((and (member (clim3:event-keystroke event) '((#\Space) (#\Return))
		      :test #'equal)
	      (active-p zone))
	 (unless (clim3:event-repeat-p event)
	   (clicked zone :select))
	 t)
	(t
	 (call-next-method))))
