;;; Following the pointer from the press of a button to its release.

(cl:in-package #:clim3-input)

(defclass tracker ()
  ((%relative-to :initarg :relative-to :reader relative-to)
   (%motion :initarg :motion :reader motion)
   ;; NIL when the function has been called.
   (%end :initarg :end :accessor end)))

(defun end-tracking (tracker &optional hpos vpos)
  (let ((end (shiftf (end tracker) nil)))
    (unless (null end)
      (funcall end hpos vpos))))

(defmethod clim3:handle-event ((tracker tracker) (event clim3:motion-event))
  (multiple-value-call (motion tracker)
    (clim3:event-position event (relative-to tracker))))

(defmethod clim3:handle-event
    ((tracker tracker) (event clim3:button-release-event))
  (when (null (clim3:event-buttons event))
    (multiple-value-call #'end-tracking tracker
      (clim3:event-position event (relative-to tracker)))))

(defmethod clim3:handle-event
    ((tracker tracker) (event clim3:capture-lost-event))
  (end-tracking tracker))

;;; Let ZONE capture the pointer, and return at once.  From then on, and
;;; until all buttons are up, MOTION is called with the position of the
;;; pointer each time it moves.  END is called exactly once: with the
;;; position of the release, or with NIL and NIL if the pointer was lost
;;; before that.  See CAPTURED-ZONE for the reasons.  If ZONE is not
;;; connected, END is called with NIL and NIL before this function
;;; returns.  The positions are relative to RELATIVE-TO, a zone in the
;;; same window, which must be given if ZONE itself is moved.
;;;
;;; This function is typically called by a method on HANDLE-EVENT for the
;;; press of a button.  ZONE itself gets no event of the pointer after
;;; that.  If no button is down, the pointer is followed until one has
;;; been pressed and released.
(defun clim3:track-pointer (zone &key motion end (relative-to zone))
  (let ((tracker (make-instance 'tracker
		   :relative-to relative-to
		   :motion (or motion (constantly nil))
		   :end (or end (constantly nil)))))
    (unless (clim3-ext:capture-pointer (clim3-ext:client zone) zone tracker)
      (end-tracking tracker))
    nil))
