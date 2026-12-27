(in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class INPUT.
;;;
;;; An input zone is very elastic.  Client code will stick the input
;;; zone in a compound zone on top of some more rigid zones.

(defclass clim3:input (clim3:standard-zone
		 clim3-ext:atomic-mixin)
  ()
  (:default-initargs :vsprawl (clim3-sprawl:sprawl 0 0 nil)
		     :hsprawl (clim3-sprawl:sprawl 0 0 nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class VISIT
;;;
;;; This class is not a subclass of zone.  Rather, it should be used
;;; as a mixin superclass of a custom zone that should detect when the
;;; pointer enters or leaves the zone.
;;;
;;; When the pointer enters the zone, the generic function ENTER is
;;; called with the zone as an argument.  When the pointer leaves the
;;; zone, the generic function LEAVE is called with the zone as an
;;; argument.  When such zones are nested, the pointer is inside all of
;;; them at the same time.

(defgeneric clim3:enter (zone)
  (:method-combination progn))

(defmethod clim3:enter progn (zone)
  (declare (ignore zone))
  nil)

(defgeneric clim3:leave (zone)
  (:method-combination progn))

(defmethod clim3:leave progn (zone)
  (declare (ignore zone))
  nil)

(defclass clim3:visit ()
  ((%inside-p :initform (constantly t)
	      :initarg :inside-p
	      :reader clim3:inside-p)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class CLICKABLE.

(defgeneric clim3:button-press (zone button)
  (:method-combination progn))

(defmethod clim3:button-press progn (zone button)
  (declare (ignore zone button))
  nil)

(defgeneric clim3:button-release (zone button)
  (:method-combination progn))

(defmethod clim3:button-release progn (zone button)
  (declare (ignore zone button))
  nil)

;;; A clickable zone handles every press of a button from when ATTENTION
;;; is called with it until AT-EASE is called with it.  It also handles
;;; the release that belongs to such a press, no matter where the pointer
;;; is by then.  The BUTTON that BUTTON-PRESS and BUTTON-RELEASE are called with
;;; is a list of the name of the button and the names of the modifiers.
;;; Turning the wheel gives a SCROLL-EVENT, which such a zone does not
;;; handle.
(defclass clim3:clickable ()
  ((%attentive-p :initform nil :accessor clim3-ext:attentive-p)))

(defgeneric clim3:attention (zone))

(defmethod clim3:attention ((zone clim3:clickable))
  (setf (clim3-ext:attentive-p zone) t))

(defgeneric clim3:at-ease (zone))

(defmethod clim3:at-ease ((zone clim3:clickable))
  (setf (clim3-ext:attentive-p zone) nil))

(defun button-and-modifiers (event)
  (cons (clim3:event-button event) (clim3:event-modifiers event)))

(defmethod clim3-ext:accepts-press-p ((zone clim3:clickable) event)
  (or (clim3-ext:attentive-p zone) (call-next-method)))

(defmethod clim3:handle-event
    ((zone clim3:clickable) (event clim3:button-press-event))
  (cond ((clim3-ext:attentive-p zone)
	 (clim3:button-press zone (button-and-modifiers event))
	 t)
	(t
	 (call-next-method))))

(defmethod clim3:handle-event
    ((zone clim3:clickable) (event clim3:button-release-event))
  (clim3:button-release zone (button-and-modifiers event))
  t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class MOTION.
;;;
;;; The handler is called with the following arguments:
;;;
;;;   the zone
;;;   hpos
;;;   vpos

(defclass clim3:motion (clim3:input)
  ((%handler :initarg :handler :reader clim3:handler)
   ;; What the port has put into its list for the zone, or NIL.
   (%listing :initform nil :accessor listing)))

(defun clim3:motion (handler)
  (make-instance 'clim3:motion :handler handler))

