(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PRESENTATION.
;;;
;;; This class is a subclass of VISIT.  In addition, it contains an
;;; underlying object, called the GEM, and a label.  The label is the
;;; presentation type that the object is presented as.  If none is
;;; given, it is the one that PTYPE-OF returns for the object.
;;;
;;; What a gesture does is decided by the translators.  An event that
;;; does not do anything to a presentation is offered to the ones that
;;; contain it.

(defclass clim3:presentation (clim3:visit)
  ((%gem :initarg :gem :reader clim3:gem)
   (%label :initform nil :initarg :type)))

(defgeneric clim3:presentation-label (presentation))

(defmethod clim3:presentation-label ((presentation clim3:presentation))
  (let ((type (slot-value presentation '%label)))
    (if (null type)
	(clim3:ptype-of (clim3:gem presentation))
	(clim3:ptype type))))

(defmethod clim3:sensitive-p ((zone clim3:presentation))
  (or (not (null (clim3:applicable-translators
		  zone clim3-ext:*input-context*)))
      (call-next-method)))

;;; Return true if some translator is applicable.
(defun handle-gesture (presentation event)
  (let ((best (first (clim3:applicable-translators
		      presentation clim3-ext:*input-context* event))))
    (cond ((null best)
	   nil)
	  (t
	   (clim3:call-translator (car best) presentation (cdr best)
				  (event-gesture event (car best)))
	   t))))

(defun event-gesture (event translator)
  (let ((name (clim3:translator-gesture translator)))
    (if (eq name t)
	(find-if (lambda (name) (gesture-matches-p event name))
		 (mapcar #'first *gestures*))
	name)))

(defmethod clim3:handle-event
    ((zone clim3:presentation) (event clim3:button-press-event))
  (or (handle-gesture zone event) (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ACTION.
;;;
;;; A presentation of an action, with the label COMMAND.

(defgeneric clim3:command-name (zone))

(defgeneric clim3:action (zone))

(defclass clim3:action (clim3:presentation)
  ((%command-name :initarg :command-name :reader clim3:command-name))
  (:default-initargs :type 'clim3:command))

(defmethod clim3:gem ((zone clim3:action))
  (clim3:action zone))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The blank area.
;;;
;;; The press of a button that no zone accepts is given to the button
;;; handler.  Unless client code has its own one, that is a gesture on
;;; the blank area.

(defparameter *blank-area*
  (make-instance 'clim3:presentation
    :gem (make-instance 'blank-area) :type 'clim3:blank-area))

;;; The button handler is told about the wheel by means of these codes.
(defparameter *wheel-button-codes* '(4 5 6 7))

(defmethod clim3:handle-button-press :after
    ((button-handler clim3:null-button-handler) button-code modifiers)
  (unless (or (null clim3-ext:*input-context*)
	      (member button-code *wheel-button-codes*))
    (destructuring-bind (button . modifiers)
	(clim3:standard-button-decoder button-code modifiers)
      (handle-gesture *blank-area*
		      (make-instance 'clim3:button-press-event
			:button button :modifiers modifiers)))))
