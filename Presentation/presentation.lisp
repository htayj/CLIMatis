(cl:in-package #:clim3-presentation)

(defparameter clim3:*presentation-highlight-color*
  (clim3:make-color 0.5 1.0 0.5))

(defparameter *default-presentation-text-color* (clim3:make-color 0.0 0.0 0.0))
(defparameter clim3:*presentation-text-color* *default-presentation-text-color*)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PRESENTATION.
;;;
;;; This class is a subclass of VISIT.  In addition, it contains an
;;; underlying object, called the GEM, and a label.  The label is the
;;; presentation type that the object is presented as.  If none is
;;; given, it is the one that PTYPE-OF returns for the object.
;;;
;;; What a gesture does is decided by the translators.  Only the pointed
;;; zone accepts a gesture, so one that does not do anything to it is not
;;; offered to the presentations that contain it.

(defclass clim3:presentation (clim3:visit)
  ((%gem :initarg :gem :reader clim3:gem)
   (%label :initform nil :initarg :type)))

(defmethod clim3-ext:slot-roles append ((zone clim3:presentation))
  '((%gem :object)))

(defgeneric clim3:presentation-label (presentation))

(defmethod clim3:presentation-label ((presentation clim3:presentation))
  (let ((type (slot-value presentation '%label)))
    (if (null type)
	(clim3:ptype-of (clim3:gem presentation))
	(clim3:ptype type))))

(defmethod clim3:sensitive-p ((zone clim3:presentation))
  (or (not (null (innermost-request zone (clim3-ext:press-gestures))))
      (call-next-method)))

;;; Return true if some translator is applicable.
(defun handle-gesture (presentation event)
  (let ((applicable (clim3:applicable-translators
		     presentation (requests-for-zone presentation) event)))
    (cond ((null applicable)
	   nil)
	  ((some #'drag-p applicable)
	   (prepare-drag presentation event)
	   t)
	  (t
	   (perform-best applicable presentation event)
	   t))))

(defun drag-p (entry)
  (typep (car entry) 'clim3:drag-translator))

;;; APPLICABLE is as the value of APPLICABLE-TRANSLATORS.
(defun perform-best (applicable presentation event)
  (unless (null applicable)
    (destructuring-bind (translator . context) (first applicable)
      (clim3:call-translator translator presentation context
			     (event-gesture event translator)))))

(defun event-gesture (event translator)
  (let ((name (clim3:translator-gesture translator)))
    (if (eq name t)
	(first (clim3:event-gestures event))
	name)))

(defmethod clim3-ext:accepts-press-p ((zone clim3:presentation) event)
  (or (and (eq zone clim3-ext:*pointed-zone*)
	   (not (clim3-input::reserved-press-p zone event))
	   (not (null (clim3:applicable-translators
		       zone (requests-for-zone zone) event))))
      (call-next-method)))

(defmethod clim3-ext:press-effect ((zone clim3:presentation) event)
  (let ((applicable (clim3:applicable-translators
		     zone (requests-for-zone zone) event)))
    (if (null applicable)
	(call-next-method)
	(destructuring-bind (translator . context) (first applicable)
	  (list translator context (clim3:gem zone))))))

(defmethod clim3:handle-event
    ((zone clim3:presentation) (event clim3:button-press-event))
  (or (and (eq zone clim3-ext:*pointed-zone*)
	   (not (clim3-input::reserved-press-p zone event))
	   (handle-gesture zone event))
      (call-next-method)))

;;; Return the position in the input context of the innermost request for
;;; which one of the presses does something.
(defun innermost-request
    (presentation gestures &optional (requests (requests-for-zone presentation)))
  (when (null requests)
    (return-from innermost-request nil))
  (let ((applicable
	  (find-if (lambda (translator)
		     (some (lambda (gesture)
			     (translator-matches-p translator (cdr gesture)))
			   gestures))
		   (clim3:applicable-translators presentation requests)
		   :key #'car)))
    (if (null applicable)
	nil
	(position (cdr applicable) requests :test #'eq))))

(defmethod clim3-ext:request-rank ((zone clim3:presentation) gestures)
  (innermost-request zone gestures))

;;; The target of the keys answers the innermost request, or a request for a
;;; part of that answer.
(defmethod clim3-ext:key-target-p ((zone clim3:presentation) gestures)
  (let ((requests (requests-for-zone zone)))
    (cond ((typep zone 'clim3:focusable) nil)
	  ((null requests) :later)
	  (t
	   (let ((rank (innermost-request zone gestures requests))
		 (current (position-if-not #'clim3-ext:part-request-p requests)))
	     (and (not (null rank))
		  (or (null current) (<= rank current))))))))

(defmethod clim3-ext:key-object ((zone clim3:presentation))
  (clim3:gem zone))

;;; A menu that a key opens is beside this zone, or at the pointer if it is
;;; NIL.
(defvar clim3-ext:*menu-anchor* nil)

(defmethod clim3-ext:key-action ((zone clim3:presentation) event)
  (let ((applicable (clim3:applicable-translators
		     zone (requests-for-zone zone) event)))
    (if (null applicable)
	nil
	(lambda ()
	  (let ((clim3-ext:*menu-anchor*
		  (if (typep (car (first applicable)) 'clim3:menu-translator)
		      zone
		      nil)))
	    (perform-best applicable zone event))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class ACTION.
;;;
;;; A presentation of an action, with the label COMMAND.  It says what it
;;; does, so it is a boundary for the presentations inside it.

(defgeneric clim3:command-name (zone))

(defgeneric clim3:action (zone))

(defclass clim3:action (clim3:presentation)
  ((%command-name :initarg :command-name :reader clim3:command-name))
  (:default-initargs :type 'clim3:command))

(defmethod clim3:gem ((zone clim3:action))
  (clim3:action zone))

(defmethod clim3-ext:request-rank ((zone clim3:action) gestures)
  (if (null (innermost-request zone gestures)) nil t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The blank area.
;;;
;;; The press of a button that no zone accepts is given to the button
;;; handler.  Unless client code has its own one, that is a gesture on
;;; the blank area, provided that no zone is pointed at.

(defparameter *blank-area*
  (make-instance 'clim3:presentation
    :gem (make-instance 'blank-area) :type 'clim3:blank-area))

;;; The button handler is told about the wheel by means of these codes.
(defparameter *wheel-button-codes* '(4 5 6 7))

(defmethod clim3:handle-button-press :after
    ((button-handler clim3:null-button-handler) button-code modifiers)
  (unless (or (null clim3-ext:*input-context*)
	      (not (null (pointed-zone (pointer-state))))
	      (member button-code *wheel-button-codes*))
    (destructuring-bind (button . modifiers)
	(clim3:standard-button-decoder button-code modifiers)
      (handle-gesture *blank-area*
		      (make-instance 'clim3:button-press-event
			:button button :modifiers modifiers)))))
