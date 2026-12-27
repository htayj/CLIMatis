(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the field of a dialog looks like.
;;;
;;; A style is a keyword.  The one of a field for text is :TEXT.  The other
;;; ones are gadgets the value of which is the object.  An application can
;;; have methods for its own types and styles.

(define-condition clim3:unsuitable-style (error)
  ((%style :initarg :style :reader unsuitable-style)
   (%style-type :initarg :type :reader type-of-style))
  (:report (lambda (condition stream)
	     (format stream "A field with the style ~s can not show ~a."
		     (unsuitable-style condition)
		     (clim3-presentation:type-description
		      (type-of-style condition))))))

;;; Return the style of a field for TYPE for which the application has not
;;; asked for any.
(defgeneric clim3:field-style (type))

(defmethod clim3:field-style (type)
  (declare (ignore type))
  :text)

(defmethod clim3:field-style ((type clim3:boolean-type))
  :toggle)

;;; Typing the beginning of a name is faster than looking for it in a menu
;;; that does not fit on the screen.
(defparameter *longest-menu* 30)

(defmethod clim3:field-style ((type clim3:member-type))
  (let ((choices (clim3:choices type)))
    (cond ((null (nthcdr 4 choices)) :radio)
	  ((null (nthcdr *longest-menu* choices)) :option)
	  (t :text))))

(defmethod clim3:field-style ((type clim3:subset-type))
  (if (null (nthcdr 6 (clim3:choices type))) :check :list))

;;; Return a new zone that contains one instance of VALUE-GADGET, the value of
;;; which is a member of TYPE.  It is VALUE if VALUE-P is true.  Otherwise the
;;; gadget shows what it likes, and if that is not a member of TYPE, then the
;;; field does not have a value yet.  ON-CHANGE and ENABLED-P are for the
;;; gadget.  ON-CHANGE is a function that has to be called with the gadget and
;;; the new value, as VALUE-CHANGED does.
(defgeneric clim3-ext:make-field-control
    (style type &key value value-p on-change enabled-p))

(defmethod clim3-ext:make-field-control
    (style type &key value value-p on-change enabled-p)
  (declare (ignore value value-p on-change enabled-p))
  (error 'clim3:unsuitable-style :style style :type type))

(defmethod clim3-ext:make-field-control
    ((style (eql :text)) type &key value value-p on-change (enabled-p t))
  (apply #'clim3:typed-field type :on-change on-change :enabled-p enabled-p
	 (if value-p (list :value value) '())))

(defmethod clim3-ext:make-field-control
    ((style (eql :toggle)) (type clim3:boolean-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (clim3-gadgets:toggle "" :value value :on-change on-change
			   :enabled-p enabled-p))

(defun call-with-choices (function type &rest arguments)
  (apply function (clim3:choices type)
	 :test (clim3-presentation::test type)
	 :label (lambda (choice) (clim3-presentation::choice-name type choice))
	 arguments))

(defmethod clim3-ext:make-field-control
    ((style (eql :radio)) (type clim3:member-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (call-with-choices #'clim3-gadgets:radio-box type
		     :value value :on-change on-change :enabled-p enabled-p))

(defmethod clim3-ext:make-field-control
    ((style (eql :option)) (type clim3:member-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (call-with-choices #'clim3-gadgets:option-pane type
		     :value value :on-change on-change :enabled-p enabled-p))

(defmethod clim3-ext:make-field-control
    ((style (eql :check)) (type clim3:subset-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (call-with-choices #'clim3-gadgets:check-box type
		     :value value :on-change on-change :enabled-p enabled-p))

(defparameter *list-height* 110)

(defun list-control (type mode value on-change enabled-p)
  (clim3:vframe *list-height* *list-height* *list-height*
		(call-with-choices #'clim3-gadgets:list-box type
				   :mode mode :value value
				   :on-change on-change
				   :enabled-p enabled-p)))

(defmethod clim3-ext:make-field-control
    ((style (eql :list)) (type clim3:subset-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (list-control type :some value on-change enabled-p))

(defmethod clim3-ext:make-field-control
    ((style (eql :list)) (type clim3:member-type)
     &key value value-p on-change (enabled-p t))
  (declare (ignore value-p))
  (list-control type :one value on-change enabled-p))

(defparameter *slider-width* 200)

(defmethod clim3-ext:make-field-control
    ((style (eql :slider)) (type clim3:real-type)
     &key value value-p on-change (enabled-p t))
  (let ((low (clim3:low type))
	(high (clim3:high type)))
    (when (or (null low) (null high))
      (error 'clim3:unsuitable-style :style style :type type))
    (clim3:hframe *slider-width* *slider-width* *slider-width*
		  (clim3-gadgets:slider
		   :min low :max high :value (if value-p value low)
		   :step (if (typep type 'clim3:integer-type) 1 nil)
		   :show-value t
		   :on-change on-change :enabled-p enabled-p))))
