(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Gestures.

;;; Each element is a list of the name of a gesture, and a button and
;;; modifiers.
(defparameter *gestures*
  '((:select :button-1)
    (:describe :button-2)
    (:menu :button-3)
    (:edit :button-1 :meta)))

;;; This is the only function that knows which button a gesture is.
(defun gesture-matches-p (event name)
  (let ((specification (rest (assoc name *gestures* :test #'eq))))
    (and (typep event 'clim3:button-press-event)
	 (not (null specification))
	 (eq (clim3:event-button event) (first specification))
	 (null (set-exclusive-or (remove :lock (clim3:event-modifiers event))
				 (rest specification))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TRANSLATOR.
;;;
;;; A translator says that a gesture on a presentation of one type
;;; answers a request for another one.

(defclass clim3:translator ()
  ((%name :initarg :name :reader clim3:translator-name)
   (%from-type :initarg :from-type :reader from-designator)
   (%to-type :initarg :to-type :reader to-designator)
   ;; The name of a gesture, or T for any gesture.
   (%gesture :initform :select :initarg :gesture
	     :reader clim3:translator-gesture)
   (%priority :initform 0 :initarg :priority
	      :reader clim3:translator-priority)
   ;; True if the translator is good for a menu.
   (%menu-p :initform t :initarg :menu :reader clim3:translator-menu-p)
   (%tester :initform (constantly t) :initarg :tester :reader tester)
   ;; A string, or a function of the object and a stream, or NIL.
   (%documentation :initform nil :initarg :documentation
		   :reader translator-documentation)
   ;; True if the function is called for what it does.
   (%action-p :initform nil :initarg :action :reader action-p)
   (%function :initarg :function :reader translator-function)))

(defmethod print-object ((translator clim3:translator) stream)
  (print-unreadable-object (translator stream :type t)
    (prin1 (clim3:translator-name translator) stream)))

;;; The types are looked up each time, so that they can be redefined.
(defun from-type (translator)
  (clim3:ptype (from-designator translator)))

(defun to-type (translator)
  (clim3:ptype (to-designator translator)))

;;; In the order of definition.
(defvar *translators* '())

(defun clim3:find-translator (name)
  (find name *translators* :key #'clim3:translator-name :test #'eq))

(defun clim3:remove-translator (name)
  (setf *translators*
	(remove name *translators* :key #'clim3:translator-name :test #'eq))
  name)

;;; A translator with the same name is replaced and keeps its place.
(defun clim3-ext:add-translator (translator)
  (let ((old (clim3:find-translator (clim3:translator-name translator))))
    (setf *translators*
	  (if (null old)
	      (append *translators* (list translator))
	      (substitute translator old *translators* :test #'eq))))
  translator)

;;; Define a translator NAME from FROM-TYPE to TO-TYPE, which are
;;; designators and are not evaluated.  VARIABLE is bound to the object of
;;; the presentation.  The value of BODY is the object to supply, and the
;;; second value, if there is one, is its label.  If BODY does not return
;;; any value, or one that is not good for the request, then the
;;; translator is not applicable.
;;;
;;; Since BODY is evaluated in order to find out whether that is the case,
;;; it must not have side effects.  With the option :ACTION T, it is only
;;; evaluated when the user makes the gesture.  Then nothing is supplied,
;;; and TO-TYPE only says during which requests this is possible.
;;;
;;; If TO-TYPE is T, then the label of the object decides which requests
;;; it is good for.
;;;
;;; The options are GESTURE, PRIORITY, MENU, TESTER, DOCUMENTATION, and
;;; ACTION.  They are evaluated.
(defmacro clim3:define-translator
    (name (from-type to-type) (&rest options) (variable) &body body)
  `(progn
     (clim3-ext:add-translator
      (make-instance 'clim3:translator
	:name ',name
	:from-type ',from-type
	:to-type ',to-type
	:function (lambda (,variable)
		    (declare (ignorable ,variable))
		    ,@body)
	,@options))
     ',name))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Finding translators.
;;;
;;; The label of an object that is translated to T is not known, so what
;;; the user points at is passed as a label, too.

;;; Return a list of the object that TRANSLATOR supplies to CONTEXT for
;;; an object GEM with the label LABEL, and the label of that object.
;;; Return NIL if the translator is not applicable.
(defgeneric translate (translator gem label context))

(defmethod translate ((translator clim3:translator) gem label context)
  (let ((type (clim3:input-context-type context))
	(to-type (to-type translator)))
    (if (and (or (typep to-type 'clim3:universal-type)
		 (clim3:ptype-admits-p type to-type))
	     (clim3-ext:type-matches-p (from-type translator) gem label)
	     (funcall (tester translator) gem))
	(if (action-p translator)
	    (list gem label)
	    (let ((values (multiple-value-list
			   (funcall (translator-function translator) gem))))
	      (if (null values)
		  nil
		  (let ((object (first values))
			(label (cond ((not (null (rest values)))
				      (clim3:ptype (second values)))
				     ((typep to-type 'clim3:universal-type)
				      (clim3:ptype-of (first values)))
				     (t to-type))))
		    (if (clim3-ext:type-matches-p type object label)
			(list object label)
			nil)))))
	nil)))

;;; Supply the object itself.
(defclass identity-translator (clim3:translator) ()
  (:default-initargs
   :name :identity :from-type t :to-type t :function #'identity))

(defmethod translate
    ((translator identity-translator) gem label context)
  (if (and (not (typep label 'clim3:blank-area-type))
	   (clim3-ext:type-matches-p
	    (clim3:input-context-type context) gem label))
      (list gem label)
      nil))

(clim3-ext:add-translator (make-instance 'identity-translator))

;;; GESTURE is T for any gesture, the name of a gesture, or an event.
(defun translator-matches-p (translator gesture)
  (let ((name (clim3:translator-gesture translator)))
    (or (eq gesture t)
	(eq name t)
	(if (typep gesture 'clim3:event)
	    (gesture-matches-p gesture name)
	    (eq gesture name)))))

;;; Return a list with an element (TRANSLATOR . CONTEXT) for each way in
;;; which GESTURE on PRESENTATION does something.  Those for an inner
;;; request come first, then those with a higher priority, and then
;;; those that were defined first.
(defun clim3:applicable-translators
    (presentation contexts &optional (gesture t))
  (if (null contexts)
      '()
      (let ((gem (clim3:gem presentation))
	    (label (clim3:presentation-label presentation))
	    (translators
	      (stable-sort (remove-if-not (lambda (translator)
					    (translator-matches-p
					     translator gesture))
					  *translators*)
			   #'> :key #'clim3:translator-priority)))
	(loop for context in contexts
	      append (loop for translator in translators
			   when (translate translator gem label context)
			     collect (cons translator context))))))

;;; Do what TRANSLATOR does for PRESENTATION.  This function returns only
;;; if nothing is supplied.
(defun clim3:call-translator
    (translator presentation context
     &optional (gesture (clim3:translator-gesture translator)))
  (let ((gem (clim3:gem presentation)))
    (if (action-p translator)
	(funcall (translator-function translator) gem)
	(let ((result (translate translator gem
				 (clim3:presentation-label presentation)
				 context)))
	  (unless (null result)
	    (supply-to context (first result) (second result) gesture))))
    nil))
