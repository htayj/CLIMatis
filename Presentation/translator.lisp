(cl:in-package #:clim3-presentation)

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

;;; Supply the object itself.  Every table has this translator unless
;;; it defines or inherits another one by the same name.
(defclass identity-translator (clim3:translator) ()
  (:default-initargs
   :name :identity :from-type t :to-type t :function #'identity))

(defvar *identity-translator* (make-instance 'identity-translator))

;;; For requests made without a command table.  An application does not
;;; inherit these translators unless it asks to.
(defvar clim3-ext:*default-translator-table* (clim3:make-command-table))

(defun current-translator-table ()
  (if (typep clim3-ext:*command-table* 'clim3:command-table)
      clim3-ext:*command-table*
      clim3-ext:*default-translator-table*))

(defun effective-translators (&optional (table (current-translator-table)))
  (clim3-command:table-translators table *identity-translator*))

(defun clim3:find-translator (name &optional (table (current-translator-table)))
  (find name (effective-translators table)
	:key #'clim3:translator-name :test #'eq))

(defun clim3:remove-translator (name &optional (table (current-translator-table)))
  (clim3-command:set-translator table name nil)
  name)

(defun clim3-ext:add-translator
    (translator &optional (table (current-translator-table)))
  (check-type translator clim3:translator)
  (check-type table clim3:command-table)
  (let ((priority (clim3:translator-priority translator)))
    (check-type priority real)
    (clim3-command:set-translator table (clim3:translator-name translator)
				  translator priority))
  translator)

;;; COMMAND-TABLE is an option of the definition, not of the translator.
;;; The same translator can be installed in several tables.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun require-translator-table (name options)
    (unless (get-properties options '(:command-table))
      (error "Specify :COMMAND-TABLE for the translator ~s.  For requests ~
	      outside an application use CLIM3-EXT:*DEFAULT-TRANSLATOR-TABLE*."
	     name))))

(defun register-translator (class name &rest initargs)
  (let ((table (getf initargs :command-table)))
    (remf initargs :command-table)
    (clim3-ext:add-translator (apply #'make-instance class :name name initargs)
			      table))
  name)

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
;;; The options are COMMAND-TABLE, GESTURE, PRIORITY, MENU, TESTER,
;;; DOCUMENTATION, and ACTION.  They are evaluated.  COMMAND-TABLE is required.
(defmacro clim3:define-translator
    (name (from-type to-type) (&rest options) (variable) &body body)
  (require-translator-table name options)
  `(register-translator 'clim3:translator ',name
     :from-type ',from-type
     :to-type ',to-type
     :function (lambda (,variable)
		 (declare (ignorable ,variable))
		 ,@body)
     ,@options))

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

;;; A diagnostic for bodies that are evaluated just to test applicability.
(defvar clim3-ext:*check-translators-p* nil)

;;; Return a list of what the function of TRANSLATOR returns for ARGUMENTS and
;;; its label, or NIL if that is not good for CONTEXT.
(defun translation (translator context &rest arguments)
  (let* ((to-type (to-type translator))
	 (function (translator-function translator))
	 (values (multiple-value-list (apply function arguments))))
    (when clim3-ext:*check-translators-p*
      (unless (equal values (multiple-value-list (apply function arguments)))
	(error "The translator ~s returned different values for the same arguments."
	       (clim3:translator-name translator))))
    (if (null values)
	nil
	(let ((object (first values))
	      (label (cond ((not (null (rest values)))
			    (clim3:ptype (second values)))
			   ((typep to-type 'clim3:universal-type)
			    (clim3:ptype-of (first values)))
			   (t to-type))))
	  (if (clim3-ext:type-matches-p
	       (clim3:input-context-type context) object label)
	      (list object label)
	      nil)))))

(defmethod translate ((translator clim3:translator) gem label context)
  (let ((type (clim3:input-context-type context))
	(to-type (to-type translator)))
    (if (and (or (typep to-type 'clim3:universal-type)
		 (clim3:ptype-admits-p type to-type))
	     (clim3-ext:type-matches-p (from-type translator) gem label)
	     (funcall (tester translator) gem))
	(if (action-p translator)
	    (list gem label)
	    (translation translator context gem))
	nil)))

(defmethod translate
    ((translator identity-translator) gem label context)
  (if (and (not (typep label 'clim3:blank-area-type))
	   (clim3-ext:type-matches-p
	    (clim3:input-context-type context) gem label))
      (list gem label)
      nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DRAG-TRANSLATOR.
;;;
;;; A drag translator says that dragging a presentation of one type onto a
;;; presentation of another one answers a request.  See the file drag.lisp.

(defclass clim3:drag-translator (clim3:translator)
  ((%destination-type :initarg :destination-type
		      :reader destination-designator)
   ;; Called with both objects.
   (%destination-tester :initform (constantly t) :initarg :destination-tester
			:reader destination-tester)
   ;; A function that returns a zone for the object that is dragged, or NIL.
   (%feedback :initform nil :initarg :feedback :reader feedback)
   ;; A string, or a function of both objects and a stream, or NIL.
   (%drop-documentation :initform nil :initarg :drop-documentation
			:reader drop-documentation)))

;;; Choosing from a menu does not say what the destination is.
(defmethod clim3:translator-menu-p ((translator clim3:drag-translator))
  nil)

;;; Define a translator NAME from FROM-TYPE, dragged onto DESTINATION-TYPE, to
;;; TO-TYPE.  OBJECT and DESTINATION are bound to the objects of the two
;;; presentations.  Everything else is as for DEFINE-TRANSLATOR, except that
;;; the additional options are DESTINATION-TESTER, FEEDBACK, and
;;; DROP-DOCUMENTATION, and that there is no option MENU.  BODY is evaluated
;;; while the pointer moves.
(defmacro clim3:define-drag-translator
    (name (from-type destination-type to-type) (&rest options)
     (object destination) &body body)
  (require-translator-table name options)
  `(register-translator 'clim3:drag-translator ',name
     :from-type ',from-type
     :destination-type ',destination-type
     :to-type ',to-type
     :function (lambda (,object ,destination)
		 (declare (ignorable ,object ,destination))
		 ,@body)
     ,@options))

;;; A drag can start if there is a request that a drop could answer.  Whether
;;; something accepts the object is not known before the pointer is there.
(defmethod translate ((translator clim3:drag-translator) gem label context)
  (let ((to-type (to-type translator)))
    (if (and (not (typep label 'clim3:blank-area-type))
	     (or (typep to-type 'clim3:universal-type)
		 (clim3:ptype-admits-p (clim3:input-context-type context)
				       to-type))
	     (clim3-ext:type-matches-p (from-type translator) gem label)
	     (funcall (tester translator) gem))
	(list gem label)
	nil)))

;;; Return a list of the object to supply to CONTEXT when GEM is dropped onto
;;; PRESENTATION, and its label.  Return NIL if PRESENTATION does not accept
;;; GEM.
(defun translate-drop (translator gem presentation context)
  (let ((destination (clim3:gem presentation)))
    (cond ((not (and (clim3-ext:type-matches-p
		      (clim3:ptype (destination-designator translator))
		      destination (clim3:presentation-label presentation))
		     (funcall (destination-tester translator)
			      gem destination)))
	   nil)
	  ((action-p translator)
	   (list gem (to-type translator)))
	  (t
	   (translation translator context gem destination)))))

;;; Return true if EVENT is a key for a gesture that a button can make, too.
(defun gesture-key-p (event)
  (some (lambda (gesture)
	  (clim3:event-matches-p event (car gesture)))
	(clim3-ext:key-gestures)))

;;; GESTURE is T for any gesture, the name of a gesture, or an event.  A key
;;; can not start a drag.
(defun translator-matches-p (translator gesture)
  (let ((name (clim3:translator-gesture translator)))
    (cond ((eq gesture t)
	   t)
	  ((and (typep gesture 'clim3:key-event)
		(typep translator 'clim3:drag-translator))
	   nil)
	  ((and (typep gesture 'clim3:key-event) (eq name t))
	   (gesture-key-p gesture))
	  ((eq name t)
	   t)
	  ((typep gesture 'clim3:event)
	   (clim3:event-matches-p gesture name))
	  (t
	   (eq gesture name)))))

;;; Return a list with an element (TRANSLATOR . CONTEXT) for each way in
;;; which GESTURE on PRESENTATION does something.  Those for an inner
;;; request come first, then those with a higher priority, then those
;;; in a nearer table, and then those that were defined first.
(defun clim3:applicable-translators
    (presentation contexts &optional (gesture t))
  (applicable-to (clim3:gem presentation)
		 (clim3:presentation-label presentation)
		 contexts gesture))

;;; The same for an object and a label that no presentation may have any more.
(defun applicable-to (gem label contexts gesture)
  (unless (null contexts)
    (let ((translators (effective-translators)))
      (unless (eq gesture t)
	(setf translators
	      (remove-if-not (lambda (translator)
			       (translator-matches-p translator gesture))
			     translators)))
      (loop for context in contexts
	    append (loop for translator in translators
			 when (translate translator gem label context)
			   collect (cons translator context))))))

;;; Do what TRANSLATOR, which has the option ACTION, is for.
(defgeneric clim3-ext:perform-translator (translator presentation))

(defmethod clim3-ext:perform-translator
    ((translator clim3:translator) presentation)
  (funcall (translator-function translator) (clim3:gem presentation)))

;;; Do what TRANSLATOR does for PRESENTATION.  This function returns only
;;; if nothing is supplied.  A drag translator needs a destination, so it does
;;; nothing here.
(defun clim3:call-translator
    (translator presentation context
     &optional (gesture (clim3:translator-gesture translator)))
  (let ((gem (clim3:gem presentation)))
    (cond ((typep translator 'clim3:drag-translator)
	   nil)
	  ((action-p translator)
	   (let ((*supply-source* (supply-source presentation)))
	     (clim3-ext:perform-translator translator presentation)))
	  (t
	   (let ((result (translate translator gem
				    (clim3:presentation-label presentation)
				    context)))
	     (unless (null result)
	       (supply-to context (first result) (second result) gesture)))))
    nil))
