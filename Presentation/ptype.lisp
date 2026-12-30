(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Presentation types.
;;;
;;; A presentation type is an instance of a subclass of
;;; PRESENTATION-TYPE, and its parameters are the slots of that
;;; instance.  Whatever depends on the type is an ordinary method that
;;; is specialized for the class of the type.
;;;
;;; A type has two uses.  An input context has one that says what is
;;; asked for, and a presentation has one that says what its object is
;;; meant to be.  The latter is called the LABEL of the presentation, and
;;; its parameters do not matter.

(defclass clim3:presentation-type () ())

;;; Any class that is not a presentation type is used as one by means of
;;; an instance of this class.
(defclass clim3:class-type (clim3:presentation-type)
  ((%lisp-class :initarg :class :reader lisp-class)))

(defmethod print-object ((type clim3:presentation-type) stream)
  (print-unreadable-object (type stream :type t :identity t)
    (clim3:describe-type type stream)))

;;; A type of this class is only admitted by a type of its own kind.  In
;;; particular, T does not admit it.
(defclass clim3-ext:reserved-type (clim3:presentation-type) ())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Names of types.

;;; The name of the class for each name of a type.  They are different
;;; for the types that have the name of a Common Lisp type.
(defvar *class-names* (clim3-runtime:make-shared-table #'eq))

;;; The reverse lookup for the default HISTORY-KEY, including NIL for
;;; the empty type.  Registering a name can change the answer.
(defvar *type-names* (clim3-runtime:make-shared-table #'eq))

(defun registered-type-name (class-name)
  (multiple-value-bind (name found-p) (gethash class-name *type-names*)
    (if found-p
	name
	(clim3-runtime:with-locked-table (*type-names*)
	  (setf (gethash class-name *type-names*)
		(loop for name being the hash-keys of *class-names*
			using (hash-value other)
		      when (eq other class-name) return name
		      finally (return class-name)))))))

;;; The instance that was made without any parameters for each class.
(defvar *parameterless-types* (clim3-runtime:make-shared-table #'eq))

(defun clim3-ext:register-presentation-type (name class-name)
  (clim3-runtime:with-locked-table (*type-names*)
    (setf (gethash name *class-names*) class-name)
    (clrhash *type-names*))
  (remhash (find-class class-name) *parameterless-types*)
  name)

;;; Define a class NAME of presentation types.  The other arguments are
;;; those of DEFCLASS, and if there are no superclasses, then
;;; PRESENTATION-TYPE is the superclass.
(defmacro clim3:define-presentation-type
    (name superclasses slots &rest class-options)
  `(progn
     (defclass ,name ,(or superclasses '(clim3:presentation-type))
       ,slots
       ,@class-options)
     (clim3-ext:register-presentation-type ',name ',name)))

;;; When two threads make the type for CLASS at the same time, both get the
;;; first one.
(defun remember-type (class type)
  (clim3-runtime:with-locked-table (*parameterless-types*)
    (or (gethash class *parameterless-types*)
	(setf (gethash class *parameterless-types*) type))))

(defun make-type (class initargs)
  (if (null initargs)
      (or (gethash class *parameterless-types*)
	  (remember-type class (make-instance class)))
      (apply #'make-instance class initargs)))

(defun make-class-type (class initargs)
  (unless (null initargs)
    (error "The type ~s does not have any parameters." (class-name class)))
  (or (gethash class *parameterless-types*)
      (remember-type class (make-instance 'clim3:class-type :class class))))

;;; Return the presentation type that DESIGNATOR stands for, which is a
;;; type, the name of a type, a class, the name of a class, or a list of
;;; a name and initargs.  INITARGS are the parameters if DESIGNATOR is a
;;; name.  The type is the same one each time if there are no
;;; parameters.
(defgeneric clim3:ptype (designator &rest initargs))

(defmethod clim3:ptype ((designator clim3:presentation-type) &rest initargs)
  (unless (null initargs)
    (error "The parameters of ~s can not be changed." designator))
  designator)

(defmethod clim3:ptype ((designator symbol) &rest initargs)
  (let* ((class-name (gethash designator *class-names*))
	 (class (find-class (or class-name designator) nil)))
    (cond ((null class)
	   (error "~s is not the name of a presentation type or of a class."
		  designator))
	  ((subtypep class 'clim3:presentation-type)
	   (make-type class initargs))
	  (t
	   (make-class-type class initargs)))))

(defmethod clim3:ptype ((designator class) &rest initargs)
  (let ((name (class-name designator)))
    (cond ((subtypep designator 'clim3:presentation-type)
	   (make-type designator initargs))
	  ((and (nth-value 1 (gethash name *class-names*))
		(eq (find-class name nil) designator))
	   (apply #'clim3:ptype name initargs))
	  (t
	   (make-class-type designator initargs)))))

(defmethod clim3:ptype ((designator cons) &rest initargs)
  (apply #'clim3:ptype (append designator initargs)))

;;; Return the type to use for OBJECT when none has been given.  Client
;;; code can supply methods.
(defgeneric clim3:ptype-of (object))

;;; Use the standard type even when CLASS-OF returns an implementation-specific
;;; subclass. Otherwise the default UNPARSE can delegate back to itself.
(defmethod clim3:ptype-of (object)
  (clim3:ptype (typecase object
		 (integer 'integer)
		 (rational 'rational)
		 (float 'float)
		 (character 'character)
		 (string 'string)
		 (pathname 'pathname)
		 (t (class-of object)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function PTYPEP.
;;;
;;; Return true if OBJECT is a member of TYPE, which can also be a
;;; designator.  The parameters of the type count.

(defgeneric clim3:ptypep (object type))

(defmethod clim3:ptypep (object type)
  (clim3:ptypep object (clim3:ptype type)))

(defmethod clim3:ptypep (object (type clim3:presentation-type))
  (declare (ignore object))
  t)

(defmethod clim3:ptypep (object (type clim3:class-type))
  (typep object (lisp-class type)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function PTYPE-ADMITS-P.
;;;
;;; Return true if a presentation with the label LABEL can be a member
;;; of TYPE, depending on its object.  Parameters do not count.
;;;
;;; A type for a class of Common Lisp objects admits every label that
;;; stands for a subset of that class, whatever the label is called.  Any
;;; other type only admits a label of its own class or of a subclass of
;;; it, because a number is only a salary if the presentation says so.

;;; An alist of the name of the class of a presentation type, and the
;;; name of the class that contains its members.  A subclass comes before
;;; its superclasses.
(defvar *covered-classes* '())

(defun covered-class (class)
  (let ((name (cdr (assoc (class-name class) *covered-classes* :test #'eq))))
    (if (null name) nil (find-class name))))

;;; Return a class that every member of a type with the label LABEL
;;; belongs to.
(defgeneric member-class (label))

(defmethod member-class ((label clim3:presentation-type))
  (find-class
   (loop for (name . covered) in *covered-classes*
	 when (typep label name)
	   return covered
	 finally (return 't))))

(defmethod member-class ((label clim3:class-type))
  (lisp-class label))

(defgeneric clim3:ptype-admits-p (type label))

(defmethod clim3:ptype-admits-p (type label)
  (clim3:ptype-admits-p (clim3:ptype type) (clim3:ptype label)))

(defmethod clim3:ptype-admits-p
    ((type clim3:presentation-type) (label clim3:presentation-type))
  (let ((covered (covered-class (class-of type))))
    (if (null covered)
	(typep label (class-of type))
	(values (subtypep (member-class label) covered)))))

(defmethod clim3:ptype-admits-p
    ((type clim3:class-type) (label clim3:presentation-type))
  (values (subtypep (member-class label) (lisp-class type))))

;;; Return true if OBJECT, when it is presented with the label LABEL, is
;;; what TYPE asks for.
(defgeneric clim3-ext:type-matches-p (type object label))

(defmethod clim3-ext:type-matches-p
    ((type clim3:presentation-type) object label)
  (and (clim3:ptype-admits-p type label)
       (clim3:ptypep object type)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function DESCRIBE-TYPE.
;;;
;;; Write a phrase such as "an integer from 0 to 9" to STREAM.

(defgeneric clim3:describe-type (type stream))

(defmethod clim3:describe-type (type stream)
  (clim3:describe-type (clim3:ptype type) stream))

(defun name-of-class (class)
  (let ((name (class-name class)))
    (or (cdr (assoc name *covered-classes* :test #'eq)) name)))

(defun write-with-article (name stream)
  (let ((words (string-downcase (substitute #\Space #\- (string name)))))
    (format stream "~:[a~;an~] ~a"
	    (and (plusp (length words)) (find (char words 0) "aeiou"))
	    words)))

(defmethod clim3:describe-type ((type clim3:presentation-type) stream)
  (write-with-article (name-of-class (class-of type)) stream))

(defmethod clim3:describe-type ((type clim3:class-type) stream)
  (write-with-article (class-name (lisp-class type)) stream))

(defun type-description (type)
  (with-output-to-string (stream)
    (clim3:describe-type type stream)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Generic function DESCRIBE-EXPECTED.
;;;
;;; Write sentences to STREAM that help the user type a member of TYPE.  They
;;; are shown after what DESCRIBE-TYPE writes.  This function can be called for
;;; every key, so a method must not have any effects.

(defgeneric clim3:describe-expected (type stream view))

(defmethod clim3:describe-expected (type stream view)
  (declare (ignore type stream view))
  nil)
