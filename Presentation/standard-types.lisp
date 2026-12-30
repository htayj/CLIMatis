(cl:in-package #:clim3-presentation)

;;; Define the class CLASS-NAME of the types with the name NAME.  COVERS
;;; is NIL, or the name of a Common Lisp class that contains the members
;;; of the type.  A subclass must be defined after its superclasses.
(defmacro define-standard-type
    ((name class-name &optional covers) superclasses slots &rest options)
  `(progn
     (defclass ,class-name ,(or superclasses '(clim3:presentation-type))
       ,slots
       ,@options)
     (clim3-ext:register-presentation-type ',name ',class-name)
     ,@(if (null covers)
	   '()
	   `((unless (assoc ',class-name *covered-classes* :test #'eq)
	       (push '(,class-name . ,covers) *covered-classes*))))
     ',name))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Types with special names.

;;; The type of everything.
(define-standard-type (t clim3:universal-type) () ())

(defmethod clim3:ptype-admits-p
    ((type clim3:universal-type) (label clim3:presentation-type))
  (not (typep label 'clim3-ext:reserved-type)))

(defmethod clim3:describe-type ((type clim3:universal-type) stream)
  (write-string "anything" stream))

;;; The type of nothing.
(define-standard-type (nil clim3:empty-type) () ())

(defmethod clim3:ptypep (object (type clim3:empty-type))
  (declare (ignore object))
  nil)

(defmethod clim3:describe-type ((type clim3:empty-type) stream)
  (write-string "something that does not exist" stream))

;;; The type of actions, which the command loop asks for.  An action is
;;; for the command loop alone.  A click on a button is therefore never
;;; taken to be the argument of a command that accepts anything.  The
;;; members are the actions the commands of which are active.
(define-standard-type (clim3:command clim3:command-type)
    (clim3-ext:reserved-type) ())

(define-standard-type (clim3:command-name clim3:command-name-type) () ())

(defmethod clim3:describe-type ((type clim3:command-name-type) stream)
  (write-string "the name of a command" stream))

;;; The type of what is under the pointer when there is no presentation.
(define-standard-type (clim3:blank-area clim3:blank-area-type)
    (clim3-ext:reserved-type) ())

(defclass blank-area () ())

(defmethod clim3:ptypep (object (type clim3:blank-area-type))
  (typep object 'blank-area))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Numbers.  A limit that is NIL does not exist, and the limits
;;; themselves are members.

(define-standard-type (real clim3:real-type real) ()
  ((%low :initform nil :initarg :low :reader clim3:low)
   (%high :initform nil :initarg :high :reader clim3:high)))

(defmethod clim3:ptypep (object (type clim3:real-type))
  (let ((low (clim3:low type))
	(high (clim3:high type)))
    (and (realp object)
	 (or (null low) (<= low object))
	 (or (null high) (<= object high)))))

(defmethod clim3:describe-type :after ((type clim3:real-type) stream)
  (let ((low (clim3:low type))
	(high (clim3:high type)))
    (cond ((and (null low) (null high)) nil)
	  ((null high) (format stream " that is at least ~a" low))
	  ((null low) (format stream " that is at most ~a" high))
	  (t (format stream " from ~a to ~a" low high)))))

(define-standard-type (rational clim3:rational-type rational)
    (clim3:real-type) ())

(defmethod clim3:ptypep (object (type clim3:rational-type))
  (and (rationalp object) (call-next-method)))

(define-standard-type (integer clim3:integer-type integer)
    (clim3:rational-type) ())

(defmethod clim3:ptypep (object (type clim3:integer-type))
  (and (integerp object) (call-next-method)))

(define-standard-type (float clim3:float-type float) (clim3:real-type) ())

(defmethod clim3:ptypep (object (type clim3:float-type))
  (and (floatp object) (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Other types without parameters.

(define-standard-type (character clim3:character-type character) () ())

(defmethod clim3:ptypep (object (type clim3:character-type))
  (characterp object))

(define-standard-type (string clim3:string-type string) () ())

(defmethod clim3:ptypep (object (type clim3:string-type))
  (stringp object))

(define-standard-type (pathname clim3:path-type pathname) () ())

(defmethod clim3:ptypep (object (type clim3:path-type))
  (pathnamep object))

(define-standard-type (symbol clim3:symbol-type symbol) () ())

(defmethod clim3:ptypep (object (type clim3:symbol-type))
  (symbolp object))

(define-standard-type (keyword clim3:keyword-type symbol)
    (clim3:symbol-type) ())

(defmethod clim3:ptypep (object (type clim3:keyword-type))
  (keywordp object))

(defmethod clim3:describe-type ((type clim3:keyword-type) stream)
  (write-string "a keyword" stream))

(define-standard-type (null clim3:null-type null) () ())

(defmethod clim3:ptypep (object (type clim3:null-type))
  (null object))

(defmethod clim3:describe-type ((type clim3:null-type) stream)
  (write-string "nothing" stream))

(define-standard-type (boolean clim3:boolean-type symbol) () ())

(defmethod clim3:ptypep (object (type clim3:boolean-type))
  (typep object 'boolean))

(defmethod clim3:describe-type ((type clim3:boolean-type) stream)
  (write-string "yes or no" stream))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Choices.  NAME-KEY is a function that returns the string that stands
;;; for a choice in a text.

(defun default-choice-name (choice)
  (typecase choice
    (string choice)
    (symbol (string-downcase choice))
    (t (princ-to-string choice))))

(defclass choice-type (clim3:presentation-type)
  ((%choices :initform '() :initarg :choices :reader clim3:choices)
   (%test :initform #'eql :initarg :test :reader test)
   (%name-key :initform #'default-choice-name
	      :initarg :name-key
	      :reader name-key)))

(defun choice-name (type choice)
  (funcall (name-key type) choice))

;;; Whether the object is one of the choices is all that matters.
(defmethod clim3:ptype-admits-p
    ((type choice-type) (label clim3:presentation-type))
  (not (typep label 'clim3-ext:reserved-type)))

(defun choice-p (object type)
  (and (member object (clim3:choices type) :test (test type)) t))

;;; Write "PREFIX a, b, c", or the beginning of that if there are many.
(defun describe-choices (prefix type stream)
  (let* ((names (loop for choice in (clim3:choices type)
		      collect (choice-name type choice)))
	 (rest (nthcdr 6 names)))
    (format stream "~a ~{~a~^, ~}~:[~;, ...~]"
	    prefix (ldiff names rest) rest)))

(define-standard-type (member clim3:member-type) (choice-type) ())

(defmethod clim3:ptypep (object (type clim3:member-type))
  (choice-p object type))

(defmethod clim3:describe-type ((type clim3:member-type) stream)
  (describe-choices "one of" type stream))

;;; The members of this type are lists of choices.
(define-standard-type (clim3:subset clim3:subset-type) (choice-type) ())

(defun proper-list-p (object)
  (and (listp object)
       (handler-case (not (null (list-length object)))
	 (type-error () nil))))

(defmethod clim3:ptypep (object (type clim3:subset-type))
  (and (proper-list-p object)
       (every (lambda (element) (choice-p element type)) object)))

(defmethod clim3:describe-type ((type clim3:subset-type) stream)
  (describe-choices "any of" type stream))

;;; Return the type of the elements of a member of TYPE.
(defgeneric clim3:element-type (type))

(defmethod clim3:element-type ((type clim3:subset-type))
  (clim3:ptype 'member :choices (clim3:choices type)
		       :test (test type) :name-key (name-key type)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Types that are made of other types.

(define-standard-type (sequence clim3:sequence-type) ()
  ((%element-type :initform t :initarg :element :reader clim3:element-type)))

(defmethod initialize-instance :after ((type clim3:sequence-type) &key)
  (setf (slot-value type '%element-type)
	(clim3:ptype (clim3:element-type type))))

(defmethod clim3:ptype-admits-p
    ((type clim3:sequence-type) (label clim3:presentation-type))
  (not (typep label 'clim3-ext:reserved-type)))

(defmethod clim3:ptypep (object (type clim3:sequence-type))
  (and (or (vectorp object) (proper-list-p object))
       (every (lambda (element)
		(clim3:ptypep element (clim3:element-type type)))
	      object)))

(defmethod clim3:describe-type ((type clim3:sequence-type) stream)
  (write-string "a sequence, each element of which is " stream)
  (clim3:describe-type (clim3:element-type type) stream))

(defclass combined-type (clim3:presentation-type)
  ((%types :initform '() :initarg :types :reader clim3:types)))

(defmethod initialize-instance :after ((type combined-type) &key)
  (setf (slot-value type '%types)
	(mapcar #'clim3:ptype (clim3:types type))))

(define-standard-type (or clim3:or-type) (combined-type) ())

(defmethod clim3:ptype-admits-p
    ((type clim3:or-type) (label clim3:presentation-type))
  (some (lambda (type) (clim3:ptype-admits-p type label))
	(clim3:types type)))

(defmethod clim3:ptypep (object (type clim3:or-type))
  (some (lambda (type) (clim3:ptypep object type)) (clim3:types type)))

;;; One and the same type must admit the label and contain the object.
(defmethod clim3-ext:type-matches-p ((type clim3:or-type) object label)
  (some (lambda (type) (clim3-ext:type-matches-p type object label))
	(clim3:types type)))

(defmethod clim3:describe-type ((type clim3:or-type) stream)
  (loop for (first . rest) on (clim3:types type)
	do (clim3:describe-type first stream)
	   (unless (null rest)
	     (write-string " or " stream))))

;;; The first type says which labels are admitted and how a text is
;;; parsed.  The others only restrict the objects.
(define-standard-type (and clim3:and-type) (combined-type) ())

;;; Return the type that says how a member of TYPE is labelled and
;;; written.
(defgeneric leading-type (type))

(defmethod leading-type ((type clim3:and-type))
  (if (null (clim3:types type))
      (clim3:ptype t)
      (first (clim3:types type))))

(defmethod clim3:ptype-admits-p
    ((type clim3:and-type) (label clim3:presentation-type))
  (clim3:ptype-admits-p (leading-type type) label))

(defmethod clim3:ptypep (object (type clim3:and-type))
  (every (lambda (type) (clim3:ptypep object type)) (clim3:types type)))

(defmethod clim3-ext:type-matches-p ((type clim3:and-type) object label)
  (and (clim3-ext:type-matches-p (leading-type type) object label)
       (clim3:ptypep object type)))

(defmethod clim3:describe-type ((type clim3:and-type) stream)
  (clim3:describe-type (leading-type type) stream))

;;; The members of TYPE for which PREDICATE returns true.
(define-standard-type (clim3:satisfying clim3:satisfying-type) ()
  ((%type :initform t :initarg :type :reader leading-type)
   (%predicate :initform (constantly t)
	       :initarg :predicate
	       :reader predicate)))

(defmethod initialize-instance :after ((type clim3:satisfying-type) &key)
  (setf (slot-value type '%type) (clim3:ptype (leading-type type))))

(defmethod clim3:ptype-admits-p
    ((type clim3:satisfying-type) (label clim3:presentation-type))
  (clim3:ptype-admits-p (leading-type type) label))

(defmethod clim3:ptypep (object (type clim3:satisfying-type))
  (and (clim3:ptypep object (leading-type type))
       (funcall (predicate type) object)
       t))

(defmethod clim3-ext:type-matches-p
    ((type clim3:satisfying-type) object label)
  (and (clim3-ext:type-matches-p (leading-type type) object label)
       (clim3:ptypep object type)))

(defmethod clim3:describe-type ((type clim3:satisfying-type) stream)
  (if (eq (class-of type) (find-class 'clim3:satisfying-type))
      (clim3:describe-type (leading-type type) stream)
      (call-next-method)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A type without a history key is for secrets.  This matters already
;;; when offering a default, before there is a text to parse.

(defgeneric clim3:history-key (type))

(defmethod clim3:history-key ((type clim3:presentation-type))
  (registered-type-name (class-name (class-of type))))

(defmethod clim3:history-key ((type clim3:class-type))
  (class-name (lisp-class type)))

(defmethod clim3:history-key ((type clim3:and-type))
  (clim3:history-key (leading-type type)))

(defmethod clim3:history-key ((type clim3:satisfying-type))
  (clim3:history-key (leading-type type)))

;;; Return a type that makes OBJECT or a part of it secret, or NIL.
(defgeneric secret-type (type object))

(defmethod secret-type :around ((type clim3:presentation-type) object)
  (declare (ignore object))
  ;; The key of the empty type is NIL because that is its name.  It
  ;; serves as a label for objects that answer no request.
  (if (and (not (eq (class-of type) (find-class 'clim3:empty-type)))
	   (null (clim3:history-key type)))
      type
      (call-next-method)))

(defmethod secret-type (type object)
  (declare (ignore type object))
  nil)

;;; Classes of presentation types that have no parts and whose secrecy
;;; can not depend on the object.  Checked by exact class with EQ, so a
;;; client subclass is never included.
(defparameter *plain-element-types*
  (mapcar #'find-class
	  '(clim3:empty-type
	    clim3:command-name-type
	    clim3:blank-area-type
	    clim3:real-type
	    clim3:rational-type
	    clim3:integer-type
	    clim3:float-type
	    clim3:character-type
	    clim3:string-type
	    clim3:path-type
	    clim3:symbol-type
	    clim3:keyword-type
	    clim3:null-type
	    clim3:boolean-type)))

(defun plain-element-type-p (type)
  (and (member (class-of type) *plain-element-types* :test #'eq) t))

(defmethod secret-type ((type clim3:sequence-type) object)
  (when (or (vectorp object) (proper-list-p object))
    (let ((element-type (clim3:element-type type)))
      (cond ((not (plain-element-type-p element-type))
	     (some (lambda (element) (secret-type element-type element)) object))
	    ((listp object)
	     (when (consp object)
	       (secret-type element-type (first object))))
	    ((plusp (length object))
	     (secret-type element-type (aref object 0)))))))

(defmethod secret-type ((type clim3:satisfying-type) object)
  (secret-type (leading-type type) object))

(defmethod secret-type ((type clim3:and-type) object)
  (some (lambda (part) (secret-type part object)) (clim3:types type)))

(defmethod secret-type ((type clim3:or-type) object)
  (loop for part in (clim3:types type)
	thereis (and (clim3:ptypep object part) (secret-type part object))))
