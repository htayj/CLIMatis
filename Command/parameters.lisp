(cl:in-package #:clim3-command)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The parameters of a command.

(defclass parameter ()
  ((%name :initarg :name :reader clim3-ext:parameter-name)
   ;; :REQUIRED, :OPTIONAL, or :KEY.
   (%kind :initarg :kind :reader clim3-ext:parameter-kind)
   ;; What the client has written for the type.
   (%designator :initarg :designator :reader designator)
   ;; NIL, or a function of the arguments before this one.
   (%default :initarg :default :reader default-function)
   (%prompt :initarg :prompt :reader prompt)
   (%documentation :initarg :documentation
		   :reader clim3-ext:parameter-documentation)))

(defmethod print-object ((object parameter) stream)
  (print-unreadable-object (object stream :type t)
    (prin1 (clim3-ext:parameter-name object) stream)))

(defun clim3-ext:parameter-type (parameter)
  (clim3:ptype (designator parameter)))

;;; Return a string that says what the argument is.
(defun clim3-ext:parameter-prompt (parameter)
  (or (prompt parameter)
      (clim3-presentation:type-description
       (clim3-ext:parameter-type parameter))))

;;; Return the keyword that comes before the argument, or NIL.
(defun clim3-ext:parameter-keyword (parameter)
  (if (eq (clim3-ext:parameter-kind parameter) :key)
      (intern (symbol-name (clim3-ext:parameter-name parameter))
	      '#:keyword)
      nil))

;;; Return the default for an argument that comes after EARLIER-ARGUMENTS, and
;;; :PRESENT, or NIL and :NONE if the client has not given any, or NIL and
;;; :FAILED if there is no telling what it is.  An earlier argument can be ?,
;;; for which the client is not prepared, so the form can signal an error or
;;; return something that is no member of the type.
(defun argument-default (parameter earlier-arguments)
  (if (null (default-function parameter))
      (values nil :none)
      (handler-case
	  (let ((default (apply (default-function parameter)
				earlier-arguments)))
	    (if (clim3:ptypep default (clim3-ext:parameter-type parameter))
		(values default :present)
		(values nil :failed)))
	(error () (values nil :failed)))))

;;; Return the default to show to the user, and true if there is one.
(defun clim3-ext:parameter-default (parameter earlier-arguments)
  (multiple-value-bind (default state)
      (argument-default parameter earlier-arguments)
    (values default (eq state :present))))

(defun check-argument-names (arguments keywords)
  (loop for (keyword) on arguments by #'cddr
	do (unless (member keyword keywords)
	     (error "~s is not the name of an argument.  The names are ~
		     ~{~s~^, ~}."
		    keyword keywords))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The lambda list of DEFINE-COMMAND.

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; A keyword or a quoted form is not a type, but it often was a default when
  ;; it was in this place.
  (defun type-designator-p (object)
    (or (and (symbolp object) (not (null object)) (not (keywordp object)))
	(and (consp object) (not (member (first object) '(quote function))))))

  (defun check-parameter (parameter)
    (unless (or (symbolp parameter)
		(and (typep parameter '(cons symbol (cons t list)))
		     (type-designator-p (second parameter))
		     (evenp (length (cddr parameter)))
		     (loop for option in (cddr parameter) by #'cddr
			   always (member option '(:default :prompt
						   :documentation)))))
      (error "~s is not a parameter of a command.  It should be a name, or a ~
	      list of a name, a type, and the options :DEFAULT, :PROMPT, and ~
	      :DOCUMENTATION.~@[  To give it a default, write ~s.~]"
	     parameter
	     (if (typep parameter '(cons symbol (cons t t)))
		 (list (first parameter) t :default (second parameter))
		 nil))))

  ;; Return a list with an element (KIND PARAMETER) for each parameter that
  ;; can have a type, and the rest of the lambda list, which starts with &REST
  ;; or &AUX.
  (defun split-lambda-list (lambda-list)
    (let ((kind :required)
	  (parameters '()))
      (loop for (item . rest) on lambda-list
	    do (case item
		 (&optional (setf kind :optional))
		 (&key (setf kind :key))
		 ((&rest &aux)
		  (when (or (eq kind :key) (member '&key rest))
		    (error "A command with named parameters can not have ~s."
			   item))
		  (return-from split-lambda-list
		    (values (nreverse parameters) (cons item rest))))
		 (t
		  (when (member item lambda-list-keywords)
		    (error "A command can not have ~s." item))
		  (check-parameter item)
		  (push (list kind item) parameters))))
      (values (nreverse parameters) '())))

  (defun name-of (parameter)
    (if (symbolp parameter) parameter (first parameter)))

  ;; Return the parameters of KIND for the method, with their defaults.
  (defun method-parameters (kind parameters)
    (loop for (other parameter) in parameters
	  when (eq other kind)
	    collect (let ((name (name-of parameter)))
		      (if (or (eq kind :required) (symbolp parameter))
			  name
			  (list name (getf (cddr parameter) :default))))))

  (defun make-lambda-list (parameters rest function)
    (flet ((section (keyword kind)
	     (let ((section (funcall function kind parameters)))
	       (if (null section) '() (cons keyword section)))))
      (append (funcall function :required parameters)
	      (section '&optional :optional)
	      (section '&key :key)
	      rest)))

  (defun parameter-names (kind parameters)
    (loop for (other parameter) in parameters
	  when (eq other kind)
	    collect (name-of parameter)))

  ;; SBCL warns about a generic function with both &OPTIONAL and &KEY.  With
  ;; &REST in the place of &KEY it does not, but then it does not check the
  ;; names either.  Return the lambda list and a list of the methods for that.
  (defun function-lambda-list (parameters rest)
    (flet ((names (kind) (parameter-names kind parameters)))
      (if (and (names :optional) (names :key))
	  (let* ((arguments (gensym "ARGUMENTS"))
		 (positional (append (names :required) (names :optional)))
		 (lambda-list `(,@(names :required)
				&optional ,@(names :optional)
				&rest ,arguments)))
	    (values lambda-list
		    `((:method :before ,lambda-list
			(declare (ignore ,@positional))
			(check-argument-names
			 ,arguments
			 ',(loop for name in (names :key)
				 collect (intern (symbol-name name)
						 '#:keyword)))))))
	  (values (make-lambda-list parameters
				    (if (eq (first rest) '&rest)
					(subseq rest 0 2)
					'())
				    #'parameter-names)
		  '()))))

  ;; Return a form that makes the instance of PARAMETER.  EARLIER are the
  ;; names of the ones before it.
  (defun parameter-form (kind parameter earlier)
    (destructuring-bind (name &optional (type t) &rest options)
	(if (symbolp parameter) (list parameter) parameter)
      `(make-instance 'parameter
	 :name ',name :kind ,kind :designator ',type
	 :default ,(if (get-properties options '(:default))
		       `(lambda ,earlier
			  (declare (ignorable ,@earlier))
			  ,(getf options :default))
		       nil)
	 :prompt ,(getf options :prompt)
	 :documentation ,(getf options :documentation))))

  (defun parameter-forms (parameters)
    (loop for (kind parameter) in parameters
	  for earlier = '() then (append earlier (list name))
	  for name = (name-of parameter)
	  collect (parameter-form kind parameter earlier))))
