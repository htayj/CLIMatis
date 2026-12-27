(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What can be said about the text at the caret, as a list of lines.

(defun lines-of (string)
  (remove "" (uiop:split-string string :separator '(#\Newline))
	  :test #'string=))

;;; Return the lines of the string that THUNK returns.  It calls code of the
;;; application, perhaps after every key.  An error there must not cost the user
;;; what has been typed, so it is shown in the place of these lines, after
;;; PREFIX.
(defun lines-or-error (thunk &optional (prefix ""))
  (handler-case (lines-of (funcall thunk))
    (error (condition)
      (list (format nil "~aThe help for this has failed: ~a"
		    prefix
		    (substitute #\Space #\Newline
				(princ-to-string condition)))))))

(defun expected-lines (type)
  (lines-or-error
   (lambda ()
     (with-output-to-string (stream)
       (clim3:describe-expected
	type stream (clim3-presentation::default-view))))))

(defun parameter-title (parameter)
  (format nil "~:[~;:~]~(~a~): "
	  (clim3-ext:parameter-keyword parameter)
	  (clim3-ext:parameter-name parameter)))

(defun parameter-line (parameter default-p default)
  (let ((type (clim3-ext:parameter-type parameter)))
    (format nil "~a~a~@[ (~a)~]~@[, default ~a~]~@[.  ~a~]"
	    (parameter-title parameter)
	    (clim3-presentation:type-description type)
	    (clim3-command::prompt parameter)
	    (if (and default-p (not (secret-type-p type)))
		(clim3:present-to-string default type)
		nil)
	    (clim3-ext:parameter-documentation parameter))))

;;; ARGUMENTS is as for COMPLETE-COMMAND-IN-DIALOG.  A default can depend on the
;;; arguments before it, so it is only known if they are.
(defun parameter-lines (parameters arguments)
  (loop with earlier = '()
	with known-p = t
	for parameter in parameters
	for type = (clim3-ext:parameter-type parameter)
	for typed = (assoc (clim3-ext:parameter-name parameter) arguments)
	append (multiple-value-bind (default default-p)
		    (if known-p
			(clim3-ext:parameter-default parameter
						     (reverse earlier))
			(values nil nil))
		  (let ((objects
			  (cond ((not (null typed))
				 (objects-of
				  (clim3-presentation::read-contents
				   type (rest typed))))
				(default-p (list default))
				(t '()))))
		    (if (null objects)
			(setf known-p nil)
			(push (first objects) earlier)))
		  (lines-or-error
		   (lambda () (parameter-line parameter default-p default))
		   (parameter-title parameter)))))

(defun command-lines (elements)
  (multiple-value-bind (command-name arguments)
      (clim3-command::split-command-line elements)
    (if (null command-name)
	'()
	(append (lines-or-error
		 (lambda ()
		   (format nil "~a:" (clim3:command-label command-name))))
		(lines-of (or (documentation command-name 'function) ""))
		(parameter-lines (clim3-ext:command-parameters command-name)
				 arguments)))))

(defun default-lines (session)
  (let ((type (request-type session)))
    (if (or (null (default-of session)) (secret-type-p type))
	'()
	(lines-or-error
	 (lambda ()
	   (format nil "The default is ~a."
		   (clim3:present-to-string (first (default-of session))
					    type)))))))

;;; Return a copy of TREE whose symbols are printed without a package if
;;; COMMON-LISP is the current one.
(defun without-packages (tree)
  (typecase tree
    (cons (cons (without-packages (car tree)) (without-packages (cdr tree))))
    (keyword tree)
    (symbol (if (eq (symbol-package tree) (find-package '#:common-lisp))
		tree
		(make-symbol (symbol-name tree))))
    (t tree)))

;;; Return LAMBDA-LIST with only the name of each parameter that can be left
;;; out.
(defun without-defaults (lambda-list)
  (labels ((name (parameter)
	     (if (consp parameter) (name (first parameter)) parameter))
	   (convert (rest optional-p)
	     (if (atom rest)
		 rest
		 (cons (if optional-p (name (first rest)) (first rest))
		       (convert (rest rest)
				(or optional-p
				    (member (first rest)
					    '(&optional &key))))))))
    (convert lambda-list nil)))

;;; Return a line with the parameters of OPERATOR as in a form, or NIL if they
;;; are not known.  Nothing is called for that but SBCL itself.
(defun operator-line (operator &key defaults-p)
  (multiple-value-bind (lambda-list unknown-p)
      (sb-introspect:function-lambda-list operator)
    (if unknown-p
	nil
	(clim3-presentation::with-standard-syntax ()
	  (let ((*package* (find-package '#:common-lisp))
		(*print-pretty* t)
		(*print-right-margin* most-positive-fixnum)
		(*print-circle* nil)
		(*print-gensym* nil))
	    (prin1-to-string
	     (without-packages
	      (cons operator
		    (if defaults-p
			lambda-list
			(without-defaults lambda-list))))))))))

;;; Return the parameters and the first line of the documentation.
(defun operator-lines (operator)
  (if (null operator)
      '()
      (append (lines-or-error
	       (lambda () (or (operator-line operator :defaults-p t) "")))
	      (let ((lines (lines-of (or (documentation operator 'function)
					 ""))))
		(ldiff lines (rest lines))))))

(defun help-for (session)
  (multiple-value-bind (elements indices caret) (contents (field session))
    (declare (ignore indices))
    (let* ((reading (clim3-presentation::read-contents
		     (request-type session) elements))
	   (part (first (clim3-presentation::parts-at reading caret)))
	   (type (if (null part) (request-type session) (first part))))
      (append (lines-or-error
	       (lambda ()
		 (format nil "~a."
			 (sentence
			  (clim3-presentation:type-description type)))))
	      (expected-lines type)
	      (operator-lines (clim3-presentation::operator-at reading caret))
	      (default-lines session)
	      (if (command-session-p session)
		  (command-lines elements)
		  '())))))
