(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What can be said about the text at the caret, as a list of lines.

(defun lines-of (string)
  (remove "" (uiop:split-string string :separator '(#\Newline))
	  :test #'string=))

;;; An error in a method must not cost the user what has been typed, so it is
;;; shown in the place of the help.
(defun expected-lines (type)
  (handler-case
      (lines-of (with-output-to-string (stream)
		  (clim3:describe-expected
		   type stream (clim3-presentation::default-view))))
    (error (condition)
      (list (format nil "The help for this has failed: ~a"
		    (substitute #\Space #\Newline
				(princ-to-string condition)))))))

(defun parameter-line (parameter default-p default)
  (let ((type (clim3-ext:parameter-type parameter)))
    (format nil "~:[~;:~]~(~a~): ~a~@[ (~a)~]~@[, default ~a~]~@[.  ~a~]"
	    (clim3-ext:parameter-keyword parameter)
	    (clim3-ext:parameter-name parameter)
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
	collect (multiple-value-bind (default default-p)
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
		  (parameter-line parameter default-p default))))

(defun command-lines (elements)
  (multiple-value-bind (command-name arguments)
      (clim3-command::split-command-line elements)
    (if (null command-name)
	'()
	(append (list (format nil "~a:" (clim3:command-label command-name)))
		(lines-of (or (documentation command-name 'function) ""))
		(parameter-lines (clim3-ext:command-parameters command-name)
				 arguments)))))

(defun default-lines (session)
  (let ((type (request-type session)))
    (if (or (null (default-of session)) (secret-type-p type))
	'()
	(list (format nil "The default is ~a."
		      (clim3:present-to-string (first (default-of session))
					       type))))))

(defun help-for (session)
  (multiple-value-bind (elements indices caret) (contents (field session))
    (declare (ignore indices))
    (let* ((reading (clim3-presentation::read-contents
		     (request-type session) elements))
	   (part (first (clim3-presentation::parts-at reading caret)))
	   (type (if (null part) (request-type session) (first part))))
      (append (list (format nil "~a."
			    (sentence
			     (clim3-presentation:type-description type))))
	      (expected-lines type)
	      (default-lines session)
	      (if (command-session-p session)
		  (command-lines elements)
		  '())))))
