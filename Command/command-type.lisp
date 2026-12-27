(cl:in-package #:clim3-command)

;;; What the presentation types COMMAND and COMMAND-NAME mean.  Only the
;;; commands of the command table in effect that are enabled count.

(defmethod clim3:ptypep (object (type clim3:command-type))
  (and (action-p object)
       (clim3:active-command-p (action-command-name object))))

(defmethod clim3:ptypep (object (type clim3:command-name-type))
  (and (symbolp object)
       (action-p object)
       (clim3:active-command-p object)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The text of an action is the name of the command and the arguments,
;;; with spaces between them.

(defun command-name-candidates ()
  (let ((candidates '()))
    (unless (null clim3-ext:*command-table*)
      (clim3:map-over-command-names
       (lambda (command-name)
	 (when (clim3:active-command-p command-name)
	   (push (cons (string-downcase command-name) command-name)
		 candidates)))
       clim3-ext:*command-table*))
    (nreverse candidates)))

(defmethod clim3:unparse
    ((type clim3:command-name-type) object stream view)
  (declare (ignore view))
  (clim3:write-token (string-downcase object) stream))

(defmethod clim3:parse ((type clim3:command-name-type) buffer view)
  (declare (ignore view))
  (clim3-presentation:parse-name (command-name-candidates) buffer))

(defmethod clim3:completions ((type clim3:command-name-type) buffer view)
  (declare (ignore view))
  (clim3-presentation:complete-names (command-name-candidates) buffer))

;;; The names of the named parameters that have not been given yet.
(clim3:define-presentation-type parameter-name (clim3:member-type) ()
  (:default-initargs :name-key #'parameter-text))

(defmethod clim3:describe-type ((type parameter-name) stream)
  (write-string "the name of an argument" stream))

(defun parameter-text (parameter)
  (format nil ":~(~a~)" (clim3-ext:parameter-name parameter)))

(defun unparse-argument (type argument stream view)
  (write-char #\Space stream)
  (if (eq argument 'clim3:?)
      (write-char #\? stream)
      (clim3:unparse type argument stream view)))

;;; A named argument comes after its name.
(defmethod clim3:unparse ((type clim3:command-type) object stream view)
  (let* ((command-name (action-command-name object))
	 (parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters))
	 (arguments (if (consp object) (rest object) '())))
    (clim3:unparse (clim3:ptype 'clim3:command-name)
		   command-name stream view)
    (loop for parameter in parameters
	  until (or (null arguments) (member parameter named))
	  do (unparse-argument (clim3-ext:parameter-type parameter)
			       (pop arguments) stream view))
    (if (null named)
	(loop for argument in arguments
	      do (unparse-argument (clim3:ptype t) argument stream view))
	(loop for (keyword argument) on arguments by #'cddr
	      for parameter = (find keyword named
				    :key #'clim3-ext:parameter-keyword)
	      do (format stream " :~(~a~)" keyword)
		 (unparse-argument (if (null parameter)
				       (clim3:ptype t)
				       (clim3-ext:parameter-type parameter))
				   argument stream view)))))

;;; While this is true, required arguments can be missing at the end of the
;;; text.  The action has ? in their place.
(defvar *incomplete-command-p* nil)

(defun parse-argument (type buffer view)
  (if (and *incomplete-command-p*
	   (not (clim3-presentation:more-tokens-p buffer)))
      'clim3:?
      (nth-value 0 (clim3:parse (clim3:ptype type) buffer view))))

(defun parameter-name-type (parameters)
  (clim3:ptype 'parameter-name :choices parameters))

;;; Return a list of keywords and arguments, in the order of the text.
(defun parse-named-arguments (parameters buffer view)
  (let ((left parameters))
    (loop while (and (not (null left))
		     (clim3-presentation:more-tokens-p buffer))
	  append (let ((parameter (nth-value 0 (clim3:parse
						(parameter-name-type left)
						buffer view))))
		   (setf left (remove parameter left))
		   (list (clim3-ext:parameter-keyword parameter)
			 (parse-argument (clim3-ext:parameter-type parameter)
					 buffer view)))
	  finally (unless (null left)
		    (clim3:expect-part buffer (parameter-name-type left))))))

;;; If an optional argument is left out and a named one follows, then it gets
;;; its default, because the arguments of an action have no gaps.
(defun parse-optional-arguments (parameters earlier named-p buffer view)
  (let ((left parameters)
	(arguments '()))
    (loop until (or (null left)
		    (not (clim3-presentation:more-tokens-p buffer))
		    (and named-p
			 (eql (clim3:peek-element buffer) #\:)))
	  do (push (parse-argument (clim3-ext:parameter-type (pop left))
				   buffer view)
		   arguments))
    (cond ((null left)
	   nil)
	  ((clim3-presentation:more-tokens-p buffer)
	   (dolist (parameter left)
	     (multiple-value-bind (default state)
		 (argument-default parameter
				   (append earlier (reverse arguments)))
	       (when (eq state :failed)
		 (clim3:signal-missing-part
		  buffer (clim3-ext:parameter-type parameter)))
	       (push default arguments))))
	  (t
	   (clim3:expect-part
	    buffer (clim3-ext:parameter-type (first left)))))
    (nreverse arguments)))

(defmethod clim3:parse ((type clim3:command-type) buffer view)
  (let* ((command-name (nth-value 0 (clim3:parse
				     (clim3:ptype 'clim3:command-name)
				     buffer view)))
	 (parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters))
	 (required (loop for parameter
			   in (parameters-of-kind :required parameters)
			 collect (parse-argument
				  (clim3-ext:parameter-type parameter)
				  buffer view)))
	 (optional (parse-optional-arguments
		    (parameters-of-kind :optional parameters)
		    required (not (null named)) buffer view))
	 (others (if (rest-parameter-p command-name)
		     (loop while (clim3-presentation:more-tokens-p buffer)
			   collect (parse-argument t buffer view))
		     (parse-named-arguments named buffer view)))
	 (arguments (append required optional others)))
    (if (null arguments)
	command-name
	(cons command-name arguments))))
