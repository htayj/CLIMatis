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

;;; The history and the transcript parse the text of a supplied object to
;;; find secret arguments.  This is not input from the command line.
(defvar *reading-supplied-text-p* nil)

(defun read-supplied-text (type string)
  (let ((*reading-supplied-text-p* t))
    (clim3-presentation::read-contents type string)))

(defun readable-command-p (command-name)
  (and (clim3:active-command-p command-name)
       (or *reading-supplied-text-p*
	   (clim3:command-typable-p command-name clim3-ext:*command-table*))))

(defun command-name-candidates ()
  (let ((candidates '()))
    (unless (null clim3-ext:*command-table*)
      (clim3:map-over-command-names
       (lambda (command-name)
	 (when (readable-command-p command-name)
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
  (clim3:parse-name (command-name-candidates) buffer))

;;; The user may know a command that is disabled.
(defmethod clim3:describe-wrong-name ((type clim3:command-name-type) token)
  (unless (null clim3-ext:*command-table*)
    (clim3:map-over-command-names
     (lambda (command-name)
       (when (and (string-equal token command-name)
		  (clim3:command-typable-p
		   command-name clim3-ext:*command-table*))
	 (return-from clim3:describe-wrong-name
	   (format nil "~a can not be used now."
		   (clim3:command-label command-name)))))
     clim3-ext:*command-table*)
    nil))

(defmethod clim3:completions ((type clim3:command-name-type) buffer view)
  (declare (ignore view))
  (clim3:complete-names (command-name-candidates) buffer))

;;; The names of the named parameters that have not been given yet.
(clim3:define-presentation-type parameter-name (clim3:member-type) ()
  (:default-initargs :name-key #'parameter-text))

(defmethod clim3:describe-type ((type parameter-name) stream)
  (write-string "the name of an argument" stream))

(defun parameter-text (parameter)
  (format nil ":~(~a~)" (clim3-ext:parameter-name parameter)))

(defun unparse-argument (type argument stream view display-p)
  (write-char #\Space stream)
  (cond ((eq argument 'clim3:?) (write-char #\? stream))
	(display-p
	 (write-string (clim3-presentation:display-text type argument view) stream))
	(t (clim3:unparse type argument stream view))))

;;; Visit every argument that will be written, even a second occurrence
;;; of a keyword that does not contribute to the call.
(defun map-arguments (function command-name arguments)
  (let* ((parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters)))
    (loop for parameter in parameters
	  until (or (null arguments) (member parameter named))
	  do (funcall function (clim3-ext:parameter-type parameter)
		      (pop arguments)))
    (if (null named)
	(loop for argument in arguments
	      do (funcall function (clim3:ptype t) argument))
	(loop for (keyword argument) on arguments by #'cddr
	      for parameter = (find keyword named
				    :key #'clim3-ext:parameter-keyword)
	      do (funcall function (if (null parameter)
				       (clim3:ptype t)
				       (clim3-ext:parameter-type parameter))
			  argument keyword)))))

(defun unparse-arguments (command-name arguments stream view &optional display-p)
  (map-arguments
   (lambda (type argument &optional (keyword nil named-p))
     (when named-p (format stream " :~(~a~)" keyword))
     (unparse-argument type argument stream view display-p))
   command-name arguments))

(defun action-arguments (action)
  (if (consp action) (rest action) '()))

;;; The text need not be readable, for instance when an earlier argument
;;; is missing.  The command itself says which arguments have been given.
(defmethod clim3-presentation:secret-type ((type clim3:command-type) object)
  (when (and (consp object) (action-p object))
    (map-arguments
     (lambda (part argument &optional keyword)
       (declare (ignore keyword))
       (unless (eq argument 'clim3:?)
	 (let ((secret (clim3-presentation:secret-type part argument)))
	   (when secret (return-from clim3-presentation:secret-type secret)))))
     (first object) (rest object))))

(defmethod clim3-presentation:display-text ((type clim3:command-type) object view)
  (let ((secret (clim3-presentation:secret-type type object)))
    (values (cond ((null secret) (clim3:present-to-string object type view))
		  ((eq secret type) "***")
		  (t (with-output-to-string (stream)
		       (let ((name (action-command-name object)))
			 (clim3:unparse (clim3:ptype 'clim3:command-name)
					name stream view)
			 (unparse-arguments name (action-arguments object)
					    stream view t)))))
	    secret)))

(defmethod clim3:unparse ((type clim3:command-type) object stream view)
  (let ((command-name (action-command-name object)))
    (clim3:unparse (clim3:ptype 'clim3:command-name)
		   command-name stream view)
    (unparse-arguments command-name (action-arguments object) stream view)))

;;; Return the ARGUMENTS of COMMAND-NAME without the ones at the end that are
;;; not given, and without the names of named ones that are not given.
(defun given-arguments (command-name arguments)
  (let* ((parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters))
	 (count (if (null named)
		    (length arguments)
		    (min (length arguments)
			 (- (length parameters) (length named)))))
	 (unnamed (subseq arguments 0 count))
	 (rest (loop for (keyword argument) on (nthcdr count arguments)
		       by #'cddr
		     unless (eq argument 'clim3:?)
		       append (list keyword argument)))
	 (last (position 'clim3:? unnamed :test-not #'eq :from-end t)))
    (cond ((not (null rest))
	   (append unnamed rest))
	  ((null last)
	   '())
	  (t
	   (subseq unnamed 0 (1+ last))))))

;;; What the user is told about an action is not what the user would type.
(defmethod clim3-presentation:document-supply
    ((label clim3:command-type) object stream)
  (when (null (clim3:history-key label))
    (return-from clim3-presentation:document-supply (write-string "***" stream)))
  (let ((command-name (action-command-name object)))
    (clim3-presentation:write-abbreviated
     (lambda (text)
       (write-string (clim3:command-label command-name) text)
       (unparse-arguments command-name
			  (given-arguments command-name
					   (action-arguments object))
			  text (clim3-presentation:default-view) t))
     stream)))

;;; While this is true, required arguments can be missing at the end of the
;;; text.  The action has ? in their place.
(defvar *incomplete-command-p* nil)

;;; What a command line consists of, whether it is right or not.
(defclass command-line ()
  (;; NIL if there is no name of a command.
   (%name :initform nil :accessor line-command-name)
   ;; A list with an element (POSITION PARAMETER) for each argument and for
   ;; each name of one, the last one first.  PARAMETER is NIL for a name.
   (%places :initform '() :accessor places)))

;;; Either NIL, or an instance of COMMAND-LINE that the parser fills in.
(defvar *command-line* nil)

;;; When something is wrong, several arguments can be expected at one place.
(defun note-place (position parameter)
  (unless (or (null *command-line*)
	      (eql position (first (first (places *command-line*)))))
    (push (list position parameter) (places *command-line*))))

;;; Nothing is noted for what is inside an argument, which can be an action.
(defun parse-parameter (parameter buffer view)
  (clim3:skip-whitespace buffer)
  (unless (null (clim3:peek-element buffer))
    (note-place (clim3:buffer-position buffer) parameter))
  (let ((*command-line* nil))
    (parse-argument (clim3-ext:parameter-type parameter) buffer view
		    (prompt parameter))))

(defun parse-argument (type buffer view &optional prompt)
  (if (and *incomplete-command-p*
	   (not (clim3-presentation:more-tokens-p buffer)))
      'clim3:?
      (nth-value 0 (clim3:parse-part type buffer view :prompt prompt))))

(defun parameter-name-type (parameters)
  (clim3:ptype 'parameter-name :choices parameters))

;;; Return true if what comes next in BUFFER is the beginning of the name of a
;;; command that can be used, or the name itself.
(defun command-name-next-p (buffer view)
  (let ((element (clim3:peek-element buffer))
	(start (clim3:buffer-position buffer)))
    (if (typep element 'clim3:buffer-object)
	(clim3-ext:type-matches-p
	 (clim3:ptype 'clim3:command-name)
	 (clim3-presentation::buffered-object element)
	 (clim3-presentation::label element))
	(let* ((elements (clim3-presentation::elements buffer))
	       (limit (clim3-presentation::end buffer))
	       (end (or (position-if #'clim3-presentation::form-delimiter-p
				     elements :start start :end limit)
			limit)))
	  (not (null (clim3:completions
		      (clim3:ptype 'clim3:command-name)
		      (clim3:make-input-buffer elements :start start :end end)
		      view)))))))

(defun starts-form-p (element)
  (and (characterp element)
       (or (digit-char-p element) (find element "('\"#`"))))

;;; Return true if a form comes next in BUFFER, and not a command.  The user
;;; can say which one it is with a comma or a colon, which is skipped.
(defun form-next-p (buffer view)
  (clim3:skip-whitespace buffer)
  (cond ((not (readable-command-p 'clim3:evaluate-form)) nil)
	((clim3:skip-character buffer #\:) nil)
	((clim3:skip-character buffer #\,) t)
	((null (clim3:peek-element buffer)) nil)
	(t (or (starts-form-p (clim3:peek-element buffer))
	       (not (command-name-next-p buffer view))))))

(defmethod clim3:parse ((type clim3:command-type) buffer view)
  (if (form-next-p buffer view)
      (list 'clim3:evaluate-form
	    (nth-value 0 (clim3:parse (clim3:ptype 'clim3:form) buffer view)))
      (parse-command buffer view)))

(defun finish-argument (parameter argument)
  (if (or (null parameter) (eq argument 'clim3:?))
      argument
      (clim3:finish-object (clim3-ext:parameter-type parameter) argument)))

(defmethod clim3:finish-object ((type clim3:command-type) object)
  (let* ((command-name (action-command-name object))
	 (parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters))
	 (arguments (action-arguments object)))
    (if (null arguments)
	object
	(cons command-name
	      (append (loop for parameter
			      in (remove :key parameters
					 :key #'clim3-ext:parameter-kind)
			    until (null arguments)
			    collect (finish-argument parameter (pop arguments)))
		      (if (null named)
			  arguments
			  (loop for (keyword argument) on arguments by #'cddr
				for parameter
				  = (find keyword named
					  :key #'clim3-ext:parameter-keyword)
				collect keyword
				collect (finish-argument parameter argument))))))))

;;; Return a list of keywords and arguments, in the order of the text.
(defun parse-named-arguments (parameters buffer view)
  (let ((left parameters))
    (loop while (and (not (null left))
		     (clim3-presentation:more-tokens-p buffer))
	  append (let ((position (clim3:buffer-position buffer))
		       (parameter (nth-value 0 (clim3:parse
						(parameter-name-type left)
						buffer view))))
		   (note-place position nil)
		   (setf left (remove parameter left))
		   (list (clim3-ext:parameter-keyword parameter)
			 (parse-parameter parameter buffer view)))
	  finally (unless (null left)
		    (clim3:expect-part buffer (parameter-name-type left)
				       :prompt "keywords")))))

(defun expect-argument (parameter earlier buffer)
  (multiple-value-bind (default default-p)
      (clim3-ext:parameter-default parameter earlier)
    (clim3:expect-part buffer (clim3-ext:parameter-type parameter)
		       :prompt (prompt parameter)
		       :default (if default-p (list default) '()))))

;;; If an optional argument is left out and a named one follows, then it gets
;;; its default, because the arguments of an action have no gaps.
(defun parse-optional-arguments (parameters earlier named-p buffer view)
  (let ((left parameters)
	(arguments '()))
    (loop until (or (null left)
		    (not (clim3-presentation:more-tokens-p buffer))
		    (and named-p
			 (eql (clim3:peek-element buffer) #\:)))
	  do (push (parse-parameter (pop left) buffer view) arguments))
    (cond ((null left)
	   nil)
	  ((clim3-presentation:more-tokens-p buffer)
	   (dolist (parameter left)
	     (multiple-value-bind (default state)
		 (argument-default parameter
				   (append earlier (reverse arguments)))
	       (when (and (eq state :failed) (null *command-line*))
		 (clim3:signal-missing-part
		  buffer (clim3-ext:parameter-type parameter)))
	       (push default arguments))))
	  (t
	   (expect-argument (first left) (append earlier (reverse arguments))
			    buffer)))
    (nreverse arguments)))

(defun parse-command-name (buffer view)
  (let ((command-name (nth-value 0 (clim3:parse
				    (clim3:ptype 'clim3:command-name)
				    buffer view))))
    (unless (null *command-line*)
      (setf (line-command-name *command-line*) command-name))
    command-name))

(defun parse-command (buffer view)
  (let* ((command-name (parse-command-name buffer view))
	 (parameters (clim3-ext:command-parameters command-name))
	 (named (parameters-of-kind :key parameters))
	 (required (loop for parameter
			   in (parameters-of-kind :required parameters)
			 collect (parse-parameter parameter buffer view)))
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

(defun trimmed-elements (elements)
  (let ((end (position-if-not #'clim3-presentation::whitespace-p elements
			      :from-end t)))
    (subseq elements 0 (if (null end) 0 (1+ end)))))

;;; ELEMENTS are the contents of a command line.  Return the name of the command
;;; or NIL, a list with an element (PARAMETER-NAME . ELEMENTS) for each argument
;;; for which something has been typed, in the order of the line, and the
;;; reading.  What comes after a mistake belongs to the argument in which it is,
;;; or to the one before it.
(defun split-command-line (elements)
  (let* ((*command-line* (make-instance 'command-line))
	 (*incomplete-command-p* t)
	 (reading (clim3-presentation::read-contents
		   (clim3:ptype 'clim3:command) elements)))
    (values (line-command-name *command-line*)
	    (loop with end = (length elements)
		  with arguments = '()
		  for (position parameter) in (places *command-line*)
		  do (unless (null parameter)
		       (push (cons (clim3-ext:parameter-name parameter)
				   (trimmed-elements
				    (subseq elements position end)))
			     arguments))
		     (setf end position)
		  finally (return arguments))
	    reading)))

;;; The same, but the beginning of the name of a command is enough.
(defun split-abbreviated-command-line (elements)
  (multiple-value-bind (name arguments reading) (split-command-line elements)
    (multiple-value-bind (text start end)
	(if (null name) (clim3-presentation::unique-completion reading) nil)
      (if (null text)
	  (values name arguments reading)
	  (split-command-line
	   (concatenate 'vector (subseq elements 0 start) text
			(subseq elements end)))))))
