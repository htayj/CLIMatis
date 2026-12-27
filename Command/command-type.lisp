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

;;; Write a space and the text of each of the ARGUMENTS of COMMAND-NAME.
(defun unparse-arguments (command-name arguments stream view)
  (loop with types = (if (fboundp command-name)
			 (required-types command-name)
			 '())
	for argument in arguments
	for type = (clim3:ptype (if (null types) t (pop types)))
	do (write-char #\Space stream)
	   (if (eq argument 'clim3:?)
	       (write-char #\? stream)
	       (clim3:unparse type argument stream view))))

(defun action-arguments (action)
  (if (consp action) (rest action) '()))

(defmethod clim3:unparse ((type clim3:command-type) object stream view)
  (let ((command-name (action-command-name object)))
    (clim3:unparse (clim3:ptype 'clim3:command-name)
		   command-name stream view)
    (unparse-arguments command-name (action-arguments object) stream view)))

;;; Return ARGUMENTS without the ones at the end that are not given.
(defun given-arguments (arguments)
  (let ((last (position 'clim3:? arguments :test-not #'eq :from-end t)))
    (if (null last)
	'()
	(subseq arguments 0 (1+ last)))))

;;; What the user is told about an action is not what the user would type.
(defmethod clim3-presentation:document-supply
    ((label clim3:command-type) object stream)
  (let ((command-name (action-command-name object)))
    (clim3-presentation:write-abbreviated
     (lambda (text)
       (write-string (clim3:command-label command-name) text)
       (unparse-arguments command-name
			  (given-arguments (action-arguments object))
			  text (clim3-presentation:default-view)))
     stream)))

;;; While this is true, required arguments can be missing at the end of the
;;; text.  The action has ? in their place.
(defvar *incomplete-command-p* nil)

;;; The required arguments must be there, and any others are taken to be
;;; optional arguments.
(defmethod clim3:parse ((type clim3:command-type) buffer view)
  (flet ((parse-argument (type)
	   (nth-value 0 (clim3:parse (clim3:ptype type) buffer view)))
	 (missing-p ()
	   (and *incomplete-command-p*
		(not (clim3-presentation:more-tokens-p buffer)))))
    (let* ((command-name (parse-argument 'clim3:command-name))
	   (required (loop for type in (required-types command-name)
			   collect (if (missing-p)
				       'clim3:?
				       (parse-argument type))))
	   (optional (loop while (clim3-presentation:more-tokens-p buffer)
			   collect (parse-argument t)))
	   (arguments (append required optional)))
      (if (null arguments)
	  command-name
	  (cons command-name arguments)))))
