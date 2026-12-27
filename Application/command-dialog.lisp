(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The dialog for the arguments of a command.
;;;
;;; There is a field for each parameter, and it contains what has been typed
;;; for it already, whether that is right or not.  A default is shown in the
;;; field while it is blank, and it follows the arguments before it, as it does
;;; in a command line.  Return on a line and Done in the dialog for that line
;;; give the same action.

;;; What the dialog knows about a parameter.
(defclass argument ()
  ((%parameter :initarg :parameter :reader parameter)
   ;; What has been typed, as a string or a fragment, or NIL.
   (%text :initarg :text :reader argument-text)
   ;; A list of the object that TEXT stands for, or NIL.
   (%objects :initarg :objects :reader argument-objects)
   ;; A list of the arguments before this one and the default that they gave,
   ;; or NIL.
   (%last-default :initform '() :accessor last-default)))

;;; Return the text that consists of ELEMENTS, which are characters and
;;; instances of BUFFER-OBJECT.
(defun text-of-elements (elements reading)
  (let* ((extents '())
	 (string (with-output-to-string (stream)
		   (loop with start = 0
			 for element across elements
			 for position from 0
			 for text = (element-text element reading position)
			 for end = (+ start (length text))
			 do (write-string text stream)
			    (unless (characterp element)
			      (push (list start end element) extents))
			    (setf start end)))))
    (if (null extents)
	string
	(clim3-edit:make-fragment string (nreverse extents)))))

;;; A label can say less than the parameter type, for instance when a
;;; sequence of passwords was supplied as a sequence of strings.
(defun element-text (element reading position)
  (if (characterp element)
      (string element)
      (loop for (type start end) in (clim3-presentation::parsed reading)
	    when (and (= start position) (= end (1+ position)))
	      return (clim3-edit:text-string
		      (object-fragment (clim3-presentation::buffered-object element)
				       (clim3-presentation::label element) type))
	    finally (return "***"))))

(defun make-argument (parameter given)
  (let* ((elements (cdr (assoc (clim3-ext:parameter-name parameter) given)))
	 (reading (when elements
		    (clim3-presentation::read-contents
		     (clim3-ext:parameter-type parameter) elements))))
    (make-instance 'argument
      :parameter parameter
      :text (when reading (text-of-elements elements reading))
      :objects (when reading (objects-of reading)))))

(defun argument-name (argument)
  (clim3-ext:parameter-name (parameter argument)))

(defun argument-label (parameter)
  (or (clim3-command::prompt parameter)
      (string-capitalize
       (substitute #\Space #\-
		   (string-downcase (clim3-ext:parameter-name parameter)))
       :end 1)))

;;; Only a field for text can show a text that is wrong.
(defun argument-field-style (argument)
  (if (and (not (null (argument-text argument)))
	   (null (argument-objects argument)))
      :text
      (clim3:field-style (clim3-ext:parameter-type (parameter argument)))))

;;; Return values like those of ARGUMENT-DEFAULT.  The user gets the default
;;; that the dialog shows, so it is not computed again for the same arguments.
(defun default-after (argument earlier)
  (if (and (not (null (last-default argument)))
	   (equal earlier (first (last-default argument))))
      (values (second (last-default argument)) :present)
      (multiple-value-bind (default state)
	  (clim3-command::argument-default (parameter argument) earlier)
	(when (eq state :present)
	  (setf (last-default argument) (list earlier default)))
	(values default state))))

;;; Call FUNCTION with each one of ARGUMENTS, a list of its value or NIL, and
;;; a list of its default or NIL.  VALUE-OF is called with the name of an
;;; argument, and returns its value and true, or NIL and NIL.  The third
;;; argument is :FAILED if nobody knows the default.  An argument without a
;;; value and a default is NIL for the ones after it, as in a call, if it does
;;; not have to be given.
(defun map-over-arguments (function arguments value-of)
  (let ((earlier '())
	(known-p t))
    (dolist (argument arguments)
      (let ((parameter (parameter argument)))
	(multiple-value-bind (default state)
	    (if known-p
		(default-after argument (reverse earlier))
		(values nil :failed))
	  (let ((offer (case state
			 (:present (list default))
			 (:failed (if (null (clim3-command::default-function
					     parameter))
				      '()
				      :failed))
			 (t '()))))
	    (multiple-value-bind (value value-p)
		(funcall value-of (argument-name argument))
	      (funcall function argument
		       (if value-p (list value) '())
		       offer)
	      (when (and (not value-p)
			 (or (eq offer :failed)
			     (and (null offer) (required-argument-p argument))))
		(setf known-p nil))
	      (push (if value-p value default) earlier))))))))

(defun required-argument-p (argument)
  (eq (clim3-ext:parameter-kind (parameter argument)) :required))

(defun argument-fields (arguments)
  (let ((fields '()))
    (map-over-arguments
     (lambda (argument values offer)
       (declare (ignore values))
       (let* ((parameter (parameter argument))
	      (offer (if (listp offer) offer '()))
	      (style (argument-field-style argument))
	      (text-p (eq style :text)))
	 (push (make-field (argument-name argument)
			   (clim3-command::designator parameter)
			   :prompt (argument-label parameter)
			   :style style
			   :required (and (required-argument-p argument)
					  (null offer))
			   :text (if text-p (argument-text argument) nil)
			   :default (if text-p '() (argument-objects argument))
			   ;; What has been typed for a gadget is its value.
			   :offer (if (or text-p
					  (null (argument-objects argument)))
				      offer
				      '()))
	       fields)))
     arguments #'clim3:field-value)
    (nreverse fields)))

(defun offered-argument (offer)
  (cond ((eq offer :failed) 'clim3:?)
	((null offer) nil)
	(t (first offer))))

;;; Return the arguments for the command, and the name of one that has to be
;;; given or NIL.  The arguments of an action have no gaps, so one that is left
;;; out before another one gets its default, or ? if nobody knows that.
(defun collect-arguments (arguments value-of)
  (let ((result '())
	(gap '())
	(missing nil))
    (map-over-arguments
     (lambda (argument values offer)
       (let ((keyword (clim3-ext:parameter-keyword (parameter argument))))
	 (cond ((not (null values))
		(loop for (name default) in (reverse (shiftf gap '()))
		      do (when (and (eq default :failed) (null missing))
			   (setf missing name))
			 (push (offered-argument default) result))
		(unless (null keyword)
		  (push keyword result))
		(push (first values) result))
	       ((required-argument-p argument)
		(push (offered-argument offer) result))
	       ((null keyword)
		(push (list (argument-name argument) offer) gap)))))
     arguments value-of)
    (values (nreverse result) missing)))

(defun complain-about-gap (arguments)
  (let ((missing (nth-value 1 (collect-arguments
			       arguments #'clim3:field-value))))
    (if (null missing)
	'()
	(list (list "This is needed for what comes after it." missing)))))

;;; Ask for the arguments of COMMAND-NAME in a dialog, and return an action, or
;;; NIL if the user gives up.  GIVEN is as for COMPLETE-COMMAND-IN-DIALOG.
;;; PLACE is as for ACCEPT-VALUES.  A command without parameters has nothing to
;;; ask for.
(defun clim3-ext:accept-command (command-name &key given (place :edge))
  (let* ((arguments (loop for parameter
			    in (clim3-ext:command-parameters command-name)
			  collect (make-argument parameter given)))
	 (first (find-if (lambda (argument)
			   (null (argument-objects argument)))
			 arguments)))
    (if (null arguments)
	command-name
	(multiple-value-bind (values done-p)
	    (clim3:accept-values
	     (lambda () (argument-fields arguments))
	     :title (clim3:command-label command-name)
	     :place place
	     :initial-focus (if (null first) nil (argument-name first))
	     :check (lambda () (complain-about-gap arguments)))
	  (if done-p
	      (make-action command-name arguments values)
	      nil)))))

;;; VALUES is what the dialog has returned.  An object can be another one than
;;; while the user was typing, and then a default can turn out to be unknown.
(defun make-action (command-name arguments values)
  (let ((given (collect-arguments
		arguments
		(lambda (name)
		  (multiple-value-bind (indicator value)
		      (get-properties values (list name))
		    (values value (not (null indicator))))))))
    (if (null given)
	command-name
	(cons command-name given))))

;;; The parts of the command line are not asked for meanwhile.  A command with
;;; any number of arguments has no field for the rest of them.
(defmethod clim3-ext:complete-command-in-dialog
    ((application clim3:application) command-name arguments)
  (if (clim3-command::rest-parameter-p command-name)
      nil
      (let ((clim3-ext:*input-context*
	      (remove-if #'clim3-ext:part-request-p
			 clim3-ext:*input-context*)))
	(clim3-ext:accept-command command-name :given arguments))))
