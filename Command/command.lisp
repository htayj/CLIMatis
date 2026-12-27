(in-package #:clim3-command)

(defclass command (standard-generic-function)
  ((%parameters :initarg :parameters :initform '() :reader parameters)
   ;; True if there can be any number of arguments.
   (%rest-p :initarg :rest-p :initform nil :reader rest-p))
  (:metaclass #.(class-name (class-of (find-class 'standard-generic-function)))))

;;; A parameter is a symbol, or a list (NAME TYPE &KEY DEFAULT PROMPT
;;; DOCUMENTATION).  DEFAULT is a form that can refer to the parameters before
;;; this one.  It is evaluated to show the default as well, so it must not have
;;; any effects.  The default of a required parameter is only offered to the
;;; user.
(defmacro clim3:define-command (name lambda-list &body body)
  (multiple-value-bind (parameters rest) (split-lambda-list lambda-list)
    (multiple-value-bind (function-lambda-list methods)
	(function-lambda-list parameters rest)
      `(progn (defgeneric ,name ,function-lambda-list
		,@methods
		(:method ,(make-lambda-list parameters rest
					    #'method-parameters)
		  ,@body)
		(:generic-function-class command))
	      (reinitialize-instance
	       #',name
	       :parameters (list ,@(parameter-forms parameters))
	       :rest-p ,(eq (first rest) '&rest))))))

;;; Return a list of the parameters of a command, in order.
(defun clim3-ext:command-parameters (command-name)
  (if (and (fboundp command-name)
	   (typep (fdefinition command-name) 'command))
      (parameters (fdefinition command-name))
      '()))

(defun rest-parameter-p (command-name)
  (and (fboundp command-name)
       (typep (fdefinition command-name) 'command)
       (rest-p (fdefinition command-name))))

(defun parameters-of-kind (kind parameters)
  (remove kind parameters :key #'clim3-ext:parameter-kind :test-not #'eq))

(defvar clim3:*application*)

(defgeneric clim3:command-table (view))

(defgeneric clim3:acquire-action (view))

;;; This variable is bound to a new object whenever the acquisition of
;;; an action starts, so that a key processor can tell whether the
;;; keystrokes it remembers belong to the same acquisition.
(defvar *acquisition* nil)

;;; A list of the action that was supplied while the arguments of another one
;;; were being acquired, its label, and the gesture, or NIL.  ACQUIRE-ACTION
;;; returns that action.
(defvar *interrupting-action* nil)

(defun wait-for-action (view)
  (let ((*acquisition* (list view)))
    (clim3:with-input-context ('clim3:command)
      (clim3-ext:await-answer :incomplete-command-p t))))

;;; The zone or the key processor that supplied the action may have
;;; decided to do so before the command was disabled.
(defmethod clim3:acquire-action (view)
  (let ((clim3-ext:*command-table* (clim3:command-table view)))
    (loop (multiple-value-bind (action label gesture)
	      (if (null *interrupting-action*)
		  (wait-for-action view)
		  (values-list (shiftf *interrupting-action* nil)))
	    (when (clim3:active-command-p (action-command-name action))
	      (clim3-ext:note-answer (clim3-presentation:current-application)
				     (clim3:ptype 'clim3:command) nil
				     action label gesture t)
	      (return action))))))

(defun argument-prompt (command-name parameter)
  (format nil "~a: ~:[choose ~a~;~:*~a~]"
	  (clim3:command-label command-name)
	  (if (null parameter) nil (prompt parameter))
	  (clim3-presentation:type-description
	   (if (null parameter)
	       (clim3:ptype t)
	       (clim3-ext:parameter-type parameter)))))

;;; PARAMETER is NIL for an argument that has none.  If DEFAULT-P is false, no
;;; default is offered.
(defun acquire-argument
    (command-name parameter earlier-arguments default-p)
  (let ((type (if (null parameter)
		  (clim3:ptype t)
		  (clim3-ext:parameter-type parameter)))
	(prompt (argument-prompt command-name parameter)))
    (multiple-value-bind (default default-p)
	(if default-p
	    (clim3-ext:parameter-default parameter earlier-arguments)
	    (values nil nil))
      (nth-value 0 (if default-p
		       (clim3:accept type :prompt prompt :default default)
		       (clim3:accept type :prompt prompt))))))

;;; Return true and the argument for PARAMETER, or NIL if ARGUMENTS, which
;;; start where the ones for PARAMETER and its successors are, have none.
(defun given-argument (parameter arguments)
  (let ((keyword (clim3-ext:parameter-keyword parameter)))
    (if (null keyword)
	(values (not (null arguments)) (first arguments))
	(multiple-value-bind (indicator argument)
	    (get-properties arguments (list keyword))
	  (values (not (null indicator)) argument)))))

(defun other-named-arguments (parameters arguments)
  (let ((keywords (mapcar #'clim3-ext:parameter-keyword parameters)))
    (loop for (keyword argument) on arguments by #'cddr
	  unless (member keyword keywords)
	    append (list keyword argument))))

;;; An argument that the action does not give, or gives as ?, is
;;; acquired if it is required or was asked for explicitly.  PARAMETERS are
;;; those of the command.  The default of a parameter sees the arguments
;;; before it, or their defaults if they are not given.  When one of those
;;; is not known, no default is offered any more.
(defun acquire-arguments (command-name parameters initial-arguments)
  (let ((rest initial-arguments)
	(earlier '())
	(earlier-known-p t)
	(arguments '()))
    (dolist (parameter parameters)
      (let ((keyword (clim3-ext:parameter-keyword parameter))
	    (required-p (eq (clim3-ext:parameter-kind parameter) :required)))
	(multiple-value-bind (given-p given) (given-argument parameter rest)
	  (when (null keyword)
	    (pop rest))
	  (let ((argument
		  (cond ((or (eq given 'clim3:?)
			     (and required-p (not given-p)))
			 (acquire-argument command-name parameter
					   (reverse earlier)
					   earlier-known-p))
			(given-p given)
			(t
			 (multiple-value-bind (default state)
			     (argument-default parameter (reverse earlier))
			   (when (eq state :failed)
			     (setf earlier-known-p nil))
			   default)))))
	    (push argument earlier)
	    (when (or given-p required-p)
	      (unless (null keyword)
		(push keyword arguments))
	      (push argument arguments))))))
    (append (nreverse arguments)
	    (if (null (parameters-of-kind :key parameters))
		(loop for argument in rest
		      collect (if (eq argument 'clim3:?)
				  (acquire-argument command-name nil '() nil)
				  argument))
		(other-named-arguments parameters rest)))))

;;; This function says how the user is asked for the arguments that an action
;;; does not give.  Return :LINE for one after the other, or :DIALOG for all of
;;; them at once.
(defgeneric clim3-ext:argument-style (application command-name))

(defmethod clim3-ext:argument-style (application command-name)
  (declare (ignore application command-name))
  :line)

;;; Return a list with an element (PARAMETER . ARGUMENT) for each one of
;;; PARAMETERS that ARGUMENTS give.
(defun given-parameters (parameters arguments)
  (loop for parameter in parameters
	append (multiple-value-bind (given-p argument)
		   (given-argument parameter arguments)
		 (when (null (clim3-ext:parameter-keyword parameter))
		   (pop arguments))
		 (if given-p (list (cons parameter argument)) '()))))

(defun arguments-missing-p (parameters arguments)
  (let ((given (given-parameters parameters arguments)))
    (or (some (lambda (element) (eq (cdr element) 'clim3:?)) given)
	(some (lambda (parameter) (null (assoc parameter given)))
	      (parameters-of-kind :required parameters)))))

(defun dialog-wanted-p (command-name parameters arguments)
  (and (boundp 'clim3:*application*)
       (not (rest-parameter-p command-name))
       (arguments-missing-p parameters arguments)
       (eq :dialog (clim3-ext:argument-style
		    clim3:*application* command-name))))

;;; Giving up the dialog gives up the command.
(defun acquire-arguments-in-dialog (command-name parameters arguments)
  (let ((action (clim3-ext:complete-command-in-dialog
		 clim3:*application* command-name
		 (loop for (parameter . argument)
			 in (given-parameters parameters arguments)
		       unless (eq argument 'clim3:?)
			 collect (cons (clim3-ext:parameter-name parameter)
				       (vector
					(clim3:buffer-object
					 argument
					 (clim3-ext:parameter-type
					  parameter))))))))
    (if (null action)
	(throw 'clim3:abort nil)
	(if (symbolp action) '() (rest action)))))

(defun acquire-missing-arguments (command-name arguments)
  (let ((parameters (clim3-ext:command-parameters command-name)))
    ;; The dialog can leave a ? in the arguments.
    (acquire-arguments
     command-name parameters
     (if (dialog-wanted-p command-name parameters arguments)
	 (acquire-arguments-in-dialog command-name parameters arguments)
	 arguments))))

;;; Acquire the arguments that ACTION does not give.  Return them, and
;;; true as a second value.  Meanwhile, the user can choose another
;;; action.  Then make that one the next one that ACQUIRE-ACTION returns,
;;; and return NIL and NIL.
(defun acquire-arguments-or-action (view command-name action)
  (setf *interrupting-action*
	(let ((clim3-ext:*command-table* (clim3:command-table view)))
	  (multiple-value-list
	   (clim3:with-input-context ('clim3:command)
	     (return-from acquire-arguments-or-action
	       (values (acquire-missing-arguments
			command-name
			(if (symbolp action) '() (rest action)))
		       t))))))
  (values nil nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Enabling and disabling commands.

(defgeneric clim3:command-enabled (command-name application))

(defgeneric (setf clim3:command-enabled) (enabled-p command-name application))

;;; Return true if COMMAND-NAME makes sense right now when VIEW is the
;;; current view of APPLICATION.  This function is called often.
(defgeneric clim3:command-enabled-p (application view command-name))

(defmethod clim3:command-enabled-p (application view command-name)
  (let ((command-table (clim3:command-table view)))
    (and (typep command-table 'clim3:command-table)
	 (clim3:command-name-in-table-p command-name command-table)
	 (clim3:command-enabled command-name application))))

(defun clim3:active-command-p (command-name)
  (and (typep clim3-ext:*command-table* 'clim3:command-table)
       (clim3:command-name-in-table-p command-name clim3-ext:*command-table*)
       (or clim3-ext:*disabled-commands-count-p*
	   (not (boundp 'clim3:*application*))
	   (clim3:command-enabled-p
	    clim3:*application*
	    (clim3:current-view clim3:*application*)
	    command-name))))

;;; This function is called after each command that returns, so that
;;; the application can show the result of the command.
;;; A method typically calls CLIM3:UPDATE with a WRAP and a form that
;;; generates everything that the WRAP shows.
(defgeneric clim3:redisplay-application (application))

(defmethod clim3:redisplay-application (application)
  (declare (ignore application))
  nil)

;;; Return a text output stream for what the commands of APPLICATION write to
;;; *STANDARD-OUTPUT*, or NIL if that is to stay as it is.
(defgeneric clim3:interactor-stream (application))

(defmethod clim3:interactor-stream (application)
  (declare (ignore application))
  nil)

(defgeneric clim3:command-loop-iteration (application view))

(defmethod clim3:command-loop-iteration (application view)
  (let ((*interrupting-action* nil))
    (loop
      (let* ((action (clim3:acquire-action view))
	     (command-name (action-command-name action)))
	(multiple-value-bind (arguments acquired-p)
	    (acquire-arguments-or-action view command-name action)
	  (when acquired-p
	    (let ((*standard-output* (or (clim3:interactor-stream application)
					 *standard-output*)))
	      (apply command-name arguments))
	    (return)))))
    (clim3:redisplay-application application)))

;;; No request can be answered while a command runs, except for those
;;; that the command makes.
(defun clim3:command-loop ()
  (let ((clim3-ext:*input-context* '()))
    (loop do (let ((view (clim3:current-view clim3:*application*)))
	       (catch 'clim3:abort
		 (clim3:command-loop-iteration clim3:*application* view))))))

;;; This function is called when the user asks for a dialog in place of the
;;; rest of a command line.  ARGUMENTS is a list with an element
;;; (PARAMETER-NAME . ELEMENTS) for each argument for which something has been
;;; typed, in the order of the line.  ELEMENTS is a vector of characters and
;;; instances of BUFFER-OBJECT, and it can be wrong.  Return an action, or NIL if
;;; the user has given up or there is no dialog.
(defgeneric clim3-ext:complete-command-in-dialog
    (application command-name arguments))

(defmethod clim3-ext:complete-command-in-dialog
    (application command-name arguments)
  (declare (ignore application command-name arguments))
  nil)

(clim3:define-command clim3:abort ()
  (throw 'clim3:abort nil))
