(in-package #:clim3-command)

(defclass command (standard-generic-function)
  ((%types :initarg :types :reader types))
  (:metaclass #.(class-name (class-of (find-class 'standard-generic-function)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun split-lambda-list (lambda-list)
    (let* ((position-or-nil (position-if (lambda (item)
  					 (member item lambda-list-keywords
  						 :test #'eq))
  				       lambda-list))
  	 (position (if (null position-or-nil)
  		       (length lambda-list)
  		       position-or-nil)))
      (values (subseq lambda-list 0 position)
  	    (subseq lambda-list position))))

  (defun extract-lambda-lists (lambda-list)
    (multiple-value-bind (required remaining)
        (split-lambda-list lambda-list)
      (let ((ordinary-required
  	    (loop for req in required
  		  collect (if (symbolp req) req (first req))))
  	  (gf-remaining
  	    (loop for element in remaining
  		  collect (cond ((symbolp element) element)
  				((symbolp (first element)) (first element))
  				(t (second (first element)))))))
        (values (loop for req in required
  		    collect (if (symbolp req) t (second req)))
  	      (append ordinary-required gf-remaining)
  	      (append ordinary-required remaining))))))

(defmacro clim3:define-command (name lambda-list &body body)
  (multiple-value-bind (types gf-lambda-list method-lambda-list)
      (extract-lambda-lists lambda-list)
    `(progn (defgeneric ,name ,gf-lambda-list
	      (:method ,method-lambda-list ,@body)
	      (:generic-function-class command))
	    (reinitialize-instance #',name
				   :types ',types))))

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

(defun argument-prompt (command-name type)
  (format nil "~a: choose ~a"
	  (clim3:command-label command-name)
	  (clim3-presentation:type-description type)))

;;; An argument that the action does not give, or gives as ?, is
;;; acquired if it is required or was asked for explicitly.
(defun acquire-arguments (command-name required-types initial-arguments)
  (loop for types = required-types then (rest types)
	for arguments = initial-arguments then (rest arguments)
	until (and (null types) (null arguments))
	collect (if (or (null arguments)
			(eq (first arguments) 'clim3:?))
		    (let ((type (if (null types) t (first types))))
		      (nth-value 0 (clim3:accept
				    type
				    :prompt (argument-prompt
					     command-name type))))
		    (first arguments))))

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
	       (values (acquire-arguments
			command-name
			(required-types command-name)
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

(defgeneric clim3:command-loop-iteration (application view))

(defun required-types (command-name)
  (types (fdefinition command-name)))

(defmethod clim3:command-loop-iteration (application view)
  (let ((*interrupting-action* nil))
    (loop
      (let* ((action (clim3:acquire-action view))
	     (command-name (action-command-name action)))
	(multiple-value-bind (arguments acquired-p)
	    (acquire-arguments-or-action view command-name action)
	  (when acquired-p
	    (apply command-name arguments)
	    (return)))))
    (clim3:redisplay-application application)))

;;; No request can be answered while a command runs, except for those
;;; that the command makes.
(defun clim3:command-loop ()
  (let ((clim3-ext:*input-context* '()))
    (loop do (let ((view (clim3:current-view clim3:*application*)))
	       (catch 'clim3:abort
		 (clim3:command-loop-iteration clim3:*application* view))))))

(clim3:define-command clim3:abort ()
  (throw 'clim3:abort nil))
