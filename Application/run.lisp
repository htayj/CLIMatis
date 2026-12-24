(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class STANDARD-APPLICATION.
;;;
;;; An application that RUN-APPLICATION can run.  It is its own view
;;; until some other view is made the current one.

(defclass clim3:standard-application (clim3:application clim3:view)
  ((%current-view :initarg :current-view :accessor clim3:current-view)
   (%command-table :initarg :command-table :reader clim3:command-table)
   (%key-processor :initarg :key-processor :reader default-key-processor)
   ;; The port that the application is running on, or NIL if it is not
   ;; running.
   (%port :initform nil :accessor port)
   ;; The root zones that the application has connected to the port.
   (%windows :initform '() :accessor windows))
  (:default-initargs
   :command-table (clim3:make-command-table :commands '(clim3:quit))
   :key-processor (make-instance 'clim3:standard-key-processor)))

(defmethod initialize-instance :after
    ((application clim3:standard-application) &key)
  (unless (slot-boundp application '%current-view)
    (setf (clim3:current-view application) application)))

(defmethod clim3:key-processor
    ((application clim3:standard-application) view input-context)
  (declare (ignore view input-context))
  (default-key-processor application))

;;; Return a new root zone.
(defgeneric clim3:make-application-window (application))

;;; Make RUN-APPLICATION return.  A method that returns without
;;; calling the next method keeps the application running.
(defgeneric clim3:exit-application (application))

(defmethod clim3:exit-application ((application clim3:standard-application))
  (throw application nil))

(clim3:define-command clim3:quit ()
  (clim3:exit-application clim3:*application*))

;;; This function is called when an error is signaled in the command
;;; loop.  A method handles the error by a transfer of control, for
;;; instance by calling CLIM3:ABORT, and declines by returning.
(defgeneric clim3:handle-command-error (application condition))

(defmethod clim3:handle-command-error (application condition)
  (declare (ignore application condition))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keys.

(defclass application-key-handler (clim3:key-handler) ())

(defmethod clim3:handle-key-press
    ((key-handler application-key-handler) key-code modifiers)
  (let ((keystroke (clim3:standard-key-decoder key-code modifiers))
	(application clim3:*application*))
    (unless (null keystroke)
      (clim3:submit-keystroke
       (clim3:key-processor application
			    (clim3:current-view application)
			    clim3-ext:*input-context*)
       keystroke))))

(defmethod clim3:handle-key-release
    ((key-handler application-key-handler) key-code modifiers)
  (declare (ignore key-code modifiers))
  nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Running an application.

;;; Run the command loop until control is transferred out of it.  A
;;; request to close a window is only recorded by the handler, because
;;; no request that arrives while EXIT-APPLICATION asks the user
;;; something would be handled if it were called by the handler.  When
;;; the connection to the window system is lost, EXIT-APPLICATION is
;;; called once, but the application exits no matter what it does.
(defun run-command-loop (application)
  (loop with close-requested-p = nil
	with lost-p = nil
	do (with-simple-restart (abort "Abandon the command of ~s." application)
	     (catch 'clim3:abort
	       (block iteration
		 (handler-bind
		     ((clim3:close-requested
			(lambda (condition)
			  (when (member (clim3:zone condition)
					(windows application))
			    (when (typep condition 'clim3:connection-lost)
			      (when lost-p
				(throw application nil))
			      (setf lost-p t))
			    (setf close-requested-p t)
			    (return-from iteration))))
		      (error
			(lambda (condition)
			  (clim3:handle-command-error application condition))))
		   (when close-requested-p
		     (setf close-requested-p nil)
		     (clim3:exit-application application)
		     (when lost-p
		       (throw application nil)))
		   (clim3:command-loop)))))))

(defun open-window (application window)
  (push window (windows application))
  (clim3:connect window (port application)))

(defun close-windows (application)
  (loop until (null (windows application))
	do (clim3:disconnect (pop (windows application)) (port application))))

(defun run-on-port (application)
  (let ((clim3:*application* application)
	(clim3:*port* (port application))
	(clim3:*key-handler* (make-instance 'application-key-handler))
	(clim3:*button-handler* clim3:*null-button-handler*)
	(clim3-ext:*input-context* nil)
	(clim3-ext:*command-table* nil))
    (catch application
      (unwind-protect
	   (progn
	     (open-window application
			  (clim3:make-application-window application))
	     (run-command-loop application))
	(close-windows application)))))

;;; Release a port that RUN-APPLICATION has made.
;;; FIXME: call DESTROY-PORT here when there is such a function.
(defun release-port (port)
  (declare (ignore port))
  nil)

;;; Run APPLICATION in a window on PORT, or on a new port if PORT is
;;; NIL, and return when the application exits.  If NEW-PROCESS is
;;; true, do this in a new thread, and return that thread right away.
(defun clim3:run-application (application &key port new-process)
  (check-type application clim3:standard-application)
  (cond (new-process
	 (bordeaux-threads:make-thread
	  (lambda ()
	    (clim3:run-application application :port port))
	  :name (format nil "Application ~a" (type-of application))))
	((not (null (port application)))
	 (error "The application ~s is already running." application))
	(t
	 (setf (port application) (or port (clim3:make-port :default)))
	 (unwind-protect (run-on-port application)
	   (when (null port)
	     (release-port (port application)))
	   (setf (port application) nil))
	 nil)))
