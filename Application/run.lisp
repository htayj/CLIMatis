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
   (%port :initform nil :accessor port :reader clim3:port)
   ;; The windows that the application has connected to the port, the most
   ;; recent one first.  The last one is the main window.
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

;;; Return a new zone that the main window shows.  If it is a WINDOW, then
;;; it is that window itself.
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
;;; Keys.  See the function CALL-AS-APPLICATION for the class.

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

;;; Open a window of APPLICATION, which is running, and return it.  ZONE is
;;; that window, or a zone that a new window is to show.
(defun clim3:open-window (application zone)
  (when (null (port application))
    (error "The application ~s is not running." application))
  (let ((window (if (typep zone 'clim3:window) zone (clim3:window zone)))
	(port (port application)))
    (when (member window (windows application) :test #'eq)
      (error "The window ~s is already open." window))
    ;; Another application can already own it on this very port.
    (unless (null (clim3-ext:parent window))
      (error "The zone ~s already has a parent." window))
    ;; Client code is called while the window is being opened, and it can
    ;; transfer control.
    (push window (windows application))
    (unwind-protect (clim3:connect window port)
      (unless (eq (clim3-ext:parent window) port)
	(forget-window application window)))
    window))

;;; The cons that OPEN-WINDOW pushed identifies this opening of WINDOW.
;;; Leave the conses of the other windows in place for REQUEST-CLOSE-LATER.
(defun forget-window (application window)
  (if (eq window (first (windows application)))
      (pop (windows application))
      (loop for tail on (windows application)
	    when (eq window (second tail))
	      return (pop (rest tail)))))

(defun main-window (application)
  (first (last (windows application))))

;;; Close WINDOW, which can be opened again later.  Do nothing if it is not
;;; a window of APPLICATION.  Closing the main window is the same as calling
;;; EXIT-APPLICATION.
(defun clim3:close-window (application window)
  (cond ((not (member window (windows application) :test #'eq))
	 nil)
	((eq window (main-window application))
	 (clim3:exit-application application))
	(t
	 (forget-window application window)
	 (clim3:disconnect window (port application)))))

;;; This function is called when the user asks for WINDOW to be closed.  A
;;; method that returns without closing it refuses, and can ask the user
;;; something before that.  When the main window is to be closed, the
;;; command that is being executed or acquired is abandoned first.
(defgeneric clim3:window-close-requested (application window))

;;; During delivery, the application and the tail of its window list that
;;; starts with the requested opening.  A method can ask a question before
;;; it calls the next method, and the window can be reopened meanwhile.
(defvar *close-request* nil)

(defmethod clim3:window-close-requested (application window)
  (when (or (not (eq application (first *close-request*)))
	    (not (eq window (second *close-request*)))
	    (eq (rest *close-request*) (member window (windows application) :test #'eq)))
    (clim3:close-window application window)))

;;; Have the event loop ask about a window that is not the main one, and go
;;; on with whatever it is doing.
(defun request-close-later (application window)
  (let ((opening (member window (windows application) :test #'eq)))
    (clim3:call-in-application
     application
     (lambda ()
       (when (eq opening (member window (windows application) :test #'eq))
	 (let ((*close-request* (cons application opening)))
	   (clim3:window-close-requested application window))))))
  (invoke-restart 'continue))

;;; Return true if there can be no more windows.
(defun lost-p (condition)
  (or (typep condition 'clim3:connection-lost)
      (clim3-ext:destroyed-p (clim3:port condition))))

;;; Run the command loop until control is transferred out of it.  A
;;; request to close a window is only recorded by the handler, because
;;; no request that arrives while WINDOW-CLOSE-REQUESTED asks the user
;;; something would be handled if it were called by the handler.  When
;;; the connection to the window system is lost, EXIT-APPLICATION is
;;; called once, but the application exits no matter what it does.  An error
;;; can also be one of another application, which runs inside this one or
;;; around it, and is not for APPLICATION then.
(defun run-command-loop (application)
  (loop with close-requested-p = nil
	with lost-p = nil
	do (with-simple-restart (abort "Abandon the command of ~s." application)
	     (catch 'clim3:abort
	       (block iteration
		 (handler-bind
		     ((clim3:close-requested
			(lambda (condition)
			  (let ((window (clim3:zone condition)))
			    (when (member window (windows application)
					  :test #'eq)
			      (cond ((lost-p condition)
				     (when lost-p
				       (throw application nil))
				     (setf lost-p t))
				    ((not (eq window (main-window application)))
				     (request-close-later application window)))
			      (setf close-requested-p t)
			      (return-from iteration)))))
		      (error
			(lambda (condition)
			  (when (eq clim3:*application* application)
			    (clim3:handle-command-error application condition)))))
		   (when close-requested-p
		     (setf close-requested-p nil)
		     (cond (lost-p
			    (clim3:exit-application application)
			    (throw application nil))
			   (t
			    (clim3:window-close-requested
			     application (main-window application)))))
		   (clim3:command-loop)))))))

;;; Disconnecting a window runs client code, which can exit again.
(defun close-windows (application)
  (unless (null (windows application))
    (unwind-protect
	 (clim3:disconnect (pop (windows application)) (port application))
      (close-windows application))))

(defun run-on-port (application)
  (call-as-application
   application
   (lambda ()
     (catch application
       (unwind-protect
	    (progn
	      (clim3:open-window
	       application (clim3:make-application-window application))
	      (run-command-loop application))
	 (unwind-protect (close-windows application)
	   (clim3-presentation::forget-documentation (port application))))))))

;;; Run APPLICATION in a window on PORT, or on a new port if PORT is
;;; NIL, and return when the application exits.  If NEW-PROCESS is
;;; true, do this in a new thread, and return that thread right away.
;;; Signal an error if the application is already running, or if some other
;;; thread looks after PORT.
(defun clim3:run-application (application &key port new-process)
  (check-type application clim3:standard-application)
  (cond (new-process
	 (let* ((specials (when (boundp 'clim3-gadgets:*theme*)
			    '(clim3-gadgets:*theme*)))
		(values (mapcar #'symbol-value specials)))
	   (bordeaux-threads:make-thread
	    (lambda ()
	      (progv specials values
		(clim3:run-application application :port port)))
	    :name (format nil "Application ~a" (type-of application)))))
	(t
	 (let ((entry (make-entry application))
	       (own-port nil))
	   (add-entry entry port)
	   (unwind-protect
		(progn
		  (when (null port)
		    (setf own-port (clim3:make-port :default))
		    (setf (port application) own-port))
		  (run-on-port application))
	     (unwind-protect
		  (unless (null own-port)
		    (clim3:destroy-port own-port))
	       (setf (port application) nil)
	       (remove-entry entry))))
	 nil)))
