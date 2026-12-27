(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The applications that are running.
;;;
;;; An application is in the list while it is inside RUN-APPLICATION.  The
;;; entry of a run is a new object, so that a function that was posted
;;; during one run is not called during the next one.

(defstruct (entry (:copier nil) (:constructor make-entry (application)))
  (application nil :read-only t)
  (thread (bordeaux-threads:current-thread) :read-only t))

;;; The most recent one is the first one.
(defvar *entries* '())

(defvar *entries-lock* (bordeaux-threads:make-lock "CLIM3 applications"))

;;; The port that APPLICATION runs on, or NIL.  See STANDARD-APPLICATION.
(defgeneric port (application))

(defgeneric (setf port) (port application))

;;; Return the entries, oldest one first.
(defun running-entries ()
  (bordeaux-threads:with-lock-held (*entries-lock*)
    (reverse *entries*)))

(defun find-entry (application)
  (find application (running-entries) :key #'entry-application))

;;; Return the thread, other than the current one, that looks after PORT, or
;;; NIL.  While it executes a command, it does not run the event loop.
(defun other-thread-of-port (port entries)
  (let ((threads (cons (clim3-port:event-loop-thread port)
		       (loop for entry in entries
			     when (eq (port (entry-application entry)) port)
			       collect (entry-thread entry)))))
    (find-if-not (lambda (thread)
		   (member thread (list nil (bordeaux-threads:current-thread))))
		 threads)))

;;; Put ENTRY into the list, and have its application run on PORT, or on a
;;; port that is made later if PORT is NIL.
(defun add-entry (entry port)
  (let ((application (entry-application entry)))
    (bordeaux-threads:with-lock-held (*entries-lock*)
      (when (find application *entries* :key #'entry-application)
	(error "The application ~s is already running." application))
      (unless (null port)
	(let ((thread (other-thread-of-port port *entries*)))
	  (unless (null thread)
	    (error "The port ~s belongs to the thread ~s." port thread))))
      (setf (port application) port)
      (push entry *entries*))))

(defun remove-entry (entry)
  (bordeaux-threads:with-lock-held (*entries-lock*)
    (setf *entries* (remove entry *entries*))))

;;; Call FUNCTION with each application that is running, in any thread, the
;;; oldest one first.
(defun clim3:map-over-applications (function)
  (loop for entry in (running-entries)
	do (funcall function (entry-application entry)))
  nil)

;;; Return the oldest application that is running and that is an instance of
;;; the class with the name CLASS-NAME, or NIL.  If PORT is given, only
;;; applications on that port count.
(defun clim3:find-application (class-name &key port)
  (loop for entry in (running-entries)
	for application = (entry-application entry)
	for its-port = (port application)
	do (when (and (typep application class-name)
		      (not (null its-port))
		      (or (null port) (eq port its-port)))
	     (return application))))

;;; It gives the keys that no zone accepts to the current application.
(defclass application-key-handler (clim3:key-handler) ())

;;; Call FUNCTION, without arguments, as APPLICATION, which must have a port.
;;; Nothing is asked for at first, whatever the command loops and the dialogs
;;; around the call are waiting for.
(defun call-as-application (application function)
  (let ((clim3-presentation:*other-requests*
	  (if (boundp 'clim3:*application*)
	      (acons clim3:*application*
		     (clim3-presentation:requests-of clim3:*application*)
		     clim3-presentation:*other-requests*)
	      clim3-presentation:*other-requests*))
	(clim3:*application* application)
	(clim3:*port* (port application))
	(clim3:*key-handler* (make-instance 'application-key-handler))
	(clim3:*button-handler* clim3:*null-button-handler*)
	(clim3-ext:*input-context* '())
	(clim3-presentation::*supply-source* nil)
	(clim3-presentation:*requests-behind-menu* '())
	(clim3-ext:*command-table* nil)
	(*dialog* nil)
	(*evaluation* nil))
    (funcall function)))

;;; Have the thread of APPLICATION call FUNCTION, without arguments and as
;;; CALL-AS-APPLICATION does.  Any thread can call this function, and it does
;;; not wait.  Return true if FUNCTION has been posted, and NIL if
;;; APPLICATION is not running.  FUNCTION is not called if the application
;;; exits first.  Look for its output pane at the time of the call, on its
;;; own thread.
(defun clim3:call-in-application (application function)
  (let ((entry (find-entry application))
	(port (port application)))
    (if (or (null entry) (null port))
	nil
	(clim3:call-in-event-loop
	 port
	 (lambda ()
	   (when (eq (find-entry application) entry)
	     (flet ((call ()
		      (let ((*standard-output*
			      (or (output-pane-stream application)
				  *standard-output*)))
			(funcall function))))
	       ;; The command that is waiting can be another application's.
	       (catch 'clim3:abort
		 (call-as-application application #'call)))))))))
