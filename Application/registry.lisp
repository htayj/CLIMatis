(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The applications that are running.
;;;
;;; An application is in the list while it is inside RUN-APPLICATION.  The
;;; entry of a run is a new object, so that a function that was posted
;;; during one run is not called during the next one.  The thread is NIL
;;; while the entry reserves the place of an application for a thread that
;;; has not started to run it.

(defstruct (entry (:copier nil)
		  (:constructor make-entry
		      (application
		       &optional (thread (bordeaux-threads:current-thread)))))
  (application nil :read-only t)
  thread)

;;; The most recent one is the first one.
(defvar *entries* '())

(defvar *entries-lock* (bordeaux-threads:make-lock "CLIM3 applications"))

(defmacro with-entries-lock (&body body)
  `(clim3-ext:in-library-lock (:registry)
     (bordeaux-threads:with-lock-held (*entries-lock*)
       ,@body)))

;;; The port that APPLICATION runs on, or NIL.  See STANDARD-APPLICATION.
(defgeneric port (application))

(defgeneric (setf port) (port application))

;;; Return the entries, oldest one first.
(defun running-entries ()
  (with-entries-lock
    (reverse *entries*)))

(defun find-entry (application)
  (find application (running-entries) :key #'entry-application))

;;; Return a thread, other than THREAD, that looks after PORT, or an entry
;;; of ENTRIES that reserves PORT for a thread that has not started, or NIL.
;;; While a thread executes a command, it does not run the event loop.
(defun other-thread-of-port
    (port entries &optional (thread (bordeaux-threads:current-thread)))
  (let ((owners (cons (clim3-port:event-loop-thread port)
		      (loop for entry in entries
			    when (eq (port (entry-application entry)) port)
			      collect (or (entry-thread entry) entry)))))
    (find-if-not (lambda (owner)
		   (member owner (list nil thread)))
		 owners)))

;;; Put ENTRY into the list, and have its application run on PORT, or on a
;;; port that is made later if PORT is NIL.  An entry without a thread
;;; reserves the place for a thread that is made next.
(defun add-entry (entry port)
  (let ((application (entry-application entry)))
    (with-entries-lock
      (when (find application *entries* :key #'entry-application)
	(error "The application ~s is already running." application))
      (unless (or (null port) clim3-port:*several-runners-p*)
	(let ((owner (other-thread-of-port port *entries* (entry-thread entry))))
	  (cond ((null owner)
		 nil)
		((entry-p owner)
		 (error "The port ~s is reserved for the application ~s."
			port (entry-application owner)))
		(t
		 (error "The port ~s belongs to the thread ~s." port owner)))))
      (setf (port application) port)
      (push entry *entries*))))

;;; The current thread starts to run the application that ENTRY reserves a
;;; place for.  Return false if the place has been given back meanwhile;
;;; then the thread must not run the application.
(defun claim-entry (entry)
  (with-entries-lock
    (when (member entry *entries*)
      (setf (entry-thread entry) (bordeaux-threads:current-thread))
      t)))

(defun remove-entry (entry)
  (with-entries-lock
    (setf *entries* (remove entry *entries*))))

;;; Take ENTRY out of the list, and its application off its port.  Do
;;; nothing if ENTRY is not in the list any more, because the application
;;; may be running again by then.
(defun release-entry (entry)
  (with-entries-lock
    (when (member entry *entries*)
      (setf (port (entry-application entry)) nil)))
  (remove-entry entry))

;;; Give the place of ENTRY back if no thread has claimed it.  A thread
;;; that has claimed it gives it back itself; one that comes later finds
;;; that it is gone.  Looking and taking out are one step.
(defun release-unclaimed-entry (entry)
  (with-entries-lock
    (when (and (member entry *entries*)
	       (null (entry-thread entry)))
      (setf (port (entry-application entry)) nil)
      (setf *entries* (remove entry *entries*)))))

;;; Call FUNCTION with each application that is running, in any thread, the
;;; oldest one first.  An application the thread of which has not started
;;; is not running yet.
(defun clim3:map-over-applications (function)
  (loop for entry in (running-entries)
	do (unless (null (entry-thread entry))
	     (funcall function (entry-application entry))))
  nil)

;;; Return the oldest application that is running and that is an instance of
;;; the class with the name CLASS-NAME, or NIL.  If PORT is given, only
;;; applications on that port count.
(defun clim3:find-application (class-name &key port)
  (loop for entry in (running-entries)
	for application = (entry-application entry)
	for its-port = (port application)
	do (when (and (typep application class-name)
		      (not (null (entry-thread entry)))
		      (not (null its-port))
		      (or (null port) (eq port its-port)))
	     (return application))))

;;; Return the thread of the current application, or NIL.
(defun current-application-thread ()
  (if (boundp 'clim3:*application*)
      (let ((entry (find-entry clim3:*application*)))
	(if (null entry) nil (entry-thread entry)))
      nil))

(setf clim3-port:*application-thread-function* 'current-application-thread)

;;; It gives the keys that no zone accepts to the current application.
(defclass application-key-handler (clim3:key-handler) ())

;;; Call FUNCTION, without arguments, as APPLICATION, which must have a port.
;;; Nothing is asked for at first, whatever the command loops and the dialogs
;;; around the call are waiting for.
(defun call-as-application (application function)
  (let ((same-application-p (and (boundp 'clim3:*application*)
                                 (eq clim3:*application* application)))
        (clim3-presentation:*other-requests*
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
    ;; Two runs can share a theme without sharing its dynamic binding.
    (if (or (null (clim3:application-theme application))
            (and same-application-p
                 (eq clim3-gadgets:*theme* (clim3:application-theme application))))
	(funcall function)
	(clim3-gadgets:with-theme ((clim3:application-theme application))
	  (funcall function)))))

;;; Have the thread of APPLICATION call FUNCTION, without arguments and as
;;; CALL-AS-APPLICATION does.  Any thread can call this function, and it does
;;; not wait.  Return true if FUNCTION has been posted, and NIL if
;;; APPLICATION is not running.  FUNCTION is not called if the application
;;; exits first.  Look for its output pane at the time of the call, on its
;;; own thread.
;;;
;;; An application whose thread has not started yet is not running.  The
;;; function is posted for the thread of the application, so no other
;;; thread that looks after the same port calls it, and it is called only
;;; if that thread still runs the application then.
(defun clim3:call-in-application (application function)
  (let* ((entry (find-entry application))
	 (port (port application))
	 (thread (if (null entry) nil (entry-thread entry))))
    (if (or (null port) (null thread))
	nil
	(let ((clim3-port:*call-thread* thread))
	  (clim3:call-in-event-loop
	   port
	   (lambda ()
	     (when (and (eq (find-entry application) entry)
			(eq (entry-thread entry)
			    (bordeaux-threads:current-thread)))
	       (flet ((call ()
			(let ((*standard-output*
				(or (output-pane-stream application)
				    *standard-output*)))
			  (funcall function))))
		 ;; The command that is waiting can be another application's.
		 (catch 'clim3:abort
		   (call-as-application application #'call))))))))))
