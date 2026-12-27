(in-package #:clim3-clx-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The connection to the X server, and the thread that reads it.
;;;
;;; The reader only waits until there is something to read, takes the lock,
;;; and puts what the X server says into the mailbox of the port.  It does
;;; not wait inside CLX, because with SBCL every other thread that waits
;;; for CLX meanwhile keeps a processor busy.  The thread that handles the
;;; events decodes them.
;;;
;;; Whoever calls a function of CLX that can read or write holds the lock.
;;; A thread that waits for a reply also gets the events that come before
;;; it.  It puts them into the mailbox before it releases the lock, so the
;;; queue of CLX itself is empty whenever nobody holds the lock.
;;;
;;; An event in the mailbox has the generation of its window, which is a
;;; number that is never used again, unlike the one of the X server.

(defclass connection ()
  ((%lock :initform (sb-thread:make-mutex :name "CLX connection") :reader connection-lock)
   (%turnstile :initform (sb-thread:make-mutex :name "CLX turnstile") :reader turnstile)
   ;; :OPEN, :CLOSING when the port is being closed, :LOST, or :CLOSED when the
   ;; display has been closed as well.
   (%state :initform :open :accessor state)
   (%reader :initform nil :accessor reader)
   ;; True if the reader has to close the display when it ends.
   (%reader-closes-p :initform nil :accessor reader-closes-p)
   (%generation :initform 0 :accessor generation-count)
   ;; Maps the numbers of the X windows to generations.
   (%generations :initform '() :accessor generations)))

;;; The connection of which this thread has the lock.
(defvar *held-connection* nil)

;;; How many seconds to wait for the lock if the port is being destroyed.
(defparameter *lock-seconds* 2)

;;; Put every event that has arrived into the mailbox, without waiting for
;;; more.  Return false if the connection is lost.
(defgeneric read-events (connection))

;;; Wait until there is something to read, or the connection has been shut
;;; down.
(defgeneric wait-for-input (connection))

;;; Have every thread that waits for the X server go on, without the lock.
(defgeneric shut-down (connection))

;;; Give everything back that belongs to CLX.
(defgeneric close-connection (connection))

;;; An X error that no request is waiting for, or whatever went wrong in the
;;; reader.  It is not an ERROR, because the application that is running need
;;; not have caused it.
(define-condition late-x-error (serious-condition)
  ((%reason :initarg :reason :reader reason))
  (:report (lambda (condition stream)
	     (format stream (if (typep (reason condition) 'xlib:request-error)
				"The X server has reported an error: ~a"
				"Reading from the X server has failed: ~a")
		     (reason condition)))))

(defun mark-as-lost (connection)
  (when (eq (state connection) :open)
    (setf (state connection) :lost)
    (loop for (nil . generation) in (generations connection)
	  do (clim3-ext:post-event connection (list :lost generation)))))

;;; Call FUNCTION with the lock and then queue the events that have arrived.
;;; Return a list of the values of FUNCTION, and a list of the conditions that
;;; must be signaled without the lock.
(defun call-with-lock (connection function)
  (let ((conditions '())
	(results '()))
    (flet ((attempt (function)
	     (handler-case
		 ;; Nobody waits for an asynchronous error, so the request goes on.
		 (handler-bind
		     ((xlib:request-error
			(lambda (condition)
			  (when (xlib::request-error-asynchronous condition)
			    (push condition conditions)
			    (continue condition)))))
		   (funcall function))
	       (xlib:request-error (condition)
		 (push condition conditions)
		 nil)
	       ((or xlib:closed-display stream-error) ()
		 (mark-as-lost connection))
	       ;; There can be half a request on the wire.
	       (serious-condition (condition)
		 (mark-as-lost connection)
		 (push condition conditions)
		 nil))))
      (attempt (lambda ()
		 (setf results (multiple-value-list (funcall function)))))
      (when (eq (state connection) :open)
	(attempt (lambda ()
		   (unless (read-events connection)
		     (mark-as-lost connection))))))
    (values results (nreverse conditions))))

;;; Whoever waits for the lock does it with the turnstile, so that a thread
;;; that takes the lock again and again does not keep the others out.
(defun take-lock (connection)
  (let ((turnstile (turnstile connection))
	(lock (connection-lock connection)))
    (flet ((take (mutex)
	     (unless (and (clim3-ext:destroyed-p connection)
			  (sb-thread:grab-mutex mutex :timeout *lock-seconds*))
	       ;; Some thread is writing to a server that does not read.
	       (when (clim3-ext:destroyed-p connection)
		 (shut-down connection))
	       (sb-thread:grab-mutex mutex))))
      (take turnstile)
      (take lock)
      (sb-thread:release-mutex turnstile))))

;;; Interrupts wait until the lock is released, because CLX can write a
;;; request in several pieces.
;;;
;;; So if the X server is stopped and does not read, a thread in the middle
;;; of a request cannot be interrupted until the server goes on or ends.  If
;;; that is the thread that handles the events, destroying the port waits for
;;; the server as well.
(defmacro with-lock ((connection) &body body)
  (let ((variable (gensym "CONNECTION")))
    `(let ((,variable ,connection))
       (sb-sys:without-interrupts
	 (take-lock ,variable)
	 (unwind-protect
	      (let ((*held-connection* ,variable)
		    (clim3-ext:*critical-sections*
		      (1+ clim3-ext:*critical-sections*)))
		,@body)
	   (sb-thread:release-mutex (connection-lock ,variable)))))))

;;; Call FUNCTION with the lock and return its values, or return NIL without
;;; calling it if there is no connection any more.  Errors are signaled when
;;; the lock has been released.
(defun call-with-connection (connection function)
  (if (eq *held-connection* connection)
      (funcall function)
      (multiple-value-bind (results conditions)
	  (with-lock (connection)
	    (if (eq (state connection) :open)
		(call-with-lock connection function)
		(values '() '())))
	(loop for condition in conditions
	      do (with-simple-restart (continue "Go on without the request.")
		   (error condition)))
	(values-list results))))

;;; Any failure in BODY other than an X error loses the connection, and with
;;; it all windows, so whatever can fail for another reason is done before.
(defmacro with-connection ((connection) &body body)
  `(call-with-connection ,connection (lambda () ,@body)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Windows.  All of this is done with the lock.

(defun add-window (connection id)
  (let ((generation (incf (generation-count connection))))
    (push (cons id generation) (generations connection))
    generation))

(defun remove-window (connection generation)
  (setf (generations connection)
	(remove generation (generations connection) :key #'cdr)))

;;; Queue an event of the kind KIND for the X window with the number ID,
;;; unless we do not have that window any more.
(defun queue-event (connection kind id &rest arguments)
  (let ((generation (cdr (assoc id (generations connection)))))
    (unless (null generation)
      (clim3-ext:post-event connection (list* kind generation arguments)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The reader.

;;; Return false if there is nothing more to read, ever.
(defun read-with-lock (connection)
  (with-lock (connection)
    (when (eq (state connection) :open)
      (loop for condition in (nth-value 1 (call-with-lock connection (constantly nil)))
	    do (clim3-ext:post-event
		connection
		(list :x-error nil
		      (make-condition 'late-x-error :reason condition)))))
    (eq (state connection) :open)))

;;; However the reader ends, the port learns about it.
(defun end-reader (connection)
  (with-lock (connection)
    (mark-as-lost connection)
    (when (reader-closes-p connection)
      (close-display connection))))

(defun run-reader (connection started)
  (unwind-protect
       (progn
	 (sb-thread:signal-semaphore started)
	 (loop do (wait-for-input connection)
	       while (read-with-lock connection)))
    (end-reader connection)))

;;; When this returns, the reader does not end any more without END-READER.
(defun start-reader (connection)
  (let* ((started (sb-thread:make-semaphore))
	 (thread (bt:make-thread (lambda () (run-reader connection started))
				 :name "CLX reader")))
    (setf (reader connection) thread)
    (loop until (or (sb-thread:wait-on-semaphore started :timeout 1/10)
		    (not (bt:thread-alive-p thread))))
    thread))

;;; END-READER can be interrupted, too.
(defun connection-lost-p (connection)
  (or (eq (state connection) :lost)
      (and (eq (state connection) :open)
	   (not (null (reader connection)))
	   (not (bt:thread-alive-p (reader connection))))))

;;; The caller has the lock, and the reader has ended or is the caller.
(defun close-display (connection)
  (unless (eq (state connection) :closed)
    (setf (state connection) :closed)
    (close-connection connection)))

;;; A caller that the reader can be waiting for does not wait for the reader.
;;; Then the reader closes the display when it ends.
(defun close-and-join (connection)
  (let ((reader (reader connection))
	(held-p (eq *held-connection* connection)))
    (flet ((note-closing ()
	     (when (eq (state connection) :open)
	       (setf (state connection) :closing))
	     (when (or held-p (eq reader (bt:current-thread)))
	       (setf (reader-closes-p connection) t))
	     (unless (eq (state connection) :closed)
	       (shut-down connection))))
      (if held-p
	  (note-closing)
	  (with-lock (connection)
	    (note-closing))))
    (cond ((reader-closes-p connection)
	   ;; A reader that has ended already does not close anything.
	   (when (and held-p (or (null reader) (not (bt:thread-alive-p reader))))
	     (close-display connection)))
	  (t
	   (unless (null reader)
	     (sb-thread:join-thread reader :default nil))
	   (with-lock (connection)
	     (close-display connection))))))
