(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The baton of a port.
;;;
;;; Of the threads that run the event loop of a port, only the one that has
;;; the baton runs.  A thread has it from the moment it starts to run the
;;; loop, or an application, until it stops doing so, except while it waits
;;; for an event.  So the zones of the port need no locks.
;;;
;;; The baton is not a mutex, because it must be possible to take it from a
;;; thread that has ended without giving it back.

(defstruct (baton (:copier nil) (:constructor make-baton ()))
  ;; The thread that has the baton, or NIL.
  (owner nil)
  ;; The internal real time at which the owner took it.
  (since 0)
  (semaphore (sb-thread:make-semaphore :name "CLIM3 baton") :read-only t))

;;; The number of seconds that a thread waits for a baton before it says
;;; on *ERROR-OUTPUT* which thread has it.
(defvar *baton-report-seconds* 5)

;;; A function that tests set.  It is called with a keyword at each place
;;; where a thread that takes or gives a baton can be interrupted.
(defvar *transition-hook* nil)

(declaim (inline transition))
(defun transition (name)
  (unless (null *transition-hook*)
    (funcall *transition-hook* name)))

(defun holds-baton-p (baton)
  (eq (baton-owner baton) (bt:current-thread)))

;;; Return true if a thread that finds OWNER as the owner of a baton can
;;; take it.
(defun takeable-p (owner)
  (or (null owner) (not (bt:thread-alive-p owner))))

(defun try-baton (baton)
  (let ((owner (baton-owner baton))
	(thread (bt:current-thread)))
    (and (takeable-p owner)
	 (eq (sb-ext:compare-and-swap (baton-owner baton) owner thread) owner)
	 (progn (setf (baton-since baton) (get-internal-real-time))
		t))))

(defun report-baton (baton seconds)
  (let ((owner (baton-owner baton)))
    (unless (null owner)
      (format *error-output*
	      "~&The thread ~s has waited ~d seconds for its turn; ~s has ~
               had it for ~d seconds.~%"
	      (bt:current-thread) (round seconds) owner
	      (round (- (get-internal-real-time) (baton-since baton))
		     internal-time-units-per-second)))))

;;; Wait until the current thread has BATON, and return true.  If TIMEOUT
;;; is not NIL, return false after that many seconds without it.
(defun take-baton (baton &key timeout)
  (loop with start = (get-internal-real-time)
	with reported-p = nil
	for waited = (/ (- (get-internal-real-time) start)
			internal-time-units-per-second)
	do (when (try-baton baton)
	     (return t))
	   (when (and (not (null timeout)) (>= waited timeout))
	     (return nil))
	   (when (and (not reported-p) (>= waited *baton-report-seconds*))
	     (setf reported-p t)
	     (report-baton baton waited))
	   (sb-thread:wait-on-semaphore (baton-semaphore baton) :timeout 1/20)))

(defun give-baton (baton)
  (when (holds-baton-p baton)
    (setf (baton-owner baton) nil)
    (sb-thread:signal-semaphore (baton-semaphore baton))))

;;; Call FUNCTION, which waits for something, without BATON, and return its
;;; values.  The current thread has the baton again when control leaves
;;; this function in any way, so the cleanup forms around the call run
;;; with it.  Giving the baton and establishing that are one step that
;;; cannot be interrupted; FUNCTION can be.
(defun call-without-baton (baton function)
  (cond ((not (holds-baton-p baton))
	 (funcall function))
	(t
	 (transition :before-giving)
	 (multiple-value-prog1
	     (sb-sys:without-interrupts
	       (unwind-protect
		    (progn
		      (give-baton baton)
		      (sb-sys:with-local-interrupts
			(transition :given)
			(multiple-value-prog1 (funcall function)
			  (transition :waited))))
		 (take-baton baton)))
	   (transition :taken)))))

;;; Call FUNCTION with BATON, and return its values.  If the current thread
;;; did not have it before, it gives it back.
(defun call-with-baton (baton function)
  (cond ((holds-baton-p baton)
	 (funcall function))
	(t
	 (sb-sys:without-interrupts
	   (unwind-protect
		(progn
		  (take-baton baton)
		  (sb-sys:with-local-interrupts
		    (transition :started)
		    (funcall function)))
	     (give-baton baton))))))
