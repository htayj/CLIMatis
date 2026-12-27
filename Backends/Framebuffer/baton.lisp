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
  ;; The number of threads that wait for the baton.
  (waiters 0 :type sb-ext:word)
  ;; For each of them a CONS of the thread and the time since when it
  ;; waits.  The lock is for this list.
  (tickets '())
  (lock (sb-thread:make-mutex :name "CLIM3 baton") :read-only t)
  ;; The thread that the baton was given to, and when.  See GIVE-BATON.
  (offer nil)
  (offer-time 0)
  (semaphore (sb-thread:make-semaphore :name "CLIM3 baton") :read-only t))

;;; The number of seconds for which a baton is kept for the thread that it
;;; was given to.  After that, any thread that waits can take it.
(defvar *baton-offer-seconds* 1/10)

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

;;; Return true if THREAD can take a baton that nobody has.  It can not
;;; while the baton is kept for another thread.
(defun offer-open-p (baton thread)
  (let ((offered (baton-offer baton)))
    (or (null offered)
	(eq offered thread)
	(not (bt:thread-alive-p offered))
	(>= (- (get-internal-real-time) (baton-offer-time baton))
	    (* *baton-offer-seconds* internal-time-units-per-second)))))

(defun try-baton (baton)
  (let ((owner (baton-owner baton))
	(thread (bt:current-thread)))
    (and (takeable-p owner)
	 (offer-open-p baton thread)
	 (eq (sb-ext:compare-and-swap (baton-owner baton) owner thread) owner)
	 (progn (setf (baton-since baton) (get-internal-real-time))
		(setf (baton-offer baton) nil)
		t))))

(defun add-ticket (baton ticket)
  (sb-thread:with-mutex ((baton-lock baton))
    (push ticket (baton-tickets baton)))
  (sb-ext:atomic-incf (baton-waiters baton)))

(defun remove-ticket (baton ticket)
  (sb-thread:with-mutex ((baton-lock baton))
    (setf (baton-tickets baton) (delete ticket (baton-tickets baton))))
  (sb-ext:atomic-decf (baton-waiters baton)))

;;; Return the thread that has waited longest for BATON, or NIL.  A thread
;;; that has ended does not count.
(defun longest-waiter (baton)
  (sb-thread:with-mutex ((baton-lock baton))
    (let ((best nil))
      (dolist (ticket (baton-tickets baton))
	(when (and (bt:thread-alive-p (car ticket))
		   (or (null best) (< (cdr ticket) (cdr best))))
	  (setf best ticket)))
      (if (null best) nil (car best)))))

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
;;;
;;; A thread counts as a waiter before it tries again, and a thread that
;;; gives the baton wakes the waiters only if there are any, so no wake-up
;;; is lost and none is left over.
;;;
;;; Whether the wait can be interrupted is up to the caller.  A thread
;;; that has disabled interrupts and does not allow them to be enabled
;;; stays here until it has the baton.
(defun take-baton (baton &key timeout)
  (or (try-baton baton)
      (let ((ticket (cons (bt:current-thread) (get-internal-real-time))))
	(sb-sys:without-interrupts
	  (add-ticket baton ticket)
	  (unwind-protect
	       (sb-sys:with-local-interrupts
		 (loop with reported-p = nil
		       for waited = (/ (- (get-internal-real-time) (cdr ticket))
				       internal-time-units-per-second)
		       do (when (try-baton baton)
			    (return t))
			  (when (and (not (null timeout)) (>= waited timeout))
			    (return nil))
			  (when (and (not reported-p)
				     (>= waited *baton-report-seconds*))
			    (setf reported-p t)
			    (handler-case (report-baton baton waited)
			      (error () nil)))
			  (transition :waiting)
			  (sb-thread:wait-on-semaphore
			   (baton-semaphore baton) :timeout 1/20)))
	    (remove-ticket baton ticket))))))

;;; The thread that has waited longest gets the baton: it is kept for it
;;; for a short time.  If it does not take it then, because it has been
;;; stopped or has given up, any other thread that waits does.  All of
;;; them are woken, since each must look whether it is its turn.
(defun give-baton (baton)
  (when (holds-baton-p baton)
    (let ((waiters (baton-waiters baton)))
      (cond ((zerop waiters)
	     (setf (baton-owner baton) nil)
	     (sb-thread:barrier (:memory))
	     (unless (zerop (baton-waiters baton))
	       (sb-thread:signal-semaphore (baton-semaphore baton))))
	    (t
	     (setf (baton-offer-time baton) (get-internal-real-time))
	     (setf (baton-offer baton) (longest-waiter baton))
	     (setf (baton-owner baton) nil)
	     (sb-thread:barrier (:memory))
	     (sb-thread:signal-semaphore (baton-semaphore baton) waiters))))))

;;; Call FUNCTION, which waits for something, without BATON, and return its
;;; values.  The current thread has the baton again when control leaves
;;; this function in any way, so the cleanup forms around the call run
;;; with it.  Giving the baton and establishing that are one step that
;;; cannot be interrupted; FUNCTION can be.  Taking the baton back cannot
;;; be interrupted or left either: a thread that is ended while another
;;; has the baton ends when it has had its turn.
(defun retake-baton (baton)
  (sb-sys:with-deadline (:seconds nil :override t)
    (take-baton baton)))

(defun call-without-baton (baton function)
  (cond ((or (not (holds-baton-p baton))
	     ;; Inside of a critical section the others must not run.
	     (plusp clim3-ext:*critical-sections*))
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
		 (retake-baton baton)))
	   (transition :taken)))))

;;; Call FUNCTION with BATON, and return its values.  If the current thread
;;; did not have it before, it gives it back.  The wait for it can be
;;; interrupted.
(defun call-with-baton (baton function)
  (cond ((holds-baton-p baton)
	 (funcall function))
	(t
	 (sb-sys:without-interrupts
	   (unwind-protect
		(progn
		  (sb-sys:allow-with-interrupts
		    (take-baton baton))
		  (sb-sys:with-local-interrupts
		    (transition :started)
		    (funcall function)))
	     (give-baton baton))))))

;;; Let the threads that wait for BATON have a turn.  A thread whose
;;; work never runs out calls this now and then.
(defun yield-baton (baton)
  (unless (zerop (baton-waiters baton))
    (call-without-baton baton (constantly nil))))

;;; True while the current thread has let go of a baton with
;;; WITH-BATON-RELEASED.
(defvar *baton-released-p* nil)

;;; The batons that the current thread has because of WITH-BATON.  They
;;; are its own for as long as the body runs, so it must not wait for an
;;; event there, which would give them to others.
(defvar *borrowed-batons* '())

(defun check-may-wait (port baton)
  (when *baton-released-p*
    (error "The thread ~s waits for an event of ~s inside of ~
            WITH-BATON-RELEASED, where it must not touch the port."
	   (bt:current-thread) port))
  (when (member baton *borrowed-batons* :test #'eq)
    (error "The thread ~s waits for an event of ~s inside of WITH-BATON, ~
            which would let other threads run in the middle of it."
	   (bt:current-thread) port)))

(defun check-holds-baton (port baton)
  (unless (holds-baton-p baton)
    (error "The thread ~s uses WITH-BATON-RELEASED for ~s without ~
            running its event loop or being inside of WITH-BATON."
	   (bt:current-thread) port)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The debugger.
;;;
;;; A thread that enters the debugger gives the baton until the debugger
;;; is left, so the other threads go on.  Inside of a critical section it
;;; keeps the baton, because the others would look at something half done;
;;; then a restart and a line on *ERROR-OUTPUT* say that all of them wait.

(defparameter *session-stopped-line*
  "Give up the command (the whole session is stopped: the error is inside of CLIM3).")

;;; True while the current thread is in the debugger.  The debugger can be
;;; entered again from inside of itself, which changes nothing.
(defvar *in-debugger-p* nil)

(defun in-debugger-p ()
  *in-debugger-p*)

(defun keeps-baton-in-debugger-p (baton)
  (and (plusp clim3-ext:*critical-sections*)
       (holds-baton-p baton)))

(defun give-up-command ()
  (let ((restart (find-restart 'abort)))
    (if (null restart)
	(abort)
	(invoke-restart restart))))

;;; Call DEBUGGER, a function of no arguments that enters the debugger.
(defun enter-debugger (baton debugger)
  (cond ((in-debugger-p)
	 (funcall debugger))
	((keeps-baton-in-debugger-p baton)
	 (let ((*in-debugger-p* t))
	   (format *error-output* "~&~a~%" *session-stopped-line*)
	   (restart-case (funcall debugger)
	     (clim3:give-up-command ()
	       :report (lambda (stream)
			 (write-string *session-stopped-line* stream))
	       (give-up-command)))))
	(t
	 (let ((*in-debugger-p* t))
	   (call-without-baton baton debugger)))))

;;; The batons for which the current thread has established the hook.
(defvar *hooked-batons* '())

;;; Call FUNCTION so that the debugger is entered as ENTER-DEBUGGER says.
(defun call-with-debugger-hook (baton function)
  (if (member baton *hooked-batons* :test #'eq)
      (funcall function)
      (let* ((*hooked-batons* (cons baton *hooked-batons*))
	     (outer sb-ext:*invoke-debugger-hook*)
	     (sb-ext:*invoke-debugger-hook*
	       (lambda (condition hook)
		 (declare (ignore hook))
		 (enter-debugger
		  baton
		  (lambda ()
		    (unless (null outer)
		      (funcall outer condition outer))
		    (invoke-debugger condition))))))
	(funcall function))))
