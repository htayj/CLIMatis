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

;;; Everything about who has the baton is in this structure and is read
;;; and written only with the lock of MAILBOX, in one stretch for each
;;; transition: take, give, miss, withdraw.  Nothing is decided by a
;;; comparison outside of the lock.  The one exception reads without
;;; changing: a thread can see without the lock whether it is the owner
;;; itself, because only that thread makes itself the owner or stops
;;; being it while it lives.
(defstruct (baton (:copier nil) (:constructor %make-baton (mailbox)))
  (mailbox nil :read-only t)
  ;; The thread that has the baton, or NIL.  A thread that has ended has
  ;; nothing.
  (owner nil)
  ;; The internal real time at which the owner took it.
  (since 0)
  ;; The threads that wait, each as a CONS of the thread and the time
  ;; since when, the one that came first in front.  The row is the offer:
  ;; when nobody has the baton, only the first of the row takes it.
  (row '())
  ;; The time at which the first of the row has missed its turn.
  (head-end 0)
  (turn (clim3-runtime:make-waiting-place "CLIM3 baton") :read-only t))

(defun make-baton (&optional (mailbox (clim3-port:make-mailbox)))
  (%make-baton mailbox))

;;; The number of seconds for which the first of the row alone can take a
;;; baton that nobody has.  After that it goes to the end of the row.
(defvar *baton-offer-seconds* 1/10)

;;; The longest time that a thread sleeps before it looks again whether it
;;; can take the baton, although nobody has woken it.  That is how it
;;; finds out that the thread in front of it or the owner has ended.
(defvar *baton-look-seconds* 1/20)

;;; The number of seconds that a thread waits for a baton before it says
;;; on *ERROR-OUTPUT* which thread has it.
(defvar *baton-report-seconds* 5)

;;; A function that tests set.  It is called with a keyword at each place
;;; where a thread that takes or gives a baton can be interrupted.
(defvar *transition-hook* nil)

;;; The places, each between two transitions: a thread can be ended, leave
;;; or be interrupted there and nowhere inside of a transition.
(defparameter *transition-places*
  '(:entered :waiting :started :registered :before-giving :given :waited
    :taken :leaving :published :realized :detached :destroying :drained
    :claimed :decoded :decided))

(declaim (inline transition))
(defun transition (name)
  (unless (null *transition-hook*)
    (funcall *transition-hook* name)))

(defun holds-baton-p (baton)
  (eq (baton-owner baton) (bt:current-thread)))

(defun baton-waited-for-p (baton)
  (not (null (baton-row baton))))

(defmacro with-baton-state ((baton) &body body)
  `(clim3-port:with-mailbox-locked ((baton-mailbox ,baton))
     ,@body))

;;; Return true if a thread that finds OWNER as the owner of a baton can
;;; take it.
(defun takeable-p (owner)
  (or (null owner) (not (bt:thread-alive-p owner))))

(defun offer-end (now)
  (+ now (ceiling (* *baton-offer-seconds* internal-time-units-per-second))))

;;; With the lock.  Take the tickets of threads that have ended out of the
;;; row, and put the first of the row to its end if it has missed its turn
;;; while nobody had the baton.  Return true if another thread is the first
;;; now, which the caller tells the row.
(defun settle-row (baton now)
  (let* ((row (baton-row baton))
	 (head (first row)))
    (unless (null row)
      (setf row (delete-if-not #'bt:thread-alive-p row :key #'car))
      (when (and (not (null (rest row)))
		 (eq (first row) head)
		 (takeable-p (baton-owner baton))
		 (>= now (baton-head-end baton)))
	(setf row (append (rest row) (list head))))
      (setf (baton-row baton) row)
      (unless (eq (first row) head)
	(setf (baton-head-end baton) (offer-end now))
	t))))

;;; With the lock.  Return true if it is the turn of the thread with
;;; TICKET, or of a thread without one if TICKET is NIL.
(defun turn-p (baton ticket)
  (and (takeable-p (baton-owner baton))
       (or (null (baton-row baton))
	   (eq (first (baton-row baton)) ticket))))

(defun wake-row (baton)
  (clim3-runtime:wake-all (baton-turn baton)))

;;; With the lock.  Take TICKET out of the row.
(defun withdraw-ticket (baton ticket now)
  (when (member ticket (baton-row baton) :test #'eq)
    (let ((head-p (eq (first (baton-row baton)) ticket)))
      (setf (baton-row baton) (delete ticket (baton-row baton) :test #'eq))
      (when head-p
	(setf (baton-head-end baton) (offer-end now))
	(wake-row baton)))))

;;; Return the thread that has BATON and the number of seconds for which
;;; it has had it.
(defun baton-holder (baton)
  (with-baton-state (baton)
    (values (baton-owner baton)
	    (round (- (get-internal-real-time) (baton-since baton))
		   internal-time-units-per-second))))

;;; Errors of the stream are ignored.
(defun report-baton (control &rest arguments)
  (handler-case (apply #'format *error-output* control arguments)
    (error () nil)))

;;; Say that the current thread still waits after SECONDS.
(defun report-wait (baton seconds)
  (multiple-value-bind (owner held) (baton-holder baton)
    (unless (null owner)
      (report-baton "~&The thread ~s has waited ~d seconds for its turn; ~s ~
                     has had it for ~d seconds.~%"
		    (bt:current-thread) (round seconds) owner held))))

;;; Say that the current thread has waited SECONDS, and that OWNER had had
;;; the baton for HELD seconds when LIMIT of them had passed.
(defun report-wait-late (seconds limit owner held)
  (unless (null owner)
    (report-baton "~&The thread ~s has waited ~d seconds for its turn; after ~
                   ~d of them ~s had had it for ~d seconds.~%"
		  (bt:current-thread) (round seconds) (round limit) owner held)))

;;; Signaled in a thread that stands in the row of a baton and comes to
;;; wait for that baton again.
(define-condition waits-already (simple-error) ())

;;; ADDITION is a format control for what follows the sentence, with
;;; ARGUMENTS.
(defun signal-waits-already (&optional (addition "") &rest arguments)
  (error 'waits-already
	 :format-control
	 (concatenate 'string
		      "The thread ~s waits for its turn already, and what ~
                       runs there cannot wait for it too."
		      addition)
	 :format-arguments (cons (bt:current-thread) arguments)))

;;; With the lock.  Return true if the thread of TICKET stands in the row
;;; with another ticket.
(defun stands-in-row-p (baton ticket)
  (loop for other in (baton-row baton)
	  thereis (and (not (eq other ticket))
		       (eq (car other) (car ticket)))))

;;; With the lock.  One look of a thread that wants the baton: it takes it
;;; and returns :TAKEN, or it stands in the row and returns the number of
;;; seconds after which it looks again.  A thread that stands there already
;;; would wait behind itself: it is not put in, and :STANDING is returned.
(defun try-baton (baton ticket now)
  (when (settle-row baton now)
    (wake-row baton))
  (cond ((turn-p baton (if (member ticket (baton-row baton) :test #'eq)
			   ticket
			   nil))
	 (withdraw-ticket baton ticket now)
	 (setf (baton-owner baton) (car ticket))
	 (setf (baton-since baton) now)
	 :taken)
	((stands-in-row-p baton ticket)
	 :standing)
	(t
	 (unless (member ticket (baton-row baton) :test #'eq)
	   (when (null (baton-row baton))
	     (setf (baton-head-end baton) (offer-end now)))
	   (setf (baton-row baton) (append (baton-row baton) (list ticket))))
	 ;; A thread that is given the baton is woken at once.  It also
	 ;; never sleeps longer than half the time for which the baton is
	 ;; kept for it, so that a thread that runs at all in that time
	 ;; does take it, and the row does not go round without end.
	 (min *baton-look-seconds* (/ *baton-offer-seconds* 2)))))

;;; Wait until the current thread has BATON, and return true.  If TIMEOUT
;;; is not NIL, return false after that many seconds without it.
;;;
;;; Each look is one stretch with the lock.  Between two looks the thread
;;; sleeps without the lock, for a bounded time.  However the wait ends,
;;; the thread is out of the row afterwards, and whoever is first then is
;;; told.
;;;
;;; Whether the sleep can be interrupted is up to the caller: it can if
;;; interrupts are enabled or allowed there.
;;;
;;; A thread that has waited *BATON-REPORT-SECONDS* says so while it waits.
;;; If REPORT-LATE-P is true, nothing is written during the wait, and the
;;; thread says it when it has the baton.
(defun take-baton (baton &key timeout report-late-p)
  (let* ((interruptible-p (clim3-runtime:leaving-allowed-p))
	 (start (get-internal-real-time))
	 (ticket (cons (bt:current-thread) start))
	 (mutex (clim3-port:mailbox-mutex (baton-mailbox baton)))
	 (reported-p nil)
	 (late nil)
	 (result nil))
    (clim3-runtime:without-leaving
      (unwind-protect
	   (loop
	     (let ((look (with-baton-state (baton)
			   (try-baton baton ticket (get-internal-real-time))))
		   (waited (/ (- (get-internal-real-time) start)
			      internal-time-units-per-second)))
	       (when (eq look :taken)
		 (setf result t)
		 (unless (null late)
		   (apply #'report-wait-late waited late))
		 (return t))
	       (when (eq look :standing)
		 ;; Where the wait could be left, the handlers of the error
		 ;; can be too.  A thread that takes the baton back does not
		 ;; come here: nothing of it runs while it stands in the row.
		 (clim3-runtime:with-leaving-allowed
		   (signal-waits-already)))
	       (when (and (not (null timeout)) (>= waited timeout))
		 (return nil))
	       (when (and (not reported-p) (>= waited *baton-report-seconds*))
		 (setf reported-p t)
		 (if report-late-p
		     (setf late (cons waited
				      (multiple-value-list (baton-holder baton))))
		     (report-wait baton waited)))
	       (clim3-runtime:with-leaving-allowed
		 (transition :waiting))
	       (bt:with-lock-held (mutex)
		 ;; Somebody may have given the baton since the look.
		 (unless (turn-p baton ticket)
		   (if interruptible-p
		       (clim3-runtime:with-leaving-as-outside
			 (clim3-runtime:wait-with-lock (baton-turn baton) mutex look))
		       (clim3-runtime:wait-with-lock (baton-turn baton) mutex look))))))
	(unless result
	  (with-baton-state (baton)
	    (withdraw-ticket baton ticket (get-internal-real-time))))))))

;;; Nobody has the baton afterwards, and the first of the row is told that
;;; it is its turn.
(defun give-baton (baton)
  (when (holds-baton-p baton)
    (with-baton-state (baton)
      (setf (baton-owner baton) nil)
      (unless (null (baton-row baton))
	(setf (baton-head-end baton) (offer-end (get-internal-real-time)))
	(wake-row baton)))))

;;; Call FUNCTION, which waits for something, without BATON, and return its
;;; values.  The current thread has the baton again when control leaves
;;; this function in any way, so the cleanup forms around the call run
;;; with it.  Giving the baton and establishing that are one step that
;;; cannot be interrupted; FUNCTION can be.  Taking the baton back cannot
;;; be interrupted or left either: a thread that is ended while another
;;; has the baton ends when it has had its turn.
;;;
;;; No code of a client runs while the thread waits to take the baton back,
;;; because a THROW from there would leave without it.  So the stream of
;;; *ERROR-OUTPUT* is written to only when the thread has the baton.
(defun retake-baton (baton)
  (clim3-runtime:without-deadline
    (take-baton baton :report-late-p t)))

(defun call-without-baton (baton function)
  (cond ((or (not (holds-baton-p baton))
	     ;; Inside of a critical section the others must not run.
	     (plusp clim3-ext:*critical-sections*))
	 (funcall function))
	(t
	 (transition :before-giving)
	 (multiple-value-prog1
	     (clim3-runtime:without-leaving
	       (unwind-protect
		    (progn
		      (give-baton baton)
		      (clim3-runtime:with-leaving-allowed
			(transition :given)
			(multiple-value-prog1 (funcall function)
			  (transition :waited))))
		 (retake-baton baton)))
	   (transition :taken)))))

;;; Call FUNCTION with BATON, and return its values.  If the current thread
;;; did not have it before, it gives it back.  The wait for it can be
;;; interrupted.  FINALLY, if it is given, is called when this is left in
;;; any way, also when FUNCTION was not called, and before the baton is
;;; given.
(defun call-with-baton (baton function &optional finally)
  (cond ((holds-baton-p baton)
	 (if (null finally)
	     (funcall function)
	     (clim3-runtime:without-leaving
	       (unwind-protect
		    (clim3-runtime:with-leaving-allowed
		      (funcall function))
		 (funcall finally)))))
	(t
	 (clim3-runtime:without-leaving
	   (unwind-protect
		(progn
		  (clim3-runtime:with-leaving-as-outside
		    (take-baton baton))
		  (clim3-runtime:with-leaving-allowed
		    (transition :started)
		    (funcall function)))
	     (unless (null finally)
	       (funcall finally))
	     (give-baton baton))))))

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

;;; Inside of a critical section the other threads must not run, so the
;;; baton is not given there.  Only the debugger is entered there, and it
;;; keeps the baton: see ENTER-DEBUGGER.
(defun check-not-critical (port what)
  (when (plusp clim3-ext:*critical-sections*)
    (error "The thread ~s ~a ~s inside of a critical section, which would ~
            let other threads see what is half done."
	   (bt:current-thread) what port)))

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
	     (outer (clim3-runtime:debugger-entry-hook)))
	(clim3-runtime:with-debugger-entry-hook
	    ((lambda (condition hook)
	       (declare (ignore hook))
	       (enter-debugger
		baton
		(lambda ()
		  (unless (null outer)
		    (funcall outer condition outer))
		  (invoke-debugger condition)))))
	  (funcall function)))))
