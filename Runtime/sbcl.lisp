(cl:in-package #:clim3-runtime)

(defun methods-using-classes (function classes)
  (closer-mop:compute-applicable-methods-using-classes function classes))

(defun make-shared-table (test &key weakness)
  (make-hash-table :test test :synchronized t :weakness weakness))

(defmacro with-locked-table ((table) &body body)
  `(sb-ext:with-locked-hash-table (,table) ,@body))

(declaim (inline storage-vector))
(defun storage-vector (array)
  (sb-ext:array-storage-vector array))

(defun seed-random-state (seed)
  (sb-ext:seed-random-state seed))

(defun on-restart (function)
  (pushnew function sb-ext:*init-hooks*))

(defun install-page (pages index page)
  (declare (type simple-vector pages) (type fixnum index))
  (let ((old-page (sb-ext:compare-and-swap (svref pages index) 0 page)))
    (if (eql old-page 0) page old-page)))

;;; What follows is what several threads on one port rest on.  "Leaving"
;;; is every transfer of control that the thread has not asked for: the
;;; thread is ended by another, it is interrupted and the interruption
;;; transfers control or runs code, or a deadline expires.

;;; BODY is a stretch that can not be left.  A request to end or to
;;; interrupt the thread that arrives before or during it is kept and takes
;;; effect at once when the outermost such stretch ends, or inside it where
;;; WITH-LEAVING-ALLOWED says so; none is lost and none acts in between.  A
;;; deadline does not expire in it, however long it waits, for a lock too;
;;; the deadline is in force again where the thread can be left, inside and
;;; afterwards.  The code of an interruption that was kept and acts when
;;; the stretch ends is not promised the deadline; what the thread does
;;; after it has it.  Code in BODY can still leave by itself, with THROW or
;;; an error, and a cleanup form established in BODY then runs inside the
;;; stretch.
;;;
;;; Interrupts that are off do not keep a deadline from expiring in a wait,
;;; so the deadline is taken away for the stretch.  The Lisp has no
;;; exported name for the deadline that is in force: SB-IMPL::*DEADLINE* is
;;; the variable that SB-SYS:WITH-DEADLINE binds.  OUTER-DEADLINE is a
;;; lexical variable for the two macros that are used inside.  What a
;;; handler does to the deadline in a part that can be left, with the
;;; restarts that defer or cancel it, is carried back out.
(defmacro without-leaving (&body body)
  `(let ((outer-deadline sb-impl::*deadline*))
     (unwind-protect
	  (let ((sb-impl::*deadline* nil))
	    (sb-sys:without-interrupts ,@body))
       (setf sb-impl::*deadline* outer-deadline))))

;;; Inside of WITHOUT-LEAVING, BODY is a part that can be left.  A request
;;; that was kept takes effect when BODY begins, and one that arrives
;;; during BODY at once, also while BODY waits.  When BODY has returned,
;;; the thread can not be left again before the next form has begun.
(defmacro with-leaving-allowed (&body body)
  `(sb-sys:with-local-interrupts
     (let ((sb-impl::*deadline* (if sb-sys:*interrupts-enabled*
				    outer-deadline
				    nil)))
       (unwind-protect (progn ,@body)
	 (when sb-sys:*interrupts-enabled*
	   (setf outer-deadline sb-impl::*deadline*))))))

;;; Inside of WITHOUT-LEAVING, a wait in BODY can be left if the thread
;;; could be left where the outermost stretch began, and only while it
;;; waits; what BODY does besides waiting can not be left.  If the thread
;;; could not be left there, BODY is like the rest of the stretch.
(defmacro with-leaving-as-outside (&body body)
  `(sb-sys:allow-with-interrupts
     (let ((sb-impl::*deadline* (if sb-sys:*allow-with-interrupts*
				    outer-deadline
				    nil)))
       (unwind-protect (progn ,@body)
	 (when sb-sys:*allow-with-interrupts*
	   (setf outer-deadline sb-impl::*deadline*))))))

;;; True if the thread can be left here, or could be in a
;;; WITH-LEAVING-AS-OUTSIDE that began here.
(defmacro leaving-allowed-p ()
  '(or sb-sys:*interrupts-enabled* sb-sys:*allow-with-interrupts*))

;;; No deadline that is in force outside expires in BODY, however long it
;;; waits; the deadline is in force again afterwards.
(defmacro without-deadline (&body body)
  `(sb-sys:with-deadline (:seconds nil :override t) ,@body))

;;; A place where threads wait with a lock of BORDEAUX-THREADS.
(defmacro make-waiting-place (name)
  `(sb-thread:make-waitqueue :name ,name))

;;; The thread holds LOCK.  Release it, wait at PLACE for at most SECONDS,
;;; a real number, and take LOCK again, also when the wait is left.  Between
;;; the release and the wait no call of WAKE-ALL by a thread that holds LOCK
;;; is missed.  The wait can end without such a call, so the caller looks
;;; again.  A wait that can be left is left within 1/10 s of the request.
(defun wait-with-lock (place lock seconds)
  (unwind-protect
       (sb-thread:condition-wait place lock :timeout seconds)
    ;; The lock is not held after a timeout, and not when a deadline has
    ;; expired while it was taken again.
    (unless (sb-thread:holding-mutex-p lock)
      (without-deadline
	(sb-thread:grab-mutex lock)))))

;;; Every thread that waits at PLACE goes on.  The caller holds the lock
;;; that they wait with.
(defun wake-all (place)
  (sb-thread:condition-broadcast place))

;;; The function that is called with a condition and itself when the
;;; debugger is about to be entered for that condition in this thread,
;;; before anything is asked of the user, or NIL.  If it returns, the
;;; debugger is entered.
(defmacro debugger-entry-hook ()
  'sb-ext:*invoke-debugger-hook*)

;;; FUNCTION is that function for the current thread while BODY runs.
(defmacro with-debugger-entry-hook ((function) &body body)
  `(let ((sb-ext:*invoke-debugger-hook* ,function))
     ,@body))

;;; Call FUNCTION before an image is saved.
(defun on-save (function)
  (pushnew function sb-ext:*save-hooks*))

;;; Call FUNCTION when Lisp exits normally.
(defun on-exit (function)
  (pushnew function sb-ext:*exit-hooks*))

;;; Start PROGRAM, searched for in PATH, in a process group of its own with
;;; ARGUMENTS, no input, no error output, and an output that READ-OCTETS
;;; reads from PROGRAM-OUTPUT.
(defun start-program (program arguments)
  (sb-ext:run-program program arguments
		      :search t :wait nil :input nil :error nil
		      :output :stream))

(defun program-output (process)
  (sb-ext:process-output process))

;;; Fill BUFFER, a simple array of (UNSIGNED-BYTE 8), from OUTPUT until
;;; BUFFER is full or end of file is reached, and return the number of
;;; octets read.  Signal an error if SECONDS, a positive real number,
;;; elapses first.
(defun read-octets (buffer output seconds)
  (sb-sys:with-deadline (:seconds seconds)
    (read-sequence buffer output)))

;;; End PROCESS and its process group at once if it is still running, so
;;; that a thread waiting in READ-OCTETS sees the end of its output.
(defun kill-program (process)
  (when (sb-ext:process-alive-p process)
    ;; What the program has started must not remain either.
    ;; mallet:disable no-ignore-errors -- the process can have ended
    (ignore-errors (sb-ext:process-kill process 9 :process-group))
    (ignore-errors (sb-ext:process-kill process 9))
    ;; mallet:enable no-ignore-errors
    nil))

;;; End PROCESS, reap it and close PROGRAM-OUTPUT. Its group is stopped
;;; only while PROCESS itself is still running: once reaped, its numeric
;;; ID can be in use again.
(defun end-program (process)
  (when (sb-ext:process-alive-p process)
    (kill-program process)
    ;; PROCESS-WAIT can sleep in SERVE-ALL-EVENTS for ten seconds when
    ;; saving an image. PROCESS-ALIVE-P itself polls and reaps the child.
    (loop with end = (+ (get-internal-real-time) internal-time-units-per-second)
          while (and (sb-ext:process-alive-p process) (< (get-internal-real-time) end))
          do (sleep 1/200)))
  (close (sb-ext:process-output process) :abort t))
