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
;;; deadline does not expire in it.  Code in BODY can still leave by itself,
;;; with THROW or an error, and a cleanup form established in BODY then runs
;;; inside the stretch.
(defmacro without-leaving (&body body)
  `(sb-sys:without-interrupts ,@body))

;;; Inside of WITHOUT-LEAVING, BODY is a part that can be left.  A request
;;; that was kept takes effect when BODY begins, and one that arrives
;;; during BODY at once, also while BODY waits.  When BODY has returned,
;;; the thread can not be left again before the next form has begun.
(defmacro with-leaving-allowed (&body body)
  `(sb-sys:with-local-interrupts ,@body))

;;; Inside of WITHOUT-LEAVING, a wait in BODY can be left if the thread
;;; could be left where the outermost stretch began, and only while it
;;; waits; what BODY does besides waiting can not be left.  If the thread
;;; could not be left there, BODY is like the rest of the stretch.
(defmacro with-leaving-as-outside (&body body)
  `(sb-sys:allow-with-interrupts ,@body))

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
  (or (sb-thread:condition-wait place lock :timeout seconds)
      ;; After a timeout the lock is not held.
      (progn (sb-thread:grab-mutex lock) nil)))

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
