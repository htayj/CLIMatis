(cl:in-package #:clim3-port)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A mailbox carries events to the thread that runs the event loop of a
;;; port, for instance from a thread that listens to the window system.
;;; It also holds the timers of the port.
;;;
;;; An event is a list, and not yet an instance of EVENT.  Its first
;;; element is a keyword that names the kind of event and its second
;;; element is the window that the event is for, in whatever
;;; representation the port uses.  The zone that an event is for is
;;; determined when the event is taken out of the mailbox.  An event of the kind :CALL is a
;;; function that some thread wants to have called.  It is not for any
;;; window, so its second element is NIL.  Every other event is input.
;;;
;;; Some kinds of input make every earlier event of the same kind for
;;; the same window irrelevant.  When such an event arrives and the
;;; most recent input for that window in the mailbox is of that kind,
;;; the older event is dropped.  That way, a thread that does
;;; not keep up with the pointer only ever lags behind by one position,
;;; no matter how many functions are posted meanwhile.  The new event
;;; is always the last one in the mailbox, so it does not overtake any
;;; function.  No other event is ever dropped, and the order of the
;;; events is never altered.

(defparameter *replaceable-kinds* '(:motion :resize))

;;; True if EVENT is for a window.  Every such event is the last of its
;;; window when it arrives, so a move replaces an earlier move only if
;;; nothing else for that window lies between them.
(defun input-p (event)
  (not (null (second event))))

(defun seconds-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

;;; Several threads can take events out of a mailbox.  Then each takes
;;; only what is its own, and the events of a thread that does not come
;;; stay where they are, in the order in which they arrived.  What is
;;; whose is decided by a function that the caller of MAILBOX-POP supplies.
;;; An event for no window can have a token, which is the thread that it
;;; is for.

(defstruct (mailbox (:constructor %make-mailbox))
  (lock (bt:make-lock "CLIM3 mailbox"))
  (condition (clim3-runtime:make-waiting-place "CLIM3 mailbox"))
  ;; A list of records in the order of arrival, of which we also keep the
  ;; last CONS.  A record is a CONS of an event and its token.  A record
  ;; that has been dropped is replaced by NIL until somebody passes it.
  (events '())
  (last nil)
  ;; For each window that has input in the list, the CONS of its most
  ;; recent input.
  (last-inputs '())
  ;; The number of events, without the ones that have been dropped.
  (count 0)
  ;; The timers in the order in which they are due.
  (timers '())
  (timer-count 0)
  ;; The timers whose event in the list is for no window, and so waits for
  ;; the thread of the timer.
  (waiting-timers '())
  ;; The events of timers in the list that are for a window.
  (window-firings '())
  ;; True when the port is being destroyed or is gone.  Nothing is put
  ;; into the mailbox any more then.
  (closed-p nil)
  ;; A function that returns the current time in seconds.
  (clock 'seconds-now))

(defun make-mailbox ()
  (%make-mailbox))

;;; Evaluate BODY with the lock of MAILBOX.  It cannot be interrupted, and
;;; a thread that enters the debugger there keeps its turn, so BODY must
;;; be short and must not wait.  The owner of a window, which decides who
;;; takes its events, changes only here.
;;; The mutex itself, for a thread that sleeps until something has changed
;;; that the lock guards.
(defun mailbox-mutex (mailbox)
  (mailbox-lock mailbox))

(defmacro with-mailbox-locked ((mailbox) &body body)
  `(clim3-runtime:without-leaving
     (clim3-ext:in-library-lock (:mailbox)
       (bt:with-lock-held ((mailbox-lock ,mailbox))
	 ,@body))))

;;; OLD is the most recent input for the window of NEW.
(defun replaces-p (new old)
  (and (member (first new) *replaceable-kinds* :test #'eq)
       (eq (first new) (first old))))

;;; The caller holds the lock.
(defun last-input-cell (mailbox window)
  (cdr (assoc window (mailbox-last-inputs mailbox))))

(defun forget-last-input (mailbox cell)
  (setf (mailbox-last-inputs mailbox)
	(delete cell (mailbox-last-inputs mailbox) :key #'cdr :test #'eq)))

(defun append-record (mailbox event token)
  (let ((cell (list (cons event token))))
    (if (null (mailbox-last mailbox))
	(setf (mailbox-events mailbox) cell)
	(setf (cdr (mailbox-last mailbox)) cell))
    (setf (mailbox-last mailbox) cell)
    (incf (mailbox-count mailbox))
    (when (input-p event)
      (let ((place (assoc (second event) (mailbox-last-inputs mailbox))))
	(if (null place)
	    (push (cons (second event) cell) (mailbox-last-inputs mailbox))
	    (setf (cdr place) cell))))))

;;; Wake the threads that wait for an event in MAILBOX, so that they look
;;; again whether there is something for them.  Each has its own idea of
;;; what it takes, so all of them are woken.  The caller holds the lock.
(defun wake-waiters (mailbox)
  (clim3-runtime:wake-all (mailbox-condition mailbox)))

(defun mailbox-wake (mailbox)
  (with-mailbox-locked (mailbox)
    (wake-waiters mailbox)))

;;; Put EVENT into MAILBOX.  If it is for no window, TOKEN is the thread
;;; that it is for, or NIL.
(defun mailbox-push (mailbox event &key token)
  (with-mailbox-locked (mailbox)
    (push-record mailbox event token))
  event)

;;; The caller holds the lock.
(defun push-record (mailbox event token)
  (unless (mailbox-closed-p mailbox)
    (let ((cell (if (input-p event)
		    (last-input-cell mailbox (second event))
		    nil)))
      (cond ((or (null cell) (not (replaces-p event (car (car cell)))))
	     (append-record mailbox event token))
	    ((eq cell (mailbox-last mailbox))
	     (setf (car (car cell)) event))
	    (t
	     (setf (car cell) nil)
	     (decf (mailbox-count mailbox))
	     (forget-last-input mailbox cell)
	     (append-record mailbox event token))))
    (wake-waiters mailbox)))

;;; Nothing is put into MAILBOX from now on, and the threads that wait
;;; there look again.  The caller holds the lock.
(defun close-mailbox (mailbox)
  (setf (mailbox-closed-p mailbox) t)
  (wake-waiters mailbox))

;;; The caller holds the lock.
;;;
;;; A CONS that has been taken out does not refer to the ones behind it.
;;; Otherwise one that the garbage collector has moved to an old generation
;;; keeps every later event for as long as the mailbox is never empty.
(defun unlink-cell (mailbox previous cell)
  (if (null previous)
      (setf (mailbox-events mailbox) (cdr cell))
      (setf (cdr previous) (cdr cell)))
  (when (eq cell (mailbox-last mailbox))
    (setf (mailbox-last mailbox) previous))
  (setf (car cell) nil
	(cdr cell) nil))

(defun remove-record (mailbox previous cell)
  (let ((event (car (car cell))))
    (when (eq (first event) :timer)
      (setf (timer-listed-p (third event)) nil)
      (unless (null (mailbox-window-firings mailbox))
	(setf (mailbox-window-firings mailbox)
	      (delete event (mailbox-window-firings mailbox) :test #'eq)))
      (unless (null (mailbox-waiting-timers mailbox))
	(setf (mailbox-waiting-timers mailbox)
	      (delete (third event) (mailbox-waiting-timers mailbox)
		      :test #'eq)))))
  (unlink-cell mailbox previous cell)
  (forget-last-input mailbox cell)
  (decf (mailbox-count mailbox)))

;;; Return the earliest event that the caller is to take, or NIL if there
;;; is none, and remove it if TAKE-P is true.  CLAIM is NIL, or a function
;;; that is called with an event and its token and returns :TAKE, :LEAVE
;;; for an event of somebody else, :DROP for an event of nobody, which
;;; is removed, or :RESERVE for an event that the caller is to have and
;;; that stays where it is.  The places of dropped events are removed on
;;; the way.  The caller holds the lock.
(defun find-own-event (mailbox claim take-p)
  (loop with previous = nil
	with cell = (mailbox-events mailbox)
	until (null cell)
	do (let ((record (car cell))
		 (next (cdr cell)))
	     (if (null record)
		 (unlink-cell mailbox previous cell)
		 (ecase (if (null claim)
			    :take
			    (funcall claim (car record) (cdr record)))
		   (:take
		    (when take-p
		      (remove-record mailbox previous cell))
		    (return (car record)))
		   (:reserve
		    (return (car record)))
		   (:drop
		    (remove-record mailbox previous cell))
		   (:leave
		    (setf previous cell))))
	     (setf cell next))))

;;; Return true if EVENT itself is in MAILBOX.  The caller holds the lock.
(defun record-present-p (mailbox event)
  (loop for record in (mailbox-events mailbox)
	  thereis (and (not (null record)) (eq (car record) event))))

;;; Remove every event for which PREDICATE returns true.  The caller holds
;;; the lock.
(defun delete-records-if (mailbox predicate)
  (loop with previous = nil
	with cell = (mailbox-events mailbox)
	until (null cell)
	do (let ((record (car cell))
		 (next (cdr cell)))
	     (cond ((null record)
		    (unlink-cell mailbox previous cell))
		   ((funcall predicate (car record))
		    (remove-record mailbox previous cell))
		   (t
		    (setf previous cell)))
	     (setf cell next))))

;;; Return true if there is an event for the caller or a timer that is
;;; due.  See FIND-OWN-EVENT for CLAIM.  The caller holds the lock.
(defun ready-p (mailbox &optional claim)
  (or (not (null (find-own-event mailbox claim nil)))
      (let ((timer (first (mailbox-timers mailbox))))
	(and (not (null timer))
	     (<= (deadline timer) (funcall (mailbox-clock mailbox)))))))

;;; Wait until there is an event for the caller in MAILBOX or a timer is
;;; due, but not for more than TIMEOUT seconds.  Return true if there is
;;; one.  See FIND-OWN-EVENT for CLAIM, which must not wait for anything.
(defun mailbox-wait (mailbox timeout &key claim)
  (flet ((ready-now-p ()
	   ;; Nothing more arrives in a mailbox that is closed.
	   (or (mailbox-closed-p mailbox)
	       (clim3-runtime:without-leaving
		 (ready-p mailbox claim)))))
    (clim3-ext:in-library-lock (:mailbox)
     (bt:with-lock-held ((mailbox-lock mailbox))
      (loop with end = (+ (seconds-now) timeout)
	    until (ready-now-p)
	    do (let ((remaining (- end (seconds-now)))
		     (timer (first (mailbox-timers mailbox))))
		 (unless (null timer)
		   (setf remaining
			 (min remaining
			      (- (deadline timer)
				 (funcall (mailbox-clock mailbox))))))
		 (when (<= remaining 0)
		   (return (ready-now-p)))
		 (clim3-runtime:wait-with-lock (mailbox-condition mailbox)
					       (mailbox-lock mailbox)
					       remaining))
	    finally (return t))))))

;;; Remove the earliest event for the caller from MAILBOX and return it.
;;; Return NIL if there is none.  If TIMEOUT is not NIL, first wait for an
;;; event for at most TIMEOUT seconds, or until a timer is due.  See
;;; FIND-OWN-EVENT for CLAIM.
(defun mailbox-pop (mailbox &key timeout claim)
  (unless (null timeout)
    (mailbox-wait mailbox timeout :claim claim))
  (with-mailbox-locked (mailbox)
    (find-own-event mailbox claim t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Timers.

(defclass clim3:timer ()
  ((%client :initarg :client :reader client)
   (%tag :initarg :tag :reader tag)
   ;; The number of seconds between two events, or NIL.
   (%repeat :initarg :repeat :reader repeat)
   (%deadline :initarg :deadline :accessor deadline)
   ;; Of two timers with the same deadline, the one with the smaller
   ;; number comes first.
   (%number :accessor timer-number)
   ;; The number that the timer had when it was set.
   (%first-number :accessor timer-first-number)
   (%mailbox :initarg :mailbox :reader timer-mailbox)
   ;; The thread that set the timer.
   (%thread :initform (bt:current-thread) :reader timer-thread)
   (%cancelled-p :initform nil :accessor timer-cancelled-p)
   ;; True while an event of the timer is in the list of the mailbox.  It
   ;; changes with the lock, and becomes false only in REMOVE-RECORD.
   (%listed-p :initform nil :accessor timer-listed-p)
   ;; The time at which that event was put there.
   (%fired-at :initform nil :accessor timer-fired-at)
   ;; True if somebody has been told that no thread handles the timer.
   (%reported-p :initform nil :accessor timer-reported-p)))

(defun earlier-p (timer other)
  (or (< (deadline timer) (deadline other))
      (and (= (deadline timer) (deadline other))
	   (< (timer-number timer) (timer-number other)))))

;;; The caller holds the lock.
(defun insert-timer (mailbox timer)
  (setf (timer-number timer) (incf (mailbox-timer-count mailbox)))
  (setf (mailbox-timers mailbox)
	(merge 'list (list timer) (mailbox-timers mailbox) #'earlier-p)))

(defun add-timer (mailbox client delay tag repeat)
  (let ((timer (make-instance 'clim3:timer
		 :client client :tag tag :mailbox mailbox
		 :repeat (if (null repeat) nil (rational repeat))
		 :deadline (+ (funcall (mailbox-clock mailbox))
			      (rational delay)))))
    (with-mailbox-locked (mailbox)
      (insert-timer mailbox timer)
      (setf (timer-first-number timer) (timer-number timer))
      (if (mailbox-closed-p mailbox)
	  (cancel-timer mailbox timer)
	  (wake-waiters mailbox)))
    timer))

;;; Return the timers of MAILBOX that are due at the time NOW, in their
;;; order, and the timers whose event waits in the list for their thread.
(defun due-timers (mailbox now)
  (with-mailbox-locked (mailbox)
    (values (loop for timer in (mailbox-timers mailbox)
		  while (<= (deadline timer) now)
		  collect timer)
	    (copy-list (mailbox-waiting-timers mailbox)))))

;;; TIMER is out of the schedule, or if it repeats, it is due again after
;;; NOW, so it does not catch up if it is late.  The caller holds the lock.
(defun advance-timer (mailbox timer now)
  (setf (mailbox-timers mailbox)
	(remove timer (mailbox-timers mailbox) :test #'eq))
  (unless (null (repeat timer))
    (setf (deadline timer) (+ now (repeat timer)))
    (insert-timer mailbox timer)))

;;; TIMER gives no more events, and one that is in the list is out of it.
;;; The caller holds the lock.
(defun cancel-timer (mailbox timer)
  (setf (timer-cancelled-p timer) t)
  (setf (mailbox-timers mailbox)
	(remove timer (mailbox-timers mailbox) :test #'eq))
  (when (timer-listed-p timer)
    (delete-records-if mailbox
		       (lambda (event)
			 (and (eq (first event) :timer)
			      (eq (third event) timer))))))

;;; Cancel every timer of MAILBOX for which PREDICATE returns true.
(defun cancel-timers-if (mailbox predicate)
  (with-mailbox-locked (mailbox)
    (dolist (timer (remove-if-not predicate (mailbox-timers mailbox)))
      (cancel-timer mailbox timer))))

;;; A value for CANCEL-TIMERS-SINCE that stands for now.  The caller holds
;;; the lock.
(defun timer-mark (mailbox)
  (mailbox-timer-count mailbox))

;;; Cancel the timers that THREAD has set since MARK was taken and whose
;;; client is not a zone, also those whose event is in the list.  The
;;; caller holds the lock.
(defun cancel-timers-since (mailbox thread mark)
  (dolist (timer (union (mailbox-timers mailbox)
			(mailbox-waiting-timers mailbox)
			:test #'eq))
    (when (and (eq (timer-thread timer) thread)
	       (> (timer-first-number timer) mark)
	       (not (clim3:zone-p (client timer))))
      (cancel-timer mailbox timer))))

;;; TIMER is due at the time NOW.  WINDOW is what stands for the window of
;;; its client in the events of the port, NIL if the client has no window,
;;; or :NONE if it is a zone that is not connected, in which case the timer
;;; is cancelled, as is a timer without a window whose thread has ended.
;;; Else the event (:TIMER WINDOW TIMER) is appended, for the thread of
;;; the timer if there is no window, unless one is in the list already.
;;; The caller holds the lock.
(defun fire-timer (mailbox now timer window)
  (cond ((or (timer-cancelled-p timer)
	     (> (deadline timer) now)
	     (not (member timer (mailbox-timers mailbox) :test #'eq)))
	 nil)
	((or (eq window :none)
	     (and (null window)
		  (not (bt:thread-alive-p (timer-thread timer)))))
	 (cancel-timer mailbox timer))
	(t
	 (advance-timer mailbox timer now)
	 (unless (timer-listed-p timer)
	   (setf (timer-listed-p timer) t)
	   (setf (timer-fired-at timer) now)
	   (let ((event (list :timer window timer)))
	     (if (null window)
		 (push timer (mailbox-waiting-timers mailbox))
		 (push event (mailbox-window-firings mailbox)))
	     (append-record mailbox event
			    (if (null window) (timer-thread timer) nil)))))))

;;; Return the events of timers in the list of MAILBOX that are for a
;;; window.
(defun window-firings (mailbox)
  (if (null (mailbox-window-firings mailbox))
      '()
      (with-mailbox-locked (mailbox)
	(copy-list (mailbox-window-firings mailbox)))))

;;; In one step: EVENT, the event of a timer, is for WINDOW from now on, at
;;; the place where it is, if it is still in the list.  If WINDOW is :NONE,
;;; the timer is cancelled.  A move for the new window that comes later
;;; does not replace one from before.
(defun retarget-firing (mailbox event window)
  (with-mailbox-locked (mailbox)
    (when (member event (mailbox-window-firings mailbox) :test #'eq)
      (cond ((eq window :none)
	     (cancel-timer mailbox (third event)))
	    ((not (eq window (second event)))
	     (setf (second event) window)
	     (setf (mailbox-last-inputs mailbox)
		   (delete window (mailbox-last-inputs mailbox) :key #'car))
	     (wake-waiters mailbox))))))

;;; In one step, each of TIMERS that is still due at the time NOW leaves
;;; the schedule or moves on in it, and its event is in the list.  WINDOWS
;;; has an element for each timer; see FIRE-TIMER.
(defun fire-timers (mailbox now timers windows)
  (with-mailbox-locked (mailbox)
    (loop for timer in timers
	  for window in windows
	  do (fire-timer mailbox now timer window))
    (wake-waiters mailbox)))

;;; Forget every event and every timer.
(defun mailbox-clear (mailbox)
  (with-mailbox-locked (mailbox)
    (delete-records-if mailbox (constantly t))
    (setf (mailbox-events mailbox) '()
	  (mailbox-last mailbox) nil
	  (mailbox-last-inputs mailbox) '()
	  (mailbox-count mailbox) 0
	  (mailbox-timers mailbox) '())))

;;; Return the mailbox of PORT.
(defgeneric clim3-ext:event-queue (port))

;;; After DELAY seconds, call HANDLE-EVENT with CLIENT and a TIMER-EVENT
;;; that contains TAG, in the thread that runs the event loop.  If REPEAT
;;; is not NIL, do the same again every REPEAT seconds.  Such a timer that
;;; is late gives a single event, and then starts to count again.
;;;
;;; CLIENT is any object.  If it is a zone that is not connected when the
;;; timer is due, there is no event, and the timer is canceled.
;;;
;;; The timer belongs to PORT, which is by default the port that CLIENT
;;; is connected to if it is a zone, and otherwise the current port.
;;; Events only arrive while the event loop runs.
(defun clim3:schedule (client delay &key tag repeat port)
  (check-type delay (real 0))
  (check-type repeat (or null (real (0))))
  (let ((port (cond ((not (null port))
		     port)
		    ((and (clim3:zone-p client)
			  (typep (clim3-ext:client client) 'clim3:port))
		     (clim3-ext:client client))
		    (t
		     clim3:*port*))))
    (when (null port)
      (error "There is no port for a timer of ~s." client))
    (add-timer (clim3-ext:event-queue port) client delay tag repeat)))

;;; Make sure that TIMER gives no more events.  Do nothing if it would
;;; not have given any.
(defun clim3:cancel (timer)
  (let ((mailbox (timer-mailbox timer)))
    (with-mailbox-locked (mailbox)
      (cancel-timer mailbox timer)))
  nil)
