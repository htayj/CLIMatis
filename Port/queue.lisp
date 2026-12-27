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
;;; most recent input in the mailbox is of that kind and for that
;;; window, the older event is dropped.  That way, a thread that does
;;; not keep up with the pointer only ever lags behind by one position,
;;; no matter how many functions are posted meanwhile.  The new event
;;; is always the last one in the mailbox, so it does not overtake any
;;; function.  No other event is ever dropped, and the order of the
;;; events is never altered.

(defparameter *replaceable-kinds* '(:motion :resize))

(defun input-p (event)
  (not (eq (first event) :call)))

(defun seconds-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defstruct (mailbox (:constructor %make-mailbox))
  (lock (bt:make-lock "CLIM3 mailbox"))
  (condition (bt:make-condition-variable :name "CLIM3 mailbox"))
  ;; The events are in a list of which we also keep the last CONS.  An
  ;; event that has been dropped is replaced by NIL.  The last element
  ;; is never NIL.
  (events '())
  (last nil)
  ;; The CONS of the most recent input, or NIL if there is no input.
  (last-input nil)
  ;; The number of events, without the ones that have been dropped.
  (count 0)
  ;; The number of threads that wait for an event.
  (waiters 0)
  ;; The timers in the order in which they are due.
  (timers '())
  (timer-count 0)
  ;; A function that returns the current time in seconds.
  (clock 'seconds-now))

(defun make-mailbox ()
  (%make-mailbox))

(defun replaces-p (new old)
  (and (member (first new) *replaceable-kinds* :test #'eq)
       (eq (first new) (first old))
       (eql (second new) (second old))))

(defun append-event (mailbox event)
  (let ((cell (list event)))
    (if (null (mailbox-last mailbox))
	(setf (mailbox-events mailbox) cell)
	(setf (cdr (mailbox-last mailbox)) cell))
    (setf (mailbox-last mailbox) cell)
    (incf (mailbox-count mailbox))
    (when (input-p event)
      (setf (mailbox-last-input mailbox) cell))))

;;; Each thread that waits has its own idea of which events it wants, so
;;; all of them are woken when there are several.  The caller holds the
;;; lock.
(defun wake-waiters (mailbox)
  (case (mailbox-waiters mailbox)
    (0 nil)
    (1 (bt:condition-notify (mailbox-condition mailbox)))
    (t (sb-thread:condition-broadcast (mailbox-condition mailbox)))))

;;; Wake the threads that wait for an event in MAILBOX, so that they look
;;; again whether there is something for them.
(defun mailbox-wake (mailbox)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (wake-waiters mailbox)))

(defun mailbox-push (mailbox event)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (let ((cell (mailbox-last-input mailbox)))
      (cond ((or (null cell) (not (replaces-p event (car cell))))
	     (append-event mailbox event))
	    ((eq cell (mailbox-last mailbox))
	     (setf (car cell) event))
	    (t
	     (setf (car cell) nil)
	     (decf (mailbox-count mailbox))
	     (append-event mailbox event))))
    (wake-waiters mailbox))
  event)

;;; The caller holds the lock, and there is at least one event.
(defun pop-event (mailbox)
  (loop
    (let* ((cell (mailbox-events mailbox))
	   (event (car cell)))
      (setf (mailbox-events mailbox) (cdr cell))
      (when (null (cdr cell))
	(setf (mailbox-last mailbox) nil))
      (when (eq cell (mailbox-last-input mailbox))
	(setf (mailbox-last-input mailbox) nil))
      (unless (null event)
	(decf (mailbox-count mailbox))
	(return event)))))

;;; Return the oldest event without removing it, or NIL if there is none.
;;; The caller holds the lock.
(defun oldest-event (mailbox)
  (loop for cell = (mailbox-events mailbox)
	until (or (null cell) (not (null (car cell))))
	do (setf (mailbox-events mailbox) (cdr cell))
	finally (return (car cell))))

;;; Return true if there is an event or a timer that is due.  If TEST is
;;; not NIL, it is called with the oldest event, or with NIL if there is
;;; none, and an event counts only if it returns true.  TEST must not
;;; wait for anything.  The caller holds the lock.
(defun ready-p (mailbox &optional test)
  (or (if (null test)
	  (not (null (mailbox-events mailbox)))
	  (funcall test (oldest-event mailbox)))
      (let ((timer (first (mailbox-timers mailbox))))
	(and (not (null timer))
	     (<= (deadline timer) (funcall (mailbox-clock mailbox)))))))

;;; Wait until there is an event in MAILBOX or a timer is due, but not
;;; for more than TIMEOUT seconds.  Return true if there is one.  See
;;; READY-P for TEST.  POLL is a function that returns NIL or a number of
;;; seconds after which TEST is to be called again, because its answer can
;;; change with time.
(defun mailbox-wait (mailbox timeout &key test poll)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (loop with end = (+ (seconds-now) timeout)
	  until (ready-p mailbox test)
	  do (let ((remaining (- end (seconds-now)))
		   (timer (first (mailbox-timers mailbox))))
	       (let ((seconds (if (null poll) nil (funcall poll))))
		 (unless (null seconds)
		   (setf remaining (min remaining seconds))))
	       (unless (null timer)
		 (setf remaining
		       (min remaining
			    (- (deadline timer)
			       (funcall (mailbox-clock mailbox))))))
	       (when (<= (- end (seconds-now)) 0)
		 (return (ready-p mailbox test)))
	       (setf remaining (max remaining 0))
	       (incf (mailbox-waiters mailbox))
	       (unwind-protect
		    (bt:condition-wait (mailbox-condition mailbox)
				       (mailbox-lock mailbox)
				       :timeout remaining)
		 (decf (mailbox-waiters mailbox))))
	  finally (return t))))

;;; Remove the oldest event from MAILBOX and return it.  Return NIL if
;;; there is none.  If TIMEOUT is not NIL, first wait for an event for at
;;; most TIMEOUT seconds, or until a timer is due.  If TEST is not NIL,
;;; the oldest event is only removed if TEST returns true for it.
(defun mailbox-pop (mailbox &key timeout test)
  (unless (null timeout)
    (mailbox-wait mailbox timeout :test test))
  (bt:with-lock-held ((mailbox-lock mailbox))
    (let ((event (oldest-event mailbox)))
      (cond ((null event)
	     nil)
	    ((and (not (null test)) (not (funcall test event)))
	     nil)
	    (t
	     (prog1 (pop-event mailbox)
	       (unless (null (mailbox-events mailbox))
		 (wake-waiters mailbox))))))))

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
   (%mailbox :initarg :mailbox :reader timer-mailbox)))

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
    (bt:with-lock-held ((mailbox-lock mailbox))
      (insert-timer mailbox timer)
      (bt:condition-notify (mailbox-condition mailbox)))
    timer))

;;; Remove the first timer that was due at the time NOW from MAILBOX and
;;; return it, or return NIL if there is none.  A timer with a number
;;; greater than LIMIT does not count.  A repeating timer is put back with
;;; a deadline that depends on NOW, so it does not catch up if it is late.
(defun pop-due-timer (mailbox now limit)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (let ((timer (find-if (lambda (timer) (<= (timer-number timer) limit))
			  (mailbox-timers mailbox))))
      (cond ((or (null timer) (> (deadline timer) now))
	     nil)
	    (t
	     (setf (mailbox-timers mailbox)
		   (remove timer (mailbox-timers mailbox) :test #'eq))
	     (unless (null (repeat timer))
	       (setf (deadline timer) (+ now (repeat timer)))
	       (insert-timer mailbox timer))
	     timer)))))

;;; Call FUNCTION with each timer that is due now, but not with the ones
;;; that FUNCTION itself adds.  If FUNCTION transfers control, the
;;; remaining timers are still there.  Return the number of calls.
(defun map-over-due-timers (function mailbox)
  (loop with now = (funcall (mailbox-clock mailbox))
	with limit = (mailbox-timer-count mailbox)
	for timer = (pop-due-timer mailbox now limit)
	until (null timer)
	count t
	do (funcall function timer)))

;;; Forget every event and every timer.
(defun mailbox-clear (mailbox)
  (bt:with-lock-held ((mailbox-lock mailbox))
    (setf (mailbox-events mailbox) '()
	  (mailbox-last mailbox) nil
	  (mailbox-last-input mailbox) nil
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
    (bt:with-lock-held ((mailbox-lock mailbox))
      (setf (mailbox-timers mailbox)
	    (remove timer (mailbox-timers mailbox) :test #'eq))))
  nil)
