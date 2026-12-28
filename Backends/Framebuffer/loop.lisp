(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.
;;;
;;; The functions that other threads want to have called, and the events
;;; of the window system, arrive in the mailbox of the port.  The second
;;; element of an event is NIL if the event is for no window.  Otherwise it
;;; is a zone entry, or whatever EVENT-ENTRY of the port understands.
;;;
;;; Several threads can run the event loop of a port.  Each takes only
;;; what is its own: the events of the windows that it owns, and what it
;;; has posted itself.  Nothing is taken for another thread, so a thread
;;; that does not come holds up nobody, and its events wait in their
;;; order.

(defun active-runner-p (port thread)
  (and (not (null (assoc thread (runners port) :test #'eq)))
       (bt:thread-alive-p thread)))

;;; An event for no window belongs to the thread that it is posted for, or
;;; else to the thread that posts it if that thread runs the event loop,
;;; and otherwise to whoever takes it.
(defmethod clim3-ext:post-event ((port framebuffer-port) event)
  (let ((thread (bt:current-thread)))
    (clim3-port:mailbox-push
     (clim3-ext:event-queue port) event
     :token (cond ((not (null (second event))) nil)
		  ((not (null clim3-port:*call-thread*))
		   clim3-port:*call-thread*)
		  ((active-runner-p port thread) thread)
		  (t nil)))))

;;; Return the zone entry that EVENT, which is in the mailbox of PORT, is for,
;;; or NIL if it is for no window or for one that is gone.  Any thread can call
;;; this at any time.  It changes nothing and signals nothing.
(defgeneric event-entry (port event))

(defmethod event-entry ((port framebuffer-port) event)
  (find (second event) (zone-entries port) :test #'eq))

;;; EVENT has just been taken out of the mailbox of PORT.  Return it as
;;; DISPATCH-EVENT wants it, or NIL if there is nothing more to do with it.
;;; Events are decoded in the order in which they arrived, by the thread that
;;; handles them.
(defgeneric decode-event (port event))

(defmethod decode-event ((port framebuffer-port) event)
  event)

;;; Return the thread that the window of ENTRY belongs to, or NIL.  A port
;;; can have its own idea of what stands for a window.
(defun entry-owner (entry)
  (if (typep entry 'zone-entry)
      (owner entry)
      nil))

(defun close-event-p (event)
  (member (first event) '(:close :closed :lost) :test #'eq))

;;; Return what THREAD does with EVENT, which is in the mailbox of PORT with
;;; TOKEN: :TAKE, :LEAVE, or :DROP.  See CLIM3-PORT::FIND-OWN-EVENT.
;;;
;;; A thread takes an event for a window of its own or of nobody, and one
;;; for a window that the port does not know, which is then dropped when
;;; it is decoded.  It takes an event for the window of a thread that has
;;; ended, and a request to close the window of a thread that does not
;;; run the event loop, in order to disconnect that window; see
;;; TAKE-EVENT.  Every other event for a window of another thread stays.
;;;
;;; A request to close a window of the thread itself is reserved if
;;; TAKE-P is true: see RESERVE-CLOSE.  A request that is reserved, and any
;;; other one for a window whose request the thread is deciding, stays.
;;;
;;; This is called with the lock of the mailbox held, under which the
;;; owner of a window and the list of runners change.
(defun claim-event (port thread event token &optional take-p)
  (if (null (second event))
      (cond ((or (null token) (eq token thread)) :take)
	    ((bt:thread-alive-p token) :leave)
	    (t :drop))
      (let ((entry (event-entry port event)))
	(if (not (typep entry 'zone-entry))
	    :take
	    (let ((owner (owner entry)))
	      (cond ((null owner) :take)
		    ;; Input for a window that is being connected waits.
		    ((eq (entry-state entry) :provisional) :leave)
		    ((eq owner thread)
		     (cond ((not (close-event-p event)) :take)
			   ((or (eq event (reserved-close entry))
				(member entry *deciding* :test #'eq))
			    :leave)
			   ((not take-p) :take)
			   (t (reserve-close port entry event)
			      :reserve)))
		    ;; The event is the reason to disconnect the window.
		    ;; To look changes nothing.
		    ((not (bt:thread-alive-p owner)) :take)
		    ;; The request has been put to the owner.
		    ((eq event (reserved-close entry)) :leave)
		    ;; The request is noted in the entry, where it stays
		    ;; whatever becomes of the thread that takes the event.
		    ((and (close-event-p event)
			  (not (active-runner-p port owner)))
		     (setf (close-wanted-p entry) t)
		     :take)
		    (t :leave)))))))

(defun claim-function (port &optional take-p)
  (let ((thread (bt:current-thread)))
    (lambda (event token)
      (claim-event port thread event token take-p))))

;;; The window of ENTRY belongs to a thread that will not handle a request
;;; to close it.  The current thread has the baton.
(defun disconnect-abandoned (port entry)
  (when (member entry (zone-entries port) :test #'eq)
    (let ((*authorized-entry* entry))
      (clim3:disconnect (zone entry) port))))

;;; Return what the current thread, which has the baton, is to do with
;;; ENTRY: :ROLL-BACK for a window whose connecting was left unfinished by
;;; a thread that is gone, :DISCONNECT for a window of a thread that has
;;; ended, or that the user has asked to close while its thread does not
;;; run the event loop, :REQUEST if that thread runs it again, or NIL.
(defun entry-duty (port entry)
  (let ((owner (owner entry))
	(debtor (debtor entry)))
    (cond ((eq (entry-state entry) :provisional)
	   (if (or (null debtor) (not (bt:thread-alive-p debtor)))
	       :roll-back
	       nil))
	  ((and (not (null owner)) (not (bt:thread-alive-p owner)))
	   :disconnect)
	  ((not (close-wanted-p entry))
	   nil)
	  ((or (null owner) (active-runner-p port owner))
	   :request)
	  (t
	   :disconnect))))

;;; Finish what threads that are gone have left: see ENTRY-DUTY.  The
;;; current thread runs the event loop and has the baton.  A window is
;;; never taken over here; that happens only when a thread starts to look
;;; after the port alone, see ADOPT-ENTRIES.
(defun disconnect-windows-of-dead-threads (port)
  (loop for entry in (copy-list (zone-entries port))
	do (ecase (entry-duty port entry)
	     ((nil) nil)
	     (:roll-back (roll-back-zone-entry port entry))
	     (:disconnect (disconnect-abandoned port entry))
	     (:request
	      ;; The owner is back; it is asked like for any request.
	      (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
		(setf (close-wanted-p entry) nil))
	      (clim3-ext:post-event port (list :close entry))))))

;;; Return the next event that the current thread is to handle, or NIL.
;;; An event that it takes for a window of another thread is the reason to
;;; disconnect that window.  The current thread has the baton.
(defun take-event (port)
  (settle-left-closes port)
  (loop with thread = (bt:current-thread)
	with claim = (claim-function port t)
	for raw = (clim3-port:mailbox-pop (clim3-ext:event-queue port)
					  :claim claim)
	until (null raw)
	do (if (eq (first raw) :timer)
	       (deliver-timer port (third raw))
	       (let* ((entry (event-entry port raw))
		      (owner (entry-owner entry))
		      (decoded (decode-event port raw)))
		 (cond ((null decoded)
			nil)
		       ((or (null owner) (eq owner thread))
			(return decoded))
		       (t
			(disconnect-abandoned port entry)))))))

(defmethod clim3-ext:next-event ((port framebuffer-port) &key timeout)
  (unless (null timeout)
    (wait-for-event port timeout))
  (take-event port))

(defmethod clim3:call-in-event-loop ((port framebuffer-port) function)
  (cond ((null (zone-entries port))
	 nil)
	(t
	 (clim3-ext:post-event port (list :call nil function))
	 t)))

;;; When a font has been found late, all windows must be updated.  The event
;;; loop does that after any event.
(defun wake-event-loops ()
  (loop for port in (alexandria:hash-table-keys *ports*)
	do (clim3:call-in-event-loop port (constantly nil))))

(pushnew 'wake-event-loops clim3-fonts:*late-answer-functions*)

;;; Wait until there is an event in the mailbox of PORT or a timer is due,
;;; but not for more than TIMEOUT seconds.  A backend that has no thread
;;; that puts events into the mailbox supplies a method that does so.
(defgeneric wait-for-event (port timeout))

(defmethod wait-for-event ((port framebuffer-port) timeout)
  (clim3-port:mailbox-wait (clim3-ext:event-queue port) timeout
			   :claim (claim-function port)))

(defun dispatch-event (port event)
  (destructuring-bind (kind entry &rest arguments) event
    (when (or (null entry) (member entry (zone-entries port) :test #'eq))
      (ecase kind
	(:call
	 (destructuring-bind (function) arguments
	   (funcall function)))
	(:destroy
	 (handle-destruction port))
	(:motion
	 (destructuring-bind (hpos vpos &rest modifiers) arguments
	   (apply #'handle-pointer-position
		  entry hpos vpos modifiers)))
	(:leave
	 (handle-pointer-leave entry))
	(:focus-in
	 (handle-focus-in entry))
	(:focus-out
	 (handle-focus-out entry))
	(:resize
	 (destructuring-bind (width height &optional (scale (window-scale entry)))
	     arguments
	   (handle-resize entry width height scale)))
	((:button-press :button-release)
	 (destructuring-bind (button modifiers hpos vpos click-count) arguments
	   (handle-pointer-position
	    entry hpos vpos :modifiers modifiers)
	   (funcall (if (eq kind :button-press)
			#'handle-button-press
			#'handle-button-release)
		    entry button modifiers :click-count click-count)))
	(:scroll
	 (destructuring-bind (dx dy modifiers hpos vpos hsteps vsteps) arguments
	   (handle-pointer-position
	    entry hpos vpos :modifiers modifiers)
	   (handle-scroll
	    entry dx dy modifiers :hsteps hsteps :vsteps vsteps)))
	(:key-press
	 (destructuring-bind (key modifiers &rest options) arguments
	   (apply #'handle-key-press entry key modifiers options)))
	(:text
	 (destructuring-bind (text) arguments
	   (handle-text-input entry text)))
	(:composition
	 (destructuring-bind (text cursor) arguments
	   (handle-composition entry text cursor)))
	(:key-release
	 (destructuring-bind (key modifiers) arguments
	   (handle-key-release entry key modifiers)))
	(:expose
	 (update-entry entry :force t))
	(:close
	 (handle-close-request entry))
	(:closed
	 (setf (gone-p entry) t)
	 (handle-close-request entry))
	(:lost
	 (handle-close-request entry 'clim3:connection-lost))))))

;;; Handle the oldest event of PORT.  Return false if there is none.
(defun call-posted-function (port)
  (let ((event (clim3-ext:next-event port)))
    (cond ((null event)
	   nil)
	  (t
	   (dispatch-event port event)
	   t))))

;;; Return true if the window of ENTRY is gone because the connection to
;;; the window system was lost.
(defgeneric lost-p (entry))

(defmethod lost-p (entry)
  (declare (ignore entry))
  nil)

(defun connected-client-p (port client)
  (or (not (clim3:zone-p client))
      (eq (clim3-ext:parent (clim3-ext:root-zone client)) port)))

(defun handle-timer-event (client event)
  (if (clim3:zone-p client)
      (clim3-ext:with-scale-of (client)
	(clim3:handle-event client event))
      (clim3:handle-event client event)))

;;; Return the thread other than the current one that is to handle TIMER,
;;; or NIL.  A timer of a zone belongs to the owner of its window.  Any
;;; other timer belongs to the thread that set it, if that runs the event
;;; loop.  The current thread has the baton.
(defun timer-stranger (port timer)
  (let* ((client (clim3-port:client timer))
	 (thread (if (clim3:zone-p client)
		     (let ((entry (find-zone-entry
				   port (clim3-ext:root-zone client))))
		       (if (null entry) nil (owner entry)))
		     (clim3-port:timer-thread timer))))
    (if (or (null thread)
	    (eq thread (bt:current-thread))
	    (not (active-runner-p port thread)))
	nil
	thread)))

;;; TIMER is due and belongs to the current thread.
(defun deliver-timer (port timer)
  (setf (pending-timers port) (remove timer (pending-timers port)))
  (let ((client (clim3-port:client timer)))
    (cond ((clim3-port:timer-cancelled-p timer)
	   nil)
	  ((connected-client-p port client)
	   (handle-timer-event
	    client
	    (make-instance 'clim3:timer-event
	      :window (if (clim3:zone-p client)
			  (values (clim3-ext:root-zone client))
			  nil)
	      :tag (clim3-port:tag timer))))
	  (t
	   (clim3:cancel timer)))))

;;; TIMER is due.  If it belongs to another thread, it is put into the
;;; mailbox for that thread, once.
(defun handle-timer (port timer)
  (let ((stranger (timer-stranger port timer))
	(client (clim3-port:client timer)))
    (cond ((null stranger)
	   (deliver-timer port timer))
	  ((member timer (pending-timers port) :test #'eq)
	   nil)
	  (t
	   (push timer (pending-timers port))
	   (if (clim3:zone-p client)
	       (clim3-port:mailbox-push
		(clim3-ext:event-queue port)
		(list :timer
		      (find-zone-entry port (clim3-ext:root-zone client))
		      timer))
	       (clim3-port:mailbox-push
		(clim3-ext:event-queue port) (list :timer nil timer)
		:token stranger))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The event loop.

;;; The number of seconds without the event loop asking for an event
;;; after which we consider that no thread is looking after the port.
(defparameter *unattended-seconds* 3)

(defun attended-p (port)
  (and (some (lambda (runner) (plusp (second runner))) (runners port))
       (< (- (get-internal-real-time) (last-poll port))
	  (* *unattended-seconds* internal-time-units-per-second))))

;;; The number of seconds to spend handling events before the windows
;;; are updated.  Events can arrive faster than they are handled, so
;;; waiting for the mailbox to be empty could take forever.
(defparameter *batch-seconds* 1/100)

;;; No event is taken out of the mailbox before the timers have been
;;; handled, because it would be lost if one of them transferred control.
;;; At least one event is handled if there is one.
;;; The thread has the baton of the port while it handles events and
;;; updates windows, and not while it waits.
(defun process-events-with-baton (port timeout)
  (let ((clim3:*port* port)
	(count 0)
	(lost-entry (find-if (lambda (entry)
			       (and (own-entry-p entry) (lost-p entry)))
			     (zone-entries port))))
    (unless (null lost-entry)
      (handle-close-request lost-entry 'clim3:connection-lost))
    (disconnect-windows-of-dead-threads port)
    (update-entries port)
    (setf (last-poll port) (get-internal-real-time))
    (call-without-baton (baton port)
			(lambda ()
			  (wait-for-event port timeout)))
    (incf count (clim3-port:map-over-due-timers
		 (lambda (timer) (handle-timer port timer))
		 (clim3-ext:event-queue port)))
    (loop with deadline = (+ (get-internal-real-time)
			     (* *batch-seconds* internal-time-units-per-second))
	  for event = (clim3-ext:next-event port)
	  until (null event)
	  do (incf count)
	     (dispatch-event port event)
	     (setf (last-poll port) (get-internal-real-time))
	  until (>= (last-poll port) deadline))
    ;; The thread has given the baton when it waited above, and it stands
    ;; behind whoever waited then, so nothing more is needed to let the
    ;; others have their turn.
    (unless (zerop count)
      (update-entries port))
    count))

(defmethod clim3-port:call-holding-baton ((port framebuffer-port) function)
  (let ((baton (baton port)))
    (if (holds-baton-p baton)
	(funcall function)
	(call-with-baton baton
			 (lambda ()
			   (let ((*borrowed-batons*
				   (cons baton *borrowed-batons*)))
			     (funcall function)))))))

(defmethod clim3-port:call-releasing-baton ((port framebuffer-port) function)
  (check-holds-baton port (baton port))
  (call-without-baton (baton port)
		      (lambda ()
			(let ((*baton-released-p* t))
			  (funcall function)))))

;;; The ports for which the current thread counts as one that runs the
;;; event loop.
(defvar *counted-ports* '())

;;; A thread that calls this without running the event loop counts as one
;;; that runs it for the whole call, also while it waits or is in the
;;; debugger, so what it posts for itself there is its own.
(defmethod clim3:process-events ((port framebuffer-port) &key (timeout 0))
  (check-not-destroyed port)
  (check-may-wait port (baton port))
  (if (and (member port *counted-ports* :test #'eq)
	   (holds-baton-p (baton port)))
      (process-events-with-baton port timeout)
      (call-as-counted-runner
       port nil
       (lambda ()
	 (process-events-with-baton port timeout))
       :strict-p nil)))

(defmethod clim3-port:event-loop-thread ((port framebuffer-port))
  (first (live-runners port)))

;;; THREAD starts to look after PORT and is the only one, as when one
;;; thread after another runs its event loop.  The windows now belong to
;;; it; those without an owner do so only if OWNERLESS-P is true.  The
;;; lock of the mailbox is held.
(defun adopt-entries (port thread ownerless-p)
  (loop for entry in (zone-entries port)
	do (when (or ownerless-p (not (null (owner entry))))
	     (setf (owner entry) thread))))

(defun other-runner (port thread)
  (first (find-if (lambda (runner)
		    (and (not (eq (first runner) thread))
			 (bt:thread-alive-p (first runner))))
		  (runners port))))

(defun find-runner (port thread)
  (assoc thread (runners port) :test #'eq))

(defun check-may-run (port)
  (let ((other (other-runner port (bt:current-thread))))
    (unless (or (null other) clim3-port:*several-runners-p*)
      (error "The thread ~s is running the event loop of ~s." other port))))

;;; A runner is a list of a thread, the number of its invocations of the
;;; event loop that are active, and the number of its other reasons to
;;; count.  The list of runners is read and written with the lock of the
;;; mailbox.  A thread that has ended is no runner, whatever the list says.

;;; With the lock.  The current thread, which is a runner, counts once
;;; more, or once less if DELTA is -1.  Return true if it is no runner any
;;; more.
(defun count-runner (port loop-p delta)
  (let ((runner (find-runner port (bt:current-thread))))
    (cond ((null runner)
	   t)
	  (t
	   (if loop-p
	       (incf (second runner) delta)
	       (incf (third runner) delta))
	   (when (and (zerop (second runner)) (zerop (third runner)))
	     (setf (runners port) (remove runner (runners port)))
	     t)))))

;;; With the lock and the baton.  The current thread becomes a runner, in
;;; one stretch with what follows from that: a thread that is alone with
;;; the port takes over its windows.  Return false if another thread runs
;;; the loop and that is not allowed.
(defun register-runner (port loop-p strict-p)
  (let ((thread (bt:current-thread)))
    (setf (runners port)
	  (remove-if-not #'bt:thread-alive-p (runners port) :key #'first))
    (let ((other (other-runner port thread)))
      (cond ((and strict-p
		  (not (null other))
		  (not clim3-port:*several-runners-p*))
	     nil)
	    (t
	     (setf (runners port)
		   (append (runners port)
			   (list (list thread (if loop-p 1 0) (if loop-p 0 1)))))
	     ;; A thread that only handles events once leaves windows
	     ;; without an owner as they are.
	     (when (null other)
	       (adopt-entries port thread strict-p))
	     t)))))

;;; Call FUNCTION while the current thread counts as one that runs the
;;; event loop of PORT.
;;;
;;; A thread that starts to count takes the baton and then becomes a
;;; runner.  What it has done so far is noted in STATE with interrupts
;;; off, inside of the form that undoes it, so wherever control leaves,
;;; exactly what was done is undone: the thread is no runner and gives the
;;; baton, unless it had it before.  Code of clients runs only inside:
;;; the windows of threads that have ended are disconnected after the
;;; thread is a runner and before it stops being one, so that it does not
;;; depend on who leaves first what becomes of them.  If that code
;;; leaves, the thread stops being a runner all the same.
(defun call-as-counted-runner (port loop-p function &key (strict-p t))
  (let* ((baton (baton port))
	 (mailbox (clim3-ext:event-queue port))
	 (thread (bt:current-thread))
	 (borrowed-p (holds-baton-p baton))
	 (state nil))
    (check-may-wait port baton)
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     (cond ((clim3-port:with-mailbox-locked (mailbox)
		      (unless (null (find-runner port thread))
			(count-runner port loop-p 1)
			t))
		    (setf state :nested))
		   (t
		    (clim3-runtime:with-leaving-allowed
		      (when strict-p
			(check-may-run port))
		      (transition :entered))
		    (unless borrowed-p
		      (clim3-runtime:with-leaving-as-outside
			(take-baton baton))
		      (setf state :taken))
		    (when (clim3-port:with-mailbox-locked (mailbox)
			    (register-runner port loop-p strict-p))
		      (setf state :entered))
		    (clim3-port:mailbox-wake mailbox)
		    (unless (eq state :entered)
		      (clim3-runtime:with-leaving-allowed
			(check-may-run port)))))
	     (clim3-runtime:with-leaving-allowed
	       (let ((*counted-ports* (cons port *counted-ports*)))
		 (call-with-debugger-hook
		  baton
		  (lambda ()
		    (when (eq state :entered)
		      (transition :registered)
		      (disconnect-windows-of-dead-threads port))
		    (funcall function))))))
	(case state
	  (:nested
	   (clim3-port:with-mailbox-locked (mailbox)
	     (count-runner port loop-p -1)))
	  (:entered
	   (unwind-protect
		(when (holds-baton-p baton)
		  (clim3-runtime:with-leaving-allowed
		    (transition :leaving)
		    (disconnect-windows-of-dead-threads port)))
	     (clim3-port:with-mailbox-locked (mailbox)
	       (count-runner port loop-p -1))
	     (clim3-port:mailbox-wake mailbox)
	     (unless borrowed-p
	       (give-baton baton))))
	  (:taken
	   (give-baton baton)))))))

(defmethod clim3-port:call-as-runner ((port framebuffer-port) function)
  (call-as-counted-runner port nil function))

(defmethod clim3:event-loop ((port framebuffer-port))
  (check-not-destroyed port)
  (call-as-counted-runner
   port t
   (lambda ()
     (loop until (clim3-ext:destroyed-p port)
	   do (clim3:process-events port :timeout 1/2)))))
