(cl:in-package #:clim3-framebuffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Events.
;;;
;;; The functions that other threads want to have called, and the events
;;; of the window system, arrive in the mailbox of the port.  The second
;;; element of an event is NIL if the event is for no window.  Otherwise it
;;; is a zone entry, or whatever EVENT-ENTRY of the port understands.

(defmethod clim3-ext:post-event ((port framebuffer-port) event)
  (clim3-port:mailbox-push (clim3-ext:event-queue port) event))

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

;;; The number of seconds that the threads that run the event loop of a
;;; port wait for the one whose window the oldest event is for.  After
;;; that it counts as away: its events are set aside until it takes its
;;; turn again, and the others go on.
(defvar *baton-patience* 1/4)

(defun set-aside-for (port thread)
  (rest (assoc thread (set-aside port) :test #'eq)))

(defun waited-long-enough-p (since)
  (>= (- (get-internal-real-time) since)
      (* *baton-patience* internal-time-units-per-second)))

;;; Return true if THREAD is to take EVENT, which is the oldest one in the
;;; mailbox of PORT, or NIL if there is none.  It takes an event for no
;;; window, one for a window of its own, and one for a window of a thread
;;; that will not come for it: one that has ended, that does not run the
;;; loop, or that is away.  An event that it takes for another thread it
;;; does not handle; see TAKE-EVENT.  A thread that has events set aside
;;; is to come for them.
;;;
;;; This is called with the lock of the mailbox held.
(defun claimable-p (port event thread)
  (if (null event)
      (not (null (set-aside-for port thread)))
      (let ((owner (entry-owner (event-entry port event))))
	(cond ((or (null owner) (eq owner thread))
	       t)
	      ((not (bt:thread-alive-p owner))
	       t)
	      ((null (assoc owner (runners port) :test #'eq))
	       t)
	      (t
	       (bt:with-lock-held ((away-lock port))
		 (let ((stall (stall port)))
		   (cond ((member owner (away port) :test #'eq)
			  t)
			 ((eq (baton-owner (baton port)) owner)
			  (setf (stall port) nil)
			  nil)
			 ((or (null stall) (not (eq (car stall) owner)))
			  (setf (stall port)
				(cons owner (get-internal-real-time)))
			  nil)
			 ((waited-long-enough-p (cdr stall))
			  (push owner (away port))
			  (setf (stall port) nil)
			  t)
			 (t
			  nil)))))))))

;;; Return the thread that the window of ENTRY belongs to, or NIL.  A port
;;; can have its own idea of what stands for a window.
(defun entry-owner (entry)
  (if (typep entry 'zone-entry)
      (owner entry)
      nil))

(defun claim-test (port)
  (let ((thread (bt:current-thread)))
    (lambda (event)
      (claimable-p port event thread))))

(defun close-event-p (event)
  (member (first event) '(:close :closed :lost) :test #'eq))

;;; Keep EVENT for THREAD.  The current thread has the baton.
(defun set-event-aside (port thread event)
  (let ((place (assoc thread (set-aside port) :test #'eq)))
    (when (null place)
      (setf place (list thread))
      (push place (set-aside port)))
    (let ((last (last place)))
      (if (and (not (eq last place))
	       (clim3-port:replaces-p event (first last)))
	  (setf (first last) event)
	  (setf (cdr last) (list event)))))
  (clim3-port:mailbox-wake (clim3-ext:event-queue port)))

;;; Return the oldest event that was set aside for the current thread, or
;;; NIL.  A thread that has taken all of them is no longer away.
(defun pop-set-aside (port)
  (let* ((thread (bt:current-thread))
	 (place (assoc thread (set-aside port) :test #'eq)))
    (cond ((null (rest place))
	   (unless (null place)
	     (setf (set-aside port) (remove place (set-aside port))))
	   (unless (null (away port))
	     (bt:with-lock-held ((away-lock port))
	       (setf (away port) (remove thread (away port)))))
	   nil)
	  (t
	   (pop (rest place))))))

;;; The window of ENTRY belongs to a thread that will not handle a request
;;; to close it.
(defun disconnect-abandoned (port entry)
  (when (member entry (zone-entries port) :test #'eq)
    (clim3:disconnect (zone entry) port)))

;;; Disconnect the windows of PORT that belong to threads that have ended.
(defun disconnect-windows-of-dead-threads (port)
  (let ((thread (bt:current-thread)))
    (loop for entry in (zone-entries port)
	  for owner = (owner entry)
	  do (unless (or (null owner)
			 (eq owner thread)
			 (bt:thread-alive-p owner))
	       (return (disconnect-abandoned port entry))))))

;;; Return the next event that the current thread is to handle, or NIL.
;;; First come the events that were set aside for it.  An event that it
;;; takes for a window of another thread is set aside for that thread,
;;; except that the window of a thread that has ended is disconnected,
;;; and so is one that is to be closed if its thread does not run the
;;; loop any more.  The current thread has the baton.
(defun take-event (port)
  (loop with thread = (bt:current-thread)
	with test = (claim-test port)
	for event = (or (pop-set-aside port)
			(let ((raw (clim3-port:mailbox-pop
				    (clim3-ext:event-queue port) :test test)))
			  (when (null raw)
			    (return nil))
			  (let* ((entry (event-entry port raw))
				 (owner (entry-owner entry))
				 (decoded (decode-event port raw)))
			    (cond ((null decoded)
				   nil)
				  ((or (null owner) (eq owner thread))
				   decoded)
				  ((not (bt:thread-alive-p owner))
				   (disconnect-abandoned port entry)
				   nil)
				  ((and (close-event-p decoded)
					(null (assoc owner (runners port)
						     :test #'eq)))
				   (disconnect-abandoned port entry)
				   nil)
				  (t
				   (set-event-aside port owner decoded)
				   nil)))))
	do (unless (null event)
	     (return event))))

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
			   :test (claim-test port)
			   :poll (lambda ()
				   (if (null (rest (runners port)))
				       nil
				       (/ *baton-patience* 2)))))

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

(defun handle-timer (port timer)
  (let ((client (clim3-port:client timer)))
    (if (connected-client-p port client)
	(handle-timer-event
	 client
	 (make-instance 'clim3:timer-event
	   :window (if (clim3:zone-p client)
		       (values (clim3-ext:root-zone client))
		       nil)
	   :tag (clim3-port:tag timer)))
	(clim3:cancel timer))))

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

(defmethod clim3:process-events ((port framebuffer-port) &key (timeout 0))
  (check-not-destroyed port)
  (check-may-wait port (baton port))
  (call-with-baton (baton port)
		   (lambda ()
		     (call-with-debugger-hook
		      (baton port)
		      (lambda ()
			(process-events-with-baton port timeout))))))

(defmethod clim3-port:event-loop-thread ((port framebuffer-port))
  (first (live-runners port)))

;;; The windows of PORT that belong to nobody now belong to THREAD.
(defun adopt-entries (port thread)
  (loop for entry in (zone-entries port)
	do (when (null (owner entry))
	     (setf (owner entry) thread))))

;;; The windows of PORT belong to nobody, so that the next thread that runs
;;; the event loop gets them.
(defun orphan-entries (port)
  (loop for entry in (zone-entries port)
	do (setf (owner entry) nil)))

;;; The current thread runs the event loop of PORT once more, or, if
;;; LOOP-P is false, something around it.  A runner is a list of a thread,
;;; the number of its invocations of the event loop that are active, and the
;;; number of its other reasons to count.
;;; A thread that starts to count takes the baton of PORT, and one that
;;; stops counting gives it back.
(defun enter-event-loop (port &optional (loop-p t))
  (check-may-wait port (baton port))
  (let ((new-p nil))
    (bt:with-lock-held ((loop-lock port))
      (setf (runners port)
	    (remove-if-not #'bt:thread-alive-p (runners port) :key #'first))
      (let* ((thread (bt:current-thread))
	     (runner (assoc thread (runners port)))
	     (other (first (first (runners port)))))
	(cond ((not (null runner))
	       nil)
	      ((or (null other) clim3-port:*several-runners-p*)
	       ;; A thread that has the baton already, because it handles
	       ;; an event without running the loop, keeps it as it is.
	       (setf runner (list thread 0 0 (holds-baton-p (baton port))))
	       (setf new-p (not (fourth runner)))
	       (setf (runners port) (append (runners port) (list runner)))
	       (adopt-entries port thread)
	       ;; The threads that wait now have somebody to wait for.
	       (unless (null other)
		 (clim3-port:mailbox-wake (clim3-ext:event-queue port))))
	      (t
	       (error "The thread ~s is running the event loop of ~s."
		      other port)))
	(if loop-p
	    (incf (second runner))
	    (incf (third runner)))))
    (when new-p
      (let ((taken-p nil))
	(unwind-protect
	     (progn
	       (transition :entered)
	       (take-baton (baton port))
	       (setf taken-p t))
	  (unless taken-p
	    (leave-event-loop port loop-p)))))))

(defun leave-event-loop (port &optional (loop-p t))
  (let ((gone-p nil))
    (bt:with-lock-held ((loop-lock port))
      (let ((runner (assoc (bt:current-thread) (runners port))))
	(unless (null runner)
	  (if loop-p
	      (decf (second runner))
	      (decf (third runner)))
	  (when (and (zerop (second runner)) (zerop (third runner)))
	    (setf gone-p (not (fourth runner)))
	    (setf (runners port) (remove runner (runners port)))
	    (when (null (live-runners port))
	      (orphan-entries port))))))
    (when gone-p
      (give-baton (baton port)))))

;;; Call FUNCTION while the current thread counts as one that runs the
;;; event loop of PORT.  Starting to count and establishing that it stops
;;; are one step.
(defun call-as-counted-runner (port loop-p function)
  (let ((entered-p nil))
    (sb-sys:without-interrupts
      (unwind-protect
	   (progn
	     (sb-sys:allow-with-interrupts
	       (enter-event-loop port loop-p))
	     (setf entered-p t)
	     (sb-sys:with-local-interrupts
	       (call-with-debugger-hook (baton port) function)))
	(when entered-p
	  (leave-event-loop port loop-p))))))

(defmethod clim3-port:call-as-runner ((port framebuffer-port) function)
  (call-as-counted-runner port nil function))

(defmethod clim3:event-loop ((port framebuffer-port))
  (check-not-destroyed port)
  (call-as-counted-runner
   port t
   (lambda ()
     (loop until (clim3-ext:destroyed-p port)
	   do (clim3:process-events port :timeout 1/2)))))
