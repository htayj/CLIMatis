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

(defun timer-event-p (event)
  (eq (first event) :timer))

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
;;; A request to close a window of the thread itself or of nobody is
;;; reserved if TAKE-P is true and the thread is in HANDLE-NEXT-EVENT: see
;;; RESERVE-CLOSE.  Any request for a window that has a reserved one, or
;;; about which the handlers of a thread are being asked, stays.
;;; The event of a timer for such a window is also reserved if TAKE-P is
;;; true: see TAKE-FIRING.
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
	    (if (and take-p (timer-event-p event)) :reserve :take)
	    (let ((owner (owner entry)))
	      (flet ((claim-own ()
		       (cond ((timer-event-p event)
			      (if take-p :reserve :take))
			     ((not (close-event-p event)) :take)
			     ((or (not (null (reserved-close entry)))
				  (not (null (asked entry))))
			      :leave)
			     ;; Without a frame that settles it, the request
			     ;; is an event like any other.
			     ((or (not take-p) (null *close-frame*)) :take)
			     (t (reserve-close entry event)
				:reserve))))
		(cond ((null owner) (claim-own))
		      ;; Input for a window that is being connected waits.
		      ((eq (entry-state entry) :provisional) :leave)
		      ((eq owner thread) (claim-own))
		      ;; The event is the reason to disconnect the window.
		      ;; To look changes nothing.
		      ((not (bt:thread-alive-p owner)) :take)
		      ;; The request has been put to the owner.
		      ((eq event (reserved-close entry)) :leave)
		      ;; The request is noted in the entry, where it stays
		      ;; whatever becomes of the thread that takes the event.
		      ((and (close-event-p event)
			    (not (active-runner-p port owner)))
		       (when take-p
			 (setf (close-wanted-p entry) t))
		       :take)
		      (t :leave))))))))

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
  (when (some (lambda (entry)
		(let ((owner (owner entry)))
		  (and (not (null owner)) (not (bt:thread-alive-p owner)))))
	      (zone-entries port))
    ;; What else a thread that has ended has left: its timers that are for
    ;; no window, which nobody else handles.
    (clim3-port:cancel-timers-if
     (clim3-ext:event-queue port)
     (lambda (timer)
       (and (not (clim3:zone-p (clim3-port:client timer)))
	    (not (bt:thread-alive-p (clim3-port:timer-thread timer)))))))
  (loop for entry in (copy-list (zone-entries port))
	do (ecase (entry-duty port entry)
	     ((nil) nil)
	     (:roll-back (roll-back-zone-entry port entry))
	     (:disconnect (disconnect-abandoned port entry))
	     (:request
	      ;; The owner is back; it is asked like for any request.
	      (let ((mailbox (clim3-ext:event-queue port)))
		(clim3-port:with-mailbox-locked (mailbox)
		  (when (close-wanted-p entry)
		    (setf (close-wanted-p entry) nil)
		    (clim3-port:push-record mailbox (list :close entry)
					    nil))))))))

;;; Return the next event that the current thread is to handle, or NIL.
;;; An event that it takes for a window of another thread is the reason to
;;; disconnect that window.  The current thread has the baton.
(defun take-event (port)
  (loop with thread = (bt:current-thread)
	with claim = (claim-function port t)
	;; The frame is in force for the taking only: what runs below, to
	;; decode an event or to disconnect a window, can take events itself.
	with frame = (if (eq (first *close-frame*) port) *close-frame* nil)
	with *close-frame* = nil
	;; Before each look, because to disconnect the window of another
	;; thread runs code of clients, which can move zones.
	for raw = (progn
		    (retarget-firings port)
		    (let ((*close-frame* frame))
		      (clim3-port:mailbox-pop (clim3-ext:event-queue port)
					      :claim claim)))
	until (null raw)
	do (transition :claimed)
	   (if (timer-event-p raw)
	       (let ((call (take-firing port thread raw)))
		 (unless (null call)
		   (return call)))
	       (let* ((entry (event-entry port raw))
		      (owner (entry-owner entry))
		      (decoded (decode-event port raw)))
		 (transition :decoded)
		 (cond ((null decoded)
			;; A request to close that is dropped here is over.
			(when (and (typep entry 'zone-entry)
				   (eq (reserved-close entry) raw))
			  (settle-close port entry)))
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
	 (destructuring-bind (key modifiers &rest options) arguments
	   (apply #'handle-key-release entry key modifiers options)))
	(:expose
	 (update-entry entry :force t))
	(:close
	 (handle-close-request entry))
	(:closed
	 (setf (gone-p entry) t)
	 (handle-close-request entry))
	(:lost
	 (handle-close-request entry 'clim3:connection-lost))))))

;;; Handle the oldest event of PORT that is for the current thread.  Return
;;; false if there is none.
;;;
;;; This is the one frame that owns a request to close that the thread
;;; reserves when it takes it: wherever control leaves between the taking
;;; and the disconnecting of the window, the request is settled here, which
;;; is a refusal if the window is still there.  It is not put to the thread
;;; again: what has thrown once would throw in every turn and hold up
;;; everything else.
;;;
;;; The thread can be left only while the event is taken and handled.  A
;;; request to end it or to leave that arrives later, also at the moment
;;; at which the handling is over, takes effect when every entry of the
;;; frame is settled.
(defun handle-next-event (port)
  (let ((frame (list port)))
    (clim3-runtime:without-leaving
      (unwind-protect
	   (clim3-runtime:with-leaving-allowed
	     (let ((event (let ((*close-frame* frame))
			    (clim3-ext:next-event port))))
	       (cond ((null event)
		      nil)
		     (t
		      (dispatch-event port event)
		      t))))
	(dolist (entry (rest frame))
	  (settle-close port entry))))))

(defun call-posted-function (port)
  (handle-next-event port))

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

;;; Return what stands for the window of the client of TIMER in the events
;;; of PORT: its zone entry, NIL if the client has no window, or :NONE if
;;; it is a zone that is not connected.  The current thread has the baton,
;;; without which nobody walks from a zone to its window.
(defun firing-window (port timer)
  (let ((client (clim3-port:client timer)))
    (cond ((not (clim3:zone-p client))
	   nil)
	  ((not (connected-client-p port client))
	   :none)
	  (t
	   (find-zone-entry port (clim3-ext:root-zone client))))))

;;; The number of seconds that the event of a timer waits for a thread
;;; that does not run the event loop before that is reported.
(defparameter *timer-report-seconds* 5)

(defun report-waiting-timer (timer seconds)
  (format *error-output*
	  "~&A timer for ~s has been due for ~d seconds.  It waits for the ~
           thread ~s, which set it and does not run the event loop.  Use a ~
           zone as the client of the timer, or post an event to the thread ~
           that runs the event loop.~%"
	  (clim3-port:client timer) (round seconds)
	  (clim3-port:timer-thread timer)))

;;; TIMERS have an event in the mailbox of PORT that waits for the thread
;;; of the timer.  Tell once about each that nobody is going to handle.
;;; The current thread has the baton.
(defun report-waiting-timers (port now timers)
  (dolist (timer timers)
    (let ((thread (clim3-port:timer-thread timer))
	  (seconds (- now (clim3-port:timer-fired-at timer))))
      (when (and (not (clim3-port:timer-reported-p timer))
		 (>= seconds *timer-report-seconds*)
		 (bt:thread-alive-p thread)
		 (not (active-runner-p port thread)))
	(setf (clim3-port:timer-reported-p timer) t)
	(handler-case (report-waiting-timer timer seconds)
	  (error () nil))))))

;;; The events of the timers of PORT that are due are in the mailbox, each
;;; for the owner of its window or for the thread of the timer.  The
;;; current thread has the baton.
(defun fire-due-timers (port)
  (let* ((mailbox (clim3-ext:event-queue port))
	 (now (funcall (clim3-port:mailbox-clock mailbox))))
    (multiple-value-bind (timers waiting) (clim3-port:due-timers mailbox now)
      (unless (null waiting)
	(report-waiting-timers port now waiting))
      (unless (null timers)
	(clim3-port:fire-timers
	 mailbox now timers
	 (mapcar (lambda (timer) (firing-window port timer)) timers))))))

;;; TIMER belongs to the current thread, and its event is out of the
;;; mailbox.
(defun deliver-timer (port timer)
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

;;; The events of timers in the mailbox of PORT are for the windows in
;;; which the zones of their timers are now.  The current thread has the
;;; baton, without which nobody walks from a zone to its window; so this
;;; is done before a thread chooses what is its own, and before the events
;;; of a window that goes are taken out.
(defun retarget-firings (port)
  (let ((mailbox (clim3-ext:event-queue port)))
    (dolist (event (clim3-port:window-firings mailbox))
      (clim3-port:retarget-firing mailbox event
				  (firing-window port (third event))))))

;;; In one step: EVENT, the event of a timer that the current thread has
;;; reserved, is settled.  WINDOW is what FIRING-WINDOW returns for the
;;; timer now.  If the event has left the mailbox meanwhile, nothing
;;; happens.  If the zone is not connected, the timer is cancelled.  If the
;;; window belongs to another thread, the event stays.  Otherwise the event
;;; is out of the mailbox; return true then, and only then.  The event is
;;; for the window in which the zone is: see RETARGET-FIRINGS, which
;;; TAKE-EVENT calls before it takes an event.
(defun settle-firing (port event window)
  (let ((mailbox (clim3-ext:event-queue port)))
    (clim3-port:with-mailbox-locked (mailbox)
      (cond ((not (clim3-port:record-present-p mailbox event))
	     nil)
	    ((eq window :none)
	     (clim3-port:cancel-timer mailbox (third event))
	     nil)
	    ((not (own-entry-p window))
	     nil)
	    (t
	     (clim3-port:delete-records-if
	      mailbox (lambda (other) (eq other event)))
	     t)))))

;;; EVENT is the event of a timer that the current thread, THREAD, has
;;; claimed in the mailbox of PORT.  Return an event that delivers it, or
;;; NIL if the thread is not to deliver it.  The current thread has the
;;; baton.
;;;
;;; An event without a window was for this thread and is out of the
;;; mailbox, and so is one for the window of a thread that has ended,
;;; which is the reason to disconnect that window.  Any other one is
;;; still there, and what has become of the zone since the timer was due
;;; is found out here, with the baton: see SETTLE-FIRING.
(defun take-firing (port thread event)
  (let* ((timer (third event))
	 (entry (event-entry port event))
	 (owner (entry-owner entry)))
    (flet ((call ()
	     (list :call nil (lambda () (deliver-timer port timer)))))
      (cond ((null (second event))
	     (call))
	    ((and (not (null owner)) (not (eq owner thread)))
	     (disconnect-abandoned port entry)
	     nil)
	    ((settle-firing port event (firing-window port timer))
	     (call))
	    (t
	     nil)))))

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

;;; Return true if ENTRY is a window of the current thread, or of nobody,
;;; whose connection is lost and about which no thread is being asked.  A
;;; handler that handles events itself is not asked again further in.
(defun lost-entry-p (port entry)
  (and (member entry (zone-entries port) :test #'eq)
       (own-entry-p entry)
       (lost-p entry)
       (null (asked entry))))

;;; Return a new list of such windows of PORT.
(defun lost-entries (port)
  (remove-if-not (lambda (entry) (lost-entry-p port entry))
		 (zone-entries port)))

;;; The timers that are due give their events first, which are handled in
;;; their order with the other events.  At least one event is handled if
;;; there is one.
;;; The thread has the baton of the port while it handles events and
;;; updates windows, and not while it waits.
(defun process-events-with-baton (port timeout)
  (let ((clim3:*port* port)
	(count 0)
	(lost-entries (lost-entries port)))
    ;; The port can be destroyed whenever the thread is without the baton,
    ;; and marked at any time.  Then there is nothing to do.
    (when (clim3-ext:destroyed-p port)
      (return-from process-events-with-baton 0))
    ;; Each of them once in a turn: a handler that refuses for one does
    ;; not keep the others from being asked.
    (dolist (entry lost-entries)
      (when (lost-entry-p port entry)
	(handle-close-request entry 'clim3:connection-lost)))
    (disconnect-windows-of-dead-threads port)
    (update-entries port)
    (setf (last-poll port) (get-internal-real-time))
    (call-without-baton (baton port)
			(lambda ()
			  (wait-for-event port timeout)))
    (when (clim3-ext:destroyed-p port)
      (return-from process-events-with-baton 0))
    (fire-due-timers port)
    (loop with deadline = (+ (get-internal-real-time)
			     (* *batch-seconds* internal-time-units-per-second))
	  while (handle-next-event port)
	  do (incf count)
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
  (check-not-critical port "releases the baton of")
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
;;; True in the call of PROCESS-EVENTS that the event loop makes for each
;;; turn.  A port that has been marked since the loop looked is no error
;;; there; the loop finds it out next.
(defvar *loop-turn-p* nil)

;;; The ports whose events the current thread is processing, so the ports
;;; that it is in a handler of.
(defvar *processing-ports* '())

(defmethod clim3:process-events ((port framebuffer-port) &key (timeout 0))
  (let ((turn-p *loop-turn-p*)
	(*loop-turn-p* nil)
	(*processing-ports* (cons port *processing-ports*)))
    (unless turn-p
      (check-not-destroyed port))
    (check-may-wait port (baton port))
    (when (plusp timeout)
      (check-not-critical port "waits for an event of"))
    (if (and (member port *counted-ports* :test #'eq)
	     (holds-baton-p (baton port)))
	(process-events-with-baton port timeout)
	(call-as-counted-runner
	 port nil
	 (lambda ()
	   ;; The thread may have waited for the baton.
	   (check-not-destroyed port)
	   (process-events-with-baton port timeout))
	 :strict-p nil))))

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
	     ;; What the thread has set for itself while it ran is of no
	     ;; use to anybody when it runs no more.
	     (unless (null (fourth runner))
	       (clim3-port:cancel-timers-since
		(clim3-ext:event-queue port) (first runner) (fourth runner)))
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
			   (list (list thread (if loop-p 1 0) (if loop-p 0 1)
				       (if strict-p
					   (clim3-port:timer-mark
					    (clim3-ext:event-queue port))
					   nil)))))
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
;;; baton, unless it had it before.  A thread that counts already and does
;;; not have the baton takes it for the call and gives it afterwards, so
;;; FUNCTION never runs without it.  Code of clients runs only inside:
;;; the windows of threads that have ended are disconnected after the
;;; thread is a runner and before it stops being one, so that it does not
;;; depend on who leaves first what becomes of them.  If that code
;;; leaves, the thread stops being a runner all the same.
(defun call-as-counted-runner (port loop-p function &key (strict-p t))
  (let* ((baton (baton port))
	 (mailbox (clim3-ext:event-queue port))
	 (thread (bt:current-thread))
	 (borrowed-p (holds-baton-p baton))
	 (marked-p nil)
	 (state nil))
    (check-may-wait port baton)
    (clim3-runtime:without-leaving
      (unwind-protect
	   (progn
	     (cond ((clim3-port:with-mailbox-locked (mailbox)
		      (let ((runner (find-runner port thread)))
			(unless (null runner)
			  (count-runner port loop-p 1)
			  ;; The first run of the thread that is not just
			  ;; one call of PROCESS-EVENTS begins here.
			  (when (and strict-p (null (fourth runner)))
			    (setf (fourth runner)
				  (clim3-port:timer-mark mailbox))
			    (setf marked-p t))
			  t)))
		    (setf state :nested)
		    ;; To count is not to have the baton: the thread may be
		    ;; in the debugger, or in an interruption of its wait.
		    (unless borrowed-p
		      (clim3-runtime:with-leaving-as-outside
			(take-baton baton))
		      (setf state :nested-taken)))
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
	  ((:nested :nested-taken)
	   (clim3-port:with-mailbox-locked (mailbox)
	     (when marked-p
	       (let ((runner (find-runner port thread)))
		 (unless (null runner)
		   (clim3-port:cancel-timers-since mailbox thread
						   (fourth runner))
		   (setf (fourth runner) nil))))
	     (count-runner port loop-p -1))
	   (when (eq state :nested-taken)
	     (give-baton baton)))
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

;;; Go on with destroying PORT, which is marked, if no thread is at it.
(defun finish-destruction (port)
  (unless (eq (destroy-stage port) :done)
    (tear-down port)))

(defmethod clim3:event-loop ((port framebuffer-port))
  (check-not-destroyed port)
  ;; A loop that a handler of this port runs is not the outermost.
  (let ((outermost-p (not (member port *processing-ports* :test #'eq))))
    (call-as-counted-runner
     port t
     (lambda ()
       (loop until (clim3-ext:destroyed-p port)
	     do (let ((*loop-turn-p* t))
		  (clim3:process-events port :timeout 1/2)))
       ;; The thread that marked the port may have ended or left before
       ;; it was done.  Then this thread, which is in no handler, goes on
       ;; with it, unless another does.
       (when outermost-p
	 (finish-destruction port))
       nil))))
