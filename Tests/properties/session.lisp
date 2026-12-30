;;;; The baton of a port: of the threads that run its event loop, one runs
;;;; at a time, whatever ends them and wherever.

(cl:in-package #:clim3-properties)

(defun session-baton (port)
  (clim3-framebuffer::baton port))

(defun session-baton-free-p (baton)
  "Nobody has BATON, and the current thread can take it at once."
  (and (clim3-framebuffer::take-baton baton :timeout 2)
       (progn (clim3-framebuffer::give-baton baton) t)
       (null (clim3-framebuffer::baton-owner baton))))

(defproperty session.one-thread-has-the-baton
    ((threads (gen-integer-in 2 4))
     (rounds (gen-integer-in 1 30)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (inside 0)
        (violations 0)
        (turns 0))
    (flet ((run ()
             (dotimes (i rounds)
               (clim3-framebuffer::call-with-baton
                baton
                (lambda ()
                  (unless (zerop inside) (incf violations))
                  (incf inside)
                  (bt:thread-yield)
                  (incf turns)
                  (decf inside))))))
      (mapc #'bt:join-thread
            (loop repeat threads
                  collect (bt:make-thread #'run :name "baton"))))
    (holds (zerop violations))
    (holds (= turns (* threads rounds)))
    (holds (session-baton-free-p baton))))

;;; A thread that waits without the baton is ended at one of the steps.  The
;;; forms around the wait that clean up run with the baton.
(defproperty session.cleanup-forms-run-with-the-baton
    ((place (gen-member :before-giving :given :waited :taken)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (seen :not-run)
         (thread
           (bt:make-thread
            (lambda ()
              (let ((clim3-framebuffer::*transition-hook*
                      (lambda (name)
                        (when (eq name place)
                          (end-this-thread)))))
                (clim3-framebuffer::call-with-baton
                 baton
                 (lambda ()
                   (unwind-protect
                        (clim3-framebuffer::call-without-baton
                         baton (lambda () (bt:thread-yield)))
                     (setf seen (clim3-framebuffer::holds-baton-p baton)))))))
            :name "baton")))
    (join-thread-quietly thread)
    (holds (eq seen t) "A form that cleans up ran without the baton.")
    (holds (session-baton-free-p baton))))

(defproperty session.a-thread-that-has-ended-does-not-keep-the-baton
    ((killed-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (thread (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::take-baton baton)
                    (when killed-p
                      (end-this-thread)))
                  :name "baton")))
    (join-thread-quietly thread)
    (holds (eq (clim3-framebuffer::baton-owner baton) thread))
    (holds (session-baton-free-p baton))))

;;; A thread that runs the event loop has the baton while it handles an
;;; event, and not while it waits.
(defproperty session.a-loop-gives-the-baton-while-it-waits
    ((events (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (called 0)
         (had-baton-p t)
         (done (bt:make-semaphore))
         (thread nil))
    (clim3:connect (clim3:wrap) port)
    (setf thread (bt:make-thread
                  (lambda ()
                    (catch 'session-end
                      (clim3:event-loop port)))
                  :name "loop"))
    (unwind-protect
         (dotimes (i events)
           ;; The loop waits, so the baton can be had.
           (holds (clim3-framebuffer::take-baton baton :timeout 5)
                  "A loop that waits keeps the baton.")
           (clim3-ext:post-event
            port (list :call nil
                       (lambda ()
                         (unless (clim3-framebuffer::holds-baton-p baton)
                           (setf had-baton-p nil))
                         (incf called)
                         (bt:signal-semaphore done))))
           (sleep 1/20)
           (holds (= called i) "An event is handled while another thread has the baton.")
           (clim3-framebuffer::give-baton baton)
           (holds (bt:wait-on-semaphore done :timeout 5))
           (holds (= called (1+ i))))
      (clim3-ext:post-event port (list :call nil (lambda () (throw 'session-end nil))))
      (bt:join-thread thread)
      (clim3:destroy-port port))
    (holds had-baton-p)
    (holds (session-baton-free-p baton))))

;;; A thread has given and taken the baton many times alone.  A thread that
;;; then waits for it sleeps between its tries.
(defproperty session.giving-alone-leaves-nothing-behind
    ((gives (gen-integer-in 100 2000)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (tries 0)
        (waiter nil))
    (dotimes (i gives)
      (clim3-framebuffer::take-baton baton)
      (clim3-framebuffer::give-baton baton))
    (clim3-framebuffer::take-baton baton)
    (setf waiter
          (bt:make-thread
           (lambda ()
             (let ((clim3-framebuffer::*transition-hook*
                     (lambda (name)
                       (when (eq name :waiting)
                         (incf tries)))))
               (clim3-framebuffer::take-baton baton)
               (clim3-framebuffer::give-baton baton)))
           :name "baton"))
    (sleep 1/4)
    (clim3-framebuffer::give-baton baton)
    (bt:join-thread waiter)
    (holds (<= 1 tries 20) "A thread that waits for the baton does not sleep.")
    (holds (session-baton-free-p baton))))

;;; A thread is ended while it waits for the baton in order to run the loop.
(defproperty session.a-thread-that-is-ended-while-it-enters-is-no-runner
    ((place (gen-member :entered :waiting)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (thread nil))
    (unwind-protect
         (progn
           (clim3-framebuffer::take-baton baton)
           (setf thread
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-framebuffer::*transition-hook*
                            (lambda (name)
                              (when (eq name place)
                                (end-this-thread)))))
                      (clim3-port:call-as-runner port (constantly nil))))
                  :name "runner"))
           (join-thread-quietly thread)
           (holds (null (clim3-framebuffer::runners port))
                  "A thread that has ended is still in the list of runners."))
      (clim3-framebuffer::give-baton baton)
      (clim3:destroy-port port))))

;;; With one thread, giving the baton and taking it again costs far less
;;; than a hundredth of a millisecond.
(defproperty session.giving-and-taking-costs-little
    ((count (gen-member 200000)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (function (constantly nil))
        (start 0))
    (clim3-framebuffer::take-baton baton)
    (setf start (get-internal-real-time))
    (dotimes (i count)
      (clim3-framebuffer::call-without-baton baton function))
    (let ((seconds (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second count)))
      (format t "~&BATON-COST ~,1f ns for giving and taking~%"
              (* 1d9 seconds))
      (holds (< seconds 1/200000)))
    (clim3-framebuffer::give-baton baton)))

;;; A thread that runs the event loop of a port and has a window there.
(defstruct (session-runner (:constructor %make-session-runner))
  thread
  (zone (clim3:wrap))
  (ready (bt:make-semaphore)))

(defun session-entry (port runner)
  (clim3-framebuffer::find-zone-entry port (session-runner-zone runner)))

(defun make-session-runner (port &key hook (loop-p t) (gate nil)
                                   (debugger nil))
  "Start a thread that connects a window to PORT and runs the event loop
until it is told to end.  If LOOP-P is false, it stops running the loop at
once and waits for GATE."
  (let ((runner (%make-session-runner)))
    (setf (session-runner-thread runner)
          (make-trial-thread
           (lambda ()
             (let ((clim3-port:*several-runners-p* t)
                   (clim3-framebuffer::*transition-hook* hook))
               (clim3-runtime:with-debugger-entry-hook (debugger)
                 (clim3-port:call-as-runner
                  port
                  (lambda ()
                    (clim3:connect (session-runner-zone runner) port)
                    (bt:signal-semaphore (session-runner-ready runner))
                    ;; As an application does, the thread takes its window
                    ;; with it however it ends.
                    (when loop-p
                      (unwind-protect
                           (catch 'session-end
                             ;; A handler can leave the loop for AGAIN.
                             (loop (catch 'again
                                     (return (clim3:event-loop port)))))
                        (clim3:disconnect (session-runner-zone runner) port)))))
                 (unless (null gate)
                   (bt:wait-on-semaphore gate :timeout 20)))))
           :name "session"))
    (bt:wait-on-semaphore (session-runner-ready runner) :timeout 20)
    runner))

(defun post-to-runner (port runner function)
  (clim3-ext:post-event port (list :call (session-entry port runner) function)))

(defun end-session-runner (port runner)
  (if (null (session-entry port runner))
      ;; It has no window any more, so it is told by a record of its own.
      (clim3-port:mailbox-push
       (clim3-ext:event-queue port)
       (list :call nil (lambda () (throw 'session-end nil)))
       :token (session-runner-thread runner))
      (post-to-runner port runner (lambda () (throw 'session-end nil))))
  (join-thread-quietly (session-runner-thread runner) 20))

(defun session-wait-until (function &optional (seconds 10))
  (loop repeat (* seconds 100)
        do (when (funcall function)
             (return t))
           (sleep 1/100)
        finally (return (funcall function))))

;;; Two threads run the loop of a port.  The events of a window are handled
;;; by the thread that it belongs to, each once and in their order.
(defproperty session.an-event-is-handled-by-the-owner-of-its-window
    ((seed (gen-integer-in 0 100000))
     (count (gen-integer-in 1 30)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runners (list (make-session-runner port) (make-session-runner port)))
         (log '()))
    (unwind-protect
         (progn
           (loop with state = seed
                 for i below count
                 do (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
                    (let ((target (if (logbitp 16 state) 1 0))
                          (number i))
                      (post-to-runner
                       port (nth target runners)
                       (lambda ()
                         (push (list number target (bt:current-thread)) log)))))
           (holds (session-wait-until (lambda () (= (length log) count)))
                  "An event was not handled.")
           (sleep 1/20)
           (holds (= (length log) count) "An event was handled twice.")
           (loop for (nil target thread) in log
                 do (holds (eq thread (session-runner-thread (nth target runners)))
                           "An event was handled by a thread that its window ~
                            does not belong to."))
           (dotimes (target 2)
             (let ((numbers (loop for (number other) in (reverse log)
                                  when (= other target)
                                    collect number)))
               (holds (equal numbers (sort (copy-list numbers) #'<))
                      "The events of a window were handled out of order."))))
      (dolist (runner runners)
        (end-session-runner port runner))
      (clim3:destroy-port port))))

;;; A thread does not take its turn for a while, although the earliest
;;; event is for one of its windows.  The other thread does not wait for
;;; it, and no event is lost or handled twice or by the wrong thread.
(defproperty session.a-thread-that-does-not-come-holds-up-nobody
    ((pause-steps (gen-integer-in 0 8))
     (count (gen-integer-in 1 6)))
    (:suite :clim3.properties.session)
  (let* ((pause (* pause-steps 1/40))
         (port (clim3:make-port :test))
         (armed-p nil)
         (pause-end nil)
         (log '())
         (quick (make-session-runner port))
         (slow (make-session-runner
                port
                :hook (lambda (name)
                        (when (and armed-p (eq name :waited))
                          (setf armed-p nil)
                          (sleep pause)
                          (setf pause-end (get-internal-real-time)))))))
    (flet ((post (runner name)
             (post-to-runner
              port runner
              (lambda ()
                (push (list name (bt:current-thread) (get-internal-real-time))
                      log)))))
      (unwind-protect
           (progn
             (setf armed-p t)
             (dotimes (i count)
               (post slow (list :slow i)))
             (dotimes (i count)
               (post quick (list :quick i)))
             (holds (session-wait-until (lambda () (= (length log) (* 2 count))))
                    "An event was not handled.")
             (sleep 1/20)
             (holds (= (length log) (* 2 count)) "An event was handled twice.")
             (loop for ((kind) thread) in log
                   do (holds (eq thread (session-runner-thread
                                         (if (eq kind :slow) slow quick)))
                             "An event was handled by the wrong thread."))
             (dolist (kind '(:slow :quick))
               (holds (equal (loop for ((other number)) in (reverse log)
                                   when (eq other kind)
                                     collect number)
                             (loop for i below count collect i))
                      "The events of a window were handled out of order."))
             (when (>= pause-steps 8)
               (let ((time (third (find :quick log :key #'caar))))
                 (holds (and (not (null pause-end)) (< time pause-end))
                        "The other thread waited for the one that did not ~
                         come."))))
        (end-session-runner port quick)
        (end-session-runner port slow)
        (clim3:destroy-port port)))))

;;; A thread has ended without disconnecting its window.  A thread that
;;; runs the loop disconnects the window, also if it is the only one.
(defproperty session.the-window-of-a-dead-thread-is-disconnected
    ((events (gen-integer-in 0 2))
     (others (gen-integer-in 1 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runners (loop repeat others collect (make-session-runner port)))
         (zone (clim3:wrap))
         (connected (bt:make-semaphore))
         (called 0)
         (dead (bt:make-thread
                (lambda ()
                  (let ((clim3-port:*several-runners-p* t))
                    (clim3-port:call-as-runner
                     port
                     (lambda ()
                       (clim3:connect zone port)
                       (bt:signal-semaphore connected)
                       (end-this-thread)))))
                :name "dead")))
    (unwind-protect
         (progn
           (holds (bt:wait-on-semaphore connected :timeout 20))
           (join-thread-quietly dead)
           (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
             (unless (null entry)
               (dotimes (i events)
                 (clim3-ext:post-event
                  port (list :call entry (lambda () (incf called)))))))
           ;; A thread that is running never takes such a window over,
           ;; also if it is the only one.
           (holds (session-wait-until
                   (lambda ()
                     (null (clim3-framebuffer::find-zone-entry port zone)))
                   5)
                  "The window of a thread that has ended stays.")
           (holds (zerop called)))
      (dolist (runner runners)
        (end-session-runner port runner))
      (clim3:destroy-port port))))

;;; A thread has stopped running the loop and lives on.  Its window is closed
;;; when the user asks for that, and nothing else is done with it.
(defproperty session.a-window-without-a-runner-can-be-closed
    ((calls (gen-integer-in 0 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (gate (bt:make-semaphore))
         (called 0)
         (gone (make-session-runner port :loop-p nil :gate gate)))
    (unwind-protect
         (let ((entry (session-entry port gone)))
           (holds (not (null entry)))
           (holds (session-wait-until
                   (lambda ()
                     (null (assoc (session-runner-thread gone)
                                  (clim3-framebuffer::runners port))))))
           (dotimes (i calls)
             (clim3-ext:post-event
              port (list :call entry (lambda () (incf called)))))
           (clim3-ext:post-event port (list :close entry))
           (holds (session-wait-until (lambda () (null (session-entry port gone))) 5)
                  "A window whose thread does not run the loop can not be ~
                   closed.")
           (holds (zerop called)
                  "A thread handled an event for a window of another."))
      (bt:signal-semaphore gate)
      (join-thread-quietly (session-runner-thread gone))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

(defun count-lines-with (text string)
  (loop with start = 0
        for position = (search text string :start2 start)
        until (null position)
        count t
        do (setf start (1+ position))))

;;; An error brings a thread that runs the loop into the debugger.  In the
;;; code of an application, the other thread goes on while the debugger is
;;; open.  Inside of a critical section it waits, and the debugger says so
;;; once, however often it is entered.
(defproperty session.the-others-go-on-while-a-thread-is-in-the-debugger
    ((critical-p (gen-boolean))
     (again-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (in-debugger (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (seen '())
         (output (make-string-output-stream))
         (hook nil)
         (after :not-run)
         (handled-p nil)
         (again again-p)
         (quick (make-session-runner port))
         (failing
           (make-session-runner
            port
            :debugger
            (lambda (condition outer)
              (declare (ignore outer))
              (push (list (clim3-framebuffer::holds-baton-p baton)
                          (not (null (find-restart 'clim3:give-up-command
                                                   condition))))
                    seen)
              (cond (again
                     (setf again nil)
                     (clim3-runtime:with-debugger-entry-hook (hook)
                       (invoke-debugger condition)))
                    (t
                     (bt:signal-semaphore in-debugger)
                     (bt:wait-on-semaphore gate :timeout 20)
                     (invoke-restart (if critical-p
                                         'clim3:give-up-command
                                         'abort))))))))
    (unwind-protect
         (progn
           (post-to-runner
            port failing
            (lambda ()
              (setf hook (clim3-runtime:debugger-entry-hook))
              (let ((*error-output* output))
                (with-simple-restart (abort "Leave the debugger.")
                  (if critical-p
                      (clim3:with-critical-section
                        (error "An error inside of a critical section."))
                      (error "An error in a command."))))
              (setf after (clim3-framebuffer::holds-baton-p baton))))
           (holds (bt:wait-on-semaphore in-debugger :timeout 20))
           (post-to-runner port quick (lambda () (setf handled-p t)))
           (if critical-p
               (progn
                 (sleep 3/10)
                 (holds (not handled-p)
                        "A thread ran while another was in the debugger ~
                         inside of a critical section."))
               (holds (session-wait-until (lambda () handled-p) 5)
                      "The session is stopped while a thread is in the ~
                       debugger."))
           (bt:signal-semaphore gate)
           (holds (session-wait-until (lambda () (eq after t)) 5)
                  "A thread that has left the debugger does not have the ~
                   baton.")
           (holds (session-wait-until (lambda () handled-p) 5))
           (holds (= (length seen) (if again-p 2 1)))
           (loop for (held-p restart-p) in seen
                 do (holds (eq held-p critical-p))
                    (holds (eq restart-p critical-p)))
           (holds (= (count-lines-with "the whole session is stopped"
                                       (get-output-stream-string output))
                     (if critical-p 1 0))))
      (bt:signal-semaphore gate)
      (end-session-runner port failing)
      (end-session-runner port quick)
      (clim3:destroy-port port))))

;;; A thread that does not run the loop connects a window while a thread
;;; that does is busy.  It waits for its turn.
(defproperty session.a-thread-that-does-not-run-the-loop-waits-for-its-turn
    ((with-baton-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (busy (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (zone (clim3:wrap))
         (done-p nil)
         (other nil))
    (unwind-protect
         (progn
           (post-to-runner port runner
                           (lambda ()
                             (bt:signal-semaphore busy)
                             (bt:wait-on-semaphore gate :timeout 20)))
           (holds (bt:wait-on-semaphore busy :timeout 20))
           (setf other
                 (bt:make-thread
                  (lambda ()
                    (if with-baton-p
                        (clim3:with-baton (port)
                          (setf done-p t))
                        (progn (clim3:connect zone port)
                               (setf done-p t))))
                  :name "other"))
           (sleep 1/5)
           (holds (not done-p)
                  "A thread did something with a port while another had ~
                   its turn.")
           (bt:signal-semaphore gate)
           (holds (session-wait-until (lambda () done-p) 5)))
      (bt:signal-semaphore gate)
      (unless (null other)
        (join-thread-quietly other 20))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; A thread lets go of its turn for something that takes long.  The other
;;; thread runs meanwhile, and waiting for an event there is an error.
(defproperty session.the-others-run-while-the-baton-is-released
    ((waits-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (quick (make-session-runner port))
         (long (make-session-runner port))
         (inside (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (handled-p nil)
         (held-inside :not-run)
         (held-after :not-run)
         (condition nil))
    (unwind-protect
         (progn
           (post-to-runner
            port long
            (lambda ()
              (clim3:with-baton-released (port)
                (setf held-inside (clim3-framebuffer::holds-baton-p baton))
                (when waits-p
                  (setf condition
                        (nth-value 1 (ignore-errors
                                      (clim3:process-events port)))))
                (bt:signal-semaphore inside)
                (bt:wait-on-semaphore gate :timeout 20))
              (setf held-after (clim3-framebuffer::holds-baton-p baton))))
           (holds (bt:wait-on-semaphore inside :timeout 20))
           (post-to-runner port quick (lambda () (setf handled-p t)))
           (holds (session-wait-until (lambda () handled-p) 5)
                  "The others wait although the baton was released.")
           (bt:signal-semaphore gate)
           (holds (session-wait-until (lambda () (eq held-after t)) 5))
           (holds (eq held-inside nil))
           (when waits-p
             (holds (typep condition 'error)
                    "A thread waited for an event without its turn.")))
      (bt:signal-semaphore gate)
      (end-session-runner port long)
      (end-session-runner port quick)
      (clim3:destroy-port port))))

(defun session-works-after-a-kill-p (port quick victim)
  "The thread of VICTIM has ended.  Return true if the thread of QUICK still
handles its events and the window of VICTIM gets disconnected."
  (let ((handled-p nil))
    (join-thread-quietly (session-runner-thread victim) 20)
    (post-to-runner port quick (lambda () (setf handled-p t)))
    (and (session-wait-until (lambda () handled-p) 5)
         (session-wait-until (lambda () (null (session-entry port victim)))
                             5))))

;;; A thread that runs the loop is ended at one of the steps of giving and
;;; taking the baton.  The other thread goes on.
(defproperty session.a-thread-ended-at-a-step-leaves-the-session-working
    ((place (gen-member :before-giving :given :waited :taken))
     (occurrence (gen-integer-in 1 4)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (quick (make-session-runner port))
         (armed-p nil)
         (seen 0)
         (victim (make-session-runner
                  port
                  :hook (lambda (name)
                          (when (and armed-p (eq name place))
                            (incf seen)
                            (when (= seen occurrence)
                              (end-this-thread)))))))
    (unwind-protect
         (progn
           (setf armed-p t)
           (dotimes (i (* 2 occurrence))
             (post-to-runner port victim (constantly nil))
             (post-to-runner port quick (constantly nil))
             (sleep 1/100))
           (holds (session-works-after-a-kill-p port quick victim)
                  "The session does not work after a thread was ended."))
      (end-session-runner port quick)
      (clim3:destroy-port port))))

;;; A thread that runs the loop is ended at some moment while it handles
;;; events.  The other thread goes on, and none of its events is lost.
(defproperty session.a-thread-ended-at-any-time-leaves-the-session-working
    ((seed (gen-integer-in 0 100000000)))
    (:suite :clim3.properties.session)
  (dotimes (round (if (deep-budget-p) 40 2))
    (let* ((port (clim3:make-port :test))
           (quick (make-session-runner port))
           (victim (make-session-runner port))
           (state (+ seed round))
           (handled 0))
      (flet ((next (limit)
               (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
               (mod (ash state -8) limit)))
        (unwind-protect
             (progn
               (dotimes (i 20)
                 (post-to-runner port victim
                                 (lambda () (bt:thread-yield)))
                 (post-to-runner port quick (lambda () (incf handled))))
               (sleep (/ (next 5000) 1000000))
               (kill-thread (session-runner-thread victim))
               (holds (session-works-after-a-kill-p port quick victim)
                      "The session does not work after a thread was ended.")
               (holds (session-wait-until (lambda () (= handled 20)) 5)
                      "An event of the other thread was lost."))
          (end-session-runner port quick)
          (clim3:destroy-port port))))))

;;; A thread has waited without the baton and wants it back while another
;;; thread has it.  It is ended or interrupted there.  Nothing of it runs
;;; before it has the baton again.
(defproperty session.taking-the-baton-back-can-not-be-left
    ((kill-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (released (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (seen :not-run)
         (other (bt:current-thread))
         (thread
           (bt:make-thread
            (lambda ()
              (catch 'session-out
                (clim3-framebuffer::call-with-baton
                 baton
                 (lambda ()
                   (unwind-protect
                        (clim3-framebuffer::call-without-baton
                         baton
                         (lambda ()
                           (bt:signal-semaphore released)
                           (bt:wait-on-semaphore gate :timeout 20)))
                     (setf seen
                           (list (clim3-framebuffer::holds-baton-p baton)
                                 (eq (clim3-framebuffer::baton-owner baton)
                                     other))))))))
            :name "baton")))
    (unwind-protect
         (progn
           (holds (bt:wait-on-semaphore released :timeout 20))
           (holds (clim3-framebuffer::take-baton baton :timeout 5))
           (bt:signal-semaphore gate)
           (sleep 1/10)
           (if kill-p
               (kill-thread thread)
               (bt:interrupt-thread
                thread (lambda () (throw 'session-out nil))))
           (sleep 3/10)
           (holds (eq seen :not-run)
                  "A thread went on without the baton while another had it."))
      (clim3-framebuffer::give-baton baton)
      (join-thread-quietly thread 20))
    (holds (equal seen '(t nil)))
    (holds (session-baton-free-p baton))))

(defun run-in-thread (function &key (seconds 5) (catch-errors-p t))
  "Call FUNCTION in a new thread.  Return its value, or the error that it
signals if CATCH-ERRORS-P is true, or :HANGS if it is not done after SECONDS;
the thread is ended then."
  (let* ((result :hangs)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result
                          (if catch-errors-p
                              (handler-case (funcall function)
                                (error (condition) condition))
                              (funcall function))))
                  :name "session")))
    (join-thread-quietly thread seconds)
    (when (bt:thread-alive-p thread)
      (kill-thread thread)
      (join-thread-quietly thread 20))
    result))

;;; A thread that has the baton because of WITH-BATON must not wait for
;;; an event, and a thread that does not have it can not release it.  Both
;;; are errors and not waits without end.
(defproperty session.a-wrong-use-of-the-baton-is-an-error
    ((use (gen-member :loop-inside :events-inside :released-outside
                      :released-twice)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (result
           (run-in-thread
            (lambda ()
              (ecase use
                (:loop-inside
                 (clim3:with-baton (port)
                   (clim3:event-loop port)))
                (:events-inside
                 (clim3:with-baton (port)
                   (clim3:process-events port :timeout 1/10)))
                (:released-outside
                 (clim3:with-baton-released (port)
                   :done))
                (:released-twice
                 (clim3:with-baton (port)
                   (clim3:with-baton-released (port)
                     (clim3:with-baton-released (port)
                       :done)))))))))
    (unwind-protect
         (progn
           (holds (not (eq result :hangs)) "A thread waits for itself.")
           (holds (typep result 'error))
           (holds (session-baton-free-p (session-baton port))))
      (clim3:destroy-port port))))

;;; A thread handles an event without running the loop, and the handler runs
;;; the loop for a while.  That works, and the baton is free afterwards.
(defproperty session.a-handler-can-run-the-loop
    ((events (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (inner 0)
         (result
           (run-in-thread
            (lambda ()
              (clim3:connect (clim3:wrap) port)
              (clim3-ext:post-event
               port
               (list :call nil
                     (lambda ()
                       (dotimes (i events)
                         (clim3-ext:post-event
                          port (list :call nil (lambda () (incf inner)))))
                       (clim3-ext:post-event
                        port (list :call nil
                                   (lambda () (throw 'session-end nil))))
                       (catch 'session-end
                         (clim3:event-loop port)))))
              (clim3:process-events port :timeout 1)
              :done))))
    (unwind-protect
         (progn
           (holds (eq result :done))
           (holds (= inner events))
           (holds (null (clim3-framebuffer::runners port)))
           (holds (session-baton-free-p (session-baton port))))
      (clim3:destroy-port port))))

;;; A thread that handles events without running the loop enters the
;;; debugger.  It gives the baton as a thread that runs the loop does.
(defproperty session.the-debugger-gives-the-baton-without-a-loop
    ((critical-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (held :not-run)
         (result
           (run-in-thread
            (lambda ()
              (clim3-runtime:with-debugger-entry-hook
                  ((lambda (condition hook)
                     (declare (ignore condition hook))
                     (setf held (clim3-framebuffer::holds-baton-p baton))
                     (invoke-restart 'abort)))
                (let ((*error-output* (make-broadcast-stream)))
                  (clim3:connect (clim3:wrap) port)
                  (clim3-ext:post-event
                   port
                   (list :call nil
                         (lambda ()
                           (with-simple-restart (abort "Leave the debugger.")
                             (if critical-p
                                 (clim3:with-critical-section
                                   (error "An error."))
                                 (error "An error."))))))
                  (clim3:process-events port :timeout 1)
                  :done)))
            :catch-errors-p nil)))
    (unwind-protect
         (progn
           (holds (eq result :done))
           (holds (eq held critical-p)))
      (clim3:destroy-port port))))

;;; A port whose window system sends an event at the first possible moment:
;;; while the window is being made.
(defclass early-port (test-port)
  ((at-realize :initarg :at-realize :reader early-port-at-realize)))

(defmethod clim3-framebuffer:realize-zone-entry :after
    ((port early-port) entry width height)
  (declare (ignore width height))
  (funcall (early-port-at-realize port) entry))

;;; The entry of a window, with its owner, is known before the window can
;;; send anything, so its first event is not lost and goes to its owner.
(defproperty session.the-first-event-of-a-window-is-not-lost
    ((runner-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let ((handler nil)
        (known-p :not-run)
        (owner :not-run)
        (port nil)
        (runner nil))
    (setf port
          (make-instance
           'early-port
           :at-realize
           (lambda (entry)
             (let ((event (list :call entry
                                (lambda ()
                                  (setf handler (bt:current-thread))))))
               (setf known-p
                     (eq (clim3-framebuffer:event-entry port event) entry))
               (setf owner (clim3-framebuffer::owner entry))
               (clim3-ext:post-event port event)))))
    (unwind-protect
         (progn
           (when runner-p
             (setf runner (make-session-runner port)))
           (setf known-p :not-run)
           (clim3:connect (clim3:wrap) port)
           (unless runner-p
             (clim3:process-events port))
           (holds (eq known-p t)
                  "A window can send an event before its entry is known.")
           (holds (session-wait-until (lambda () (not (null handler))) 5)
                  "The first event of a window was lost.")
           (if runner-p
               (progn
                 (holds (eq owner (session-runner-thread runner)))
                 (holds (eq handler (session-runner-thread runner))))
               (holds (eq handler (bt:current-thread)))))
      (unless (null runner)
        (end-session-runner port runner))
      (clim3:destroy-port port))))

;;; A thread has ended and left a window, and two threads run the loop.  One
;;; of them stops before the other has had a turn.  The window is
;;; disconnected, and not adopted by the one that is then alone.
(defproperty session.who-leaves-first-does-not-decide-about-a-dead-window
    ((events (gen-integer-in 0 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (leaving (make-session-runner port))
         (armed-p nil)
         (resume (bt:make-semaphore))
         (staying (make-session-runner
                   port
                   :hook (lambda (name)
                           (when (and armed-p (eq name :waited))
                             (setf armed-p nil)
                             (bt:wait-on-semaphore resume :timeout 20)))))
         (zone (clim3:wrap))
         (connected (bt:make-semaphore))
         (dead nil))
    (unwind-protect
         (progn
           ;; The thread that stays does not take its turn for now.
           (setf armed-p t)
           (post-to-runner port staying (constantly nil))
           (holds (session-wait-until (lambda () (not armed-p)) 5))
           (setf dead
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-port:*several-runners-p* t))
                      (clim3-port:call-as-runner
                       port
                       (lambda ()
                         (clim3:connect zone port)
                         (bt:signal-semaphore connected)
                         (end-this-thread)))))
                  :name "dead"))
           (holds (bt:wait-on-semaphore connected :timeout 20))
           (join-thread-quietly dead)
           (dotimes (i events)
             (post-to-runner port leaving (constantly nil)))
           (end-session-runner port leaving)
           (holds (null (clim3-framebuffer::find-zone-entry port zone))
                  "A window of a thread that has ended is left for the ~
                   thread that stays, which adopts it."))
      (bt:signal-semaphore resume)
      (end-session-runner port staying)
      (clim3:destroy-port port))))

;;; A thread gives the baton and wants it again at once, while two others
;;; wait.  The one that has waited longest gets it first, then the other.
(defproperty session.the-baton-goes-to-the-thread-that-waited-longest
    ((rounds (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (order '())
        (waiters '()))
    (clim3-framebuffer::take-baton baton)
    (unwind-protect
         (dotimes (round rounds)
           (setf order '())
           (setf waiters
                 (loop for name in '(:first :second)
                       collect (let ((name name))
                                 (bt:make-thread
                                  (lambda ()
                                    (clim3-framebuffer::take-baton baton)
                                    (push name order)
                                    (clim3-framebuffer::give-baton baton))
                                  :name "baton"))
                       do (sleep 1/20)))
           (clim3-framebuffer::give-baton baton)
           (clim3-framebuffer::take-baton baton)
           (push :giver order)
           (mapc #'bt:join-thread waiters)
           (holds (equal (reverse order) '(:first :second :giver))
                  "The baton did not go to the thread that had waited ~
                   longest."))
      (clim3-framebuffer::give-baton baton))
    (holds (session-baton-free-p baton))))

;;; The thread that the baton is kept for does not take it, because it has
;;; been stopped or has ended.  The next one gets it after a short time.
(defproperty session.a-baton-that-is-not-taken-goes-to-the-next
    ((how (gen-member :stopped :ended)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (resume (bt:make-semaphore))
        (got nil)
        (first nil)
        (second nil))
    (clim3-framebuffer::take-baton baton)
    (unwind-protect
         (progn
           (setf first
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-framebuffer::*transition-hook*
                            (lambda (name)
                              (when (eq name :waiting)
                                (bt:wait-on-semaphore resume :timeout 20)))))
                      (clim3-framebuffer::take-baton baton)
                      (clim3-framebuffer::give-baton baton)))
                  :name "baton"))
           (sleep 1/20)
           (setf second
                 (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::take-baton baton)
                    (setf got (get-internal-real-time))
                    (clim3-framebuffer::give-baton baton))
                  :name "baton"))
           (sleep 1/20)
           (when (eq how :ended)
             (kill-thread first)
             (join-thread-quietly first))
           (let ((given (get-internal-real-time)))
             (clim3-framebuffer::give-baton baton)
             (holds (session-wait-until (lambda () (not (null got))) 5)
                    "A baton that is kept for a thread that does not take ~
                     it stays there.")
             (holds (< (- got given)
                       (* 3/4 internal-time-units-per-second)))))
      (bt:signal-semaphore resume)
      (join-thread-quietly first 20)
      (unless (null second)
        (join-thread-quietly second 20)))
    (holds (session-baton-free-p baton))))

;;; A thread always has an event of its own waiting.  The other thread gets
;;; its turn all the same.
;;;
;;; The other thread gets its work while the busy one has the baton, and is
;;; held where it stands in the row until the busy one, which has given the
;;; baton, either stands behind it or has taken the baton again.  So which
;;; of the two is first is seen at a place, not found out by a race.
(defproperty session.a-thread-with-endless-work-lets-the-others-run
    ((events (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (quick-runner nil)
         (busy-runner nil)
         (quick nil)
         (busy nil)
         (go-on (bt:make-semaphore))
         (stop-p nil)
         (state :before)
         (overtaken 0)
         (rounds 0)
         (posted 0)
         (last 0)
         (handled 0))
    (labels ((standing-p ()
               (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
                 (not (null (member quick
                                    (clim3-framebuffer::baton-row baton)
                                    :key #'car)))))
             (release ()
               (setf state :released)
               (bt:signal-semaphore go-on))
             (at (name)
               (let ((thread (bt:current-thread)))
                 (cond ((and (eq thread quick)
                             (eq name :waiting)
                             (eq state :posted))
                        (setf state :held)
                        (bt:wait-on-semaphore go-on :timeout 5))
                       ((and (eq thread busy)
                             (eq state :held))
                        (case name
                          (:waiting
                           (release))
                          (:taken
                           (when (standing-p)
                             (incf overtaken))
                           (release)))))))
             (again ()
               (unless stop-p
                 (incf rounds)
                 (sleep 1/1000)
                 (when (and (= rounds 20) (eq state :before))
                   (setf posted rounds)
                   (setf state :posted)
                   (dotimes (i events)
                     (post-to-runner port quick-runner
                                     (lambda ()
                                       (setf last rounds)
                                       (incf handled))))
                   (session-wait-until (lambda () (eq state :held)) 5))
                 (post-to-runner port busy-runner #'again))))
      (unwind-protect
           (progn
             (setf quick-runner (make-session-runner port :hook #'at))
             (setf busy-runner (make-session-runner port :hook #'at))
             (setf quick (session-runner-thread quick-runner))
             (setf busy (session-runner-thread busy-runner))
             (post-to-runner port busy-runner #'again)
             (holds (session-wait-until (lambda () (= handled events)) 10)
                    "A thread whose work never runs out keeps the baton.")
             (holds (eq state :released)
                    "The other thread did not come to stand in the row: ~s."
                    state)
             (holds (zerop overtaken)
                    "A thread whose work never runs out took the baton again ~
                     while the other one stood in the row.")
             (holds (<= (- last posted) 30)
                    "The other thread waited ~d turns of a thread whose work ~
                     never runs out."
                    (- last posted)))
        (setf stop-p t)
        (setf state :over)
        (bt:signal-semaphore go-on)
        (unless (null quick-runner)
          (end-session-runner port quick-runner))
        (unless (null busy-runner)
          (end-session-runner port busy-runner))
        (clim3:destroy-port port)))))

;;; A thread that runs the event loop of a port with a window and a handler
;;; for CLOSE-REQUESTED, which calls DECIDE with the condition.  The loop
;;; is run again when DECIDE throws to AGAIN, as long as the window is
;;; there.  The thread does not take its window with it when it ends.
(defun make-deciding-runner (port decide)
  (let ((runner (%make-session-runner)))
    (setf (session-runner-thread runner)
          (bt:make-thread
           (lambda ()
             (let ((clim3-port:*several-runners-p* t)
                   (zone (session-runner-zone runner)))
               (clim3-port:call-as-runner
                port
                (lambda ()
                  (clim3:connect zone port)
                  (bt:signal-semaphore (session-runner-ready runner))
                  (catch 'session-end
                    (loop until (null (session-entry port runner))
                          do (catch 'again
                               (with-simple-restart (abort "Run the loop again.")
                                 (handler-bind
                                     ((clim3:close-requested decide))
                                   (clim3:event-loop port))))))))))
           :name "decider"))
    (bt:wait-on-semaphore (session-runner-ready runner) :timeout 20)
    runner))

(defun session-mailbox-empty-p (port)
  (zerop (clim3-port:mailbox-count (clim3-ext:event-queue port))))

(defun session-settled-p (port)
  (and (session-mailbox-empty-p port)
       (notany #'clim3-framebuffer::reserved-close
               (clim3-framebuffer:zone-entries port))))

;;; A handler of CLOSE-REQUESTED transfers control.  The window stays, the
;;; request is over and is not put to the thread again; a request that
;;; arrives afterwards is a new one.
(defproperty session.a-close-refused-by-a-transfer-is-asked-once
    ((others (gen-integer-in 0 3))
     (again-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (asked 0)
         (handled 0)
         (runner (make-deciding-runner
                  port (lambda (condition)
                         (declare (ignore condition))
                         (incf asked)
                         (throw 'again nil)))))
    (unwind-protect
         (let ((entry (session-entry port runner)))
           (flet ((ask (expected)
                    (clim3-ext:post-event port (list :close entry))
                    (dotimes (i others)
                      (post-to-runner port runner (lambda () (incf handled))))
                    (holds (session-wait-until (lambda () (= asked expected)) 5)
                           "The thread of a window is not asked whether it ~
                            is to be closed.")
                    (holds (session-wait-until (lambda () (session-settled-p port)) 5)
                           "A request to close that was refused by a ~
                            transfer of control stays.")
                    (sleep 1/10)
                    (holds (= asked expected)
                           "A request to close that was refused by a ~
                            transfer of control is put ~d times."
                           asked)))
             (ask 1)
             (when again-p
               (ask 2))
             (holds (= handled (* others (if again-p 2 1))))
             (holds (eq (session-entry port runner) entry)
                    "The window is closed though its thread refused.")))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; The thread of a window ends in its handler of CLOSE-REQUESTED.  The
;;; request goes with the window, and the others go on.
(defproperty session.a-thread-that-ends-while-it-decides-leaves-nothing
    ((way (gen-member :end :kill)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (other (make-session-runner port))
         (inside (bt:make-semaphore))
         (handled 0)
         (runner (make-deciding-runner
                  port (lambda (condition)
                         (declare (ignore condition))
                         (bt:signal-semaphore inside)
                         (ecase way
                           (:end (end-this-thread))
                           (:kill (sleep 20)))))))
    (unwind-protect
         (let ((entry (session-entry port runner)))
           (clim3-ext:post-event port (list :close entry))
           (holds (bt:wait-on-semaphore inside :timeout 20))
           (when (eq way :kill)
             (kill-thread (session-runner-thread runner)))
           (join-thread-quietly (session-runner-thread runner) 20)
           (holds (session-wait-until
                   (lambda ()
                     (not (member entry (clim3-framebuffer::zone-entries port))))
                   5)
                  "The window of a thread that ended while it decided stays.")
           (holds (session-wait-until (lambda () (session-settled-p port)) 5)
                  "The request to close of a thread that ended stays.")
           (post-to-runner port other (lambda () (incf handled)))
           (holds (session-wait-until (lambda () (= handled 1)) 5)))
      (end-session-runner port other)
      (clim3:destroy-port port))))

;;; A handler of CLOSE-REQUESTED asks its question inside the window that
;;; is to be closed and runs the event loop for the answer.  It gets the
;;; input of that window.  The requests to close it that arrive meanwhile
;;; are part of the one that it decides.
(defproperty session.a-question-in-the-window-to-be-closed-gets-its-input
    ((closes (gen-integer-in 0 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (asked 0)
         (answer nil)
         (inside (bt:make-semaphore))
         (runner (make-deciding-runner
                  port (lambda (condition)
                         (declare (ignore condition))
                         (incf asked)
                         (setf answer nil)
                         (bt:signal-semaphore inside)
                         (loop repeat 100
                               until answer
                               do (clim3:process-events port :timeout 1/10))
                         (invoke-restart 'continue)))))
    (unwind-protect
         (let ((entry (session-entry port runner)))
           (flet ((ask (expected)
                    (clim3-ext:post-event port (list :close entry))
                    (holds (bt:wait-on-semaphore inside :timeout 20))
                    (dotimes (i closes)
                      (clim3-ext:post-event port (list :close entry)))
                    (post-to-runner port runner (lambda () (setf answer t)))
                    (holds (session-wait-until (lambda () answer) 5)
                           "A handler that asks in the window that is to be ~
                            closed gets no input of that window.")
                    (holds (session-wait-until (lambda () (session-settled-p port)) 5)
                           "A request to close that arrived while its ~
                            thread decided stays.")
                    (sleep 1/10)
                    (holds (= asked expected)
                           "The thread was asked ~d times." asked)))
             (ask 1)
             (ask 2)
             (holds (eq (session-entry port runner) entry))))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; While a handler of CLOSE-REQUESTED runs the event loop, the window is
;;; disconnected there, and connected again if AGAIN-P.  When the handler
;;; returns, nothing more is done: a window that is new stays.
(defproperty session.a-window-closed-while-its-thread-decides-is-left-alone
    ((again-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (done nil)
         (inside (bt:make-semaphore))
         (handled 0)
         (runner (make-deciding-runner
                  port (lambda (condition)
                         (declare (ignore condition))
                         (bt:signal-semaphore inside)
                         (loop repeat 100
                               until done
                               do (clim3:process-events port :timeout 1/10))))))
    (unwind-protect
         (let ((entry (session-entry port runner))
               (zone (session-runner-zone runner)))
           (clim3-ext:post-event port (list :close entry))
           (holds (bt:wait-on-semaphore inside :timeout 20))
           (post-to-runner port runner
                           (lambda ()
                             (clim3:disconnect zone port)
                             (when again-p
                               (clim3:connect zone port))
                             (setf done t)))
           (holds (session-wait-until (lambda () done) 5))
           (holds (session-wait-until (lambda () (session-settled-p port)) 5))
           (sleep 1/10)
           (holds (not (member entry (clim3-framebuffer::zone-entries port))))
           (cond (again-p
                  (holds (not (null (session-entry port runner)))
                         "A window that was connected while its thread ~
                          decided about the one before is closed.")
                  (post-to-runner port runner (lambda () (incf handled)))
                  (holds (session-wait-until (lambda () (= handled 1)) 5)))
                 (t
                  (holds (null (session-entry port runner))))))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; A timer of a zone is due while the thread of its window is busy, so
;;; another thread puts it into the mailbox for that thread.  Then the
;;; window is disconnected, and connected again if AGAIN-P.  The timer is
;;; not noted as waiting in the mailbox any more.
(defproperty session.a-timer-whose-window-is-closed-waits-no-longer
    ((again-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (other (make-session-runner port))
         (runner (make-session-runner port))
         (zone (session-runner-zone runner))
         (state nil))
    (unwind-protect
         (progn
           (post-to-runner
            port runner
            (lambda ()
              (let ((timer (clim3:schedule zone 1/20 :port port)))
                (clim3-port:call-releasing-baton
                 port
                 (lambda ()
                   (session-wait-until
                    (lambda ()
                      (clim3-port:timer-listed-p timer))
                    5)))
                (let ((waiting-p (clim3-port:timer-listed-p timer)))
                  (clim3:disconnect zone port)
                  (when again-p
                    (clim3:connect zone port))
                  (setf state
                        (list waiting-p
                              (clim3-port:timer-listed-p timer)))))))
           (holds (session-wait-until (lambda () (not (null state))) 10))
           (holds (first state)
                  "The timer was not put into the mailbox for its thread.")
           (holds (null (second state))
                  "A timer whose event left the mailbox with its window ~
                   still counts as waiting there."))
      (end-session-runner port runner)
      (end-session-runner port other)
      (clim3:destroy-port port))))

;;; The log of what becomes of the records of a port, if one is kept, and
;;; the record that the current thread is handling: see CALL-WITH-RECORD-LOG.
(defvar *record-log* nil)

(defvar *handled-record* nil)

;;; A zone and an object that call a function with the tag of each event of
;;; their timers.  Each call is noted in the log, with the client.
(defclass session-timer-zone (clim3:opaque)
  ((%function :initarg :function :reader timer-function)))

(defclass session-timer-client ()
  ((%function :initarg :function :reader timer-function)))

(defmethod clim3:handle-event ((zone session-timer-zone) (event clim3:timer-event))
  (note-callback zone)
  (funcall (timer-function zone) (clim3:event-tag event)))

(defmethod clim3:handle-event ((client session-timer-client) (event clim3:timer-event))
  (note-callback client)
  (funcall (timer-function client) (clim3:event-tag event)))

(defun make-session-timer-zone (function)
  (make-instance 'session-timer-zone
    :color (aref *zone-colors* 0) :function function))

(defun call-in-runner (port runner function)
  "Have RUNNER call FUNCTION in its event loop, and return its value, or
:LATE if that takes too long."
  (let ((result nil)
        (done-p nil))
    (post-to-runner port runner
                    (lambda ()
                      (setf result (funcall function)
                            done-p t)))
    (if (session-wait-until (lambda () done-p) 10)
        result
        :late)))

(defun session-firings (port timer)
  "The number of events of TIMER in the mailbox of PORT."
  (let ((mailbox (clim3-ext:event-queue port)))
    (clim3-port:with-mailbox-locked (mailbox)
      (count-if (lambda (record)
                  (and (not (null record))
                       (eq (first (car record)) :timer)
                       (eq (third (car record)) timer)))
                (clim3-port::mailbox-events mailbox)))))

;;; The event of a timer stands in the mailbox where it was put when the
;;; timer was due: behind the events that were there, before later ones.
(defproperty session.a-timer-waits-its-turn-in-the-list
    ((before (gen-integer-in 0 3))
     (after (gen-integer-in 0 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (noted '())
         (zone (make-session-timer-zone (lambda (tag) (push tag noted)))))
    (unwind-protect
         (progn
           (holds (not (eq :late
                           (call-in-runner
                            port runner
                            (lambda ()
                              (setf (clim3:children (session-runner-zone runner))
                                    zone)
                              (dotimes (i before)
                                (let ((i i))
                                  (post-to-runner
                                   port runner
                                   (lambda () (push (list :before i) noted)))))
                              (clim3:schedule zone 0 :tag :timer :port port)
                              (clim3-framebuffer::fire-due-timers port)
                              (dotimes (i after)
                                (let ((i i))
                                  (post-to-runner
                                   port runner
                                   (lambda () (push (list :after i) noted))))))))))
           (holds (session-wait-until
                   (lambda () (= (length noted) (+ before after 1)))
                   5))
           (holds (equal (reverse noted)
                         (append (loop for i below before collect (list :before i))
                                 (list :timer)
                                 (loop for i below after collect (list :after i))))))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; A timer that repeats is due again while the handler of its event runs.
;;; Its next event is in the mailbox, once, however often the timer is due
;;; meanwhile, and whether the handler returns or is left.  Afterwards the
;;; timer goes on.
(defproperty session.a-timer-that-is-due-again-waits-once
    ((leave-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (timer nil)
         (handled 0)
         (counts '())
         (zone (make-session-timer-zone
                (lambda (tag)
                  (declare (ignore tag))
                  (when (= (incf handled) 1)
                    (dotimes (i 2)
                      (sleep 3/100)
                      (clim3-framebuffer::fire-due-timers port)
                      (push (session-firings port timer) counts))
                    (when leave-p
                      (throw 'again nil)))))))
    (unwind-protect
         (progn
           (holds (not (eq :late
                           (call-in-runner
                            port runner
                            (lambda ()
                              (setf (clim3:children (session-runner-zone runner))
                                    zone)
                              (setf timer (clim3:schedule zone 0 :repeat 1/100
                                                                 :port port)))))))
           (holds (session-wait-until (lambda () (= (length counts) 2)) 5))
           (holds (equal counts '(1 1))
                  "A timer that was due while its handler ran has ~s events ~
                   in the mailbox."
                  counts)
           (holds (session-wait-until (lambda () (>= handled 4)) 5)
                  "A timer that repeats gives no more events.")
           (clim3:cancel timer))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; The zone of a timer goes to the window of another thread, or to no
;;; window, after the timer was due and before its event is handled.  The
;;; event goes with the zone, at its place in the mailbox, or the timer is
;;; cancelled.
(defproperty session.a-timer-follows-its-zone
    ((connected-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (first (make-session-runner port))
         (second (make-session-runner port))
         (noted '())
         (timer nil)
         (zone (make-session-timer-zone
                (lambda (tag)
                  (push (list tag (bt:current-thread)) noted)))))
    (flet ((note (tag)
             (lambda () (push (list tag (bt:current-thread)) noted))))
      (unwind-protect
           (progn
             (holds (not (eq :late
                             (call-in-runner
                              port first
                              (lambda ()
                                (setf (clim3:children (session-runner-zone first))
                                      zone)
                                (post-to-runner port second (note :before))
                                (setf timer (clim3:schedule zone 0 :tag :timer
                                                                   :port port))
                                (clim3-framebuffer::fire-due-timers port)
                                (post-to-runner port second (note :after))
                                (setf (clim3:children (session-runner-zone first))
                                      nil)
                                (when connected-p
                                  (setf (clim3:children (session-runner-zone second))
                                        zone)))))))
             (holds (session-wait-until
                     (lambda () (= (length noted) (if connected-p 3 2)))
                     5))
             (sleep 1/10)
             (let ((thread (session-runner-thread second)))
               (holds (equal (reverse noted)
                             (if connected-p
                                 (list (list :before thread) (list :timer thread)
                                       (list :after thread))
                                 (list (list :before thread) (list :after thread))))))
             (holds (zerop (session-firings port timer)))
             (unless connected-p
               (holds (clim3-port:timer-cancelled-p timer))))
        (end-session-runner port first)
        (end-session-runner port second)
        (clim3:destroy-port port)))))

;;; A timer that is cancelled while its event is in the mailbox gives no
;;; event, and that one is out of the mailbox at once.
(defproperty session.a-cancelled-timer-leaves-no-event
    ((repeat-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (handled 0)
         (zone (make-session-timer-zone
                (lambda (tag)
                  (declare (ignore tag))
                  (incf handled)))))
    (unwind-protect
         (progn
           (holds (equal '(1 t 0 nil)
                         (call-in-runner
                          port runner
                          (lambda ()
                            (setf (clim3:children (session-runner-zone runner))
                                  zone)
                            (let ((timer (clim3:schedule
                                          zone 0 :repeat (if repeat-p 1/100 nil)
                                                 :port port)))
                              (clim3-framebuffer::fire-due-timers port)
                              (let ((before (list (session-firings port timer)
                                                  (clim3-port:timer-listed-p timer))))
                                (clim3:cancel timer)
                                (append before
                                        (list (session-firings port timer)
                                              (clim3-port:timer-listed-p timer)))))))))
           (sleep 1/10)
           (holds (zerop handled)))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; A timer whose client is not a zone is for the thread that set it.  Its
;;; event waits for that thread, which handles it when it handles events,
;;; and no other thread does.  If the thread ends, the event is dropped.
(defproperty session.a-timer-without-a-window-waits-for-its-thread
    ((ends-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (noted '())
         (client (make-instance 'session-timer-client
                   :function (lambda (tag)
                               (declare (ignore tag))
                               (push (bt:current-thread) noted))))
         (timer nil)
         (gate (bt:make-semaphore))
         (setter (bt:make-thread
                  (lambda ()
                    (let ((clim3-port:*several-runners-p* t))
                      (setf timer (clim3:schedule client 0 :port port))
                      (bt:wait-on-semaphore gate :timeout 20)
                      (unless ends-p
                        (loop repeat 100
                              until (not (null noted))
                              do (clim3:process-events port :timeout 1/100)))))
                  :name "session timer")))
    (unwind-protect
         (progn
           (holds (session-wait-until
                   (lambda ()
                     (and (not (null timer)) (clim3-port:timer-listed-p timer)))
                   5)
                  "The timer gave no event.")
           (sleep 2/10)
           (holds (null noted)
                  "A timer for no window was handled by a thread that did ~
                   not set it.")
           (bt:signal-semaphore gate)
           (join-thread-quietly setter 10)
           (holds (not (bt:thread-alive-p setter)))
           (holds (session-wait-until
                   (lambda ()
                     (call-in-runner port runner (constantly nil))
                     (not (clim3-port:timer-listed-p timer)))
                   5)
                  "The event of a timer whose thread has ended stays.")
           (sleep 1/10)
           (if ends-p
               (holds (null noted))
               (holds (equal noted (list setter)))))
      (bt:signal-semaphore gate)
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; A timer whose event waits for a thread that lives and does not run the
;;; event loop is reported, once.
(defproperty session.a-timer-that-nobody-handles-is-reported
    ((turns (gen-integer-in 3 10)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (client (make-instance 'session-timer-client :function #'identity))
         (timer nil)
         (reports '())
         (gate (bt:make-semaphore))
         (setter (bt:make-thread
                  (lambda ()
                    (setf timer (clim3:schedule client 0 :port port))
                    (bt:wait-on-semaphore gate :timeout 20))
                  :name "session timer"))
         (seconds clim3-framebuffer::*timer-report-seconds*))
    (call-recording
     'clim3-framebuffer::report-waiting-timer
     (lambda (original waiting seconds)
       (push (with-output-to-string (*error-output*)
               (funcall original waiting seconds))
             reports))
     (lambda ()
       (unwind-protect
            (progn
              (setf clim3-framebuffer::*timer-report-seconds* 1/10)
              (holds (session-wait-until
                      (lambda ()
                        (call-in-runner port runner (constantly nil))
                        (not (null reports)))
                      5)
                     "Nothing is said about a timer that nobody handles.")
              (dotimes (i turns)
                (call-in-runner port runner (constantly nil))
                (sleep 1/50))
              (holds (= (length reports) 1))
              (holds (search "does not run the event loop" (first reports)))
              (holds (not (clim3-port:timer-cancelled-p timer))))
         (setf clim3-framebuffer::*timer-report-seconds* seconds)
         (bt:signal-semaphore gate)
         (join-thread-quietly setter 10)
         (end-session-runner port runner)
         (clim3:destroy-port port))))))

;;; A thread that has a window and a timer for no window, far ahead, ends
;;; and leaves both.  The thread that disconnects the window also cancels
;;; the timer.
(defproperty session.the-timers-of-a-thread-that-ended-are-gone
    ((hours (gen-integer-in 1 5)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (zone (clim3:wrap))
         (client (make-instance 'session-timer-client :function #'identity))
         (timer nil)
         (other nil)
         (ready (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (application
           (bt:make-thread
            (lambda ()
              (let ((clim3-port:*several-runners-p* t))
                ;; Set before the thread runs, so only its end takes it away.
                (setf timer (clim3:schedule client (* hours 3600) :port port))
                (clim3-port:call-as-runner
                 port
                 (lambda ()
                   (clim3:connect zone port)
                   (bt:signal-semaphore ready)
                   (bt:wait-on-semaphore gate :timeout 20)))))
            :name "session application")))
    (unwind-protect
         (progn
           (holds (bt:wait-on-semaphore ready :timeout 20))
           (setf other (clim3:schedule client 3600 :port port))
           (bt:signal-semaphore gate)
           (join-thread-quietly application 10)
           (holds (session-wait-until
                   (lambda ()
                     (call-in-runner port runner (constantly nil))
                     (null (clim3-framebuffer::find-zone-entry port zone)))
                   10)
                  "The window of a thread that has ended stays.")
           (holds (session-wait-until
                   (lambda () (clim3-port:timer-cancelled-p timer))
                   5)
                  "The timer of a thread that has ended stays.")
           (let ((mailbox (clim3-ext:event-queue port)))
             (holds (equal (clim3-port:with-mailbox-locked (mailbox)
                             (copy-list (clim3-port:mailbox-timers mailbox)))
                           (list other))
                    "A timer of a thread that lives is gone too.")))
      (bt:signal-semaphore gate)
      (unless (null other)
        (clim3:cancel other))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; What tests record about locks: which locks of the library a thread has
;;; when it takes another, and when it gives the baton.
(defun call-recording-locks (function)
  "Call FUNCTION with a function that returns the violations so far: a lock
of the library taken while another is held."
  (let ((held (clim3-runtime:make-shared-table #'eq))
        (violations '()))
    (unwind-protect
         (progn
           (setf clim3-ext:*lock-observer*
                 (lambda (action name)
                   (let ((thread (bt:current-thread)))
                     (ecase action
                       (:take
                        (unless (null (gethash thread held))
                          (push (list name (gethash thread held)) violations))
                        (push name (gethash thread held)))
                       (:release
                        (pop (gethash thread held)))))))
           (funcall function
                    (lambda () violations)
                    (lambda () (gethash (bt:current-thread) held))))
      (setf clim3-ext:*lock-observer* nil))))

;;; No lock of the library is taken while another is held, and the baton is
;;; not given while one is held.
(defproperty session.the-locks-of-the-library-are-leaves
    ((events (gen-integer-in 1 5)))
    (:suite :clim3.properties.session)
  (call-recording-locks
   (lambda (violations held)
     (let* ((port (clim3:make-port :test))
            (given-with-lock '())
            (hook (lambda (name)
                    (when (and (eq name :before-giving)
                               (not (null (funcall held))))
                      (push (funcall held) given-with-lock))))
            (first (make-session-runner port :hook hook))
            (second (make-session-runner port :hook hook))
            (handled 0)
            (zone (clim3:wrap)))
       (unwind-protect
            (progn
              (dotimes (i events)
                (post-to-runner
                 port (if (evenp i) first second)
                 (lambda ()
                   (clim3:find-application 'clim3:standard-application)
                   (incf handled))))
              ;; A thread that does not run the loop connects a window while
              ;; two do; the window goes to the thread of its application.
              (let ((clim3:*application* nil))
                (ignore-errors (clim3:connect zone port)))
              (holds (session-wait-until (lambda () (= handled events)) 5))
              (holds (null (funcall violations))
                     "A lock of the library was taken while another was ~
                      held: ~s" (funcall violations))
              (holds (null given-with-lock)
                     "The baton was given with a lock of the library held."))
         (end-session-runner port first)
         (end-session-runner port second)
         (clim3:destroy-port port))))))

;;; A thread does not disconnect the window of another that runs the loop.
;;; The error has a restart that leaves it to the owner.
(defproperty session.a-window-is-disconnected-by-its-owner
    ((runner-p (gen-boolean))
     (continue-p (gen-boolean))
     (held (gen-member nil :after-the-return :before-the-note)))
    (:suite :clim3.properties.session)
  ;; Only a thread that leaves it to the owner and does not run the loop
  ;; can be held until the owner is done, and the owner where its window
  ;; is out of the list and the disconnection is not noted yet.
  (when (and held (or runner-p (not continue-p)))
    (discard))
  (let* ((port (clim3:make-port :test))
         (owner (make-session-runner port))
         (other (if runner-p (make-session-runner port) nil))
         (zone (session-runner-zone owner))
         (disconnector nil)
         (left-p nil)
         (done-p t)
         (reached (bt:make-semaphore))
         (go-on (bt:make-semaphore))
         (result :not-run))
    (flet ((note (original disconnected from)
             (when (eq disconnected zone)
               (setf disconnector (bt:current-thread)))
             (funcall original disconnected from))
           (hold (original entry)
             (when (and (eq held :before-the-note)
                        (eq (clim3-framebuffer:zone entry) zone)
                        (eq (bt:current-thread) (session-runner-thread owner)))
               (bt:signal-semaphore reached)
               (bt:wait-on-semaphore go-on :timeout 10))
             (funcall original entry))
           (noted-p ()
             (not (null disconnector)))
           (try ()
             (setf result
                   (handler-case
                       (handler-bind
                           ((error (lambda (condition)
                                     (when continue-p
                                       (setf left-p t)
                                       (continue condition)))))
                         (clim3:disconnect zone port)
                         (when (eq held :after-the-return)
                           (setf done-p
                                 (session-wait-until
                                  (lambda () (not (null disconnector)))
                                  5)))
                         (if left-p :left-to-the-owner :disconnected))
                     (error () :refused)))))
      (unwind-protect
           (progn
             (call-recording
              'clim3-framebuffer::leave-every-zone #'hold
              (lambda ()
                (call-recording
                 'clim3-ext:note-disconnected #'note
                 (lambda ()
                   (if runner-p
                       (post-to-runner port other #'try)
                       (try))
                   (holds (session-wait-until
                           (lambda () (not (eq result :not-run))) 5))
                   (when (eq held :before-the-note)
                     (holds (bt:wait-on-semaphore reached :timeout 5)
                            "The owner did not begin to disconnect its ~
                             window.")
                     (holds (null (session-entry port owner)))
                     (holds (not (noted-p)))
                     (bt:signal-semaphore go-on))
                   (when continue-p
                     (holds (session-wait-until
                             #'noted-p
                             5)
                            "The owner did not disconnect its window."))))))
             (cond (continue-p
                    (holds done-p
                           "The owner did not disconnect its window in time.")
                    (holds (eq result :left-to-the-owner)
                           "A thread disconnected a window of another: ~s ~
                            did it."
                           disconnector)
                    (holds (eq disconnector (session-runner-thread owner))))
                   (t
                    (holds (eq result :refused)
                           "A thread disconnected a window of another.")
                    (holds (not (null (session-entry port owner)))))))
        (unless (null other)
          (end-session-runner port other))
        (end-session-runner port owner)
        (clim3:destroy-port port)))))

(defun call-recording (name function body)
  "Call BODY while each call of the function NAME is given to FUNCTION, which
gets the original function and the arguments."
  (unwind-protect
       (progn
         (wrap-function name 'session-recording function)
         (funcall body))
    (unwrap-function name 'session-recording)))

;;; A window is updated, and its timers are handled, by the thread that it
;;; belongs to, also when another thread has connected it or set the timer.
(defproperty session.a-window-is-updated-by-its-owner
    ((timers (gen-integer-in 1 6)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (owner (make-session-runner port))
         (other (make-session-runner port))
         (zone (clim3:wrap))
         (strangers '())
         (updates 0)
         (delivered '()))
    (call-recording
     'clim3-framebuffer::update-entry
     (lambda (original entry &rest arguments)
       (let ((thread (clim3-framebuffer::owner entry)))
         (cond ((or (null thread) (eq thread (bt:current-thread)))
                (when (eq (clim3-framebuffer::zone entry) zone)
                  (incf updates)))
               (t
                (push (list :update (bt:current-thread) thread) strangers))))
       (apply original entry arguments))
     (lambda ()
       (call-recording
        'clim3-framebuffer::deliver-timer
        (lambda (original port timer)
          (declare (ignore original port))
          (when (eq (clim3-port:client timer) zone)
            (push (bt:current-thread) delivered)))
        (lambda ()
          (unwind-protect
               (progn
                 ;; The window goes to the thread of its application.
                 (let ((clim3-port:*application-thread-function*
                         (lambda () (session-runner-thread owner))))
                   (clim3:connect zone port))
                 (holds (eq (window-owner port zone)
                            (session-runner-thread owner)))
                 (holds (session-wait-until (lambda () (plusp updates)) 5)
                        "A window that another thread has connected is ~
                         not updated by its owner.")
                 (dotimes (i timers)
                   (clim3:schedule zone (/ (1+ i) 100) :port port)
                   ;; The other thread has something to do meanwhile.
                   (post-to-runner port other (constantly nil)))
                 (holds (session-wait-until
                         (lambda () (= (length delivered) timers))
                         5)
                        "A timer was not handled.")
                 (holds (every (lambda (thread)
                                 (eq thread (session-runner-thread owner)))
                               delivered)
                        "A timer was handled by a thread that its window ~
                         does not belong to.")
                 (holds (null strangers)
                        "A window was updated by a thread that it does not ~
                         belong to: ~s" strangers))
            (end-session-runner port other)
            (end-session-runner port owner)
            (clim3:destroy-port port))))))))

;;; Inside of a critical section a thread keeps the baton also where it
;;; would give it otherwise.
(defproperty session.the-baton-is-kept-in-a-critical-section
    ((critical-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (held :not-run))
    (clim3-framebuffer::take-baton baton)
    (flet ((look ()
             (clim3-framebuffer::call-without-baton
              baton
              (lambda ()
                (setf held (clim3-framebuffer::holds-baton-p baton))))))
      (if critical-p
          (clim3:with-critical-section (look))
          (look)))
    (holds (eq held critical-p))
    (clim3-framebuffer::give-baton baton)))

;;; A model of who handles what.  Threads start to run the loop, leave it,
;;; and are ended; windows are connected; calls are posted for windows and
;;; for threads.  The model says for each window and each thread which calls
;;; are handled, in which order, and by which thread.
;;;
;;; Operations are (:enter 0), and (:leave N), (:kill N), (:post N),
;;; (:tell N) and (:connect N), where N chooses among the threads or the
;;; windows that there are.  Before a thread starts or stops, everything that
;;; was posted has been handled, so the model has no races of its own; the
;;; calls between are handled by several threads at once.

(defun session-operation-p (operation)
  (and (consp operation)
       (member (first operation)
               '(:enter :leave :kill :post :tell :connect))
       (integerp (second operation))
       (null (cddr operation))))

(define-generator gen-session-operation () #'session-operation-p
  (frequency (2 (tuple :enter (gen-integer-in 0 0)))
             (1 (tuple :leave (gen-integer-in 0 5)))
             (1 (tuple :kill (gen-integer-in 0 5)))
             (6 (tuple :post (gen-integer-in 0 5)))
             (3 (tuple :tell (gen-integer-in 0 5)))
             (1 (tuple :connect (gen-integer-in 0 5)))))

(defstruct script-runner
  thread
  (zone (clim3:wrap))
  ;; The calls for the thread itself that it is expected to handle.
  (told '()))

(defstruct script-window
  zone
  ;; A MODEL-RUNNER, or NIL if the thread has ended and nobody runs the loop.
  owner
  (gone-p nil)
  ;; What is expected to be handled, as (id . thread), and what waits for a
  ;; thread that adopts the window.
  (expected '())
  (pending '()))

(defstruct script-state
  port
  (live '())
  (windows '())
  (next-id 0)
  (lock (bt:make-lock "script"))
  ;; What was handled: for each zone a list of (id . thread), for each
  ;; thread a list of ids, the newest first.
  (handled (make-hash-table :test #'eq))
  (strangers '()))

(defun script-record (model key value)
  (bt:with-lock-held ((script-state-lock model))
    (push value (gethash key (script-state-handled model)))))

(defun script-handled (model key)
  (bt:with-lock-held ((script-state-lock model))
    (reverse (gethash key (script-state-handled model)))))

(defun script-entry (model zone)
  (clim3-framebuffer::find-zone-entry (script-state-port model) zone))

(defun script-tell (model runner function)
  (clim3-port:mailbox-push
   (clim3-ext:event-queue (script-state-port model))
   (list :call nil function)
   :token (script-runner-thread runner)))

(defun script-quiet-p (model)
  (and (every (lambda (window)
                (= (length (script-handled model (script-window-zone window)))
                   (length (script-window-expected window))))
              (script-state-windows model))
       (every (lambda (runner)
                (= (length (script-handled model (script-runner-thread runner)))
                   (length (script-runner-told runner))))
              (script-state-live model))))

(defun script-settle (model)
  (holds (session-wait-until (lambda () (script-quiet-p model)) 5)
         "Something that was posted is not handled."))

;;; Return true if the windows of the port are those of the model, with
;;; their owners.
(defun script-windows-match-p (model)
  (every (lambda (window)
           (let ((entry (script-entry model (script-window-zone window)))
                 (owner (script-window-owner window)))
             (cond ((script-window-gone-p window) (null entry))
                   ((null entry) nil)
                   ((null owner)
                    (not (bt:thread-alive-p
                          (clim3-framebuffer::owner entry))))
                   (t (eq (clim3-framebuffer::owner entry)
                          (script-runner-thread owner))))))
         (script-state-windows model)))

(defun script-add-window (model zone runner)
  (setf (script-state-windows model)
        (append (script-state-windows model)
                (list (make-script-window :zone zone :owner runner)))))

(defun script-enter (model)
  (let ((port (script-state-port model))
        (runner (make-script-runner))
        (ready (bt:make-semaphore))
        (alone-p (null (script-state-live model))))
    (setf (script-runner-thread runner)
          (bt:make-thread
           (lambda ()
             (handler-case
                 (let ((clim3-port:*several-runners-p* t))
                   (clim3-port:call-as-runner
                    port
                    (lambda ()
                      (clim3:connect (script-runner-zone runner) port)
                      (bt:signal-semaphore ready)
                      (catch 'script-end
                        (clim3:event-loop port)))))
               (error () nil)))
           :name "script"))
    (holds (bt:wait-on-semaphore ready :timeout 20))
    ;; A thread that is alone with the port adopts what is there.
    (when alone-p
      (dolist (window (script-state-windows model))
        (unless (script-window-gone-p window)
          (setf (script-window-owner window) runner)
          (setf (script-window-expected window)
                (append (script-window-expected window)
                        (loop for id in (script-window-pending window)
                              collect (cons id (script-runner-thread runner)))))
          (setf (script-window-pending window) '()))))
    (script-add-window model (script-runner-zone runner) runner)
    (push runner (script-state-live model))))

;;; RUNNER has stopped.  If others run, the windows that it leaves are
;;; disconnected; with nobody they stay until a thread enters.
(defun script-orphan (model runner)
  (setf (script-state-live model)
        (remove runner (script-state-live model)))
  (let ((others (script-state-live model)))
    (dolist (window (script-state-windows model))
      (when (and (eq (script-window-owner window) runner)
                 (not (script-window-gone-p window)))
        (if (null others)
            (setf (script-window-owner window) nil)
            (setf (script-window-gone-p window) t))))
    (unless (null others)
      (clim3:call-in-event-loop (script-state-port model) (constantly nil)))
    (holds (session-wait-until (lambda () (script-windows-match-p model)) 5)
           "The windows of a thread that stopped are not where they belong.")))

(defun script-leave (model runner)
  (let ((port (script-state-port model))
        (zone (script-runner-zone runner)))
    (script-tell model runner
                (lambda ()
                  (clim3:disconnect zone port)
                  (throw 'script-end nil)))
    (join-thread-quietly (script-runner-thread runner) 20)
    (holds (not (bt:thread-alive-p (script-runner-thread runner))))
    (dolist (window (script-state-windows model))
      (when (eq (script-window-zone window) zone)
        (setf (script-window-gone-p window) t)))
    (script-orphan model runner)))

(defun script-kill (model runner)
  (kill-thread (script-runner-thread runner))
  (join-thread-quietly (script-runner-thread runner) 20)
  (script-orphan model runner))

(defun script-post (model window)
  (let* ((id (incf (script-state-next-id model)))
         (zone (script-window-zone window))
         (entry (script-entry model zone))
         (owner (script-window-owner window)))
    (if (null owner)
        (setf (script-window-pending window)
              (append (script-window-pending window) (list id)))
        (setf (script-window-expected window)
              (append (script-window-expected window)
                      (list (cons id (script-runner-thread owner))))))
    (clim3-ext:post-event
     (script-state-port model)
     (list :call entry
           (lambda ()
             (let ((thread (bt:current-thread)))
               (unless (eq (clim3-framebuffer::owner entry) thread)
                 (bt:with-lock-held ((script-state-lock model))
                   (push id (script-state-strangers model))))
               (script-record model zone (cons id thread))))))))

(defun script-tell-id (model runner)
  (let ((id (incf (script-state-next-id model))))
    (setf (script-runner-told runner)
          (append (script-runner-told runner) (list id)))
    (script-tell model runner
                (lambda ()
                  (script-record model (bt:current-thread) id)))))

(defun script-connect (model runner)
  (let ((zone (clim3:wrap))
        (port (script-state-port model)))
    (script-tell model runner (lambda () (clim3:connect zone port)))
    (holds (session-wait-until
            (lambda () (not (null (script-entry model zone)))) 5))
    (script-add-window model zone runner)))

(defun script-choose (list index)
  (if (null list) nil (nth (mod index (length list)) list)))

(defun script-operate (model operation)
  (destructuring-bind (kind index) operation
    (let ((runner (script-choose (reverse (script-state-live model)) index))
          (window (script-choose (remove-if #'script-window-gone-p
                                           (script-state-windows model))
                                index)))
      (ecase kind
        (:enter
         (when (< (length (script-state-live model)) 4)
           (script-settle model)
           (script-enter model)))
        (:leave
         (unless (null runner)
           (script-settle model)
           (script-leave model runner)))
        (:kill
         (unless (null runner)
           (script-settle model)
           (script-kill model runner)))
        (:post
         (unless (null window)
           (script-post model window)))
        (:tell
         (unless (null runner)
           (script-tell-id model runner)))
        (:connect
         (unless (null runner)
           (script-connect model runner)))))))

(defproperty session.matches-a-model
    ((operations (list (gen-session-operation))))
    (:suite :clim3.properties.session :max-size 16)
  (let* ((port (clim3:make-port :test))
         (model (make-script-state :port port)))
    (unwind-protect
         (progn
           (dolist (operation operations)
             (script-operate model operation))
           (script-settle model)
           (dolist (window (script-state-windows model))
             (holds (equal (script-handled model (script-window-zone window))
                           (script-window-expected window))
                    "A window did not get its calls, each once, in order, ~
                     in the thread that it belongs to."))
           (dolist (runner (script-state-live model))
             (holds (equal (script-handled model (script-runner-thread runner))
                           (script-runner-told runner))
                    "A thread did not get its calls, each once, in order."))
           (holds (null (script-state-strangers model))
                  "A call for a window ran in a thread that the window does ~
                   not belong to."))
      (dolist (runner (script-state-live model))
        (script-tell model runner (lambda () (throw 'script-end nil))))
      (dolist (runner (script-state-live model))
        (let ((thread (script-runner-thread runner)))
          (join-thread-quietly thread 5)
          (when (bt:thread-alive-p thread)
            (kill-thread thread)
            (join-thread-quietly thread 5))))
      (clim3:destroy-port port))))

;;; A thread leaves at one of the places between two transitions, in one of
;;; three ways: it is ended, it throws to a caller that lives on, or it
;;; signals something that is continued.  Another thread runs the loop and
;;; sleeps, and calls for both are under way.  Afterwards the thread that
;;; sleeps gets everything that is its own without anybody's help, the
;;; baton is free, nobody is listed as running who is not, and each window
;;; has its owner or is gone.

(define-condition leave-probe (error) ())

(defun leave-at-place (way)
  (ecase way
    (:kill (end-this-thread))
    (:throw (throw 'left nil))
    (:continue
     (with-simple-restart (continue "Go on.")
       (error 'leave-probe)))))

(defproperty session.every-transition-can-be-left
    ((place (apply #'gen-member clim3-framebuffer::*transition-places*))
     (way (gen-member :kill :throw :continue))
     (loop-p (gen-boolean))
     (occurrence (gen-integer-in 1 3))
     (calls (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (sleeper (make-session-runner port))
         (zone (clim3:wrap))
         (ready (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (stop-p nil)
         (seen 0)
         (left-p nil)
         (inside 0)
         (overlap-p nil)
         (lock (bt:make-lock "leave"))
         (log '())
         (victim nil)
         ;; The thread that the window of the victim belongs to: the victim
         ;; if it runs the loop, else the thread that does.
         (zone-owner nil))
    (labels ((note (key id)
               (bt:with-lock-held (lock)
                 (when (plusp inside)
                   (setf overlap-p t))
                 (incf inside))
               (sleep 1/1000)
               (bt:with-lock-held (lock)
                 (decf inside)
                 (push (list key id (bt:current-thread)) log)))
             (handled (key)
               (bt:with-lock-held (lock)
                 (reverse (loop for (k id thread) in log
                                when (eq k key) collect (cons id thread)))))
             (hook (name)
               (when (and (eq name place) (not left-p))
                 (incf seen)
                 (when (= seen occurrence)
                   (setf left-p t)
                   (leave-at-place way))))
             (post-own (first-id)
               (loop for id from first-id below (+ first-id calls)
                     do (let ((id id))
                          (post-to-runner port sleeper
                                          (lambda () (note :sleeper id))))))
             (post-victim (first-id)
               (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
                 (unless (null entry)
                   (loop for id from first-id below (+ first-id calls)
                         do (let ((id id))
                              (clim3-ext:post-event
                               port (list :call entry
                                          (lambda () (note :victim id)))))))))
             (work ()
               (cond (loop-p
                      (clim3-port:call-as-runner
                       port
                       (lambda ()
                         (clim3:connect zone port)
                         (bt:signal-semaphore ready)
                         (catch 'session-end
                           (clim3:event-loop port)))))
                     (t
                      (clim3:connect zone port)
                      (bt:signal-semaphore ready)
                      (loop until stop-p
                            do (clim3:process-events port :timeout 1/20))))))
      (unwind-protect
           (progn
             (setf victim
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t)
                            (clim3-framebuffer::*transition-hook* #'hook))
                        ;; If it leaves before it has a window, it says so
                        ;; too, however it leaves.
                        (unwind-protect
                             (catch 'left
                               (handler-bind ((leave-probe #'continue))
                                 (handler-case (work)
                                   (clim3:connection-lost () nil))))
                          (bt:signal-semaphore ready))
                        (bt:wait-on-semaphore gate :timeout 20)))
                    :name "victim"))
             (holds (bt:wait-on-semaphore ready :timeout 20))
             (setf zone-owner (window-owner port zone))
             (holds (member zone-owner
                            (list :none
                                  (if loop-p
                                      victim
                                      (session-runner-thread sleeper)))))
             (post-own 0)
             (post-victim 100)
             (sleep 1/5)
             (post-own 10)
             (post-victim 110)
             ;; The thread that sleeps gets its own without help.
             (holds (session-wait-until
                     (lambda () (= (length (handled :sleeper)) (* 2 calls)))
                     5)
                    "A thread that sleeps does not get its calls after ~
                     another has left at ~s by ~s." place way)
             (holds (equal (mapcar #'car (handled :sleeper))
                           (append (loop for id from 0 below calls collect id)
                                   (loop for id from 10 below (+ 10 calls)
                                         collect id))))
             (holds (every (lambda (pair)
                             (eq (cdr pair) (session-runner-thread sleeper)))
                           (handled :sleeper)))
             ;; What was for the window of the other thread ran there, each
             ;; once, in order.
             (let ((ids (mapcar #'car (handled :victim))))
               (holds (equal ids (sort (remove-duplicates ids) #'<)))
               (holds (every (lambda (pair) (eq (cdr pair) zone-owner))
                             (handled :victim))))
             (holds (not overlap-p) "Two threads ran at once.")
             (let ((gone-p (and left-p (not (eq way :continue)))))
               (when gone-p
                 ;; It is no runner, alive or not.
                 (holds (session-wait-until
                         (lambda ()
                           (null (assoc victim
                                        (clim3-framebuffer::runners port))))
                         5)
                        "A thread that left at ~s by ~s is still listed ~
                         as running." place way))
               (when (and gone-p loop-p (eq way :kill))
                 (holds (session-wait-until
                         (lambda ()
                           (null (clim3-framebuffer::find-zone-entry
                                  port zone)))
                         5)
                        "The window of a thread that was ended stays."))
               (when (and gone-p loop-p (eq way :throw)
                          (not (eq zone-owner :none)))
                 (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
                   (holds (or (null entry)
                              (eq (clim3-framebuffer::owner entry) victim))
                          "The window of a thread that lives went to ~
                           another.")))))
        (setf stop-p t)
        (bt:signal-semaphore gate)
        (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
          (unless (or (null entry) (not loop-p))
            (clim3-ext:post-event
             port (list :call entry (lambda () (throw 'session-end nil))))))
        (join-thread-quietly victim 5)
        (when (bt:thread-alive-p victim)
          (kill-thread victim)
          (join-thread-quietly victim 5))
        (end-session-runner port sleeper)
        (holds (session-baton-free-p (clim3-framebuffer::baton port)))
        (clim3:destroy-port port)))))

;;; The test above leaves at every place that there is.
(defproperty session.every-place-of-a-transition-is-listed
    ((loop-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (names '())
         (thread
           (bt:make-thread
            (lambda ()
              (let ((clim3-framebuffer::*transition-hook*
                      (lambda (name) (pushnew name names))))
                (if loop-p
                    (clim3-port:call-as-runner
                     port (lambda () (clim3:process-events port :timeout 1/50)))
                    (clim3:process-events port :timeout 1/50))
                (clim3-port:call-holding-baton port (constantly nil))))
            :name "places")))
    (join-thread-quietly thread 20)
    (clim3:destroy-port port)
    (holds (subsetp names clim3-framebuffer::*transition-places*)
           "A place where a thread can leave is not in the list: ~s"
           (set-difference names clim3-framebuffer::*transition-places*))))

;;; The time for which the baton is kept for a thread is shorter than the
;;; time after which a waiting thread looks again.  Two threads that give
;;; the baton to each other get on all the same.
(defproperty session.a-short-offer-does-not-go-round-without-end
    ((rounds (gen-integer-in 5 20)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (offer clim3-framebuffer::*baton-offer-seconds*)
        (look clim3-framebuffer::*baton-look-seconds*)
        (done 0)
        (lock (bt:make-lock "rounds")))
    (unwind-protect
         (progn
           (setf clim3-framebuffer::*baton-offer-seconds* 1/100)
           (setf clim3-framebuffer::*baton-look-seconds* 1)
           (let ((threads
                   (loop repeat 2
                         collect (bt:make-thread
                                  (lambda ()
                                    (dotimes (i rounds)
                                      (clim3-framebuffer::take-baton baton)
                                      (sleep 1/500)
                                      (clim3-framebuffer::give-baton baton))
                                    (bt:with-lock-held (lock)
                                      (incf done)))
                                  :name "round"))))
             (holds (session-wait-until (lambda () (= done 2)) 10)
                    "Two threads that give the baton to each other do not ~
                     get on.")
             (dolist (thread threads)
               (join-thread-quietly thread 20))))
      (setf clim3-framebuffer::*baton-offer-seconds* offer)
      (setf clim3-framebuffer::*baton-look-seconds* look))
    (holds (session-baton-free-p baton))))

;;; A thread that stands in the row and comes to wait for the baton a
;;; second time, as code that runs where it waits can make it, would wait
;;; behind itself.  It is told so with an error.
(defproperty session.a-thread-does-not-wait-behind-itself
    ((timeout-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (entered (bt:make-semaphore))
         (release (bt:make-semaphore))
         (result :none)
         (nested-p nil)
         (holder (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::take-baton baton)
                    (bt:signal-semaphore entered)
                    (bt:wait-on-semaphore release :timeout 20)
                    (clim3-framebuffer::give-baton baton))
                  :name "holder"))
         (waiter nil))
    (holds (bt:wait-on-semaphore entered :timeout 20))
    (setf waiter
          (bt:make-thread
           (lambda ()
             (let ((clim3-framebuffer::*transition-hook*
                     (lambda (name)
                       (when (and (eq name :waiting) (not nested-p))
                         (setf nested-p t)
                         (setf result
                               (handler-case
                                   (if timeout-p
                                       (clim3-framebuffer::take-baton
                                        baton :timeout 1/2)
                                       (clim3-framebuffer::take-baton baton))
                                 (clim3-framebuffer::waits-already ()
                                   :refused)))))))
               (clim3-framebuffer::take-baton baton)
               (clim3-framebuffer::give-baton baton)))
           :name "waiter"))
    (unwind-protect
         (progn
           (holds (session-wait-until (lambda () (not (eq result :none))) 3)
                  "A thread that waits for the baton a second time does not ~
                   come back.")
           (holds (eq result :refused)
                  "It was not refused: ~s" result))
      (bt:signal-semaphore release)
      (join-thread-quietly holder 20)
      (unless (session-wait-until
               (lambda () (not (bt:thread-alive-p waiter))) 5)
        (kill-thread waiter)
        (join-thread-quietly waiter 20)))
    (holds (session-baton-free-p baton))))

;;; DESTROY-PORT in a thread that stands in the row of the port marks the
;;; port and then meets that error, which says so.  The port is finished by
;;; whoever is at it next.
(defproperty session.destroy-port-from-the-row-says-that-the-port-is-marked
    ((windows (gen-integer-in 0 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (entered (bt:make-semaphore))
         (release (bt:make-semaphore))
         (result :none)
         (stage nil)
         (nested-p nil)
         (holder nil)
         (waiter nil))
    (unwind-protect
         (progn
           (loop repeat windows
                 do (clim3:connect (clim3:wrap) port))
           (setf holder
                 (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::call-with-baton
                     baton
                     (lambda ()
                       (bt:signal-semaphore entered)
                       (bt:wait-on-semaphore release :timeout 20))))
                  :name "holder"))
           (holds (bt:wait-on-semaphore entered :timeout 20))
           (setf waiter
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-framebuffer::*transition-hook*
                            (lambda (name)
                              (when (and (eq name :waiting) (not nested-p))
                                (setf nested-p t)
                                (let ((value (handler-case
                                                 (clim3:destroy-port port)
                                               (error (condition) condition))))
                                  (setf stage (session-destroy-stage port))
                                  (setf result value))))))
                      (clim3-framebuffer::call-with-baton
                       baton (constantly nil))))
                  :name "waiter"))
           (holds (session-wait-until (lambda () (not (eq result :none))) 5)
                  "DESTROY-PORT in a thread that stands in the row does not ~
                   come back.")
           (holds (typep result 'clim3-framebuffer::waits-already)
                  "It gave ~s." result)
           (holds (search "or DESTROY-PORT is called again"
                          (princ-to-string result))
                  "The error does not say what became of the port: ~a" result)
           (holds (clim3-ext:destroyed-p port))
           (holds (not (eq stage :done)))
           (bt:signal-semaphore release)
           (join-thread-quietly holder 20)
           (join-thread-quietly waiter 20)
           (holds (eq (clim3:destroy-port port) t))
           (holds (eq (session-destroy-stage port) :done))
           (holds-nothing-left port)
           (holds (zerop (test-port-windows port))))
      (bt:signal-semaphore release)
      (clim3:destroy-port port))))

;;; The times after which a waiting thread looks again are long.  It is
;;; woken when it is its turn all the same.
(defproperty session.a-thread-that-waits-is-woken-for-its-turn
    ((rounds (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let ((baton (clim3-framebuffer::make-baton))
        (offer clim3-framebuffer::*baton-offer-seconds*)
        (look clim3-framebuffer::*baton-look-seconds*)
        (got 0)
        (waiter nil))
    (unwind-protect
         (progn
           (setf clim3-framebuffer::*baton-offer-seconds* 20)
           (setf clim3-framebuffer::*baton-look-seconds* 5)
           (clim3-framebuffer::take-baton baton)
           (setf waiter
                 (bt:make-thread
                  (lambda ()
                    (dotimes (i rounds)
                      (clim3-framebuffer::take-baton baton)
                      (incf got)
                      (clim3-framebuffer::give-baton baton)
                      (sleep 1/50)))
                  :name "woken"))
           (sleep 1/10)
           (dotimes (i rounds)
             (clim3-framebuffer::give-baton baton)
             (holds (session-wait-until (lambda () (> got i)) 2)
                    "A thread that waits sleeps through its turn.")
             (clim3-framebuffer::take-baton baton))
           (clim3-framebuffer::give-baton baton))
      (setf clim3-framebuffer::*baton-offer-seconds* offer)
      (setf clim3-framebuffer::*baton-look-seconds* look)
      (unless (null waiter)
        (join-thread-quietly waiter 20)))
    (holds (session-baton-free-p baton))))

;;; A thread connects a window and leaves in the middle: after the entry is
;;; in the list, or after the window exists.  It is ended, it throws to a
;;; caller that lives on, or what undoes the connecting is left as well.
;;; Nothing of the window stays, and another thread that runs the loop goes
;;; on.
(defproperty session.a-connect-that-is-left-leaves-nothing
    ((place (gen-member :published :realized))
     (way (gen-member :kill :throw :throw-twice))
     (runner-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (sleeper (make-session-runner port))
         (zone (clim3:wrap))
         (done (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (handled 0)
         (thrown-p nil)
         (victim nil))
    (flet ((hook (name)
             (when (eq name place)
               (if (eq way :kill)
                   (end-this-thread)
                   (throw 'left nil))))
           (connect ()
             (if runner-p
                 (clim3-port:call-as-runner
                  port (lambda () (clim3:connect zone port)))
                 (clim3:connect zone port))))
      (unwind-protect
           (call-recording
            'clim3-framebuffer::remove-zone-entry
            (lambda (original port entry)
              ;; What undoes the connecting is left once, too.
              (when (and (eq way :throw-twice)
                         (equal (bt:thread-name (bt:current-thread)) "victim")
                         (not thrown-p))
                (setf thrown-p t)
                (throw 'left nil))
              (funcall original port entry))
            (lambda ()
              (setf victim
                    (bt:make-thread
                     (lambda ()
                       (let ((clim3-port:*several-runners-p* t)
                             (clim3-framebuffer::*transition-hook* #'hook))
                         (unwind-protect
                              (catch 'left
                                (connect))
                           (bt:signal-semaphore done))
                         (bt:wait-on-semaphore gate :timeout 20)))
                     :name "victim"))
              (holds (bt:wait-on-semaphore done :timeout 20))
              (dotimes (i 2)
                (post-to-runner port sleeper (lambda () (incf handled))))
              (holds (session-wait-until (lambda () (= handled 2)) 5)
                     "A thread that runs the loop does not go on after ~
                      another left its connecting at ~s by ~s." place way)
              (holds (session-wait-until
                      (lambda ()
                        (null (clim3-framebuffer::find-zone-entry port zone)))
                      5)
                     "A window that was never connected stays in the list.")
              (holds (null (clim3-ext:parent zone)))
              (holds (null (assoc victim (clim3-framebuffer::runners port))))))
        (bt:signal-semaphore gate)
        (join-thread-quietly victim 20)
        (end-session-runner port sleeper)
        (holds (session-baton-free-p (clim3-framebuffer::baton port)))
        (clim3:destroy-port port)))))

;;; A thread disconnects its window and leaves when the window is out of
;;; the list and the zones are about to be told.  Nothing of the window
;;; stays, and another thread that runs the loop goes on.
(defproperty session.a-disconnect-that-is-left-leaves-nothing
    ((way (gen-member :kill :throw :continue)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (sleeper (make-session-runner port))
         (zone (clim3:wrap))
         (ready (bt:make-semaphore))
         (go-on (bt:make-semaphore))
         (done (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (handled 0)
         (listed-p nil)
         (victim nil))
    (flet ((hook (name)
             (when (eq name :detached)
               (setf listed-p
                     (not (null (clim3-framebuffer::find-zone-entry
                                 port zone))))
               (leave-at-place way))))
      (unwind-protect
           (progn
             (setf victim
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t))
                        (unwind-protect
                             (catch 'left
                               (handler-bind ((leave-probe #'continue))
                                 (clim3-port:call-as-runner
                                  port
                                  (lambda ()
                                    (clim3:connect zone port)
                                    (bt:signal-semaphore ready)
                                    (waiting-as-runner
                                     port
                                     (lambda ()
                                       (bt:wait-on-semaphore go-on
                                                             :timeout 20)))
                                    (let ((clim3-framebuffer::*transition-hook*
                                            #'hook))
                                      (clim3:disconnect zone port))))))
                          (bt:signal-semaphore done))
                        (bt:wait-on-semaphore gate :timeout 20)))
                    :name "victim"))
             (holds (bt:wait-on-semaphore ready :timeout 20))
             (holds (eq (window-owner port zone) victim))
             (bt:signal-semaphore go-on)
             (holds (bt:wait-on-semaphore done :timeout 20))
             (dotimes (i 2)
               (post-to-runner port sleeper (lambda () (incf handled))))
             (holds (session-wait-until (lambda () (= handled 2)) 5))
             (holds (not listed-p)
                    "A window is in the list while its zones are told ~
                     that it is gone.")
             (holds (eq (window-owner port zone) :none)
                    "A window whose disconnecting was left at once stays ~
                     in the list.")
             (holds (null (clim3-ext:parent zone)))
             (holds (null (assoc victim (clim3-framebuffer::runners port)))))
        (bt:signal-semaphore go-on)
        (bt:signal-semaphore gate)
        (join-thread-quietly victim 20)
        (end-session-runner port sleeper)
        (holds (session-baton-free-p (clim3-framebuffer::baton port)))
        (clim3:destroy-port port)))))

;;; A thread that lives owns a window and does not run the loop.  Another
;;; thread may disconnect that window only if no thread runs the loop at
;;; all.
(defproperty session.a-window-of-a-thread-that-does-not-run-is-kept
    ((runner-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (gate (bt:make-semaphore))
         ;; The other thread runs the loop first, so that it does not take
         ;; over the window as a thread does that enters alone.
         (other (if runner-p (make-session-runner port) nil))
         (owner (make-session-runner port :loop-p nil :gate gate))
         (zone (session-runner-zone owner))
         (result nil))
    (unwind-protect
         (progn
           (holds (eq (window-owner port zone) (session-runner-thread owner)))
           (setf result
                 (handler-case (progn (clim3:disconnect zone port)
                                      :disconnected)
                   (error () :refused)))
           (cond (runner-p
                  (holds (eq result :refused)
                         "A thread disconnected the window of a thread ~
                          that lives while another runs the loop.")
                  (holds (eq (window-owner port zone)
                             (session-runner-thread owner))))
                 (t
                  (holds (eq result :disconnected))
                  (holds (eq (window-owner port zone) :none)))))
      (bt:signal-semaphore gate)
      (join-thread-quietly (session-runner-thread owner) 20)
      (unless (null other)
        (end-session-runner port other))
      (clim3:destroy-port port))))

;;; Input that arrives for a window while it is being connected is handled
;;; after the window is there, and not before.  The window is connected by
;;; a thread that does not run the loop, so it belongs to the one that does.
(defproperty session.input-for-a-window-that-is-being-connected-waits
    ((calls (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (sleeper (make-session-runner port))
         (zone (clim3:wrap))
         (early :unknown)
         (seen '())
         (thread nil))
    (flet ((hook (name)
             (when (eq name :realized)
               (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
                 (dotimes (i calls)
                   (let ((i i))
                     (clim3-ext:post-event
                      port (list :call entry (lambda () (push i seen)))))))
               ;; The thread that runs the loop has time to take what it
               ;; must not take yet.
               (sleep 1/5)
               (setf early (copy-list seen)))))
      (unwind-protect
           (progn
             (setf thread
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t)
                            (clim3-framebuffer::*transition-hook* #'hook))
                        (clim3:connect zone port)))
                    :name "connects"))
             (join-thread-quietly thread 20)
             (holds (eq (window-owner port zone)
                        (session-runner-thread sleeper)))
             (holds (null early)
                    "Input for a window was handled before the window was ~
                     there.")
             (holds (session-wait-until (lambda () (= (length seen) calls)) 5)
                    "Input that came while a window was being connected is ~
                     lost.")
             (holds (equal (reverse seen)
                           (loop for i from 0 below calls collect i))))
        (end-session-runner port sleeper)
        (clim3:destroy-port port)))))

;;; An application that quits disconnects its windows itself, so nothing
;;; tells later that it is gone.  When its thread stops being a runner, in
;;; any way, the timers without a zone that it has set since it began are
;;; cancelled, also one whose event waits in the list.  Those that it set
;;; before stay, and nothing happens when an inner call ends.
(defproperty session.a-thread-that-leaves-takes-the-timers-of-its-run-along
    ((way (gen-member :return :throw))
     (due-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (runner (make-session-runner port))
         (client (make-instance 'session-timer-client :function #'identity))
         (before nil)
         (since nil)
         (inner nil)
         (inner-kept-p nil)
         (left (bt:make-semaphore))
         (go-on (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (application
           (bt:make-thread
            (lambda ()
              (let ((clim3-port:*several-runners-p* t))
                (setf before (clim3:schedule client 3600 :port port))
                (catch 'out
                  (clim3-port:call-as-runner
                   port
                   (lambda ()
                     (setf since (clim3:schedule client (if due-p 0 3600)
                                                 :port port))
                     (clim3-port:call-as-runner
                      port
                      (lambda ()
                        (setf inner (clim3:schedule client 3600 :port port))))
                     (setf inner-kept-p
                           (not (clim3-port:timer-cancelled-p inner)))
                     (when due-p
                       (clim3-port:call-releasing-baton
                        port
                        (lambda ()
                          (bt:wait-on-semaphore go-on :timeout 20))))
                     (when (eq way :throw)
                       (throw 'out nil)))))
                (bt:signal-semaphore left)
                (bt:wait-on-semaphore gate :timeout 20)))
            :name "session application")))
    (unwind-protect
         (progn
           (when due-p
             (holds (session-wait-until
                     (lambda ()
                       (call-in-runner port runner (constantly nil))
                       (and (not (null since))
                            (= (session-firings port since) 1)))
                     10)
                    "The event of a timer that is due is not in the list.")
             (bt:signal-semaphore go-on))
           (holds (bt:wait-on-semaphore left :timeout 20))
           (holds inner-kept-p
                  "A timer is gone when an inner call ends.")
           (holds (clim3-port:timer-cancelled-p since)
                  "A timer of the run stays when its thread runs no more.")
           (holds (clim3-port:timer-cancelled-p inner)
                  "A timer set in an inner call stays.")
           (holds (zerop (session-firings port since))
                  "The event of a timer of the run stays in the list.")
           (holds (not (clim3-port:timer-cancelled-p before))
                  "A timer from before the run is gone.")
           (let ((mailbox (clim3-ext:event-queue port)))
             (holds (equal (clim3-port:with-mailbox-locked (mailbox)
                             (copy-list (clim3-port:mailbox-timers mailbox)))
                           (list before)))))
      (bt:signal-semaphore go-on)
      (bt:signal-semaphore gate)
      (join-thread-quietly application 10)
      (unless (null before)
        (clim3:cancel before))
      (end-session-runner port runner)
      (clim3:destroy-port port))))

;;; Destroying a port.

(defun session-destroy-stage (port)
  (clim3-port:with-mailbox-locked ((clim3-ext:event-queue port))
    (clim3-framebuffer::destroy-stage port)))

(defun session-row-length (port)
  (let ((baton (clim3-framebuffer::baton port)))
    (clim3-framebuffer::with-baton-state (baton)
      (length (clim3-framebuffer::baton-row baton)))))

(defun holds-nothing-left (port)
  (holds (eq (session-destroy-stage port) :done)
         "The port is not done: ~s." (session-destroy-stage port))
  (holds (null (clim3-framebuffer::zone-entries port))
         "A window outlives its port.")
  (holds (zerop (session-row-length port))
         "A thread still stands in the row.")
  (let ((mailbox (clim3-ext:event-queue port)))
    (holds (clim3-port:with-mailbox-locked (mailbox)
             (and (every #'null (clim3-port::mailbox-events mailbox))
                  (null (clim3-port:mailbox-timers mailbox))))
           "Something is left in the mailbox.")))

;;; A thread that runs the loop destroys the port in a handler, while
;;; other threads run the loop too and wait for an event, and while threads
;;; that want to connect a window wait for the baton.  All of them end:
;;; those that waited for the baton get it and are told that the port is
;;; gone, and a thread that waits for an event for a long time does not
;;; wait on.  The thread that destroys does not wait for itself, and what
;;; it does afterwards in the handler finds the port destroyed.  Nothing
;;; is left.
(defproperty session.a-port-is-destroyed-under-the-threads-that-use-it
    ((waiters (gen-integer-in 0 2))
     (others (gen-integer-in 0 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (first (make-session-runner port))
         (runners (loop repeat others collect (make-session-runner port)))
         (zones (loop repeat waiters collect (clim3:wrap)))
         (lock (bt:make-lock "destroy"))
         (results '())
         (after '())
         (started (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (sleeper
           (bt:make-thread
            (lambda ()
              (let ((clim3-port:*several-runners-p* t))
                (handler-case (clim3:process-events port :timeout 60)
                  (error () nil))))
            :name "sleeper"))
         (threads '()))
    (flet ((note (result)
             (bt:with-lock-held (lock)
               (push result results)))
           (signals-p (function)
             (handler-case (progn (funcall function) nil)
               (error () t))))
      (unwind-protect
           (progn
             (holds (session-wait-until
                     (lambda ()
                       (clim3-port:with-mailbox-locked
                           ((clim3-ext:event-queue port))
                         (not (null (assoc sleeper
                                           (clim3-framebuffer::runners port))))))
                     10))
             (post-to-runner
              port first
              (lambda ()
                (bt:signal-semaphore started)
                (bt:wait-on-semaphore gate :timeout 20)
                (setf after
                      (list (clim3:destroy-port port)
                            (clim3:destroy-port port)
                            (signals-p
                             (lambda () (clim3:connect (clim3:wrap) port)))
                            (signals-p
                             (lambda () (clim3:process-events port)))
                            (not (signals-p
                                  (lambda ()
                                    (clim3:disconnect
                                     (session-runner-zone first) port))))))))
             (holds (bt:wait-on-semaphore started :timeout 20))
             (setf threads
                   (loop for zone in zones
                         collect (let ((zone zone))
                                   (bt:make-thread
                                    (lambda ()
                                      (let ((clim3-port:*several-runners-p* t))
                                        (handler-case
                                            (progn (clim3:connect zone port)
                                                   (note :connected))
                                          (error () (note :refused)))))
                                    :name "waiter"))))
             (holds (session-wait-until
                     (lambda () (= (session-row-length port) waiters))
                     10)
                    "The threads that connect do not wait for the baton.")
             (bt:signal-semaphore gate)
             (dolist (thread (append threads
                                     (list sleeper)
                                     (mapcar #'session-runner-thread
                                             (cons first runners))))
               (join-thread-quietly thread 20)
               (holds (not (bt:thread-alive-p thread))
                      "The thread ~s does not end when the port is destroyed."
                      thread))
             (holds (equal results (make-list waiters :initial-element :refused))
                    "Threads that waited to connect: ~s." results)
             (holds (equal after '(t t t t t))
                    "In the handler after the port was destroyed, of: it is ~
                     destroyed, and again, a window is refused, events are ~
                     refused, disconnecting does nothing: ~s"
                    after)
             (holds (every (lambda (zone) (null (clim3-ext:parent zone))) zones))
             (holds-nothing-left port))
        (bt:signal-semaphore gate)
        (clim3:destroy-port port)))))

;;; A thread has left the connecting of a window, and what undoes it as
;;; well, so the window is half connected and nobody owes it anything.
;;; Destroying the port takes it away.
(defproperty session.a-port-is-destroyed-with-a-window-half-connected
    ((place (gen-member :published :realized)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (done (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (thrown-p nil)
        (victim nil))
    (flet ((hook (name)
             (when (eq name place)
               (throw 'left nil))))
      (unwind-protect
           (call-recording
            'clim3-framebuffer::remove-zone-entry
            (lambda (original port entry)
              (when (and (equal (bt:thread-name (bt:current-thread)) "victim")
                         (not thrown-p))
                (setf thrown-p t)
                (throw 'left nil))
              (funcall original port entry))
            (lambda ()
              (setf victim
                    (bt:make-thread
                     (lambda ()
                       (let ((clim3-framebuffer::*transition-hook* #'hook))
                         (unwind-protect
                              (catch 'left
                                (clim3:connect zone port))
                           (bt:signal-semaphore done))
                         (bt:wait-on-semaphore gate :timeout 20)))
                     :name "victim"))
              (holds (bt:wait-on-semaphore done :timeout 20))
              (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
                (holds (not (null entry))
                       "The window is not half connected, so nothing is tried.")
                (clim3:destroy-port port)
                (holds (null (clim3-framebuffer::find-zone-entry port zone))
                       "A window that was half connected outlives its port.")
                (unless (null entry)
                  (holds (not (clim3-framebuffer::realized-p entry)))))
              (holds (null (clim3-ext:parent zone)))
              (holds-nothing-left port)))
        (bt:signal-semaphore gate)
        (unless (null victim)
          (join-thread-quietly victim 20))
        (clim3:destroy-port port)))))

;;; A thread that destroys a port is ended, or leaves, after it has marked
;;; the port or after it has taken the windows out.  After the mark nothing
;;; new is begun on the port: an event is not kept, a timer is canceled, a
;;; window is refused.  A thread that has ended or has left is at it no
;;; more, so the next call, of whichever thread, finishes.  Later than
;;; that the thread finishes where it leaves.
(defproperty session.a-destruction-that-is-left-is-finished
    ((place (gen-member :destroying :drained))
     (way (gen-member :kill :throw)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (client (make-instance 'session-timer-client :function #'identity))
        (done (bt:make-semaphore))
        (again (bt:make-semaphore))
        (finished (bt:make-semaphore))
        (left-p nil)
        (closes 0)
        (thread nil))
    (flet ((hook (name)
             (when (and (eq name place) (not left-p))
               (setf left-p t)
               (if (eq way :kill)
                   (end-this-thread)
                   (throw 'left nil)))))
      (unwind-protect
           (progn
             (wrap-function 'clim3-framebuffer:close-port 'session-closes
                            (lambda (original port)
                              (incf closes)
                              (funcall original port)))
             (clim3:connect zone port)
             (setf thread
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-framebuffer::*transition-hook* #'hook))
                        (unwind-protect
                             (catch 'left
                               (clim3:destroy-port port))
                          (bt:signal-semaphore done))
                        (bt:wait-on-semaphore again :timeout 20)
                        (clim3:destroy-port port)
                        (bt:signal-semaphore finished)))
                    :name "destroyer"))
             (holds (bt:wait-on-semaphore done :timeout 20))
             (holds left-p "The place ~s is not passed." place)
             (holds (clim3-ext:destroyed-p port))
             (holds (not (member port (clim3-port::existing-ports)))
                    "A port that is being destroyed is still found.")
             (clim3-ext:post-event port (list :call nil #'identity))
             (holds (zerop (clim3-port::mailbox-count (clim3-ext:event-queue port)))
                    "An event is kept for a port that is being destroyed.")
             (holds (clim3-port:timer-cancelled-p
                     (clim3:schedule client 3600 :port port))
                    "A timer is set for a port that is being destroyed.")
             (holds (handler-case (progn (clim3:connect (clim3:wrap) port) nil)
                      (error () t))
                    "A window is connected to a port that is being destroyed.")
             (ecase place
               (:drained
                (holds-nothing-left port))
               (:destroying
                (holds (eq (session-destroy-stage port) :draining))
                (holds (not (null (clim3-framebuffer::find-zone-entry port zone))))
                (when (eq way :kill)
                  (join-thread-quietly thread 20))
                (holds (eq (clim3:destroy-port port) t)
                       "The next call does not finish what a thread that ~
                        ended or left has begun.")
                (holds-nothing-left port)
                (when (eq way :throw)
                  (bt:signal-semaphore again)
                  (holds (bt:wait-on-semaphore finished :timeout 20)))))
             (holds (null (clim3-ext:parent zone)))
             (holds (= closes 1)
                    "The connection is closed ~d times." closes))
        (bt:signal-semaphore again)
        (unless (null thread)
          (join-thread-quietly thread 20))
        (clim3:destroy-port port)
        (unwrap-function 'clim3-framebuffer:close-port 'session-closes)))))

;;; While a thread destroys a port, before it has the baton or while it
;;; takes the windows out, a call of its own further in and a call of
;;; another thread do nothing and say so.  The connection is closed once.
(defproperty session.a-destruction-is-done-by-one-call
    ((place (gen-member :destroying :drained)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zones (list (clim3:wrap) (clim3:wrap)))
        (closes 0)
        (asked-p nil)
        (seen '()))
    (flet ((hook (name)
             (when (and (eq name place) (not asked-p))
               (setf asked-p t)
               (let ((other nil))
                 (join-thread-quietly
                  (bt:make-thread
                   (lambda () (setf other (list (clim3:destroy-port port))))
                   :name "other")
                  20)
                 (push (list (clim3:destroy-port port)
                             other
                             (session-destroy-stage port)
                             closes)
                       seen)))))
      (unwind-protect
           (progn
             (wrap-function 'clim3-framebuffer:close-port 'session-closes
                            (lambda (original port)
                              (incf closes)
                              (funcall original port)))
             (dolist (zone zones)
               (clim3:connect zone port))
             (holds (eq (let ((clim3-framebuffer::*transition-hook* #'hook))
                          (clim3:destroy-port port))
                        t))
             (holds (equal seen '((nil (nil) :draining 0)))
                    "At ~s, of: the value of a call further in, that of ~
                     another thread, the stage, how often the connection ~
                     was closed: ~s"
                    place seen)
             (holds (= closes 1)
                    "The connection is closed ~d times." closes)
             (holds-nothing-left port))
        (clim3:destroy-port port)
        (unwrap-function 'clim3-framebuffer:close-port 'session-closes)))))

;;; A thread that runs the loop marks the port in a handler and is ended,
;;; or leaves, before it has taken anything out.  The other threads that
;;; run the loop return from it because the port is marked, and one of them
;;; finishes.  The connection is closed once.
(defproperty session.a-loop-finishes-a-destruction-that-was-left
    ((way (gen-member :kill :throw))
     (loops (gen-integer-in 1 2)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (ready (bt:make-semaphore))
        (done (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (left-p nil)
        (closes 0)
        (runners '())
        (thread nil))
    (flet ((hook (name)
             (when (and (eq name :destroying) (not left-p))
               (setf left-p t)
               (if (eq way :kill)
                   (end-this-thread)
                   (throw 'left nil)))))
      (unwind-protect
           (progn
             (wrap-function 'clim3-framebuffer:close-port 'session-closes
                            (lambda (original port)
                              (incf closes)
                              (funcall original port)))
             (setf runners (loop repeat loops
                                 collect (make-session-runner port)))
             (setf thread
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t)
                            (clim3-framebuffer::*transition-hook* #'hook))
                        (unwind-protect
                             (catch 'left
                               (clim3-port:call-as-runner
                                port
                                (lambda ()
                                  (clim3:connect zone port)
                                  (bt:signal-semaphore ready)
                                  (clim3:event-loop port))))
                          (bt:signal-semaphore done))
                        (bt:wait-on-semaphore gate :timeout 20)))
                    :name "destroyer"))
             (holds (bt:wait-on-semaphore ready :timeout 20))
             (clim3-ext:post-event
              port (list :call (clim3-framebuffer::find-zone-entry port zone)
                         (lambda () (clim3:destroy-port port))))
             (holds (bt:wait-on-semaphore done :timeout 20))
             (holds left-p "The port was not marked in the handler.")
             (dolist (runner runners)
               (join-thread-quietly (session-runner-thread runner) 20)
               (holds (not (bt:thread-alive-p (session-runner-thread runner)))
                      "A loop does not return from a port that is marked."))
             (holds-nothing-left port)
             (holds (null (clim3-ext:parent zone)))
             (holds (= closes 1)
                    "The connection is closed ~d times." closes))
        (bt:signal-semaphore gate)
        (unless (null thread)
          (join-thread-quietly thread 20))
        (clim3:destroy-port port)
        (unwrap-function 'clim3-framebuffer:close-port 'session-closes)))))

;;; A thread runs the loop of a second port in a handler of a first one.
;;; On the second port it is in no handler, so there its loop finishes a
;;; destruction that another thread has left.
(defproperty session.a-loop-in-a-handler-of-another-port-finishes
    ((way (gen-member :kill :throw)))
    (:suite :clim3.properties.session)
  (let ((first-port (clim3:make-port :test))
        (port (clim3:make-port :test))
        (first-zone (clim3:wrap))
        (inner-zone (clim3:wrap))
        (zone (clim3:wrap))
        (ready (bt:make-semaphore))
        (inner-ready (bt:make-semaphore))
        (returned (bt:make-semaphore))
        (done (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (left-p nil)
        (closes 0)
        (outer nil)
        (thread nil))
    (flet ((hook (name)
             (when (and (eq name :destroying) (not left-p))
               (setf left-p t)
               (if (eq way :kill)
                   (end-this-thread)
                   (throw 'left nil)))))
      (unwind-protect
           (progn
             (wrap-function 'clim3-framebuffer:close-port 'session-closes
                            (lambda (original closed)
                              (when (eq closed port)
                                (incf closes))
                              (funcall original closed)))
             (setf outer
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t))
                        (clim3-port:call-as-runner
                         first-port
                         (lambda ()
                           (clim3:connect first-zone first-port)
                           (bt:signal-semaphore ready)
                           (catch 'session-end
                             (clim3:event-loop first-port))))))
                    :name "outer"))
             (holds (bt:wait-on-semaphore ready :timeout 20))
             (clim3-ext:post-event
              first-port
              (list :call (clim3-framebuffer::find-zone-entry first-port first-zone)
                    (lambda ()
                      (clim3:connect inner-zone port)
                      (bt:signal-semaphore inner-ready)
                      (clim3:event-loop port)
                      (bt:signal-semaphore returned))))
             (holds (bt:wait-on-semaphore inner-ready :timeout 20))
             (setf thread
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t)
                            (clim3-framebuffer::*transition-hook* #'hook))
                        (unwind-protect
                             (catch 'left
                               (clim3-port:call-as-runner
                                port
                                (lambda ()
                                  (clim3:connect zone port)
                                  (bt:signal-semaphore ready)
                                  (clim3:event-loop port))))
                          (bt:signal-semaphore done))
                        (bt:wait-on-semaphore gate :timeout 20)))
                    :name "destroyer"))
             (holds (bt:wait-on-semaphore ready :timeout 20))
             (clim3-ext:post-event
              port (list :call (clim3-framebuffer::find-zone-entry port zone)
                         (lambda () (clim3:destroy-port port))))
             (holds (bt:wait-on-semaphore done :timeout 20))
             (holds left-p "The port was not marked in the handler.")
             (holds (bt:wait-on-semaphore returned :timeout 20)
                    "The loop in the handler does not return from the port ~
                     that is marked.")
             (holds-nothing-left port)
             (holds (= closes 1)
                    "The connection is closed ~d times." closes)
             (holds (not (clim3-ext:destroyed-p first-port))))
        (bt:signal-semaphore gate)
        (unless (null thread)
          (join-thread-quietly thread 20))
        (let ((entry (clim3-framebuffer::find-zone-entry first-port first-zone)))
          (unless (null entry)
            (clim3-ext:post-event
             first-port
             (list :call entry (lambda () (throw 'session-end nil))))))
        (unless (null outer)
          (join-thread-quietly outer 20))
        (clim3:destroy-port port)
        (clim3:destroy-port first-port)
        (unwrap-function 'clim3-framebuffer:close-port 'session-closes)))))

;;; Code of a client leaves the disconnecting of a window before anything
;;; of the window is taken away, while the port is destroyed.  The window
;;; goes all the same, with what the window system has for it, and so do
;;; the windows after it.
(defproperty session.a-window-that-is-not-disconnected-goes-with-its-port
    ((first-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zones (list (clim3:wrap) (clim3:wrap)))
        (entries '())
        (victim nil)
        (left-p nil))
    (unwind-protect
         (progn
           (dolist (zone zones)
             (clim3:connect zone port))
           (setf entries (copy-list (clim3-framebuffer::zone-entries port)))
           (setf victim (if first-p (first entries) (second entries)))
           (wrap-function 'clim3-framebuffer::close-zone-entry 'session-left
                          (lambda (original port entry continuation)
                            (when (and (eq entry victim) (not left-p))
                              (setf left-p t)
                              (throw 'left nil))
                            (funcall original port entry continuation)))
           (catch 'left
             (clim3:destroy-port port))
           (holds left-p "The disconnecting was not left, so nothing is tried.")
           (holds (notany #'clim3-framebuffer::realized-p entries)
                  "The window system keeps a window of a port that is gone: ~s"
                  (mapcar #'clim3-framebuffer::realized-p entries))
           (holds (every (lambda (zone) (null (clim3-ext:parent zone))) zones))
           (holds-nothing-left port))
      (unwrap-function 'clim3-framebuffer::close-zone-entry 'session-left)
      (clim3:destroy-port port))))

;;; A thread that connects a window has passed the test whether the port
;;; exists when another thread marks the port.  The window is refused, and
;;; nothing of it appears after the windows have been taken out.  An event
;;; and a timer from just before the mark go with the port; from just
;;; after it, they are not taken.
(defproperty session.a-window-is-refused-from-the-mark-on
    ((late-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (at-entry (bt:make-semaphore))
        (go-on (bt:make-semaphore))
        (result nil)
        (timer nil)
        (client (make-instance 'session-timer-client :function #'identity))
        (connecter nil)
        (destroyer nil)
        (listed-p nil))
    (flet ((send ()
             (clim3-ext:post-event port (list :call nil #'identity))
             (setf timer (clim3:schedule client 3600 :port port))))
    (unwind-protect
         (call-recording
          'clim3-framebuffer::add-zone-entry
          (lambda (original port entry)
            ;; By its name: the thread can be here before CONNECTER is set.
            (when (equal (bt:thread-name (bt:current-thread)) "connecter")
              (bt:signal-semaphore at-entry)
              (bt:wait-on-semaphore go-on :timeout 20))
            (funcall original port entry)
            (when (clim3-ext:destroyed-p port)
              (setf listed-p t)))
          (lambda ()
            (setf connecter
                  (bt:make-thread
                   (lambda ()
                     (let ((clim3-port:*several-runners-p* t))
                       (setf result
                             (handler-case
                                 (progn (clim3:connect zone port)
                                        :connected)
                               (error () :refused)))))
                   :name "connecter"))
            (holds (bt:wait-on-semaphore at-entry :timeout 20))
            (unless late-p
              (send))
            (setf destroyer
                  (bt:make-thread (lambda () (clim3:destroy-port port))
                                  :name "destroyer"))
            (holds (session-wait-until
                    (lambda () (eq (session-destroy-stage port) :draining))
                    10)
                   "The port is not marked while a thread connects.")
            (when late-p
              (send))
            (bt:signal-semaphore go-on)
            (join-thread-quietly connecter 20)
            (join-thread-quietly destroyer 20)
            (holds (eq result :refused)
                   "A window that was begun before the mark: ~s." result)
            (holds (not listed-p)
                   "The window was in the list of a port that is marked.")
            (holds (null (clim3-ext:parent zone)))
            (holds (eq (clim3-port:timer-cancelled-p timer) late-p)
                   "A timer is canceled only if it comes after the mark.")
            (holds-nothing-left port)))
      (bt:signal-semaphore go-on)
      (clim3:destroy-port port)))))

;;; What the third review found.  Each of the properties down to the mark
;;; below failed on the head that was reviewed.

;;; A deadline runs out while a thread that leaves the loop waits for the
;;; lock of the mailbox, which another thread holds.  The thread still
;;; stops being a runner and gives the baton.
(defproperty session.a-deadline-leaves-nothing-behind
    ((place (gen-member :leaving :entered :registered)))
    (:suite :clim3.properties.session
     :skip-when (if (deadlines-p) nil "This Lisp has no deadlines."))
  (let* ((port (clim3:make-port :test))
         (mailbox (clim3-ext:event-queue port))
         (baton (session-baton port))
         (start (bt:make-semaphore))
         (held (bt:make-semaphore))
         (done (bt:make-semaphore))
         (met-p nil)
         (result nil)
         (holder (bt:make-thread
                  (lambda ()
                    (when (bt:wait-on-semaphore start :timeout 20)
                      (clim3-port:with-mailbox-locked (mailbox)
                        (bt:signal-semaphore held)
                        (sleep 1/2))))
                  :name "holder"))
         (victim nil))
    (flet ((hook (name)
             (when (and (eq name place) (not met-p))
               (setf met-p t)
               (bt:signal-semaphore start)
               (bt:wait-on-semaphore held :timeout 20))))
      (unwind-protect
           (progn
             (setf victim
                   (bt:make-thread
                    (lambda ()
                      (let ((clim3-port:*several-runners-p* t)
                            (clim3-framebuffer::*transition-hook* #'hook))
                        (setf result
                              (call-with-deadline
                               1/4
                               (lambda ()
                                 (clim3-port:call-as-runner
                                  port (constantly :returned)))))
                        (bt:signal-semaphore done)))
                    :name "victim"))
             (holds (bt:wait-on-semaphore done :timeout 20))
             (holds met-p "The place ~s is not passed." place)
             (join-thread-quietly holder 20)
             (holds (null (assoc victim (clim3-framebuffer::runners port)))
                    "After ~s, the thread is still a runner." result)
             (holds (not (eq (clim3-framebuffer::baton-owner baton) victim))
                    "After ~s, the thread still has the baton." result)
             (holds (eq (clim3-port:call-as-runner port (constantly :free))
                        :free)))
        (bt:signal-semaphore start)
        (join-thread-quietly holder 20)
        (unless (null victim)
          (join-thread-quietly victim 20))
        (clim3:destroy-port port)))))

;;; Inside of a critical section the baton is not given: to release it
;;; there, or to wait for an event there, is an error.
(defproperty session.a-critical-section-does-not-give-the-baton
    ((way (gen-member :release :wait)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (held '()))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (holds (eq (clim3-port:call-as-runner
                       port
                       (lambda ()
                         (clim3:connect zone port)
                         (clim3:with-critical-section
                           (handler-case
                               (ecase way
                                 (:release
                                  (clim3:with-baton-released (port)
                                    (push (clim3-framebuffer::holds-baton-p
                                           (session-baton port))
                                          held))
                                  :returned)
                                 (:wait
                                  (clim3:process-events port :timeout 1/50)
                                  :returned))
                             (error () :refused)))))
                      :refused)
                  "Inside of a critical section, ~s is no error; the baton ~
                   was held: ~s."
                  way held))
      (clim3:destroy-port port))))

;;; A thread is in the debugger, so it has given the baton, and another
;;; thread has it.  What the first thread handles from there, it handles
;;; when it has the baton again, not beside the other thread.
(defproperty session.a-handler-in-the-debugger-has-the-baton
    ((seconds (gen-member 3/10 1/10)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (held (bt:make-semaphore))
         (seen '())
         (other nil)
         (failing
           (make-session-runner
            port
            :debugger
            (lambda (condition outer)
              (declare (ignore condition outer))
              (setf other
                    (bt:make-thread
                     (lambda ()
                       (clim3-framebuffer::call-with-baton
                        baton
                        (lambda ()
                          (bt:signal-semaphore held)
                          (sleep seconds))))
                     :name "other"))
              (bt:wait-on-semaphore held :timeout 20)
              (handler-case (clim3:process-events port)
                (error () (push :refused seen)))
              (invoke-restart 'abort)))))
    (unwind-protect
         (progn
           (post-to-runner
            port failing
            (lambda ()
              (clim3-ext:post-event
               port
               (list :call nil
                     (lambda ()
                       (push (list (clim3-framebuffer::holds-baton-p baton)
                                   (eq (clim3-framebuffer::baton-owner baton)
                                       other))
                             seen))))
              (with-simple-restart (abort "Leave the debugger.")
                (invoke-debugger
                 (make-condition 'simple-error :format-control "A trial.")))))
           (holds (session-wait-until (lambda () (not (null seen))) 5)
                  "The call is not handled.")
           (holds (member (first seen) '((t nil) :refused) :test #'equal)
                  "A handler ran in the debugger; of: the thread has the ~
                   baton, the other thread has it: ~s"
                  seen))
      (unless (null other)
        (join-thread-quietly other 20))
      (end-session-runner port failing)
      (clim3:destroy-port port))))

;;; The zone of a timer goes to the window of another thread after the
;;; timer was due, and the thread that it came from looks no more.  The
;;; other thread handles the event.
(defproperty session.a-timer-goes-to-the-thread-of-its-zone
    ((later (gen-integer-in 0 2)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (first (make-session-runner port))
         (second (make-session-runner port))
         (gate (bt:make-semaphore))
         (moved (bt:make-semaphore))
         (noted '())
         (timer nil)
         (zone (make-session-timer-zone
                (lambda (tag)
                  (push (list tag (bt:current-thread)) noted)))))
    (unwind-protect
         (progn
           (post-to-runner
            port first
            (lambda ()
              (setf (clim3:children (session-runner-zone first)) zone)
              (setf timer (clim3:schedule zone 0 :tag :timer :port port))
              (clim3-framebuffer::fire-due-timers port)
              (setf (clim3:children (session-runner-zone first)) nil)
              (setf (clim3:children (session-runner-zone second)) zone)
              (dotimes (i later)
                (post-to-runner port second
                                (lambda ()
                                  (push (list :later (bt:current-thread))
                                        noted))))
              ;; The thread lives and looks no more.
              (clim3:with-baton-released (port)
                (bt:signal-semaphore moved)
                (bt:wait-on-semaphore gate :timeout 20))))
           (holds (bt:wait-on-semaphore moved :timeout 20))
           (holds (session-wait-until
                   (lambda () (find :timer noted :key #'first))
                   3)
                  "The event of a timer whose zone went to another thread ~
                   is not handled: ~s"
                  (mapcar #'first noted))
           (holds (every (lambda (note)
                           (eq (second note) (session-runner-thread second)))
                         noted)))
      (unless (null timer)
        (clim3:cancel timer))
      (bt:signal-semaphore gate)
      (end-session-runner port first)
      (end-session-runner port second)
      (clim3:destroy-port port))))

;;; A thread that has the baton destroys the port itself, whether it is
;;; the thread that has run the loop longest or not.
(defproperty session.who-has-the-baton-destroys
    ((runner-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (first (make-session-runner port))
         (value :none))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (if runner-p
               (clim3-port:call-as-runner
                port (lambda () (setf value (clim3:destroy-port port))))
               (clim3:with-baton (port)
                 (setf value (clim3:destroy-port port))))
           (holds (eq value t)
                  "DESTROY-PORT in a thread that has the baton returns ~s."
                  value)
           (join-thread-quietly (session-runner-thread first) 20)
           (holds (not (bt:thread-alive-p (session-runner-thread first))))
           (holds-nothing-left port))
      (clim3:destroy-port port)
      (join-thread-quietly (session-runner-thread first) 20))))

;;; A handler refuses a request to close by leaving, and its thread stops
;;; running the loop.  The request is settled then: the thread that runs
;;; the loop next finds nothing reserved and nothing waiting.
(defproperty session.a-close-refused-by-leaving-is-settled
    ((way (gen-member :throw :kill)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (asked 0)
        (entry nil)
        (thread nil))
    (unwind-protect
         (progn
           (setf thread
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-port:*several-runners-p* t))
                      (clim3-port:call-as-runner
                       port
                       (lambda ()
                         (clim3:connect zone port)
                         (setf entry (clim3-framebuffer::find-zone-entry
                                      port zone))
                         (clim3-ext:post-event port (list :close entry))
                         (catch 'quit
                           (handler-bind
                               ((clim3:close-requested
                                  (lambda (condition)
                                    (declare (ignore condition))
                                    (incf asked)
                                    (if (eq way :kill)
                                        (end-this-thread)
                                        (throw 'quit t)))))
                             (clim3:process-events port)))))))
                  :name "first"))
           (join-thread-quietly thread 20)
           (holds (= asked 1) "The handler was called ~d times." asked)
           (let ((seen :none))
             (clim3-port:call-as-runner
              port
              (lambda ()
                (clim3:process-events port)
                (setf seen
                      (list (not (null (clim3-framebuffer::reserved-close entry)))
                            (clim3-port::mailbox-count
                             (clim3-ext:event-queue port))))))
             (holds (equal seen '(nil 0))
                    "After a refusal by ~s, of: a request is reserved, how ~
                     many records wait: ~s"
                    way seen)
             (holds (= asked 1)
                    "The handler was asked again for a request that it ~
                     had refused.")))
      (unless (null thread)
        (join-thread-quietly thread 20))
      (clim3:destroy-port port))))

;;; A move does not replace an earlier move of its window if any record
;;; for that window lies between them.
(defproperty session.a-record-of-the-window-ends-the-merging-of-moves
    ((kind (gen-member :call :close :timer)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (make-session-timer-zone #'identity))
        (before 0)
        (after 0)
        (timer nil))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (clim3-port:call-as-runner
            port
            (lambda ()
              (clim3:connect zone port)
              (clim3:process-events port)
              (let ((entry (clim3-framebuffer::find-zone-entry port zone))
                    (mailbox (clim3-ext:event-queue port)))
                (setf before (clim3-port::mailbox-count mailbox))
                (clim3-ext:post-event port (list :motion entry 1 1))
                (ecase kind
                  (:call (clim3-ext:post-event
                          port (list :call entry (constantly nil))))
                  (:close (clim3-ext:post-event port (list :close entry)))
                  (:timer
                   (setf timer (clim3:schedule zone 0 :port port))
                   (clim3-framebuffer::fire-due-timers port)))
                (clim3-ext:post-event port (list :motion entry 2 2))
                (setf after (clim3-port::mailbox-count mailbox)))))
           (holds (= (- after before) 3)
                  "A move, a ~s for its window and a move are ~d records."
                  kind (- after before)))
      (unless (null timer)
        (clim3:cancel timer))
      (clim3:destroy-port port))))

;;; Code that runs while a window is being connected destroys the port.
;;; The window is not made after that, or is taken away again, and
;;; CONNECT signals an error.
(defproperty session.a-connect-finds-the-port-gone
    ((place (gen-member :published :realized)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (native 0)
        (done-p nil)
        (result nil))
    (flet ((hook (name)
             (when (and (eq name place) (not done-p))
               (setf done-p t)
               (clim3:destroy-port port))))
      (unwind-protect
           (progn
             (wrap-function 'clim3-framebuffer:realize-zone-entry 'session-native
                            (lambda (original &rest arguments)
                              (incf native)
                              (apply original arguments)))
             (wrap-function 'clim3-framebuffer:destroy-zone-entry 'session-native
                            (lambda (original &rest arguments)
                              (decf native)
                              (apply original arguments)))
             (setf result
                   (let ((clim3-framebuffer::*transition-hook* #'hook))
                     (handler-case (progn (clim3:connect zone port) :returned)
                       (error () :refused))))
             (holds done-p "The place ~s is not passed." place)
             (holds (eq result :refused)
                    "CONNECT on a port that was destroyed meanwhile: ~s." result)
             (holds (null (clim3-ext:parent zone)))
             (holds (zerop native)
                    "~d windows are left with the window system." native)
             (holds-nothing-left port))
        (unwrap-function 'clim3-framebuffer:realize-zone-entry 'session-native)
        (unwrap-function 'clim3-framebuffer:destroy-zone-entry 'session-native)
        (clim3:destroy-port port)))))

;;; The mark: down to here, what the third review found.

;;; What reading the repairs found.

;;; The only thread that runs the loop does not have the baton, because it
;;; is in the debugger or has released the baton, and destroys the port
;;; from there.  It does so itself, since no other thread would.
(defproperty session.a-runner-without-the-baton-destroys-itself
    ((place (gen-member :debugger :released)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (result :none)
        (stage :none)
        (runner nil))
    (flet ((destroy ()
             (setf result (clim3:destroy-port port))
             (setf stage (session-destroy-stage port))))
      (setf runner (make-session-runner
                    port
                    :debugger (lambda (condition outer)
                                (declare (ignore condition outer))
                                (destroy)
                                (invoke-restart 'abort))))
      (unwind-protect
           (progn
             (post-to-runner
              port runner
              (lambda ()
                (ecase place
                  (:debugger
                   (with-simple-restart (abort "Leave the debugger.")
                     (invoke-debugger
                      (make-condition 'simple-error
                                      :format-control "A trial."))))
                  (:released
                   (clim3:with-baton-released (port)
                     (destroy))))))
             (holds (session-wait-until (lambda () (not (eq stage :none))) 5)
                    "DESTROY-PORT does not return.")
             (holds (eq result t)
                    "DESTROY-PORT in a thread that runs the loop without the ~
                     baton returns ~s."
                    result)
             (holds (eq stage :done))
             (join-thread-quietly (session-runner-thread runner) 20)
             (holds (not (bt:thread-alive-p (session-runner-thread runner))))
             (holds-nothing-left port))
        (end-session-runner port runner)
        (clim3:destroy-port port)))))

;;; Code that runs while a zone is being connected disconnects it and
;;; connects it again.  The call that was under way signals an error and
;;; takes nothing from the window that the zone has now.
(defproperty session.a-zone-connected-again-meanwhile-keeps-its-window
    ((place (gen-member :published :realized)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (done-p nil))
    (unwind-protect
         (let* ((clim3-framebuffer::*transition-hook*
                  (lambda (name)
                    (when (and (eq name place) (not done-p))
                      (setf done-p t)
                      (clim3:disconnect zone port)
                      (clim3:connect zone port))))
                (result (handler-case (progn (clim3:connect zone port)
                                             :returned)
                          (error () :refused)))
                (entry (clim3-framebuffer::find-zone-entry port zone)))
           (holds done-p)
           (holds (eq result :refused)
                  "CONNECT of a zone that was connected again meanwhile: ~s."
                  result)
           (holds (eq (clim3-ext:parent zone) port)
                  "The zone has lost its parent.")
           (holds (= (length (clim3-framebuffer:zone-entries port)) 1))
           (holds (and (not (null entry))
                       (eq (clim3-framebuffer::entry-state entry) :live)
                       (clim3-framebuffer::realized-p entry))
                  "The window that the zone has now is not as it was made."))
      (clim3:destroy-port port))))

;;; A thread that destroys a port is left when it has the baton and has not
;;; begun.  When it gives the baton, it is not the one that destroys the
;;; port any more, so the thread that gets the baton next goes on with it
;;; instead of finding it busy.
(defproperty session.who-leaves-a-destruction-is-not-at-it-when-the-baton-goes
    ((way (gen-member :throw :kill)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (baton (session-baton port))
         (zone (clim3:wrap))
         (seen '())
         (thread nil))
    (clim3:connect zone port)
    (wrap-function
     'clim3-framebuffer::give-baton 'leaving
     (lambda (original given)
       (when (and (eq given baton)
                  (equal (bt:thread-name (bt:current-thread)) "destroyer"))
         (push (eq (clim3-framebuffer::destroyer port) (bt:current-thread))
               seen))
       (funcall original given)))
    (unwind-protect
         (progn
           (setf thread
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-framebuffer::*transition-hook*
                            (lambda (name)
                              (when (eq name :started)
                                (leave-at-place way)))))
                      (catch 'left
                        (clim3:destroy-port port))))
                  :name "destroyer"))
           (join-thread-quietly thread 20)
           (holds (not (bt:thread-alive-p thread)))
           (holds (equal seen '(nil))
                  "Of each time the thread gave the baton, whether it was ~
                   still the one that destroys the port: ~s"
                  seen)
           (holds (eq (clim3:destroy-port port) t))
           (holds-nothing-left port))
      (unwrap-function 'clim3-framebuffer::give-baton 'leaving)
      (clim3:destroy-port port))))

;;; A thread calls PROCESS-EVENTS by itself, and a handler there runs as an
;;; application does.  That run takes its timers along when it is over,
;;; and a timer from before it stays.
(defproperty session.a-run-inside-of-one-call-takes-its-timers-along
    ((way (gen-member :return :throw)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (client (make-instance 'session-timer-client :function #'identity))
         (before nil)
         (state nil)
         (thread
           (bt:make-thread
            (lambda ()
              (let ((clim3-port:*several-runners-p* t))
                (clim3-port:mailbox-push
                 (clim3-ext:event-queue port)
                 (list :call nil
                       (lambda ()
                         (let ((since nil))
                           (setf before (clim3:schedule client 3600 :port port))
                           (catch 'out
                             (clim3-port:call-as-runner
                              port
                              (lambda ()
                                (setf since
                                      (clim3:schedule client 3600 :port port))
                                (when (eq way :throw)
                                  (throw 'out nil)))))
                           (setf state
                                 (list (clim3-port:timer-cancelled-p since)
                                       (clim3-port:timer-cancelled-p before))))))
                 :token (bt:current-thread))
                (clim3:process-events port)))
            :name "caller")))
    (unwind-protect
         (progn
           (join-thread-quietly thread 20)
           (holds (equal state '(t nil))
                  "Of: the timer of the run is cancelled, the timer from ~
                   before it is cancelled: ~s"
                  state))
      (unless (null before)
        (clim3:cancel before))
      (clim3:destroy-port port))))

;;; PROCESS-EVENTS that would wait inside of a critical section signals its
;;; error before it does anything.
(defproperty session.a-wait-in-a-critical-section-is-refused-before-anything-happens
    ((seconds (gen-member 1/50 1/2)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (updates 0)
        (result nil))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (clim3-port:call-as-runner
            port
            (lambda ()
              (clim3:connect zone port)
              (wrap-function 'clim3-framebuffer::update-entries 'critical
                             (lambda (original port)
                               (incf updates)
                               (funcall original port)))
              (unwind-protect
                   (clim3:with-critical-section
                     (setf result
                           (handler-case
                               (progn
                                 (clim3:process-events port :timeout seconds)
                                 :returned)
                             (error () :refused))))
                (unwrap-function 'clim3-framebuffer::update-entries
                                 'critical))))
           (holds (eq result :refused))
           (holds (zerop updates)
                  "The windows were looked at ~d times before the error."
                  updates))
      (clim3:destroy-port port))))

;;; What the second reading of the repairs found.

;;; A thread takes a request to close one of its windows, and control
;;; leaves before the window is disconnected: when the event has been
;;; taken, when it has been decoded, or when the handlers have returned.
;;; The thread lives on and stops running the loop.  The request is settled
;;; then, as a refusal: the thread that runs the loop next finds nothing
;;; reserved and nothing waiting, and the window is still there.
(defproperty session.a-close-that-was-taken-is-settled-wherever-control-leaves
    ((place (gen-member :claimed :decoded :decided)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (gate (bt:make-semaphore))
        (out (bt:make-semaphore))
        (asked 0)
        (entry nil)
        (thread nil))
    (unwind-protect
         (progn
           (setf thread
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-port:*several-runners-p* t))
                      (clim3-port:call-as-runner
                       port
                       (lambda ()
                         (clim3:connect zone port)
                         (setf entry (clim3-framebuffer::find-zone-entry
                                      port zone))
                         (clim3-ext:post-event port (list :close entry))
                         (catch 'quit
                           (let ((clim3-framebuffer::*transition-hook*
                                   (lambda (name)
                                     (when (eq name place)
                                       (throw 'quit t)))))
                             (handler-bind
                                 ((clim3:close-requested
                                    (lambda (condition)
                                      (declare (ignore condition))
                                      (incf asked))))
                               (clim3:process-events port))))))
                      (bt:signal-semaphore out)
                      (bt:wait-on-semaphore gate :timeout 20)))
                  :name "first"))
           (holds (bt:wait-on-semaphore out :timeout 20))
           (holds (= asked (if (eq place :decided) 1 0))
                  "The handler was called ~d times." asked)
           (let ((seen :none))
             (clim3-port:call-as-runner
              port
              (lambda ()
                (clim3:process-events port)
                (setf seen
                      (list (not (null (clim3-framebuffer::reserved-close entry)))
                            (clim3-port::mailbox-count
                             (clim3-ext:event-queue port))
                            (not (null (clim3-framebuffer::find-zone-entry
                                        port zone)))))))
             (holds (equal seen '(nil 0 t))
                    "After control left at ~s, of: a request is reserved, how ~
                     many records wait, the window is there: ~s"
                    place seen)))
      (bt:signal-semaphore gate)
      (unless (null thread)
        (join-thread-quietly thread 20))
      (clim3:destroy-port port))))

;;; The window system signals an error instead of destroying a window, when
;;; its zone is disconnected or when a connect that was left is undone.
;;; The window is not forgotten: when the port is destroyed, it is tried
;;; once more, and if the window system signals again, that is said and the
;;; port is destroyed all the same.
(defproperty session.a-window-that-could-not-be-destroyed-goes-with-the-port
    ((way (gen-member :disconnect :roll-back))
     (failures (gen-integer-in 1 2)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (result nil)
        (said ""))
    (unwind-protect
         (progn
           (ecase way
             (:disconnect
              (clim3:connect zone port)
              (setf (test-port-destroy-failures port) failures)
              (setf result (handler-case (progn (clim3:disconnect zone port)
                                                :returned)
                             (native-failure () :failed))))
             (:roll-back
              (let ((clim3-framebuffer::*transition-hook*
                      (lambda (name)
                        (when (eq name :realized)
                          (setf (test-port-destroy-failures port) failures)
                          (throw 'left nil)))))
                (setf result (handler-case (catch 'left
                                             (clim3:connect zone port)
                                             :returned)
                               (native-failure () :failed))))))
           (holds (eq result :failed)
                  "The error of the window system was not signalled: ~s." result)
           (holds (null (clim3-framebuffer:zone-entries port)))
           (holds (= (test-port-windows port) 1))
           (holds (= (test-port-destroy-failures port) (1- failures))
                  "The window system was asked again before the port was ~
                   destroyed.")
           (setf said (with-output-to-string (*error-output*)
                        (holds (eq (clim3:destroy-port port) t))))
           (holds (= (test-port-windows port) (1- failures))
                  "After the port was destroyed, ~d windows exist."
                  (test-port-windows port))
           (holds (eq (not (null (search "could not be destroyed" said)))
                      (= failures 2))
                  "What was said: ~s" said)
           (holds (zerop (test-port-destroy-failures port)))
           (holds (null (test-port-problems port)))
           (holds-nothing-left port))
      (setf (test-port-destroy-failures port) 0)
      (clim3:destroy-port port))))

(defclass session-leaving-zone (clim3:opaque)
  ((%function :initarg :function :reader leaving-function)))

(defmethod clim3-ext:note-disconnected :after
    ((zone session-leaving-zone) port)
  (declare (ignore port))
  (funcall (leaving-function zone)))

;;; A thread takes an event for the window of a thread that has ended, and
;;; so disconnects that window, which runs code of the client.  That code
;;; moves the zone of a timer that is due into a window of the thread.  The
;;; event of the timer is the next that the thread takes, in the same look.
(defproperty session.a-timer-follows-a-zone-that-moved-while-a-window-was-closed
    ((calls (gen-integer-in 0 1)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (mover (make-session-runner port))
         (other (make-session-runner port))
         (noted '())
         (taken :none)
         (timer nil)
         (parked (bt:make-semaphore))
         (hold (bt:make-semaphore))
         (zone (make-session-timer-zone
                (lambda (tag)
                  (push (list tag (bt:current-thread)) noted))))
         (leaving (make-instance 'session-leaving-zone
                    :color (aref *zone-colors* 0)
                    :function
                    (lambda ()
                      (setf (clim3:children (session-runner-zone other)) nil)
                      (setf (clim3:children (session-runner-zone mover))
                            zone)))))
    (unwind-protect
         (progn
           ;; The other thread is in a handler too, so that it is not the
           ;; one that disconnects the window.
           (post-to-runner
            port other
            (lambda ()
              (bt:signal-semaphore parked)
              (clim3:with-baton-released (port)
                (bt:wait-on-semaphore hold :timeout 20))))
           (holds (bt:wait-on-semaphore parked :timeout 20))
           (post-to-runner
            port mover
            (lambda ()
              ;; A thread connects a window and ends while this one is in
              ;; a handler, so nobody has disconnected the window yet.
              (clim3:with-baton-released (port)
                (join-thread-quietly
                 (bt:make-thread
                  (lambda ()
                    (let ((clim3-port:*several-runners-p* t))
                      (clim3-port:call-as-runner
                       port (lambda () (clim3:connect leaving port)))))
                  :name "gone")
                 20))
              (setf (clim3:children (session-runner-zone other)) zone)
              (dotimes (i (1+ calls))
                (clim3-ext:post-event
                 port (list :call
                            (clim3-framebuffer::find-zone-entry port leaving)
                            (constantly nil))))
              (setf timer (clim3:schedule zone 0 :tag :timer :port port))
              (clim3-framebuffer::fire-due-timers port)
              ;; Something else can be there for the thread, such as the
              ;; answer of a font that was asked for.
              (loop for event = (clim3-ext:next-event port)
                    until (null event)
                    do (clim3-framebuffer::dispatch-event port event)
                    until (not (null noted))
                    finally (setf taken (not (null event))))))
           (holds (session-wait-until (lambda () (not (eq taken :none))) 20))
           (holds (eq taken t)
                  "The look that closed the window found nothing more.")
           (holds (equal noted
                         (list (list :timer (session-runner-thread mover))))
                  "Who handled the event of the timer: ~s" noted))
      (bt:signal-semaphore hold)
      (unless (null timer)
        (clim3:cancel timer))
      (end-session-runner port mover)
      (end-session-runner port other)
      (clim3:destroy-port port))))

;;; The frame that owns a reserved request to close is in force only while
;;; an event is taken, and it settles every request that it has reserved.

;;; A handler of a request to close takes the next event by itself, which
;;; is a request to close another window of the thread, on the same port or
;;; on another one, and then leaves.  The request that the handler took is
;;; an event like any other for it, and the one that was being decided is
;;; settled.
(defproperty session.a-handler-that-takes-a-close-itself-leaves-nothing-reserved
    ((other-port-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (second-port (if other-port-p (clim3:make-port :test) port))
         (first (clim3:wrap))
         (second (clim3:wrap))
         (taken :none)
         (seen nil))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (clim3-port:call-as-runner
            port
            (lambda ()
              (clim3-port:call-as-runner
               second-port
               (lambda ()
                 (clim3:connect first port)
                 (clim3:connect second second-port)
                 (let ((first-entry
                         (clim3-framebuffer::find-zone-entry port first))
                       (second-entry
                         (clim3-framebuffer::find-zone-entry second-port
                                                             second)))
                   (clim3-ext:post-event port (list :close first-entry))
                   (clim3-ext:post-event second-port
                                         (list :close second-entry))
                   (catch 'quit
                     (handler-bind
                         ((clim3:close-requested
                            (lambda (condition)
                              (declare (ignore condition))
                              (setf taken
                                    (first (clim3-ext:next-event second-port)))
                              (throw 'quit t))))
                       (clim3:process-events port)))
                   (setf seen
                         (list (not (null (clim3-framebuffer::reserved-close
                                           first-entry)))
                               (not (null (clim3-framebuffer::reserved-close
                                           second-entry)))
                               (clim3-port::mailbox-count
                                (clim3-ext:event-queue port))
                               (clim3-port::mailbox-count
                                (clim3-ext:event-queue second-port)))))))))
           (holds (eq taken :close)
                  "The handler took ~s." taken)
           (holds (equal seen '(nil nil 0 0))
                  "Of: the first window has a reserved request, the second ~
                   has one, how many records wait in the first mailbox, in ~
                   the second: ~s"
                  seen))
      (clim3:destroy-port port)
      (clim3:destroy-port second-port))))

;;; A request to close is taken and then dropped where it is decoded.  It
;;; is settled there, and the request for another window that the thread
;;; takes next is put to it as always.
(defproperty session.a-close-that-is-dropped-where-it-is-decoded-is-settled
    ((way (gen-member :return :throw)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (first (clim3:wrap))
        (second (clim3:wrap))
        (asked '())
        (seen nil))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (clim3-port:call-as-runner
            port
            (lambda ()
              (clim3:connect first port)
              (clim3:connect second port)
              (let ((first-entry (clim3-framebuffer::find-zone-entry port first))
                    (second-entry
                      (clim3-framebuffer::find-zone-entry port second)))
                (setf (test-port-decode-hook port)
                      (lambda (event)
                        (if (eq (second event) first-entry) :drop nil)))
                (clim3-ext:post-event port (list :close first-entry))
                (clim3-ext:post-event port (list :close second-entry))
                (catch 'quit
                  (handler-bind
                      ((clim3:close-requested
                         (lambda (condition)
                           (push (clim3:zone condition) asked)
                           (if (eq way :throw)
                               (throw 'quit t)
                               (continue condition)))))
                    (clim3:process-events port)))
                (setf (test-port-decode-hook port) nil)
                (setf seen
                      (list (not (null (clim3-framebuffer::reserved-close
                                        first-entry)))
                            (not (null (clim3-framebuffer::reserved-close
                                        second-entry)))
                            (clim3-port::mailbox-count
                             (clim3-ext:event-queue port)))))))
           (holds (equal asked (list second))
                  "The handlers were asked about ~d windows." (length asked))
           (holds (equal seen '(nil nil 0))
                  "Of: the first window has a reserved request, the second ~
                   has one, how many records wait: ~s"
                  seen))
      (clim3:destroy-port port))))

;;; What the fifth review found.

;;; A thread refuses a request to close, after another request was dropped
;;; where it was decoded, so the frame has two entries.  At the moment at
;;; which the handling is over and the frame begins to settle them, a
;;; request to end the thread or an interruption that throws arrives.  It
;;; takes effect when both are settled.
(defproperty session.a-frame-is-settled-when-its-thread-is-left-at-the-end
    ((way (gen-member :kill :throw :both)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (first (clim3:wrap))
        (second (clim3:wrap))
        (at-end (bt:make-semaphore))
        (go-on (bt:make-semaphore))
        (done (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (first-entry nil)
        (second-entry nil)
        (met-p nil)
        (asked 0)
        (thread nil))
    (flet ((work ()
             (clim3:connect first port)
             (clim3:connect second port)
             (setf first-entry (clim3-framebuffer::find-zone-entry port first))
             (setf second-entry
                   (clim3-framebuffer::find-zone-entry port second))
             (setf (test-port-decode-hook port)
                   (lambda (event)
                     (if (eq (second event) first-entry) :drop nil)))
             (clim3-ext:post-event port (list :close first-entry))
             (clim3-ext:post-event port (list :close second-entry))
             (dotimes (i 2)
               (catch 'out
                 (handler-bind
                     ((clim3:close-requested
                        (lambda (condition)
                          (incf asked)
                          (continue condition))))
                   (clim3:process-events port)))
               (bt:signal-semaphore done)
               (bt:wait-on-semaphore gate :timeout 20))))
      (unwind-protect
           (call-recording
            'clim3-framebuffer::settle-close
            (lambda (original port entry)
              (when (and (eq entry second-entry)
                         (not met-p)
                         (equal (bt:thread-name (bt:current-thread)) "victim"))
                (setf met-p t)
                (bt:signal-semaphore at-end)
                (bt:wait-on-semaphore go-on :timeout 5))
              (funcall original port entry))
            (lambda ()
              (setf thread
                    (bt:make-thread
                     (lambda ()
                       (let ((clim3-port:*several-runners-p* t))
                         (clim3-port:call-as-runner port #'work)))
                     :name "victim"))
              (holds (bt:wait-on-semaphore at-end :timeout 20)
                     "The frame did not come to settle the request that was ~
                      refused.")
              (when (member way '(:throw :both))
                (bt:interrupt-thread thread (lambda () (throw 'out nil))))
              (when (member way '(:kill :both))
                (kill-thread thread))
              (sleep 1/10)
              (bt:signal-semaphore go-on)
              (if (eq way :throw)
                  (holds (bt:wait-on-semaphore done :timeout 20))
                  (holds (session-wait-until
                          (lambda () (not (bt:thread-alive-p thread))) 20)))
              (let ((seen (list (not (null (clim3-framebuffer::reserved-close
                                            first-entry)))
                                (not (null (clim3-framebuffer::reserved-close
                                            second-entry)))
                                (clim3-port::mailbox-count
                                 (clim3-ext:event-queue port)))))
                (holds (equal seen '(nil nil 0))
                       "Of: the first window has a reserved request, the ~
                        second has one, how many records wait: ~s"
                       seen))
              (when (eq way :throw)
                (clim3-ext:post-event port (list :close second-entry))
                (bt:signal-semaphore gate)
                (holds (bt:wait-on-semaphore done :timeout 20))
                (holds (= asked 2)
                       "The handlers were asked ~d times; a new request is ~
                        the second."
                       asked))))
        (bt:signal-semaphore go-on)
        (bt:signal-semaphore gate)
        (bt:signal-semaphore gate)
        (unless (null thread)
          (join-thread-quietly thread 20))
        (clim3:destroy-port port)))))

;;; A request to close the same window arrives while a handler decides, and
;;; the handler refuses.  The thread is left at the moment at which the
;;; deciding is over.  The request that came meanwhile is part of the one
;;; that was decided all the same, and is not put to a thread again.
(defproperty session.a-request-that-came-meanwhile-is-merged-when-the-thread-is-left
    ((way (gen-member :kill :throw)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (at-end (bt:make-semaphore))
        (go-on (bt:make-semaphore))
        (done (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (entry nil)
        (met-p nil)
        (asked 0)
        (thread nil))
    (flet ((work ()
             (clim3:connect zone port)
             (setf entry (clim3-framebuffer::find-zone-entry port zone))
             (clim3-ext:post-event port (list :close entry))
             (dotimes (i 2)
               (catch 'out
                 (handler-bind
                     ((clim3:close-requested
                        (lambda (condition)
                          (incf asked)
                          (clim3-ext:post-event port (list :close entry))
                          (continue condition))))
                   (clim3:process-events port)))
               (bt:signal-semaphore done)
               (bt:wait-on-semaphore gate :timeout 20))))
      (unwind-protect
           (call-recording
            'clim3-framebuffer::end-deciding
            (lambda (original port entry)
              (when (and (not met-p)
                         (equal (bt:thread-name (bt:current-thread)) "victim"))
                (setf met-p t)
                (bt:signal-semaphore at-end)
                (bt:wait-on-semaphore go-on :timeout 5))
              (funcall original port entry))
            (lambda ()
              (setf thread
                    (bt:make-thread
                     (lambda ()
                       (let ((clim3-port:*several-runners-p* t))
                         (clim3-port:call-as-runner port #'work)))
                     :name "victim"))
              (holds (bt:wait-on-semaphore at-end :timeout 20)
                     "The thread did not come to the end of deciding.")
              (ecase way
                (:throw (bt:interrupt-thread thread
                                             (lambda () (throw 'out nil))))
                (:kill (kill-thread thread)))
              (sleep 1/10)
              (bt:signal-semaphore go-on)
              (if (eq way :throw)
                  (holds (bt:wait-on-semaphore done :timeout 20))
                  (holds (session-wait-until
                          (lambda () (not (bt:thread-alive-p thread))) 20)))
              (holds (zerop (clim3-port::mailbox-count
                             (clim3-ext:event-queue port)))
                     "The request that came while the handler ran is still ~
                      there.")
              (when (eq way :throw)
                (bt:signal-semaphore gate)
                (holds (bt:wait-on-semaphore done :timeout 20))
                (holds (= asked 1)
                       "The handlers were asked ~d times." asked))))
        (bt:signal-semaphore go-on)
        (bt:signal-semaphore gate)
        (bt:signal-semaphore gate)
        (unless (null thread)
          (join-thread-quietly thread 20))
        (clim3:destroy-port port)))))

;;; A handler cancels the deadline that expires while it runs.  The deadline
;;; is cancelled after the event is handled too, so what the caller does
;;; next is not left by it.
(defproperty session.a-deadline-that-a-handler-cancels-stays-cancelled
    ((events (gen-integer-in 1 2)))
    (:suite :clim3.properties.session
     :skip-when (if (deadlines-p) nil "This Lisp has no deadlines."))
  (let* ((port (clim3:make-port :test))
         (zone (clim3:wrap))
         (first (bt:make-lock "first"))
         (second (bt:make-lock "second"))
         (held (bt:make-semaphore))
         (ran 0)
         (result nil)
         (holders
           (loop for (lock seconds) in (list (list first 3/10)
                                             (list second 6/10))
                 collect (let ((lock lock) (seconds seconds))
                           (bt:make-thread
                            (lambda ()
                              (bt:with-lock-held (lock)
                                (bt:signal-semaphore held)
                                (sleep seconds)))
                            :name "holder")))))
    (unwind-protect
         (let ((clim3-port:*several-runners-p* t))
           (holds (bt:wait-on-semaphore held :timeout 20))
           (holds (bt:wait-on-semaphore held :timeout 20))
           (clim3-port:call-as-runner
            port
            (lambda ()
              (clim3:connect zone port)
              (dotimes (i events)
                (clim3-ext:post-event
                 port
                 (list :call nil
                       (lambda ()
                         (call-cancelling-deadline
                          (lambda ()
                            (bt:with-lock-held (first)
                              (incf ran))))))))
              (setf result
                    (call-with-deadline
                     1/10
                     (lambda ()
                       ;; An event that takes long is the last of its turn.
                       (dotimes (i events)
                         (clim3:process-events port))
                       (bt:with-lock-held (second)
                         :returned))))))
           (holds (= ran events))
           (holds (eq result :returned)
                  "The deadline that the handler cancelled expired later: ~s."
                  result))
      (mapc (lambda (holder) (join-thread-quietly holder 20)) holders)
      (clim3:destroy-port port))))

(defclass session-printed-zone (clim3:opaque) ())

;;; A function that is called when a zone of that class is printed, or NIL.
(defvar *session-printing-hook* nil)

(defmethod print-object :before ((zone session-printed-zone) stream)
  (declare (ignore stream))
  (unless (null *session-printing-hook*)
    (funcall *session-printing-hook*)))

;;; Several windows could not be destroyed.  When the port is destroyed and
;;; that is left, by a throw from the window system or from what is said
;;; about a window, every window that is not finished stays with the port,
;;; the port is not done, and the next call goes on with them.
(defproperty session.windows-that-could-not-be-destroyed-stay-until-they-are
    ((count (gen-integer-in 2 3))
     (at (gen-integer-in 0 2))
     (where (gen-member :retry :report)))
    (:suite :clim3.properties.session)
  (when (>= at count)
    (discard))
  (let ((port (clim3:make-port :test))
        (zones (loop repeat count
                     collect (make-instance 'session-printed-zone
                               :color (aref *zone-colors* 0))))
        (calls 0))
    (flet ((debts ()
             (length (clim3-framebuffer::undestroyed port)))
           (leave-at ()
             (when (= (1- (incf calls)) at)
               (throw 'left :left))))
      (unwind-protect
           (progn
             (dolist (zone zones)
               (clim3:connect zone port))
             (setf (test-port-destroy-failures port) count)
             (dolist (zone zones)
               (handler-case (clim3:disconnect zone port)
                 (native-failure () nil)))
             (holds (= (debts) count))
             (holds (= (test-port-windows port) count))
             (let ((result
                     (with-output-to-string (*error-output*)
                       (ecase where
                         (:retry
                          (setf (test-port-destroy-hook port)
                                (lambda (entry)
                                  (declare (ignore entry))
                                  (leave-at)))
                          (holds (eq (catch 'left (clim3:destroy-port port))
                                     :left)))
                         (:report
                          (setf (test-port-destroy-failures port) count)
                          (let ((*session-printing-hook* #'leave-at))
                            (holds (eq (catch 'left (clim3:destroy-port port))
                                       :left))))))))
               (declare (ignore result)))
             (setf (test-port-destroy-hook port) nil)
             (setf (test-port-destroy-failures port) 0)
             (holds (not (eq (session-destroy-stage port) :done))
                    "The port is done with windows that are not finished.")
             (holds (= (debts) (- count at))
                    "After the destruction was left at window ~d of ~d, ~d ~
                     are kept."
                    at count (debts))
             (holds (= (test-port-windows port)
                       (if (eq where :retry) (- count at) count)))
             (with-output-to-string (*error-output*)
               (holds (eq (clim3:destroy-port port) t)))
             (holds (eq (session-destroy-stage port) :done))
             (holds (zerop (debts)))
             ;; A window about which it was said that it could not be
             ;; destroyed is not tried again.
             (holds (= (test-port-windows port)
                       (if (eq where :retry) 0 at))
                    "After the port was destroyed, ~d windows exist."
                    (test-port-windows port))
             (holds (null (test-port-problems port)))
             (holds-nothing-left port))
        (setf (test-port-destroy-hook port) nil)
        (setf (test-port-destroy-failures port) 0)
        (clim3:destroy-port port)))))

;;; The error for a thread that stands in the row is signaled where the
;;; wait for the baton could be left, so a handler of it can be left too.
(defproperty session.the-error-of-the-row-is-signaled-where-the-wait-can-be-left
    ((timeout-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (entered (bt:make-semaphore))
         (release (bt:make-semaphore))
         (result :none)
         (nested-p nil)
         (holder (bt:make-thread
                  (lambda ()
                    (clim3-framebuffer::take-baton baton)
                    (bt:signal-semaphore entered)
                    (bt:wait-on-semaphore release :timeout 20)
                    (clim3-framebuffer::give-baton baton))
                  :name "holder"))
         (waiter nil))
    (holds (bt:wait-on-semaphore entered :timeout 20))
    (setf waiter
          (bt:make-thread
           (lambda ()
             (let ((clim3-framebuffer::*transition-hook*
                     (lambda (name)
                       (when (and (eq name :waiting) (not nested-p))
                         (setf nested-p t)
                         (let ((allowed-p :not-signaled))
                           (handler-case
                               (handler-bind
                                   ((clim3-framebuffer::waits-already
                                      (lambda (condition)
                                        (declare (ignore condition))
                                        (setf allowed-p
                                              (clim3-runtime:leaving-allowed-p)))))
                                 (if timeout-p
                                     (clim3-framebuffer::take-baton
                                      baton :timeout 1/2)
                                     (clim3-framebuffer::take-baton baton)))
                             (error () nil))
                           (setf result allowed-p))))))
               (clim3-framebuffer::take-baton baton)
               (clim3-framebuffer::give-baton baton)))
           :name "waiter"))
    (unwind-protect
         (progn
           (holds (session-wait-until (lambda () (not (eq result :none))) 3))
           (holds (eq result t)
                  "In the handler of the error, the thread can be left: ~s."
                  result))
      (bt:signal-semaphore release)
      (join-thread-quietly holder 20)
      (unless (session-wait-until
               (lambda () (not (bt:thread-alive-p waiter))) 5)
        (kill-thread waiter)
        (join-thread-quietly waiter 20)))
    (holds (session-baton-free-p baton))))

;;; A stream that calls ACT with each character.
(defclass session-acting-stream
    (trivial-gray-streams:fundamental-character-output-stream)
  ((%act :initarg :act :reader act)))

(defmethod trivial-gray-streams:stream-write-char
    ((stream session-acting-stream) character)
  (funcall (act stream) character)
  character)

(defmethod trivial-gray-streams:stream-line-column
    ((stream session-acting-stream))
  nil)

;;; A thread that takes the baton back after a wait runs no code of a
;;; client until it has it: what leaves from the stream of *ERROR-OUTPUT*
;;; leaves with the baton, so the cleanup forms outside run with it.
(defproperty session.no-code-of-a-stream-runs-while-the-baton-is-taken-back
    ((way (gen-member :throw :nested)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (go (bt:make-semaphore))
         (ready (bt:make-semaphore))
         (release (bt:make-semaphore))
         (acted-p nil)
         (status :none)
         (held :none)
         (holder (bt:make-thread
                  (lambda ()
                    (bt:wait-on-semaphore go :timeout 20)
                    (clim3-framebuffer::call-with-baton
                     baton
                     (lambda ()
                       (bt:signal-semaphore ready)
                       (bt:wait-on-semaphore release :timeout 20))))
                  :name "holder"))
         (victim
           (bt:make-thread
            (lambda ()
              (let ((clim3-framebuffer::*baton-report-seconds* 0)
                    (*error-output*
                      (make-instance
                       'session-acting-stream
                       :act (lambda (character)
                              (declare (ignore character))
                              (unless acted-p
                                (setf acted-p t)
                                (ecase way
                                  (:throw (throw 'out :thrown))
                                  (:nested
                                   (handler-bind
                                       ((clim3-framebuffer::waits-already
                                          (lambda (condition)
                                            (declare (ignore condition))
                                            (throw 'out :refused))))
                                     (clim3-framebuffer::call-with-baton
                                      baton
                                      (lambda () (throw 'out :thrown)))))))))))
                (clim3-framebuffer::take-baton baton)
                (setf status
                      (catch 'out
                        (unwind-protect
                             (clim3-framebuffer::call-without-baton
                              baton
                              (lambda ()
                                (bt:signal-semaphore go)
                                (bt:wait-on-semaphore ready :timeout 20)))
                          (setf held (clim3-framebuffer::holds-baton-p baton))
                          (clim3-framebuffer::give-baton baton))))))
            :name "victim")))
    (unwind-protect
         (progn
           (session-wait-until
            (lambda ()
              (or (not (eq held :none))
                  (find victim (clim3-framebuffer::baton-row baton)
                        :key #'car)))
            5)
           (sleep 1/10)
           (bt:signal-semaphore release)
           (holds (session-wait-until
                   (lambda () (not (bt:thread-alive-p victim))) 10))
           (holds (eq held t)
                  "The cleanup outside has the baton: ~s." held)
           (holds (eq status :thrown)
                  "The stream is written to with the baton: ~s." status))
      (bt:signal-semaphore release)
      (join-thread-quietly holder 20)
      (when (bt:thread-alive-p victim)
        (kill-thread victim)
        (join-thread-quietly victim 20)))
    (holds (null (clim3-framebuffer::baton-row baton)))
    (holds (session-baton-free-p baton))))

;;; A thread that has waited long says so once, with the thread that had
;;; the baton: while it waits, or, if it takes the baton back, when it has
;;; it.
(defproperty session.a-long-wait-for-the-baton-is-reported-once
    ((retake-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((baton (clim3-framebuffer::make-baton))
         (go (bt:make-semaphore))
         (ready (bt:make-semaphore))
         (release (bt:make-semaphore))
         (text (make-string-output-stream))
         (with-baton 0)
         (without-baton 0)
         (holder (bt:make-thread
                  (lambda ()
                    (bt:wait-on-semaphore go :timeout 20)
                    (clim3-framebuffer::call-with-baton
                     baton
                     (lambda ()
                       (bt:signal-semaphore ready)
                       (bt:wait-on-semaphore release :timeout 20))))
                  :name "holder of the baton"))
         (waiter
           (bt:make-thread
            (lambda ()
              (let ((clim3-framebuffer::*baton-report-seconds* 0)
                    (*error-output*
                      (make-instance
                       'session-acting-stream
                       :act (lambda (character)
                              (if (clim3-framebuffer::holds-baton-p baton)
                                  (incf with-baton)
                                  (incf without-baton))
                              (write-char character text)))))
                (cond (retake-p
                       (clim3-framebuffer::take-baton baton)
                       (clim3-framebuffer::call-without-baton
                        baton
                        (lambda ()
                          (bt:signal-semaphore go)
                          (bt:wait-on-semaphore ready :timeout 20))))
                      (t
                       (bt:signal-semaphore go)
                       (bt:wait-on-semaphore ready :timeout 20)
                       (clim3-framebuffer::take-baton baton)))
                (clim3-framebuffer::give-baton baton)))
            :name "waiter for the baton")))
    (unwind-protect
         (progn
           (holds (session-wait-until
                   (lambda ()
                     (find waiter (clim3-framebuffer::baton-row baton)
                           :key #'car))
                   5))
           (sleep 3/10)
           (bt:signal-semaphore release)
           (holds (session-wait-until
                   (lambda () (not (bt:thread-alive-p waiter))) 10)))
      (bt:signal-semaphore release)
      (join-thread-quietly holder 20)
      (when (bt:thread-alive-p waiter)
        (kill-thread waiter)
        (join-thread-quietly waiter 20)))
    (let* ((text (get-output-stream-string text))
           (first (search "has waited" text)))
      (holds (and first (not (search "has waited" text :start2 (1+ first))))
             "One message: ~s." text)
      (holds (search "holder of the baton" text)
             "The message names the holder: ~s." text)
      (holds (search "waiter for the baton" text)
             "The message names the thread that waited: ~s." text)
      (if retake-p
          (holds (zerop without-baton)
                 "~d characters are written without the baton." without-baton)
          (holds (zerop with-baton)
                 "~d characters are written with the baton." with-baton)))
    (holds (session-baton-free-p baton))))

;;; What becomes of each record.
;;;
;;; Every record that is put into the mailbox of a port gets exactly one
;;; outcome, and it gets it at the moment at which it leaves the list, not
;;; by what is true later.  The log below notes each record when it is put
;;; in, when it is replaced by a later one of its kind, and when it is
;;; taken out, with the thread that does it, the reason, the thread that
;;; the record was for at that moment and whether that thread ran the loop.
;;; For a record of any kind it notes when a thread begins to handle it,
;;; with whether that thread has the baton and whose window it is then,
;;; when the handler of the library or of the test has in fact run, and
;;; whether handling has ended or has been left.

(defstruct (record-log (:constructor make-record-log (port)))
  (lock (bt:make-lock "record log"))
  port
  ;; Each note is a list: the event, what happened, the thread, more.
  (notes '())
  ;; For each thread, what it last answered when it was asked whether a
  ;; record is its own.
  (claims '())
  ;; For the event that delivers a timer, the record of that timer.
  (aliases '())
  ;; The calls of the test, whose function notes that it has run.
  (calls '()))

;;; Why the current thread takes records out of the list, if that is known
;;; where it happens.
(defvar *record-reason* nil)

(defun note-record (log event what &optional more)
  (bt:with-lock-held ((record-log-lock log))
    (push (list event what (bt:current-thread) more) (record-log-notes log))))

;;; The code of a client itself, not what calls it, notes that it runs for
;;; the record that its thread is handling: the handler of a timer with
;;; its client, and a handler of CLOSE-REQUESTED with the zone that it is
;;; asked about.
(defun note-callback (client)
  (let ((log *record-log*))
    (unless (or (null log) (null *handled-record*))
      (note-record log *handled-record* :ran client))))

(defun note-asked (condition)
  (let ((log *record-log*))
    (unless (or (null log) (null *handled-record*))
      (note-record log *handled-record* :asked (clim3:zone condition)))))

(defun note-handler-ran (log)
  (unless (null *handled-record*)
    (note-record log *handled-record* :ran)))

(defun record-close-p (event)
  (member (first event) '(:close :closed :lost)))

(defun record-timer-zone (event)
  "The zone of the timer of EVENT, or NIL if EVENT is not the event of a
timer of a zone."
  (if (eq (first event) :timer)
      (let ((client (clim3-port:client (third event))))
        (if (clim3:zone-p client) client nil))
      nil))

(defun record-entry (port event)
  "The entry of the window of EVENT if PORT has that window, or NIL.  For
the event of a timer of a zone it is the window in which that zone is now,
whatever the event says."
  (let ((zone (record-timer-zone event)))
    (if (null zone)
        (let ((entry (second event)))
          (if (and (typep entry 'clim3-framebuffer::zone-entry)
                   (member entry (clim3-framebuffer::zone-entries port)
                           :test #'eq))
              entry
              nil))
        (let ((root (values (clim3-ext:root-zone zone))))
          (if (eq (clim3-ext:parent root) port)
              (clim3-framebuffer::find-zone-entry port root)
              nil)))))

(defun record-target (port event token)
  "The thread that EVENT is for now, and whether its window is known.  The
caller holds the lock of the mailbox."
  (cond ((and (null (second event)) (null (record-timer-zone event)))
         (values token t))
        ((null (record-entry port event))
         (values nil nil))
        (t
         (values (clim3-framebuffer::owner (record-entry port event)) t))))

(defun record-facts (port event token)
  "What is true of EVENT, which is in the mailbox of PORT with TOKEN: the
thread that it is for, whether that thread lives, whether its window is
known, whether that thread runs the loop, and whether it is a request to
close that is put to a thread.  The caller holds the lock of the mailbox."
  (multiple-value-bind (target known-p) (record-target port event token)
    (let ((entry (record-entry port event)))
      (list target
            (or (null target) (bt:thread-alive-p target))
            known-p
            (and (not (null target))
                 (clim3-framebuffer::active-runner-p port target))
            (and (not (null entry))
                 (eq (clim3-framebuffer::reserved-close entry) event))))))

(defun call-with-record-log (port function)
  "Call FUNCTION with a log of what becomes of the records of PORT."
  (let ((log (make-record-log port))
        (mailbox (clim3-ext:event-queue port))
        (baton (session-baton port))
        (names '()))
    (labels ((wrap (name wrapper)
               (push name names)
               (wrap-function name 'record-log wrapper))
             (reason (name reason &optional always-p)
               (wrap name
                     (lambda (original &rest arguments)
                       (let ((*record-reason* (if always-p
                                                  reason
                                                  (or *record-reason* reason))))
                         (apply original arguments)))))
             (ran (name)
               (wrap name
                     (lambda (original &rest arguments)
                       (note-handler-ran log)
                       (apply original arguments)))))
      (unwind-protect
           (progn
             (setf *record-log* log)
             (wrap 'clim3-port::append-record
                   (lambda (original box event token)
                     (when (eq box mailbox)
                       (note-record log event :born))
                     (funcall original box event token)))
             (wrap 'clim3-port::replaces-p
                   (lambda (original new old)
                     (let ((result (funcall original new old)))
                       (when result
                         (note-record log old :merged)
                         (note-record log new :born))
                       result)))
             (wrap 'clim3-framebuffer::claim-event
                   (lambda (original port thread event token &optional take-p)
                     (let ((claim (funcall original port thread event token
                                           take-p)))
                       (bt:with-lock-held ((record-log-lock log))
                         (setf (getf (record-log-claims log) thread) claim))
                       claim)))
             (wrap 'clim3-port::remove-record
                   (lambda (original box previous cell)
                     (when (and (eq box mailbox) (not (null (car cell))))
                       (let* ((event (car (car cell)))
                              (thread (bt:current-thread))
                              (claim (bt:with-lock-held ((record-log-lock log))
                                       (getf (record-log-claims log) thread))))
                         (note-record
                          log event :gone
                          (cons (cond ((not (null *record-reason*))
                                       *record-reason*)
                                      ((eq claim :drop) :dropped)
                                      ((eq claim :take) :claimed)
                                      (t :unknown))
                                (record-facts port event (cdr (car cell)))))))
                     (funcall original box previous cell)))
             (wrap 'clim3-framebuffer::take-firing
                   (lambda (original port thread event)
                     (let ((call (funcall original port thread event)))
                       (unless (null call)
                         (bt:with-lock-held ((record-log-lock log))
                           (push (cons call event) (record-log-aliases log))))
                       call)))
             (wrap 'clim3-framebuffer::dispatch-event
                   (lambda (original port event)
                     (let* ((record (or (bt:with-lock-held ((record-log-lock log))
                                          (cdr (assoc event
                                                      (record-log-aliases log)
                                                      :test #'eq)))
                                        event))
                            (entry (record-entry port record))
                            (ended-p nil))
                       (if (and (not (null (second event)))
                                (null (record-entry port event)))
                           (progn
                             (note-record log record :skipped)
                             (funcall original port event))
                           (let ((*handled-record* record))
                             (note-record
                              log record :started
                              (list (clim3-framebuffer::holds-baton-p baton)
                                    (if (null entry)
                                        nil
                                        (clim3-framebuffer::owner entry))))
                             (unwind-protect
                                  (multiple-value-prog1
                                      (funcall original port event)
                                    (setf ended-p t))
                               (note-record log record
                                            (if ended-p :ended :left))))))))
             (wrap 'clim3-framebuffer::deliver-timer
                   (lambda (original port timer)
                     (when (and (clim3-port:timer-cancelled-p timer)
                                (not (null *handled-record*)))
                       (note-record log *handled-record* :cancelled-late))
                     (funcall original port timer)))
             (wrap 'clim3-framebuffer::reserve-close
                   (lambda (original entry event)
                     (note-record log event :reserved)
                     (funcall original entry event)))
             (ran 'clim3-framebuffer::handle-pointer-position)
             (ran 'clim3-framebuffer::handle-close-request)
             (ran 'clim3-framebuffer::handle-destruction)
             (reason 'clim3-framebuffer::begin-close :window)
             (reason 'clim3-framebuffer::settle-firing :claimed)
             (reason 'clim3-framebuffer::end-deciding :deciding-ended)
             (reason 'clim3-framebuffer::settle-close :refused)
             (reason 'clim3-port:cancel-timer :cancelled t)
             (reason 'clim3-port:mailbox-clear :port)
             (reason 'clim3-port:delete-records-if :deleted)
             (funcall function log))
        (setf *record-log* nil)
        (dolist (name names)
          (unwrap-function name 'record-log))))))

(defun post-noted-call (log port entry function &key token)
  "Post a call of FUNCTION for the window of ENTRY, or for the thread TOKEN,
that notes in LOG that it has run.  Return the event."
  (let ((event (list :call entry
                     (lambda ()
                       (note-handler-ran log)
                       (funcall function)))))
    (bt:with-lock-held ((record-log-lock log))
      (push event (record-log-calls log)))
    (if (null entry)
        (clim3-port:mailbox-push (clim3-ext:event-queue port) event :token token)
        (clim3-ext:post-event port event))
    event))

(defun pending-record-fault (port event)
  "Return NIL if EVENT may wait in the mailbox of PORT when nothing happens
any more, or else what is wrong with that."
  (let ((mailbox (clim3-ext:event-queue port)))
    (clim3-port:with-mailbox-locked (mailbox)
      (let ((record (find-if (lambda (record)
                               (and (not (null record)) (eq (car record) event)))
                             (clim3-port::mailbox-events mailbox))))
        (if (null record)
            nil
            (destructuring-bind (target alive-p known-p running-p reserved-p)
                (record-facts port event (cdr record))
              (cond ((not known-p)
                     "waits for a window that is gone")
                    (reserved-p
                     (format nil "is still put to ~s" target))
                    ((null target)
                     (if (null (clim3-framebuffer::live-runners port))
                         nil
                         "waits though it is for whoever looks"))
                    ((not alive-p)
                     (format nil "waits for ~s, which has ended" target))
                    (running-p
                     (format nil "waits though ~s runs the loop" target))
                    (t
                     nil))))))))

(defun record-outcomes (log leavers)
  "Return a list with the outcome of each record in LOG, as a list of the
event and a keyword, in the order in which the records were put in, and a
list of what is wrong.  LEAVERS are the threads that have left what they
were doing; the record that such a thread had taken last and not begun to
handle went with it."
  (let* ((port (record-log-port log))
         (mailbox (clim3-ext:event-queue port))
         (notes (reverse (bt:with-lock-held ((record-log-lock log))
                           (copy-list (record-log-notes log)))))
         (calls (bt:with-lock-held ((record-log-lock log))
                  (copy-list (record-log-calls log))))
         (events '())
         (outcomes '())
         (wrong '()))
    (dolist (note notes)
      (when (eq (second note) :born)
        (pushnew (first note) events :test #'eq)))
    (setf events (reverse events))
    (flet ((notes-of (event what)
             (remove-if-not (lambda (note)
                              (and (eq (first note) event)
                                   (eq (second note) what)))
                            notes))
           (wrong (event control &rest arguments)
             (push (list* (first event) (apply #'format nil control arguments))
                   wrong)))
      (dolist (event events)
        (let* ((gone (notes-of event :gone))
               (merged (notes-of event :merged))
               (started (notes-of event :started))
               (ended (notes-of event :ended))
               (left (notes-of event :left))
               (ran (notes-of event :ran))
               (asked (notes-of event :asked))
               (reserved (notes-of event :reserved))
               (skipped (notes-of event :skipped))
               (late (notes-of event :cancelled-late))
               (close-p (record-close-p event))
               (starter (if (null started) nil (third (first started))))
               ;; Whether what handles a record of this kind notes that it
               ;; has run.
               (noting-p (or (member event calls :test #'eq)
                             (member (first event)
                                     '(:motion :timer :close :closed :lost
                                       :destroy))))
               (outcome nil))
          (flet ((handled ()
                   ;; The thread that took the record has begun to handle
                   ;; it, and then the handler has run to its end, or the
                   ;; thread has left it.  A thread that leaves between
                   ;; the two takes along the one record that it has in
                   ;; its hand.
                   (let ((taker (third (first gone))))
                     (cond ((null started)
                            (if (and (member taker leavers :test #'eq)
                                     (null (rest (member
                                                  (first gone)
                                                  (remove-if-not
                                                   (lambda (note)
                                                     (and (eq (second note) :gone)
                                                          (eq (third note) taker)))
                                                   notes)))))
                                (setf outcome :abandoned)
                                (wrong event "was taken by ~s and never handled"
                                       taker)))
                           ((not (null late))
                            (setf outcome :cancelled))
                           ((not (null ended))
                            (if (and noting-p (null ran))
                                (wrong event "was begun by ~s and ended, and ~
                                              its handler never ran"
                                       starter)
                                (setf outcome :handled)))
                           ((not (null left))
                            ;; What destroys the port ends by leaving.
                            (setf outcome (if (and (eq (first event) :destroy)
                                                   (not (null ran)))
                                              :handled
                                              :abandoned)))
                           (t
                            (wrong event "is still being handled by ~s"
                                   starter))))))
            (cond ((> (+ (length gone) (length merged)) 1)
                   (wrong event "has left the list more than once: ~s"
                          (mapcar (lambda (note) (first (fourth note))) gone)))
                  ((not (null merged))
                   (setf outcome :merged))
                  ((null gone)
                   (cond ((not (clim3-port:with-mailbox-locked (mailbox)
                                 (clim3-port:record-present-p mailbox event)))
                          (wrong event "is not in the list and never left it"))
                         (t
                          (setf outcome :pending)
                          (let ((fault (pending-record-fault port event)))
                            (unless (null fault)
                              (wrong event "~a" fault))))))
                  (t
                   (destructuring-bind
                       (reason target alive-p known-p running-p reserved-p)
                       (fourth (first gone))
                     (let ((taker (third (first gone))))
                       (ecase reason
                         (:claimed
                          (cond ((or (not known-p) (not (null skipped)))
                                 ;; Also a window that went while the
                                 ;; thread had the record in its hand.
                                 (setf outcome :revoked-with-its-window))
                                ((and (not (null target)) (not alive-p))
                                 (setf outcome :dropped-with-its-thread))
                                ((or (null target) (eq target taker))
                                 (handled))
                                ;; The window of a thread that does not run
                                ;; the loop is closed for it.
                                ((and close-p (not running-p))
                                 (setf outcome :closed-for-its-thread)
                                 (let ((entry (record-entry port event)))
                                   (unless (or (null entry)
                                               (clim3-framebuffer::active-runner-p
                                                port
                                                (clim3-framebuffer::owner entry)))
                                     (wrong event "was taken by ~s to close ~
                                                   the window of ~s, which is ~
                                                   still there"
                                            taker target))))
                                (t
                                 (wrong event "was for ~s and was taken by ~s"
                                        target taker))))
                         (:dropped
                          (if alive-p
                              (wrong event "was dropped though ~s lives" target)
                              (setf outcome :dropped-with-its-thread)))
                         (:window
                          ;; The thread that was asked closes the window, or
                          ;; the window goes for another reason.
                          (setf outcome (if (and close-p reserved-p
                                                 (eq taker starter))
                                            :closed
                                            :revoked-with-its-window)))
                         (:port (setf outcome :revoked-with-the-port))
                         (:cancelled
                          (if (eq (first event) :timer)
                              (setf outcome :cancelled)
                              (wrong event "was cancelled like a timer")))
                         (:deciding-ended
                          (cond ((not close-p)
                                 (wrong event "was deleted like a request to ~
                                               close"))
                                ((not reserved-p)
                                 (setf outcome :part-of-another-request))
                                ((eq taker target)
                                 (setf outcome :refused))
                                (t
                                 (wrong event "was put to ~s and refused by ~s"
                                        target taker))))
                         ;; The thread that the request was put to is done
                         ;; with it, and the window is still there.
                         (:refused
                          (if (and close-p reserved-p (eq taker target))
                              (setf outcome :refused)
                              (wrong event "was settled by ~s like a request ~
                                            that was put to it"
                                     taker)))
                         (:deleted
                          (wrong event "was deleted for no known reason"))
                         (:unknown
                          (wrong event "left the list for no known reason")))))))
            (when (> (length started) 1)
              (wrong event "was handled ~d times" (length started)))
            (unless (null started)
              (destructuring-bind (baton-p owner) (fourth (first started))
                (unless baton-p
                  (wrong event "was handled by ~s without the baton" starter))
                (unless (or (null owner) (eq owner starter)
                            (not (bt:thread-alive-p owner)))
                  (wrong event "was handled by ~s in the window of ~s"
                         starter owner)))
              (unless (member outcome
                              (if close-p
                                  '(:handled :abandoned :closed :refused
                                    :revoked-with-its-window
                                    :revoked-with-the-port nil)
                                  '(:handled :abandoned :cancelled nil)))
                (wrong event "was handled and is ~s" outcome))
              (when (and (not close-p) (not (null gone))
                         (not (eq starter (third (first gone)))))
                (wrong event "was taken by ~s and handled by ~s"
                       (third (first gone)) starter)))
            (when (and (not (null skipped))
                       (not (eq outcome :revoked-with-its-window)))
              (wrong event "was not handled because its window is gone, and ~
                            is ~s"
                     outcome))
            (when (and (eq outcome :closed) (null ran))
              (wrong event "is ~s though nobody was asked" outcome))
            ;; What handles the record runs once, in the thread that has
            ;; begun, also when that thread leaves afterwards.
            (when (> (length ran) 1)
              (wrong event "had its handler run ~d times" (length ran)))
            (dolist (note ran)
              (unless (eq (third note) starter)
                (wrong event "was begun by ~s, and its handler ran in ~s"
                       starter (third note))))
            (when (eq (first event) :timer)
              (dolist (note ran)
                (unless (eq (fourth note) (clim3-port:client (third event)))
                  (wrong event "is the event of a timer of ~s, and the ~
                                handler of ~s ran"
                         (clim3-port:client (third event)) (fourth note)))))
            ;; A request to close whose handling ends has been put to the
            ;; handlers, once, in the thread that it was reserved for; one
            ;; that is left before that is refused without it.
            (when (eq (first event) :close)
              (when (> (length asked) 1)
                (wrong event "was put to the handlers ~d times" (length asked)))
              (when (and (not (null ended)) (/= (length asked) 1))
                (wrong event "was begun by ~s and ended, and the handlers ~
                              were asked ~d times"
                       starter (length asked)))
              (dolist (note asked)
                (unless (eq (third note) starter)
                  (wrong event "was begun by ~s, and a handler in ~s was asked"
                         starter (third note)))
                (unless (and (typep (second event) 'clim3-framebuffer::zone-entry)
                             (eq (fourth note)
                                 (clim3-framebuffer::zone (second event))))
                  (wrong event "is for another window than the one that the ~
                                handler was asked about")))
              (when (> (length reserved) 1)
                (wrong event "was reserved ~d times" (length reserved)))
              (when (and (not (null reserved)) (not (null started))
                         (not (eq (third (first reserved)) starter)))
                (wrong event "was reserved by ~s and begun by ~s"
                       (third (first reserved)) starter)))
            (push (list event outcome) outcomes))))
      ;; What is for a thread, it takes in the order of arrival, and to
      ;; reserve a request to close is to take it.  A
      ;; handler can begin later than those of records that were taken
      ;; after its own, when the thread handles events between the taking
      ;; and the handler; and what was for another thread becomes free
      ;; only when that thread has ended or runs no more.
      (let ((order (remove-if-not (lambda (note)
                                    (or (eq (second note) :reserved)
                                        (and (eq (second note) :gone)
                                             (eq (first (fourth note)) :claimed)
                                             (eq (second (fourth note))
                                                 (third note)))))
                                  notes))
            (threads '()))
        (dolist (note order)
          (pushnew (third note) threads :test #'eq))
        (dolist (thread threads)
          (let ((positions (loop for note in order
                                 when (eq (third note) thread)
                                   collect (position (first note) events
                                                     :test #'eq))))
            (unless (equal positions (sort (copy-list positions) #'<))
              (push (list :order
                          (format nil "~s took its records in the order ~s"
                                  thread positions))
                    wrong))))))
    (values (reverse outcomes) (reverse wrong))))

;;; Return true if a thread passes PLACE in SCENE for certain.
(defun record-scene-reaches-p (place scene)
  (case place
    (:started (eq scene :calls))
    ((:destroying :drained :leaving) (eq scene :destroy))
    (:detached (member scene '(:disconnect :destroy)))
    (:decided (member scene '(:close :one-close)))
    (t t)))

;;; A thread that runs the loop comes to one of the places between two
;;; transitions while records of every kind are under way: calls for both
;;; threads, calls for the thread itself, moves, requests to close, events
;;; of timers, and what follows when the thread disconnects the first of
;;; its two windows or destroys the port.  The requests to close come as
;;; several, of which the thread refuses the first, or as a single one.  There it is ended, or it leaves
;;; by a throw, or it goes on; or a deadline of the Lisp runs out while
;;; another thread holds the lock that the next step needs; or it destroys
;;; the port from where it is; or it enters the debugger and handles its
;;; events from there while another thread has the baton; or the window
;;; system refuses once to destroy a window for it, and it goes on or
;;; leaves by a throw.  In the scene with requests to close, the places
;;; between the taking of an event and its handler count for a request to
;;; close only.  The thread had
;;; to wait for the baton when it began, because the other thread was in a
;;; handler.  Each record gets exactly one outcome that is right at the
;;; moment at which it leaves the list, no handler runs without the baton
;;; or in the window of another thread, and what the other thread is to
;;; handle, it handles.
(defproperty session.every-record-has-one-outcome
    ((place (apply #'gen-member clim3-framebuffer::*transition-places*))
     (way (gen-member :kill :throw :continue :deadline :destroy :debugger
                      :native :native-throw))
     (scene (gen-member :calls :close :one-close :timer :disconnect :destroy))
     (occurrence (gen-integer-in 1 5)))
    (:suite :clim3.properties.session)
  (when (and (eq way :deadline) (not (deadlines-p)))
    (discard))
  (let* ((port (clim3:make-port :test))
         (mailbox (clim3-ext:event-queue port))
         (baton (session-baton port))
         (sleeper (make-session-runner port))
         (zone (make-session-timer-zone #'identity))
         (second-zone (clim3:wrap))
         (client (make-instance 'session-timer-client :function #'identity))
         (ready (bt:make-semaphore))
         (gate (bt:make-semaphore))
         (release (bt:make-semaphore))
         (hold (bt:make-semaphore))
         (held (bt:make-semaphore))
         (stop-p nil)
         (seen 0)
         (in-hand nil)
         (left-p nil)
         (out-p nil)
         (refused-p nil)
         (excused-p nil)
         (errors '())
         (timers '())
         (helpers '())
         (victim nil))
    (labels ((victim-p ()
               (equal (bt:thread-name (bt:current-thread)) "victim"))
             ;; The event that the thread has in its hand is noted here,
             ;; between the place where it is taken and the place where it
             ;; is decoded.
             (decoding (event)
               (when (victim-p)
                 (setf in-hand event)
                 (when (and (eq place :claimed)
                            (member scene '(:close :one-close))
                            (record-close-p event))
                   (at-place))))
             (hook (name)
               (when (and (eq name place)
                          (or (not (member scene '(:close :one-close)))
                              (not (member place '(:claimed :decoded)))
                              (and (eq place :decoded)
                                   (record-close-p in-hand))))
                 (at-place)))
             (at-place ()
               (when (not left-p)
                 (incf seen)
                 (when (= seen occurrence)
                   (setf left-p t)
                   (ecase way
                     ((:kill :throw :continue)
                      (leave-at-place way))
                     (:deadline
                      ;; The next step needs the lock of the mailbox.
                      (when (deadline-in-force-p)
                        (bt:signal-semaphore hold)
                        (bt:wait-on-semaphore held :timeout 5)
                        (expire-deadline-in 1/20)))
                     (:destroy
                      ;; A thread that stands in the row and destroys the
                      ;; port itself cannot wait for its turn again; the
                      ;; port is marked, and the loop finishes it.
                      (let ((standing-p (stands-in-row-p)))
                        (handler-case (clim3:destroy-port port)
                          (error (condition)
                            (if (and standing-p
                                     (typep condition
                                            'clim3-framebuffer::waits-already))
                                (setf excused-p t)
                                (push condition errors))))))
                     ((:native :native-throw)
                      (setf (test-port-failing-thread port) (bt:current-thread))
                      (setf (test-port-destroy-failures port) 1)
                      (when (eq way :native-throw)
                        (throw 'left nil)))
                     (:debugger
                      (with-simple-restart (abort "Leave the debugger.")
                        (invoke-debugger
                         (make-condition 'simple-error
                                         :format-control "A trial."))))))))
             (stands-in-row-p ()
               (clim3-port:with-mailbox-locked (mailbox)
                 (not (null (member (bt:current-thread)
                                    (clim3-framebuffer::baton-row baton)
                                    :key #'car)))))
             (debugger (condition outer)
               (declare (ignore condition outer))
               (push (bt:make-thread
                      (lambda ()
                        (clim3-framebuffer::call-with-baton
                         baton
                         (lambda ()
                           (bt:signal-semaphore held)
                           (sleep 1/10))))
                      :name "other")
                     helpers)
               (bt:wait-on-semaphore held :timeout 1)
               ;; Where the thread stands in the row, as when it takes the
               ;; baton back, it cannot wait for its turn a second time.
               (let ((standing-p (stands-in-row-p))
                     (error-p
                       (handler-case (progn (clim3:process-events port) nil)
                         (clim3-framebuffer::waits-already () t))))
                 (when (and standing-p (not error-p))
                   (push (make-condition
                          'simple-error
                          :format-control "A thread that stood in the row ~
                                           waited for its turn again.")
                         errors)))
               (invoke-restart 'abort))
             (decide (condition)
               (note-asked condition)
               (let ((restart (find-restart 'continue condition)))
                 (unless (or refused-p (null restart) (eq place :decided))
                   (setf refused-p t)
                   (invoke-restart restart))))
             (work ()
               (clim3-port:call-as-runner
                port
                (lambda ()
                  (clim3:connect zone port)
                  (clim3:connect second-zone port)
                  (bt:signal-semaphore ready)
                  (catch 'session-end
                    (loop
                      (when (clim3-ext:destroyed-p port)
                        (return))
                      (with-simple-restart (abort "Run the loop again.")
                        (handler-bind ((clim3:close-requested #'decide))
                          (return (clim3:event-loop port)))))))))
             (entry ()
               (clim3-framebuffer::find-zone-entry port zone))
             (act (log entry)
               (ecase scene
                 (:calls
                  ;; The thread gives the baton and takes it again.
                  (post-noted-call
                   log port entry
                   (lambda ()
                     (clim3-framebuffer::call-without-baton
                      baton
                      (lambda ()
                        (clim3-framebuffer::call-with-baton
                         baton (constantly nil)))))))
                 (:close
                  (clim3-ext:post-event port (list :close entry))
                  (post-noted-call log port entry (constantly nil))
                  (clim3-ext:post-event port (list :close entry)))
                 (:one-close
                  (clim3-ext:post-event port (list :close entry)))
                 (:timer
                  (post-noted-call
                   log port entry
                   (lambda ()
                     (push (clim3:schedule zone 0 :repeat 1/100 :port port)
                           timers)
                     (push (clim3:schedule client 0 :port port) timers))))
                 (:disconnect
                  (post-noted-call log port entry
                                   (lambda () (clim3:disconnect zone port))))
                 (:destroy
                  (post-noted-call log port entry
                                   (lambda () (clim3:destroy-port port)))))))
      (call-with-record-log
       port
       (lambda (log)
         (unwind-protect
              (progn
                (setf (test-port-decode-hook port) #'decoding)
                (when (eq way :deadline)
                  (push (bt:make-thread
                         (lambda ()
                           (when (and (bt:wait-on-semaphore hold :timeout 30)
                                      (not stop-p))
                             (clim3-port:with-mailbox-locked (mailbox)
                               (bt:signal-semaphore held)
                               (sleep 3/10))))
                         :name "holder")
                        helpers))
                ;; The other thread is in a handler, so the thread that
                ;; comes has to wait for the baton.
                (let ((busy (bt:make-semaphore)))
                  (post-noted-call log port (session-entry port sleeper)
                                   (lambda ()
                                     (bt:signal-semaphore busy)
                                     (bt:wait-on-semaphore release :timeout 5)))
                  (holds (bt:wait-on-semaphore busy :timeout 20)))
                (setf victim
                      (bt:make-thread
                       (lambda ()
                         (let ((clim3-port:*several-runners-p* t)
                               (clim3-framebuffer::*transition-hook* #'hook))
                           (unwind-protect
                                (catch 'left
                                  (clim3-runtime:with-debugger-entry-hook
                                      (#'debugger)
                                    (handler-case
                                        (handler-bind ((leave-probe #'continue))
                                          (call-with-deadline 60 #'work))
                                      (clim3:connection-lost () nil)
                                      (native-failure () nil)
                                      (error (condition)
                                        (unless (clim3-ext:destroyed-p port)
                                          (push condition errors))))))
                             (setf out-p t)
                             (bt:signal-semaphore ready))
                           (bt:wait-on-semaphore gate :timeout 20)))
                       :name "victim"))
                (session-wait-until
                 (lambda ()
                   (or left-p
                       (not (bt:thread-alive-p victim))
                       (plusp (session-row-length port))))
                 5)
                (sleep 1/20)
                (bt:signal-semaphore release)
                (holds (bt:wait-on-semaphore ready :timeout 20))
                (let ((own '()))
                  (flet ((post-round ()
                           (push (post-noted-call log port
                                                  (session-entry port sleeper)
                                                  (constantly nil))
                                 own)
                           (let ((entry (entry)))
                             (unless (null entry)
                               (post-noted-call log port entry (constantly nil))
                               (clim3-ext:post-event
                                port (list :motion entry 1 1))
                               (clim3-ext:post-event
                                port (list :motion entry 2 2))))
                           (post-noted-call log port nil (constantly nil)
                                            :token victim)))
                    (post-round)
                    (let ((entry (entry)))
                      (unless (null entry)
                        (act log entry)))
                    (post-round)
                    (sleep 1/10)
                    (unless (eq scene :destroy)
                      (post-round))
                    (sleep 1/10)
                    ;; A record that is put in for a thread that has ended
                    ;; goes when a thread next takes one that comes later.
                    (unless (eq scene :destroy)
                      (push (post-noted-call log port
                                             (session-entry port sleeper)
                                             (constantly nil))
                            own)))
                  ;; If the thread that was to destroy the port has ended,
                  ;; somebody else must, or the port stays as it is.
                  (setf (test-port-destroy-failures port) 0)
                  (when (and (not excused-p)
                             (or (eq scene :destroy)
                                 (and (member way
                                              '(:destroy :native :native-throw))
                                      left-p)))
                    (clim3:destroy-port port))
                  (mapc #'clim3:cancel timers)
                  ;; Until the last call has been handled or the port is
                  ;; gone, and nothing more happens.
                  (session-wait-until
                   (lambda ()
                     (let ((count (length (record-log-notes log))))
                       (sleep 1/10)
                       (and (= count (length (record-log-notes log)))
                            (if (clim3-ext:destroyed-p port)
                                (and (eq (session-destroy-stage port) :done)
                                     (zerop (session-row-length port)))
                                (or (null own)
                                    (find-if (lambda (note)
                                               (and (eq (first note) (first own))
                                                    (eq (second note) :ended)))
                                             (record-log-notes log)))))))
                   5)
                  (when (and (= occurrence 1)
                             (record-scene-reaches-p place scene))
                    (holds left-p "The place ~s is not passed in the scene ~s."
                           place scene))
                  (holds (null errors)
                         "After ~s at ~s in the scene ~s, an error: ~{~%  ~a~}"
                         way place scene errors)
                  (when excused-p
                    (holds (eq (session-destroy-stage port) :done)
                           "After ~s at ~s in the scene ~s the port was marked ~
                            and no loop has finished it."
                           way place scene))
                  (multiple-value-bind (outcomes wrong)
                      (record-outcomes log (if out-p (list victim) '()))
                    (holds (null wrong)
                           "After ~s at ~s in the scene ~s: ~{~%  ~s~}~%The ~
                            thread that came to the place is ~:[gone~;at:~%~a~]"
                           way place scene wrong
                           (bt:thread-alive-p victim)
                           (if (or (null wrong)
                                   (not (bt:thread-alive-p victim)))
                               ""
                               (format nil "baton of ~s, row ~s, runners ~s~%~a"
                                       (clim3-framebuffer::baton-owner baton)
                                       (clim3-framebuffer::baton-row baton)
                                       (clim3-framebuffer::runners port)
                                       (thread-backtrace victim))))
                    (cond ((clim3-ext:destroyed-p port)
                           (holds-nothing-left port)
                           (holds (zerop (test-port-windows port))
                                  "After ~s at ~s in the scene ~s the port is ~
                                   destroyed, and ~d of its windows exist."
                                  way place scene (test-port-windows port)))
                          (t
                           ;; The thread that sleeps gets what is its own.
                           (holds (every (lambda (event)
                                           (eq (second (assoc event outcomes
                                                              :test #'eq))
                                               :handled))
                                         own)
                                  "The other thread has not handled its ~
                                   calls: ~s"
                                  (mapcar (lambda (event)
                                            (second (assoc event outcomes
                                                           :test #'eq)))
                                          own)))))))
           (mapc #'clim3:cancel timers)
           (setf (test-port-destroy-failures port) 0)
           (setf stop-p t)
           (bt:signal-semaphore hold)
           (bt:signal-semaphore release)
           (bt:signal-semaphore gate)
           (let ((entry (entry)))
             (unless (null entry)
               (clim3-ext:post-event
                port (list :call entry (lambda () (throw 'session-end nil))))))
           (unless (null victim)
             (join-thread-quietly victim 5)
             (when (bt:thread-alive-p victim)
               (kill-thread victim)
               (join-thread-quietly victim 5)))
           (dolist (helper helpers)
             (join-thread-quietly helper 5))
           (end-session-runner port sleeper)
           (clim3:destroy-port port)))))))

;;; What waited for the merge.

;;; A zone without a window that is rendered is in the list of the port
;;; meanwhile.  The list is written with the lock and where the thread can
;;; not be left, as everywhere.
(defproperty session.a-zone-that-is-rendered-is-listed-with-the-lock
    ((size (gen-integer-in 1 20)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (writes '()))
    (unwind-protect
         (call-recording-locks
          (lambda (violations held)
            (declare (ignore violations))
            (let ((*entries-hook*
                    (lambda ()
                      (push (list (not (null (funcall held)))
                                  (clim3-runtime:leaving-allowed-p))
                            writes))))
              (clim3:zone-pixels zone :port port :width size :height size))
            (holds (= (length writes) 2)
                   "The list is written ~d times." (length writes))
            (holds (every #'first writes)
                   "Of each time the list is written, whether a lock is ~
                    held and whether the thread can be left: ~s"
                   writes)
            (holds (notany #'second writes)
                   "Of each time the list is written, whether a lock is ~
                    held and whether the thread can be left: ~s"
                   writes)
            (holds (null (clim3-framebuffer::zone-entries port)))
            (holds (null (clim3-ext:parent zone)))))
      (clim3:destroy-port port))))

;;; Control leaves the disconnecting of a window when the window is out of
;;; the list and before the zones are told.  The pixels of the window and
;;; what was on display are let go of all the same.
(defproperty session.a-window-is-let-go-of-when-its-disconnecting-is-left
    ((way (gen-member :throw :error)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (entry nil))
    (unwind-protect
         (progn
           (clim3:connect zone port)
           (clim3:process-events port)
           (setf entry (clim3-framebuffer::find-zone-entry port zone))
           (holds (plusp (array-total-size
                          (clim3-framebuffer::pixel-array entry)))
                  "The window has no pixels, so nothing is tried.")
           (let ((clim3-framebuffer::*transition-hook*
                   (lambda (name)
                     (when (eq name :detached)
                       (ecase way
                         (:throw (throw 'left nil))
                         (:error (error 'leave-probe)))))))
             (catch 'left
               (handler-case (clim3:disconnect zone port)
                 (leave-probe () nil))))
           (holds (null (clim3-framebuffer::find-zone-entry port zone)))
           (holds (zerop (array-total-size
                          (clim3-framebuffer::pixel-array entry)))
                  "The pixels of a window that is gone are kept.")
           (holds (null (clim3-framebuffer::hierarchy entry))
                  "What was on display in a window that is gone is kept.")
           (holds (null (clim3-framebuffer::environment entry))))
      (clim3:destroy-port port))))

;;; A request to close a window, or the loss of its connection, is put to
;;; a thread whose handler handles events itself, with the same handler in
;;; force further in.  It is put once, however it comes: the loss as a
;;; state of the window alone, or with its event as the backends send it,
;;; and a request as an event, with another that arrives each time the
;;; handler is asked.  That holds for a window of the thread and for one of
;;; nobody.
(defproperty session.a-request-to-close-is-put-once-to-a-handler-that-handles-events
    ((kind (gen-member :flag :lost :close :closed))
     (owner-p (gen-boolean))
     (levels (gen-integer-in 1 5)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (entry nil)
        (asks 0)
        (depth 0))
    (unwind-protect
         (labels ((send ()
                    (unless (eq kind :flag)
                      (clim3-ext:post-event port (list kind entry))))
                  (run ()
                    (handler-bind
                        ((clim3:close-requested
                           (lambda (condition)
                             (declare (ignore condition))
                             (incf asks)
                             (when (< depth levels)
                               (incf depth)
                               (send)
                               (run)))))
                      (with-simple-restart (abort "Back.")
                        (clim3:process-events port))))
                  (work ()
                    (clim3:connect zone port)
                    (setf entry (clim3-framebuffer::find-zone-entry port zone))
                    (holds (eq (not (null (clim3-framebuffer::owner entry)))
                               owner-p)
                           "The window belongs to ~s."
                           (clim3-framebuffer::owner entry))
                    (when (member kind '(:flag :lost))
                      (setf (test-port-lost-p port) t))
                    (send)
                    (run)))
           (if owner-p
               (let ((clim3-port:*several-runners-p* t))
                 (clim3-port:call-as-runner port #'work))
               (work))
           (holds (= asks 1)
                  "The thread is asked ~d times, with ~d levels."
                  asks levels)
           (holds (= depth 1))
           (holds (null (clim3-framebuffer::find-zone-entry port zone))
                  "A window that nobody keeps stays.")
           (holds (zerop (clim3-port::mailbox-count
                          (clim3-ext:event-queue port)))))
      (clim3:destroy-port port))))

;;; A window of nobody, and two threads that handle events of the port by
;;; themselves.  While the handler of one is asked about the window and has
;;; given its turn, the other is not asked about it.
(defproperty session.a-window-of-nobody-is-asked-about-by-one-thread-at-a-time
    ((kind (gen-member :flag :lost :close :closed)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (entry nil)
        (inside (bt:make-semaphore))
        (release (bt:make-semaphore))
        (first-asks 0)
        (second-asks 0)
        (first nil)
        (second nil))
    (flet ((send ()
             (unless (eq kind :flag)
               (clim3-ext:post-event port (list kind entry)))))
      (unwind-protect
           (progn
             (clim3:connect zone port)
             (setf entry (clim3-framebuffer::find-zone-entry port zone))
             (holds (null (clim3-framebuffer::owner entry)))
             (when (member kind '(:flag :lost))
               (setf (test-port-lost-p port) t))
             (send)
             (setf first
                   (bt:make-thread
                    (lambda ()
                      (handler-bind
                          ((clim3:close-requested
                             (lambda (condition)
                               (incf first-asks)
                               (clim3:with-baton-released (port)
                                 (bt:signal-semaphore inside)
                                 (bt:wait-on-semaphore release :timeout 20))
                               (continue condition))))
                        (clim3:process-events port)))
                    :name "first"))
             (holds (bt:wait-on-semaphore inside :timeout 20))
             (send)
             (setf second
                   (bt:make-thread
                    (lambda ()
                      (handler-bind
                          ((clim3:close-requested
                             (lambda (condition)
                               (incf second-asks)
                               (continue condition))))
                        (clim3:process-events port)))
                    :name "second"))
             (join-thread-quietly second 20)
             (holds (not (bt:thread-alive-p second)))
             (holds (zerop second-asks)
                    "A second thread is asked ~d times while the first ~
                     decides."
                    second-asks)
             (bt:signal-semaphore release)
             (join-thread-quietly first 20)
             (holds (= first-asks 1)
                    "The first thread is asked ~d times." first-asks))
        (bt:signal-semaphore release)
        (unless (null first)
          (join-thread-quietly first 20))
        (unless (null second)
          (join-thread-quietly second 20))
        (setf (test-port-lost-p port) nil)
        (clim3:destroy-port port)))))

;;; The connections of several windows are lost, and the handler keeps
;;; each window.  In every turn the thread is asked about each of them
;;; once.
(defproperty session.every-lost-window-is-asked-about-in-a-turn
    ((windows (gen-integer-in 2 4)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (zones (loop repeat windows collect (clim3:wrap)))
        (asked '()))
    (unwind-protect
         (flet ((turn ()
                  (handler-bind
                      ((clim3:connection-lost
                         (lambda (condition)
                           (push (clim3:zone condition) asked)
                           (continue condition))))
                    (clim3:process-events port))))
           (dolist (zone zones)
             (clim3:connect zone port))
           (setf (test-port-lost-p port) t)
           (turn)
           (holds (= (length asked) windows)
                  "In a turn the thread is asked ~d times about ~d windows."
                  (length asked) windows)
           (holds (null (set-difference zones asked)))
           (turn)
           (holds (= (length asked) (* 2 windows))
                  "In two turns the thread is asked ~d times about ~d ~
                   windows."
                  (length asked) windows))
      (setf (test-port-lost-p port) nil)
      (clim3:destroy-port port))))

(defclass session-told-zone (clim3:opaque) ())

;;; A function that is called with the new parent when a zone of that class
;;; gets one, or NIL.
(defvar *session-told-hook* nil)

(defmethod (setf clim3-ext:parent) :after (parent (zone session-told-zone))
  (unless (null *session-told-hook*)
    (funcall *session-told-hook* parent)))

;;; A zone without a window is rendered.  A method that is called when the
;;; zone gets the port for its parent runs where the thread can be left,
;;; and is left.  Nothing of the rendering stays; and if the method has
;;; connected the zone to another port, the zone keeps that parent.
(defproperty session.a-zone-that-is-rendered-is-told-where-the-thread-can-be-left
    ((way (gen-member :throw :elsewhere)))
    (:suite :clim3.properties.session)
  (let ((port (clim3:make-port :test))
        (other (clim3:make-port :test))
        (zone (make-instance 'session-told-zone
                             :color (aref *zone-colors* 0)))
        (allowed-p :not-told))
    (unwind-protect
         (progn
           (let ((*session-told-hook*
                   (lambda (parent)
                     (when (and (eq parent port) (eq allowed-p :not-told))
                       (setf allowed-p (clim3-runtime:leaving-allowed-p))
                       (when (eq way :elsewhere)
                         (clim3:disconnect zone port)
                         (clim3:connect zone other))
                       (throw 'left nil)))))
             (catch 'left
               (clim3:zone-pixels zone :port port :width 5 :height 5)))
           (holds (null (clim3-framebuffer::zone-entries port))
                  "The zone stays in the list of the port.")
           (ecase way
             (:throw
              (holds (null (clim3-ext:parent zone))))
             (:elsewhere
              (holds (eq (clim3-ext:parent zone) other)
                     "The zone has the parent ~s." (clim3-ext:parent zone))
              (holds (not (null (clim3-framebuffer::find-zone-entry
                                 other zone))))))
           (holds (eq allowed-p t)
                  "When the zone is told its parent, the thread can be ~
                   left: ~s."
                  allowed-p))
      (clim3:destroy-port other)
      (clim3:destroy-port port))))

;;; What a window showed is given up, by itself or because the window is
;;; disconnected.  The thread can not be left between the zones and the
;;; window, so afterwards no zone leads to what was shown.
(defproperty session.no-zone-leads-to-what-a-window-showed-when-that-is-given-up
    ((caller (gen-member :direct :disconnect)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (child (make-instance 'session-printed-zone
                               :color (aref *zone-colors* 0)))
         (root (clim3:brick 300 200 child))
         (entry nil)
         (seen '())
         (left-p nil))
    (flet ((leads-p (zone)
             (and (clim3-framebuffer::has-marks-p zone)
                  (not (null (clim3-framebuffer::node zone))))))
      (unwind-protect
           (progn
             (clim3:connect root port)
             (clim3:process-events port)
             (setf entry (clim3-framebuffer::find-zone-entry port root))
             (holds (and (leads-p child)
                         (not (null (clim3-framebuffer::hierarchy entry))))
                    "Nothing is on display, so nothing is tried.")
             (call-recording
              'clim3-framebuffer::take-nodes
              (lambda (original skeleton)
                (let ((allowed-p (clim3-runtime:leaving-allowed-p)))
                  (push allowed-p seen)
                  (when (and allowed-p (not left-p))
                    (setf left-p t)
                    (throw 'left nil)))
                (funcall original skeleton))
              (lambda ()
                (catch 'left
                  (ecase caller
                    (:direct (clim3-framebuffer::give-up-hierarchy entry))
                    (:disconnect (clim3:disconnect root port))))
                ;; What a cleanup form does that comes afterwards.
                (when (eq caller :direct)
                  (clim3-framebuffer::give-up-hierarchy entry))))
             (holds (not (null seen))
                    "The zones were not gone through.")
             (holds (not (leads-p child))
                    "A zone leads to what a window showed.")
             (holds (not (leads-p root)))
             (holds (null (clim3-framebuffer::hierarchy entry)))
             (holds (not left-p)
                    "The zones are gone through where the thread can be ~
                     left."))
        (clim3:destroy-port port)))))
