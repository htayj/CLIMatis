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
                  (sb-thread:thread-yield)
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
                          (sb-thread:abort-thread)))))
                (clim3-framebuffer::call-with-baton
                 baton
                 (lambda ()
                   (unwind-protect
                        (clim3-framebuffer::call-without-baton
                         baton (lambda () (sb-thread:thread-yield)))
                     (setf seen (clim3-framebuffer::holds-baton-p baton)))))))
            :name "baton")))
    (sb-thread:join-thread thread :default nil)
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
                      (sb-thread:abort-thread)))
                  :name "baton")))
    (sb-thread:join-thread thread :default nil)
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
                                (sb-thread:abort-thread)))))
                      (clim3-port:call-as-runner port (constantly nil))))
                  :name "runner"))
           (sb-thread:join-thread thread :default nil)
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
          (bt:make-thread
           (lambda ()
             (let ((clim3-port:*several-runners-p* t)
                   (clim3-framebuffer::*transition-hook* hook)
                   (sb-ext:*invoke-debugger-hook* debugger))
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
                           (clim3:event-loop port))
                      (clim3:disconnect (session-runner-zone runner) port)))))
               (unless (null gate)
                 (bt:wait-on-semaphore gate :timeout 20))))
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
  (sb-thread:join-thread (session-runner-thread runner)
                         :default nil :timeout 20))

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

;;; A thread has ended without disconnecting its window.  If several threads
;;; run the loop, one of them disconnects the window.  A thread that is
;;; alone with the port has the window from then on.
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
                       (sb-thread:abort-thread)))))
                :name "dead")))
    (unwind-protect
         (progn
           (holds (bt:wait-on-semaphore connected :timeout 20))
           (sb-thread:join-thread dead :default nil)
           (let ((entry (clim3-framebuffer::find-zone-entry port zone)))
             (unless (null entry)
               (dotimes (i events)
                 (clim3-ext:post-event
                  port (list :call entry (lambda () (incf called)))))))
           (cond ((= others 1)
                  (holds (session-wait-until
                          (lambda ()
                            (let ((entry (clim3-framebuffer::find-zone-entry
                                          port zone)))
                              (and (not (null entry))
                                   (eq (clim3-framebuffer::owner entry)
                                       (session-runner-thread
                                        (first runners)))
                                   (= called events))))
                          5)
                         "A thread that is alone with a port does not get ~
                          the window of a thread that has ended."))
                 (t
                  (holds (session-wait-until
                          (lambda ()
                            (null (clim3-framebuffer::find-zone-entry
                                   port zone)))
                          5)
                         "The window of a thread that has ended stays.")
                  (holds (zerop called)))))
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
      (sb-thread:join-thread (session-runner-thread gone) :default nil)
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
                     (let ((sb-ext:*invoke-debugger-hook* hook))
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
              (setf hook sb-ext:*invoke-debugger-hook*)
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
        (sb-thread:join-thread other :default nil :timeout 20))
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
    (sb-thread:join-thread (session-runner-thread victim)
                           :default nil :timeout 20)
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
                              (sb-thread:abort-thread)))))))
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
                                 (lambda () (sb-thread:thread-yield)))
                 (post-to-runner port quick (lambda () (incf handled))))
               (sleep (/ (next 5000) 1000000))
               (sb-thread:terminate-thread (session-runner-thread victim))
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
               (sb-thread:terminate-thread thread)
               (sb-thread:interrupt-thread
                thread (lambda () (throw 'session-out nil))))
           (sleep 3/10)
           (holds (eq seen :not-run)
                  "A thread went on without the baton while another had it."))
      (clim3-framebuffer::give-baton baton)
      (sb-thread:join-thread thread :default nil :timeout 20))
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
    (sb-thread:join-thread thread :default nil :timeout seconds)
    (when (bt:thread-alive-p thread)
      (sb-thread:terminate-thread thread)
      (sb-thread:join-thread thread :default nil :timeout 20))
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
              (let ((sb-ext:*invoke-debugger-hook*
                      (lambda (condition hook)
                        (declare (ignore condition hook))
                        (setf held (clim3-framebuffer::holds-baton-p baton))
                        (invoke-restart 'abort)))
                    (*error-output* (make-broadcast-stream)))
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
                :done))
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
                         (sb-thread:abort-thread)))))
                  :name "dead"))
           (holds (bt:wait-on-semaphore connected :timeout 20))
           (sb-thread:join-thread dead :default nil)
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
             (sb-thread:terminate-thread first)
             (sb-thread:join-thread first :default nil))
           (let ((given (get-internal-real-time)))
             (clim3-framebuffer::give-baton baton)
             (holds (session-wait-until (lambda () (not (null got))) 5)
                    "A baton that is kept for a thread that does not take ~
                     it stays there.")
             (holds (< (- got given)
                       (* 3/4 internal-time-units-per-second)))))
      (bt:signal-semaphore resume)
      (sb-thread:join-thread first :default nil :timeout 20)
      (unless (null second)
        (sb-thread:join-thread second :default nil :timeout 20)))
    (holds (session-baton-free-p baton))))

;;; A thread always has an event of its own waiting.  The other thread gets
;;; its turn all the same.
(defproperty session.a-thread-with-endless-work-lets-the-others-run
    ((events (gen-integer-in 1 3)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (quick (make-session-runner port))
         (busy (make-session-runner port))
         (stop-p nil)
         (handled 0))
    (labels ((again ()
               (unless stop-p
                 (sleep 1/1000)
                 (post-to-runner port busy #'again))))
      (unwind-protect
           (progn
             (post-to-runner port busy #'again)
             (sleep 1/20)
             (dotimes (i events)
               (post-to-runner port quick (lambda () (incf handled))))
             (holds (session-wait-until (lambda () (= handled events)) 3)
                    "A thread whose work never runs out keeps the baton."))
        (setf stop-p t)
        (end-session-runner port quick)
        (end-session-runner port busy)
        (clim3:destroy-port port)))))

;;; What tests record about locks: which locks of the library a thread has
;;; when it takes another, and when it gives the baton.
(defun call-recording-locks (function)
  "Call FUNCTION with a function that returns the violations so far: a lock
of the library taken while another is held."
  (let ((held (make-hash-table :test #'eq :synchronized t))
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
     (continue-p (gen-boolean)))
    (:suite :clim3.properties.session)
  (let* ((port (clim3:make-port :test))
         (owner (make-session-runner port))
         (other (if runner-p (make-session-runner port) nil))
         (zone (session-runner-zone owner))
         (disconnector nil)
         (result :not-run))
    (flet ((note (original disconnected from)
             (when (eq disconnected zone)
               (setf disconnector (bt:current-thread)))
             (funcall original disconnected from))
           (try ()
             (setf result
                   (handler-case
                       (handler-bind
                           ((error (lambda (condition)
                                     (when continue-p
                                       (continue condition)))))
                         (clim3:disconnect zone port)
                         (if (null (session-entry port owner))
                             :disconnected
                             :left-to-the-owner))
                     (error () :refused)))))
      (unwind-protect
           (progn
             (call-recording
              'clim3-ext:note-disconnected #'note
              (lambda ()
                (if runner-p
                    (post-to-runner port other #'try)
                    (try))
                (holds (session-wait-until
                        (lambda () (not (eq result :not-run))) 5))
                (when continue-p
                  (holds (session-wait-until
                          (lambda () (null (session-entry port owner)))
                          5)
                         "The owner did not disconnect its window."))))
             (cond (continue-p
                    (holds (eq result :left-to-the-owner)
                           "A thread disconnected a window of another.")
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
         (sb-int:encapsulate name 'session-recording function)
         (funcall body))
    (sb-int:unencapsulate name 'session-recording)))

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
