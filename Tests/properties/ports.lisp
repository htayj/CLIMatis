(cl:in-package #:clim3-properties)

;;; Several ports, and the end of a port.

(defmethod clim3:make-port ((display-server (eql :test)))
  (make-instance 'test-port))

(defun port-operation-p (operation)
  (and (consp operation)
       (member (first operation) '(:move :leave :press :release :key :focus))
       t))

(define-generator gen-port-operation () #'port-operation-p
  (frequency (5 (tuple :move (gen-integer-in 0 59) (gen-integer-in 0 59)))
             (1 (tuple :leave))
             (3 (tuple :press (gen-integer-in 1 3)))
             (3 (tuple :release (gen-integer-in 1 3)))
             (1 (tuple :key))))

(defun port-operation-event (entry operation)
  "The event of the mailbox that stands for OPERATION."
  (destructuring-bind (kind &optional a b) operation
    (ecase kind
      (:move (list :motion entry a b))
      (:leave (list :leave entry))
      ((:press :release)
       (list (if (eq kind :press) :button-press :button-release) entry a 0 5 5 1))
      (:key (list :key-press entry 97 0)))))

(defun plain-log (log)
  "LOG without the objects, which are different in each run."
  (loop for (kind id nil event position) in (reverse log)
        collect (list kind id (and event (type-of event)) position)))

(defun run-port-operations (descriptor operations end)
  "Run an event loop on a port of its own until it has handled OPERATIONS, and
return the log and the port. END is called in the event loop with the port."
  (with-zone-registry ()
    (let* ((port (clim3:make-port :test))
           (zone (build-zone (list :slot descriptor)))
           (clim3:*port* port))
      (clim3:connect zone port)
      (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
        (set-test-entry-size entry 60 60)
        (dolist (operation operations)
          (clim3-ext:post-event port (port-operation-event entry operation)))
        (clim3:call-in-event-loop port (lambda () (funcall end port)))
        (clim3:event-loop port))
      (list (plain-log *zone-log*) port))))

(defproperty ports.do-not-disturb-each-other
    ((descriptors (tuple (gen-zone) (gen-zone)))
     (operations (tuple (list (gen-port-operation)) (list (gen-port-operation)))))
    (:suite :clim3.properties.ports :cost :stateful)
  (let ((alone (loop for descriptor in descriptors
                     for list in operations
                     collect (run-port-operations descriptor list #'clim3:destroy-port)))
        (together
          (mapcar #'bt:join-thread
                  (loop for descriptor in descriptors
                        for list in operations
                        collect (let ((descriptor descriptor) (list list))
                                  (bt:make-thread
                                   (lambda ()
                                     (run-port-operations descriptor list
                                                          #'clim3:destroy-port))
                                   :name "port"))))))
    ;; How consecutive motions are merged does not depend on the threads, because
    ;; all events are posted before the event loop starts.
    (holds (equal (mapcar #'first alone) (mapcar #'first together)))
    (loop for (nil port) in (append alone together)
          do (holds (clim3-ext:destroyed-p port))
             (holds (null (test-port-problems port))))))

(defun check-destroyed (port zones)
  (holds (clim3-ext:destroyed-p port))
  (holds (null (clim3-framebuffer:zone-entries port)))
  (holds (every (lambda (zone) (null (clim3-ext:parent zone))) zones))
  (holds (null (clim3:captured-zone port)))
  (holds (null (clim3-port:mailbox-timers (clim3-ext:event-queue port))))
  (holds (zerop (clim3-port:mailbox-count (clim3-ext:event-queue port))))
  (holds (null (clim3:call-in-event-loop port #'list)))
  (holds (nth-value 1 (ignore-errors (clim3:connect (clim3:wrap) port))))
  (holds (nth-value 1 (ignore-errors (clim3:event-loop port))))
  (clim3:map-over-ports (lambda (other) (holds (not (eq other port)))))
  (clim3:destroy-port port)
  (holds (null (test-port-problems port))))

(defproperty ports.destroying-leaves-nothing
    ((descriptors (list (gen-zone 2) :max-length 3))
     (operations (list (gen-port-operation)))
     (calls (gen-member 1000 0 1 2)))
    (:suite :clim3.properties.ports)
  (with-zone-registry ()
    (let* ((port (clim3:make-port :test))
           (clim3:*port* port)
           (clim3:*key-handler* clim3:*null-key-handler*)
           (clim3:*button-handler* clim3:*null-button-handler*)
           (zones (loop for descriptor in descriptors
                        collect (build-zone (list :slot descriptor)))))
      (dolist (zone zones)
        (clim3:connect zone port)
        (let ((entry (clim3-framebuffer:find-zone-entry port zone)))
          (set-test-entry-size entry 60 60)
          (dolist (operation operations)
            (clim3-framebuffer::dispatch-event
             port (port-operation-event entry operation)))))
      (clim3:schedule :nobody 0 :port port)
      (clim3:call-in-event-loop port #'list)
      (let ((*calls-until-exit* calls))
        (catch 'exit (clim3:destroy-port port)))
      (holds (null (entered-zones *zone-log*)))
      (check-destroyed port zones))))

(defproperty ports.another-thread-can-destroy
    ((count (gen-integer-in 1 3))
     (handled-p (gen-boolean)))
    (:suite :clim3.properties.ports :cost :window)
  (let* ((port (clim3:make-port :test))
         (zones (loop repeat count collect (clim3:wrap)))
         (running (bt:make-semaphore))
         (asked '())
         (thread (bt:make-thread
                  (lambda ()
                    (let ((clim3:*port* port))
                      (dolist (zone zones) (clim3:connect zone port))
                      (clim3:call-in-event-loop
                       port (lambda () (bt:signal-semaphore running)))
                      (block nil
                        (handler-bind ((clim3:close-requested
                                         (lambda (condition)
                                           (push (clim3:zone condition) asked)
                                           (when handled-p (return)))))
                          (with-simple-restart (abort "Leave the event loop.")
                            (clim3:event-loop port))))))
                  :name "destroyed port")))
    (bt:wait-on-semaphore running)
    (clim3:destroy-port port)
    (bt:join-thread thread)
    (if handled-p
        (holds (= (length asked) 1))
        (holds (same-zones-p asked zones)))
    (check-destroyed port zones)))

(defproperty ports.are-found-until-they-are-destroyed
    ((operations (list (gen-member :make :find :destroy))))
    (:suite :clim3.properties.ports)
  (let ((ports '()))
    (unwind-protect
         (progn
           (clim3:map-over-ports
            (lambda (port) (when (typep port 'test-port) (clim3:destroy-port port))))
           (dolist (operation operations)
             (ecase operation
               (:make (setf ports (append ports (list (clim3:make-port :test)))))
               (:find (let ((port (clim3:find-port :test)))
                        (if ports
                            (holds (eq port (first ports)))
                            (push port ports))))
               (:destroy (when ports (clim3:destroy-port (pop ports)))))
             (let ((found '()))
               (clim3:map-over-ports
                (lambda (port) (when (typep port 'test-port) (push port found))))
               (holds (equal (reverse found) ports)))))
      (mapc #'clim3:destroy-port ports))))

(defun try-event-loop (port)
  "Run the event loop of PORT in a new thread, and return :RAN or :REFUSED."
  (bt:join-thread
   (bt:make-thread
    (lambda ()
      (let ((thread (bt:current-thread)))
        (catch 'leave
          (clim3-ext:post-event
           port (list :call nil (lambda ()
                                  (when (eq thread (bt:current-thread))
                                    (throw 'leave :ran)))))
          (handler-case (clim3:event-loop port)
            (error () :refused)))))
    :name "second event loop")))

;;; The owner of a window.  A runner is a thread that counts as running the
;;; event loop of a port and does what it is told, so that no two threads
;;; ever touch the port at once.

(defun waiting-as-runner (port function)
  "Call FUNCTION, which waits, as a thread that runs the loop of PORT waits
for an event: without the baton."
  (clim3-framebuffer::call-without-baton (clim3-framebuffer::baton port)
                                         function))

(defstruct (loop-runner (:constructor %make-loop-runner))
  thread
  (tasks '())
  (wake (bt:make-semaphore))
  (done (bt:make-semaphore)))

(defun make-loop-runner (port)
  (let ((runner (%make-loop-runner)))
    (setf (loop-runner-thread runner)
          (bt:make-thread
           (lambda ()
             (let ((clim3-port:*several-runners-p* t))
               (clim3-port:call-as-runner
                port
                (lambda ()
                  (loop
                    (bt:signal-semaphore (loop-runner-done runner))
                    (waiting-as-runner
                     port
                     (lambda ()
                       (bt:wait-on-semaphore (loop-runner-wake runner))))
                    (let ((task (pop (loop-runner-tasks runner))))
                      (when (null task) (return))
                      (funcall task)))))))
           :name "runner"))
    (bt:wait-on-semaphore (loop-runner-done runner))
    runner))

(defun call-in-loop-runner (runner function)
  "Have the thread of RUNNER call FUNCTION, and return its values as a list,
or the error that it signals."
  (let ((result nil))
    (push (lambda ()
            (setf result (handler-case (multiple-value-list (funcall function))
                           (error (condition) condition))))
          (loop-runner-tasks runner))
    (bt:signal-semaphore (loop-runner-wake runner))
    (bt:wait-on-semaphore (loop-runner-done runner))
    result))

;;; On Clozure CL, BT:JOIN-THREAD can return a moment before the thread
;;; counts as ended, and what the library does for a thread that has ended
;;; goes by the latter.
(defun end-loop-runner (runner)
  (bt:signal-semaphore (loop-runner-wake runner))
  (join-thread-quietly (loop-runner-thread runner)))

(defun window-owner (port zone)
  (let ((entry (find zone (clim3-framebuffer:zone-entries port)
                     :key #'clim3-framebuffer::zone)))
    (if (null entry) :none (clim3-framebuffer::owner entry))))

(defproperty ports.a-window-belongs-to-a-runner
    ((count (gen-integer-in 0 2))
     (connect-first-p (gen-boolean))
     (connector (gen-member :stranger :runner :application))
     (owner-first-p (gen-boolean)))
    (:suite :clim3.properties.ports)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (runners '())
        (result nil)
        (disconnected-p nil))
    (labels ((threads ()
               (mapcar #'loop-runner-thread runners))
             (start-runners ()
               (dotimes (i count)
                 (setf runners (append runners (list (make-loop-runner port))))))
             (connect ()
               (setf result
                     (handler-case (progn (clim3:connect zone port) :connected)
                       (error () :refused))))
             (connect-as (connector)
               (ecase connector
                 (:stranger (connect))
                 (:runner
                  (if (null runners)
                      (connect)
                      (call-in-loop-runner (alexandria:lastcar runners) #'connect)))
                 (:application
                  (let ((clim3-port:*application-thread-function*
                          (lambda () (alexandria:lastcar (threads)))))
                    (connect))))))
      (unwind-protect
           (cond (connect-first-p
                  (connect-as :stranger)
                  (holds (eq result :connected))
                  (holds (null (window-owner port zone)))
                  (start-runners)
                  ;; The first thread that runs the loop has adopted it.
                  (holds (eq (window-owner port zone) (first (threads)))))
                 (t
                  (start-runners)
                  (connect-as connector)
                  (cond ((and (= count 2) (eq connector :stranger))
                         (holds (eq result :refused)
                                "A window is given to a thread by a guess.")
                         (holds (eq (window-owner port zone) :none))
                         (holds (null (clim3-ext:parent zone))))
                        (t
                         (holds (eq result :connected))
                         (holds (eq (window-owner port zone)
                                    (if (eq connector :stranger)
                                        (first (threads))
                                        (alexandria:lastcar (threads)))))))))
        ;; The thread that the window belongs to ends before the others or
        ;; after them.  A thread that still runs when the owner has ended
        ;; disconnects the window.
        (let* ((owner (find (window-owner port zone) runners
                            :key #'loop-runner-thread))
               (others (remove owner runners)))
          (setf disconnected-p
                (and owner-first-p
                     (not (null owner))
                     (not (null others))))
          (mapc #'end-loop-runner
                (cond ((null owner) runners)
                      (owner-first-p (cons owner others))
                      (t (append others (list owner)))))))
      ;; The threads that ran the loop have ended.  A window that is still
      ;; there keeps its owner until a thread looks after the port again,
      ;; alone, which adopts it.
      (clim3:process-events port)
      (holds (eq (window-owner port zone)
                 (cond ((not (eq result :connected)) :none)
                       (disconnected-p :none)
                       ((zerop count) nil)
                       (t (bt:current-thread)))))
      (clim3:destroy-port port))))

;;; A thread starts to run the loop while a window is being connected,
;;; after its owner has been chosen.
(defproperty ports.a-window-is-not-missed-by-a-thread-that-enters
    ((count (gen-integer-in 0 1)))
    (:suite :clim3.properties.ports)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (entered (bt:make-semaphore))
        (gate (bt:make-semaphore))
        (thread nil)
        (runners '())
        (original (fdefinition 'clim3-framebuffer::owner-for-new-window)))
    (unwind-protect
         (progn
           (dotimes (i count)
             (push (make-loop-runner port) runners))
           (setf (fdefinition 'clim3-framebuffer::owner-for-new-window)
                 (lambda (port candidate)
                   (prog1 (funcall original port candidate)
                     (setf thread
                           (bt:make-thread
                            (lambda ()
                              (let ((clim3-port:*several-runners-p* t))
                                (clim3-port:call-as-runner
                                 port
                                 (lambda ()
                                   (bt:signal-semaphore entered)
                                   (waiting-as-runner
                                    port
                                    (lambda ()
                                      (bt:wait-on-semaphore gate :timeout 20)))))))
                            :name "runner"))
                     ;; It enters now, or it waits for the window.
                     (when (bt:wait-on-semaphore entered :timeout 1/5)
                       (bt:signal-semaphore entered)))))
           (clim3:connect zone port)
           (holds (bt:wait-on-semaphore entered :timeout 20))
           (holds (eq (window-owner port zone)
                      (if (null runners)
                          thread
                          (loop-runner-thread (first runners))))
                  "A window has no owner although a thread runs the loop."))
      (setf (fdefinition 'clim3-framebuffer::owner-for-new-window) original)
      (bt:signal-semaphore gate)
      (unless (null thread)
        (bt:join-thread thread))
      (mapc #'end-loop-runner runners)
      (clim3:destroy-port port))))

;;; Each loop is run inside of the one before.
(defproperty ports.have-one-thread-for-the-event-loop
    ((depth (gen-integer-in 1 4)))
    (:suite :clim3.properties.ports)
  (let ((port (clim3:make-port :test))
        (thread (bt:current-thread))
        (tries 0))
    (clim3:connect (clim3:wrap) port)
    (labels ((try ()
               (incf tries)
               (holds (eq (clim3-port:event-loop-thread port) thread))
               (holds (eq (try-event-loop port) :refused)))
             (run (depth)
               (let ((tag (list depth)))
                 (catch tag
                   (clim3:call-in-event-loop
                    port (lambda ()
                           (try)
                           (when (> depth 1)
                             (run (1- depth))
                             (try))
                           (throw tag nil)))
                   (clim3:event-loop port)))))
      (holds (null (clim3-port:event-loop-thread port)))
      (holds (eq (try-event-loop port) :ran))
      (run depth)
      (holds (= tries (1- (* 2 depth))))
      (holds (null (clim3-port:event-loop-thread port)))
      (holds (eq (try-event-loop port) :ran))
      (clim3:destroy-port port))))

;;; A thread has run the loop and has ended.  The thread that runs it next,
;;; alone, has the window, and the user can close it there.
(defproperty ports.an-adopted-window-can-be-closed
    ((loops (gen-integer-in 1 2)))
    (:suite :clim3.properties.ports)
  (let ((port (clim3:make-port :test))
        (zone (clim3:wrap))
        (owner :not-run)
        (tag (list nil)))
    (unwind-protect
         (progn
           (clim3:connect zone port)
           (dotimes (i loops)
             (holds (eq (try-event-loop port) :ran)))
           (let ((entry (find zone (clim3-framebuffer:zone-entries port)
                              :key #'clim3-framebuffer::zone)))
             (clim3:call-in-event-loop
              port (lambda () (setf owner (window-owner port zone))))
             (clim3-ext:post-event port (list :close entry))
             (clim3-ext:post-event
              port (list :call nil (lambda () (throw tag nil))))
             ;; A window that is closed ends what was going on with ABORT.
             (with-simple-restart (abort "Leave the event loop.")
               (catch tag
                 (clim3:event-loop port))))
           (holds (eq owner (bt:current-thread))
                  "A thread that is alone with a port does not have its ~
                   windows.")
           (holds (eq (window-owner port zone) :none)
                  "An adopted window can not be closed."))
      (clim3:destroy-port port))))
