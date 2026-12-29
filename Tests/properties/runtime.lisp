(cl:in-package #:clim3-properties)

;;; What the names in CLIM3-RUNTIME for interrupts, waiting and the debugger
;;; hook promise, on every Lisp.

(defun runtime-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun runtime-wait-until (function &optional (seconds 5))
  (loop with end = (+ (runtime-now) seconds)
        until (funcall function)
        do (when (> (runtime-now) end)
             (return nil))
           (sleep 1/500)
        finally (return t)))

(defun runtime-ended-p (thread seconds)
  (runtime-wait-until (lambda () (not (bt:thread-alive-p thread))) seconds))

(defun runtime-work (seconds)
  "Use the processor for SECONDS without waiting."
  (loop with end = (+ (runtime-now) seconds)
        while (< (runtime-now) end)))

(defun runtime-marks (function &optional (seconds 5))
  "Call FUNCTION in a new thread with a function that notes its argument and
one that tells that the thread is where it is to be ended.  End it there, and
return what it noted, or :NOT-ENDED if it lives after SECONDS."
  (let* ((marks '())
         (reached-p nil)
         (thread (bt:make-thread
                  (lambda ()
                    (funcall function
                             (lambda (mark) (push mark marks))
                             (lambda () (setf reached-p t))))
                  :name "Runtime trial")))
    (runtime-wait-until (lambda () reached-p))
    (kill-thread thread)
    (if (runtime-ended-p thread seconds)
        (reverse marks)
        :not-ended)))

(defun runtime-held-p (lock)
  "True if a thread holds LOCK, which another thread finds out."
  (let ((got-p nil))
    (bt:join-thread
     (bt:make-thread (lambda ()
                       (when (bt:acquire-lock lock nil)
                         (setf got-p t)
                         (bt:release-lock lock)))
                     :name "Runtime lock"))
    (not got-p)))

;;; A thread that is ended inside of a stretch goes on to the end of the
;;; stretch, or to the next part that can be left.
(defproperty runtime.a-stretch-is-left-only-where-it-allows
    ((shape (gen-member :plain :nested :kept :allowed-in-nested :as-outside :cleanup)))
    (:suite :clim3.properties.runtime :cost :window)
  (let ((marks
          (runtime-marks
           (lambda (mark reached)
             (ecase shape
               (:plain
                (clim3-runtime:without-leaving
                  (funcall reached)
                  (runtime-work 1/10)
                  (funcall mark :end)))
               (:nested
                (clim3-runtime:without-leaving
                  (clim3-runtime:without-leaving
                    (funcall reached)
                    (runtime-work 1/10)
                    (funcall mark :inner))
                  (runtime-work 1/20)
                  (funcall mark :end)))
               (:kept
                (clim3-runtime:without-leaving
                  (unwind-protect
                       (progn
                         (funcall reached)
                         (runtime-work 1/10)
                         (funcall mark :before)
                         (clim3-runtime:with-leaving-allowed
                           (funcall mark :inside))
                         (funcall mark :past))
                    (funcall mark :cleanup))))
               (:allowed-in-nested
                (clim3-runtime:without-leaving
                  (clim3-runtime:without-leaving
                    (funcall reached)
                    (runtime-work 1/10)
                    (clim3-runtime:with-leaving-allowed
                      (runtime-work 1/20)
                      (funcall mark :inside)))
                  (funcall mark :end)))
               (:as-outside
                (clim3-runtime:without-leaving
                  (clim3-runtime:with-leaving-as-outside
                    (funcall reached)
                    (runtime-work 1/10)
                    (funcall mark :end))))
               (:cleanup
                (clim3-runtime:without-leaving
                  (unwind-protect
                       (clim3-runtime:with-leaving-allowed
                         (funcall reached)
                         (runtime-work 2))
                    (funcall mark :one)
                    (runtime-work 1/10)
                    (funcall mark :end)))))
             (runtime-work 2)
             (funcall mark :after)))))
    (holds (equal marks
                  (ecase shape
                    ((:plain :as-outside) '(:end))
                    (:nested '(:inner :end))
                    (:kept '(:before :cleanup))
                    (:allowed-in-nested '(:inside :end))
                    (:cleanup '(:one :end)))))))

(defun runtime-leaving-allowed ()
  "What LEAVING-ALLOWED-P says in a stretch, in a part of it that can be left,
and in a part whose waits can be left."
  (clim3-runtime:without-leaving
    (list (clim3-runtime:leaving-allowed-p)
          (clim3-runtime:with-leaving-allowed
            (clim3-runtime:leaving-allowed-p))
          (clim3-runtime:with-leaving-as-outside
            (clim3-runtime:leaving-allowed-p))
          (clim3-runtime:with-leaving-as-outside
            (clim3-runtime:without-leaving
              (clim3-runtime:with-leaving-allowed
                (clim3-runtime:leaving-allowed-p)))))))

;;; Only the outermost stretch decides what its parts allow.
(defproperty runtime.only-the-outermost-stretch-allows-leaving
    ((outside-p (gen-boolean)))
    (:suite :clim3.properties.runtime)
  (holds (clim3-runtime:leaving-allowed-p))
  (if outside-p
      (holds (equal (runtime-leaving-allowed) '(nil t t t)))
      (holds (equal (clim3-runtime:without-leaving (runtime-leaving-allowed))
                    '(nil nil nil nil))))
  (holds (clim3-runtime:leaving-allowed-p)))

;;; The thread holds the lock after a wait, whether it was woken or the
;;; time ran out.
(defproperty runtime.the-lock-is-held-after-a-wait
    ((woken-p (gen-boolean)))
    (:suite :clim3.properties.runtime :cost :window)
  (let* ((lock (bt:make-lock "Runtime"))
         (place (clim3-runtime:make-waiting-place "Runtime"))
         (waiting-p nil)
         (waker (bt:make-thread
                 (lambda ()
                   (when woken-p
                     (runtime-wait-until (lambda () waiting-p))
                     (bt:with-lock-held (lock)
                       (clim3-runtime:wake-all place))))
                 :name "Runtime waker")))
    (bt:with-lock-held (lock)
      (setf waiting-p t)
      (clim3-runtime:wait-with-lock place lock (if woken-p 2 1/50))
      (holds (runtime-held-p lock)))
    (holds (runtime-ended-p waker 5))
    (holds (not (runtime-held-p lock)))))

;;; A wait in a part whose waits can be left is left when the thread is
;;; ended, and a wait in the stretch itself is not.  The lock is free
;;; afterwards.
(defproperty runtime.a-wait-is-left-only-where-it-may-be
    ((leavable-p (gen-boolean)))
    (:suite :clim3.properties.runtime :cost :window)
  (let* ((lock (bt:make-lock "Runtime"))
         (place (clim3-runtime:make-waiting-place "Runtime"))
         (marks
           (runtime-marks
            (lambda (mark reached)
              (clim3-runtime:without-leaving
                (unwind-protect
                     (bt:with-lock-held (lock)
                       (funcall reached)
                       (if leavable-p
                           (loop
                             (clim3-runtime:with-leaving-as-outside
                               (clim3-runtime:wait-with-lock place lock 1/2)))
                           (clim3-runtime:wait-with-lock place lock 1/4))
                       (funcall mark :waited))
                  (funcall mark :cleanup)))
              (runtime-work 2)
              (funcall mark :after))
            2)))
    (holds (equal marks (if leavable-p '(:cleanup) '(:waited :cleanup))))
    (holds (not (runtime-held-p lock)))))

;;; One call wakes every thread that waits.
(defproperty runtime.one-call-wakes-every-thread
    ((count (gen-integer-in 1 8)))
    (:suite :clim3.properties.runtime :cost :window)
  (let* ((lock (bt:make-lock "Runtime"))
         (place (clim3-runtime:make-waiting-place "Runtime"))
         (waiting 0)
         (go-p nil)
         (woken 0)
         (threads (loop repeat count
                        collect (bt:make-thread
                                 (lambda ()
                                   (bt:with-lock-held (lock)
                                     (incf waiting)
                                     (loop until go-p
                                           do (clim3-runtime:wait-with-lock
                                               place lock 3))
                                     (incf woken)))
                                 :name "Runtime waiter"))))
    (holds (runtime-wait-until
            (lambda () (bt:with-lock-held (lock) (= waiting count)))))
    (sleep 1/50)
    (bt:with-lock-held (lock)
      (setf go-p t)
      (clim3-runtime:wake-all place))
    (let ((end (+ (runtime-now) 1)))
      (holds (every (lambda (thread)
                      (runtime-ended-p thread (max 0 (- end (runtime-now)))))
                    threads)
             "A thread that waits was not woken."))
    (holds (= woken count))))

;;; Two threads that take turns miss no call, however the release of the
;;; lock and the wait fall.
(defproperty runtime.no-call-is-missed-between-the-release-and-the-wait
    ((turns (gen-integer-in 1 1000)))
    (:suite :clim3.properties.runtime :cost :window)
  (let* ((lock (bt:make-lock "Runtime"))
         (place (clim3-runtime:make-waiting-place "Runtime"))
         (turn 0)
         (threads (loop for me below 2
                        collect (let ((me me))
                                  (bt:make-thread
                                   (lambda ()
                                     (loop repeat turns
                                           do (bt:with-lock-held (lock)
                                                (loop until (= turn me)
                                                      do (clim3-runtime:wait-with-lock
                                                          place lock 5))
                                                (setf turn (- 1 me))
                                                (clim3-runtime:wake-all place))))
                                   :name "Runtime turn")))))
    (let ((end (+ (runtime-now) 4)))
      (holds (every (lambda (thread)
                      (runtime-ended-p thread (max 0 (- end (runtime-now)))))
                    threads)))))

;;; A thread that is ended at any moment while it takes the lock, waits
;;; and releases it leaves the lock free.
(defproperty runtime.a-thread-ended-at-any-moment-leaves-the-lock-free
    ((delays (list (gen-integer-in 0 40))))
    (:suite :clim3.properties.runtime :cost :window)
  (let ((lock (bt:make-lock "Runtime"))
        (place (clim3-runtime:make-waiting-place "Runtime")))
    (dolist (delay delays)
      ;; The moments begin when the function of the thread has: see
      ;; KILL-THREAD for Clozure CL.
      (let* ((begun (bt:make-semaphore))
             (thread (bt:make-thread
                      (lambda ()
                        (bt:signal-semaphore begun)
                        (loop
                          (clim3-runtime:without-leaving
                            (bt:with-lock-held (lock)
                              (clim3-runtime:with-leaving-as-outside
                                (clim3-runtime:wait-with-lock place lock 1/1000))))))
                      :name "Runtime victim")))
        (holds (bt:wait-on-semaphore begun :timeout 20))
        (sleep (/ delay 10000))
        (kill-thread thread)
        (holds (runtime-ended-p thread 2))
        (holds (not (runtime-held-p lock)))))))

;;; The hook is called before the debugger is entered, and can transfer
;;; control.
(defproperty runtime.the-hook-is-called-before-the-debugger
    ((way (gen-member :error :break)))
    (:suite :clim3.properties.runtime)
  (holds (eq (block nil
               (clim3-runtime:with-debugger-entry-hook
                   ((lambda (condition hook)
                      (declare (ignore condition hook))
                      (return :hook)))
                 (ecase way
                   (:error (invoke-debugger
                            (make-condition 'simple-error :format-control "A trial.")))
                   (:break (break "A trial.")))))
             :hook)))

(defproperty runtime.without-deadline-returns-the-values
    ((numbers (list (gen-integer-in 0 9))))
    (:suite :clim3.properties.runtime)
  (holds (equal (multiple-value-list
                 (clim3-runtime:without-deadline (values-list numbers)))
                numbers)))

;;; A deadline and a request to end the thread act at the same places.  A
;;; deadline that runs out while a stretch waits for a lock that another
;;; thread holds does not expire there.  It expires in a part that can be
;;; left, in a wait that can be left, and at the first wait after the
;;; stretch.  What a handler does to it in such a part holds afterwards.
(defproperty runtime.a-deadline-expires-only-where-a-stretch-can-be-left
    ((shape (gen-member :plain :allowed :allowed-in-nested :as-outside
                        :nested-in-allowed :cancelled)))
    (:suite :clim3.properties.runtime :cost :window
     :skip-when (if (deadlines-p) nil "This Lisp has no deadlines."))
  (let* ((lock (bt:make-lock "Runtime trial"))
         (held-p nil)
         (marks '())
         (holder (bt:make-thread
                  (lambda ()
                    (bt:with-lock-held (lock)
                      (setf held-p t)
                      (sleep 3/10)))
                  :name "Runtime holder")))
    (flet ((mark (name)
             (push name marks))
           (take ()
             (bt:with-lock-held (lock)
               (push :got marks))))
      (runtime-wait-until (lambda () held-p))
      (let ((result
              (call-with-deadline
               1/10
               (lambda ()
                 (ecase shape
                   (:plain
                    (clim3-runtime:without-leaving
                      (take)))
                   (:allowed
                    (clim3-runtime:without-leaving
                      (clim3-runtime:with-leaving-allowed
                        (take))
                      (mark :past)))
                   (:allowed-in-nested
                    (clim3-runtime:without-leaving
                      (clim3-runtime:without-leaving
                        (clim3-runtime:with-leaving-allowed
                          (take)))
                      (mark :past)))
                   (:as-outside
                    (clim3-runtime:without-leaving
                      (clim3-runtime:with-leaving-as-outside
                        (take))
                      (mark :past)))
                   (:nested-in-allowed
                    (clim3-runtime:without-leaving
                      (clim3-runtime:with-leaving-allowed
                        (clim3-runtime:without-leaving
                          (take))
                        (mark :inner)
                        (sleep 1/100)
                        (mark :past))))
                   (:cancelled
                    (clim3-runtime:without-leaving
                      (clim3-runtime:with-leaving-allowed
                        (call-cancelling-deadline #'take)))))
                 (mark :end)
                 (sleep 1/100)
                 :returned))))
        (bt:join-thread holder)
        (holds (equal (list result (reverse marks))
                      (ecase shape
                        (:plain '(:timeout (:got :end)))
                        ((:allowed :as-outside) '(:timeout ()))
                        (:allowed-in-nested '(:timeout (:got :past :end)))
                        (:nested-in-allowed '(:timeout (:got :inner)))
                        (:cancelled '(:returned (:got :end)))))
               "With a deadline in the shape ~s: ~s" shape
               (list result (reverse marks)))))))

;;; The deadline that a stretch takes away and gives back is the one that
;;; the Lisp looks at.
(defproperty runtime.a-stretch-knows-the-deadline-of-the-lisp
    ((seconds (gen-integer-in 10 20)))
    (:suite :clim3.properties.runtime
     :skip-when (if (deadlines-p) nil "This Lisp has no deadlines."))
  (holds (not (deadline-in-force-p)))
  (holds (equal (call-with-deadline
                 seconds
                 (lambda ()
                   (list (deadline-in-force-p)
                         (clim3-runtime:without-leaving
                           (list (deadline-in-force-p)
                                 (clim3-runtime:with-leaving-allowed
                                   (deadline-in-force-p))
                                 (clim3-runtime:with-leaving-as-outside
                                   (deadline-in-force-p))
                                 (clim3-runtime:without-leaving
                                   (clim3-runtime:with-leaving-allowed
                                     (deadline-in-force-p)))
                                 (clim3-runtime:without-deadline
                                   (deadline-in-force-p))))
                         (deadline-in-force-p))))
                '(t (nil t t nil nil) t)))
  (holds (not (deadline-in-force-p))))

;;; A deadline runs out while a wait that can be left takes the lock again,
;;; which another thread holds.  However the wait ends then, the thread
;;; holds the lock.
(defproperty runtime.the-lock-is-held-when-a-deadline-ends-a-wait
    ((woken-p (gen-boolean)))
    (:suite :clim3.properties.runtime :cost :window
     :skip-when (if (deadlines-p) nil "This Lisp has no deadlines."))
  (let* ((lock (bt:make-lock "Runtime trial"))
         (place (clim3-runtime:make-waiting-place "Runtime trial"))
         (waiting-p nil)
         (seen :none)
         (holder (bt:make-thread
                  (lambda ()
                    (runtime-wait-until (lambda () waiting-p))
                    (bt:with-lock-held (lock)
                      (when woken-p
                        (clim3-runtime:wake-all place))
                      (sleep 3/10)))
                  :name "Runtime holder")))
    (call-with-deadline
     15/100
     (lambda ()
       (bt:with-lock-held (lock)
         (clim3-runtime:without-leaving
           (unwind-protect
                (progn
                  (setf waiting-p t)
                  (clim3-runtime:with-leaving-as-outside
                    (clim3-runtime:wait-with-lock place lock
                                                  (if woken-p 2 1/20))))
             (setf seen (holding-lock-p lock)))))))
    (bt:join-thread holder)
    (holds (eq seen t)
           "After a wait that a deadline ended, the thread holds the lock: ~s"
           seen)
    (holds (not (runtime-held-p lock)))))
