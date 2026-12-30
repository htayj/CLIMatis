(cl:in-package #:clim3-properties)

(5am:in-suite :clim3.properties.trials)

;;; A trial may have to wait for a thread that does more work than the
;;; trial's own allowance. Only the waiting thread is on the trial clock.
(5am:test trials.another-thread-does-not-use-up-the-limit
  (let ((start (cpu-now))
        (worker nil))
    (unwind-protect
         (with-time-limit (1/10)
           (setf worker
                 (bt:make-thread
                  (lambda ()
                    (loop with end = (+ (cpu-now) 1/4)
                          while (< (cpu-now) end))
                    :done)
                  :name "Other trial work"))
           (5am:is (eq :done (join-thread-quietly worker 10)))
           (5am:is (< (- (cpu-now) start) 1/10)))
      (when (and worker (bt:thread-alive-p worker))
        (kill-thread worker)
        (join-thread-quietly worker 5)))))
