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

;;; Leave just after MAKE-SESSION-RUNNER, before the caller can establish
;;; its cleanup. A timeout must survive the cleanup; a normal return with
;;; a live runner must not turn into a passing trial.
(5am:test trials.a-runner-cannot-outlive-its-trial
  (dolist (timeout-p '(nil t))
    (let ((port (clim3:make-port :test))
          (runner nil)
          (condition nil)
          (notes (make-string-output-stream)))
      (unwind-protect
           (let ((property (make-property
                            :name 'leaves-a-runner :make-generator (constantly nil)
                            :body (lambda ()
                                    (setf runner (make-session-runner port))
                                    (when timeout-p
                                      (error 'time-limit-exceeded :cpu 1 :wall 1))))))
             (let ((*error-output* notes))
               (handler-case (call-body property nil)
                 (serious-condition (caught) (setf condition caught))))
             (5am:is (not (bt:thread-alive-p (session-runner-thread runner))))
             (if timeout-p
                 (progn
                   (5am:is (typep condition 'time-limit-exceeded))
                   (5am:is (search "left a live thread" (get-output-stream-string notes))))
                 (5am:is (search "left a live thread" (princ-to-string condition)))))
        (when (and runner (bt:thread-alive-p (session-runner-thread runner)))
          (end-session-runner port runner))
        (clim3:destroy-port port)))))
