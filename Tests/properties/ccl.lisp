(cl:in-package #:clim3-properties)

(defun seed-random-state (seed)
  (apply #'ccl::initialize-mrg31k3p-state
         (loop repeat 6
               do (setf seed (ldb (byte 64 0) (+ (* 6364136223846793005 seed) 1)))
               collect (1+ (ldb (byte 30 32) seed)))))

(defun utf-8 (string)
  (babel:string-to-octets string :encoding :utf-8))

(deftype trapped-condition () 'serious-condition)

(define-condition trial-timeout (bt2:timeout) ())

(defun timeout-p (condition)
  (typep condition 'bt2:timeout))

(defun cpu-now ()
  (/ (get-internal-run-time) internal-time-units-per-second))

;;; A single watchdog watches the runner, not a new thread for every trial.
(defvar *alarms* nil)
(defvar *watchdog* nil)

(defun call-with-timer (function check)
  (unless *watchdog*
    (let ((runner (bt:current-thread)))
      (setf *watchdog*
            (bt:make-thread
             (lambda ()
               (loop do (sleep 1/20)
                        (dolist (cell *alarms*)
                          (let ((pending (car cell)))
                            (when (and pending (>= (get-internal-real-time) (car pending)))
                              (bt:interrupt-thread
                               runner (lambda ()
                                        (when (and (member pending *alarms* :key #'car)
                                                   (eq runner (bt:current-thread)))
                                          (funcall (cdr pending))))))))))
             :name "Property watchdog"))))
  (let ((cell (list nil)))
    (push cell *alarms*)
    (unwind-protect
         (funcall function
                  (lambda (delay)
                    (setf (car cell) (cons (+ (get-internal-real-time)
                                              (ceiling (* delay internal-time-units-per-second)))
                                           check))))
      (pop *alarms*))))

(defun allocated-bytes ()
  (ccl::total-bytes-allocated))

(defun heap-usage ()
  (ccl::%usedbytes))
