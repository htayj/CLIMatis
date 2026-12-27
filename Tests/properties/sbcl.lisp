(cl:in-package #:clim3-properties)

(defun seed-random-state (seed)
  (sb-ext:seed-random-state seed))

(defun utf-8 (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(deftype trapped-condition ()
  '(and serious-condition (not sb-sys:interactive-interrupt)))

(define-condition trial-timeout (sb-ext:timeout) ())

(defun timeout-p (condition)
  (typep condition 'sb-ext:timeout))

(defconstant +current-thread+ 1
  "The value of RUSAGE_THREAD.")

(defun cpu-now ()
  "The CPU time in seconds that the current thread has used, without the time
in the kernel, which can be many times longer when the machine is short of memory."
  (multiple-value-bind (success-p microseconds)
      (sb-unix:unix-getrusage +current-thread+)
    (assert success-p)
    (/ microseconds 1000000)))

(defun call-with-timer (function check)
  (let ((timer (sb-ext:make-timer check)))
    (unwind-protect
         (funcall function (lambda (delay) (sb-ext:schedule-timer timer delay)))
      (sb-ext:unschedule-timer timer))))

(defun allocated-bytes ()
  (sb-ext:get-bytes-consed))

(defun heap-usage ()
  (sb-kernel:dynamic-usage))
