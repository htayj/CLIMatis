(cl:in-package #:clim3-properties)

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

(defun end-this-thread ()
  "End the current thread as another thread would: its cleanup forms run."
  (sb-thread:abort-thread))

(defun kill-thread (thread)
  (sb-thread:terminate-thread thread))

(defun join-thread-quietly (thread &optional timeout)
  "Wait until THREAD has ended, for at most TIMEOUT seconds, and return its
value, or NIL if it was ended or is still running."
  (sb-thread:join-thread thread :default nil :timeout timeout))

(defun wrap-function (name tag function)
  "From now on a call of the function NAME calls FUNCTION with the original
function and the arguments."
  (sb-int:encapsulate name tag function))

(defun unwrap-function (name tag)
  (sb-int:unencapsulate name tag))
