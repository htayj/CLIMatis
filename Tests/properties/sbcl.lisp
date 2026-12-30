(cl:in-package #:clim3-properties)

(defparameter *wrong-command-argument* ":WRONG is not the name")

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

(defun deadlines-p ()
  t)

(defun call-with-deadline (seconds function)
  "Call FUNCTION with a deadline of SECONDS and return its values, or
:TIMEOUT if the deadline expires."
  (handler-case (sb-sys:with-deadline (:seconds seconds) (funcall function))
    (sb-sys:deadline-timeout () :timeout)))

(defun deadline-in-force-p ()
  "True if a deadline is in force here, as the Lisp itself sees it."
  (not (null sb-impl::*deadline*)))

(defun call-cancelling-deadline (function)
  "Call FUNCTION; a deadline that expires in it is cancelled where it expires."
  (handler-bind ((sb-sys:deadline-timeout
                   (lambda (condition) (sb-sys:cancel-deadline condition))))
    (funcall function)))

(defun holding-lock-p (lock)
  "True if the current thread holds LOCK."
  (sb-thread:holding-mutex-p lock))

(defun expire-deadline-in (seconds)
  "The deadline that is in force here expires SECONDS from now instead."
  (handler-bind ((sb-sys:deadline-timeout
                   (lambda (condition)
                     (sb-sys:defer-deadline seconds condition))))
    (sb-sys:signal-deadline)))

(defun thread-backtrace (thread)
  "What THREAD waits for and what it is doing, as a string."
  (let ((text nil))
    (handler-case
        (sb-thread:interrupt-thread
         thread
         (lambda ()
           (setf text (with-output-to-string (stream)
                        (sb-debug:print-backtrace :count 45 :stream stream)))))
      (error () nil))
    (loop repeat 100 until text do (sleep 1/100))
    (format nil "it waits for ~s~%~a"
            (sb-thread::thread-waiting-for thread)
            (or text "it does not answer"))))

(defun end-threads-that-enter-the-debugger ()
  "From now on a thread other than the current one that enters the debugger says
so on a line and ends, instead of waiting for a terminal that it never gets."
  (let ((main (bt:current-thread))
        (outer (sb-ext:symbol-global-value 'sb-ext:*invoke-debugger-hook*)))
    (setf (sb-ext:symbol-global-value 'sb-ext:*invoke-debugger-hook*)
          (lambda (condition hook)
            (cond ((not (eq (bt:current-thread) main))
                   (format t "~&THREAD-ENDED-IN-THE-DEBUGGER ~A: ~A~%"
                           (bt:thread-name (bt:current-thread)) condition)
                   (finish-output)
                   (sb-thread:abort-thread))
                  ((not (null outer))
                   (funcall outer condition hook)))))))

(defun make-program-executable (namestring)
  (sb-posix:chmod namestring #o700))

(defun process-number-alive-p (process-number)
  (handler-case (progn (sb-posix:kill process-number 0) t)
    (sb-posix:syscall-error () nil)))

(defun kill-process-number (process-number)
  (ignore-errors (sb-posix:kill process-number 9)))

(defun kill-only-program (process)
  (when (sb-ext:process-alive-p process)
    (ignore-errors (sb-ext:process-kill process 9))
    nil))

(defun other-lisp-command (forms)
  (list* (namestring sb-ext:*runtime-pathname*)
         "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
         (loop for form in forms append (list "--eval" form))))

(defun exit-lisp-form ()
  "(sb-ext:exit)")

(defun save-lisp-form (core body-form)
  (format nil "(sb-ext:save-lisp-and-die ~S :toplevel (lambda () ~A (sb-ext:exit)))"
          (namestring core) body-form))

(defun saved-lisp-command (core)
  (list (namestring sb-ext:*runtime-pathname*) "--core" (namestring core) "--noinform"))

(defun missing-character-library-environment ()
  nil)

(defun registered-on-restart-p (function)
  (not (null (member function sb-ext:*init-hooks*))))
