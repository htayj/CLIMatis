(cl:in-package #:clim3-properties)

;;; CCL checks the keywords of the applicable methods before it runs the
;;; command's :BEFORE method. Its own "Bad keyword" error names the key.
(defparameter *wrong-command-argument* "Bad keyword :WRONG")

(defun utf-8 (string)
  (babel:string-to-octets string :encoding :utf-8))

(deftype trapped-condition () 'serious-condition)

(define-condition trial-timeout (bt2:timeout) ())

(defun timeout-p (condition)
  (typep condition 'bt2:timeout))

;;; GET-INTERNAL-RUN-TIME includes the work of every thread in the image.
;;; A trial is charged only for the thread in which the watchdog checks it.
(defconstant +thread-cpu-clock+ 3 "CLOCK_THREAD_CPUTIME_ID on Linux.")

(defun cpu-now ()
  (ccl:rlet ((time :timespec))
    (unless (zerop (ccl:external-call "clock_gettime" :int +thread-cpu-clock+
                                     :address time :int))
      (error "Cannot read the CPU clock of this thread."))
    (+ (ccl:pref time :timespec.tv_sec)
       (/ (ccl:pref time :timespec.tv_nsec) 1000000000))))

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

(defun end-this-thread ()
  "End the current thread as another thread would: its cleanup forms run."
  (ccl:process-kill ccl:*current-process*))

;;; This Lisp can lose the request if it arrives before the function of
;;; THREAD has begun: the thread then runs on.
(defun kill-thread (thread)
  (ccl:process-kill thread))

(defun join-thread-quietly (thread &optional timeout)
  "Wait until THREAD has ended, for at most TIMEOUT seconds, and return its
value, or NIL if it was ended or is still running."
  (loop with end = (and timeout
                        (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second)))
        until (ccl::process-exhausted-p thread)
        do (when (and end (>= (get-internal-real-time) end))
             (return-from join-thread-quietly nil))
           (sleep 1/200))
  (let ((result (ccl::process-result thread)))
    (if (car result) (values-list (cdr result)) nil)))

(defvar *wrapped-functions* '()
  "Lists of a name, a tag and the function that the name had before.")

(defun wrap-function (name tag function)
  "From now on a call of the function NAME calls FUNCTION with the original
function and the arguments."
  (unwrap-function name tag)
  (let ((original (fdefinition name))
        (ccl:*warn-if-redefine-kernel* nil))
    (push (list name tag original) *wrapped-functions*)
    (setf (fdefinition name)
          (lambda (&rest arguments)
            (apply function original arguments)))))

(defun unwrap-function (name tag)
  (let ((entry (find-if (lambda (entry)
                          (and (equal (first entry) name) (eq (second entry) tag)))
                        *wrapped-functions*)))
    (when entry
      (setf *wrapped-functions* (remove entry *wrapped-functions*)
            (fdefinition name) (third entry)))))

(defun deadlines-p ()
  nil)

(defun call-with-deadline (seconds function)
  (declare (ignore seconds))
  (funcall function))

(defun deadline-in-force-p ()
  nil)

(defun call-cancelling-deadline (function)
  (funcall function))

(defun holding-lock-p (lock)
  (declare (ignore lock))
  t)

(defun expire-deadline-in (seconds)
  (declare (ignore seconds))
  nil)

(defun thread-backtrace (thread)
  (declare (ignore thread))
  "")

(defun end-threads-that-enter-the-debugger ()
  nil)

(defun make-program-executable (namestring)
  (ccl:with-cstrs ((name namestring))
    (unless (zerop (ccl::int-errno-call
                    (ccl:external-call "chmod" :address name :unsigned-int #o700 :int)))
      (error "Could not make ~A executable." namestring))))

(defun process-number-alive-p (process-number)
  (zerop (ccl::int-errno-call
          (ccl:external-call "kill" :int process-number :int 0 :int))))

(defun kill-process-number (process-number)
  (ccl::int-errno-call
   (ccl:external-call "kill" :int process-number :int 9 :int)))

(defun kill-only-program (program)
  (ccl:with-lock-grabbed ((clim3-runtime::running-program-lock program))
    (setf (clim3-runtime::running-program-killed-p program) t)
    (let ((pid (clim3-runtime::running-program-pid program)))
      (unless (null pid)
        (ccl::int-errno-call
         (ccl:external-call "kill" :int pid :int 9 :int))))))

(defun other-lisp-command (forms)
  (list* "ccl" "--no-init" "--batch" "--quiet"
         "--eval"
         "(setf *debugger-hook* (lambda (condition hook) (declare (ignore hook)) (format *error-output* \"~&~A~%\" condition) (finish-output *error-output*) (ccl:quit 1)))"
         (loop for form in forms append (list "--eval" form))))

(defun exit-lisp-form ()
  "(ccl:quit)")

(defun save-lisp-form (core body-form)
  (format nil "(ccl:save-application ~S :error-handler :quit :toplevel-function (lambda () (let ((*debugger-hook* (lambda (condition hook) (declare (ignore hook)) (format *error-output* \"~~&~~A~~%\" condition) (finish-output *error-output*) (ccl:quit 1)))) (handler-case (progn ~A) (serious-condition (condition) (format t \"~~&SAVED-IMAGE-ERROR: ~~A~~%\" condition))) (finish-output) (ccl:quit))))"
          (namestring core) body-form))

(defun saved-lisp-command (core)
  (list "ccl" "--no-init" "--batch" "--quiet" "-I" (namestring core)))

(defun missing-character-library-environment ()
  '("CLIM3_ICU_LIBRARY=/no/such/libicuuc.so.76"))

(defun registered-on-restart-p (function)
  (not (null (member function ccl:*lisp-startup-functions*))))
