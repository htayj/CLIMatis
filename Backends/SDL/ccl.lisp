(cl:in-package #:clim3-sdl)

;;; A fault inside a foreign library stops or ends CCL instead of signaling
;;; a Lisp error as on SBCL; this condition covers accesses made by Lisp.
(deftype memory-fault () 'ccl::invalid-memory-access)

(defun exiting-p () ccl::*quitting*)

(defmacro with-float-traps-masked (&body body)
  `(let ((saved (ccl:get-fpu-mode)))
     (unwind-protect
          (progn
            (ccl:set-fpu-mode :invalid nil :division-by-zero nil :overflow nil
                              :underflow nil :inexact nil)
            ,@body)
       (apply #'ccl:set-fpu-mode saved))))

(defun error-number () (ccl:get-errno))
(defun error-text (number) (ccl::%strerror number))

(defun end-of-thread (thread seconds)
  (loop with end = (when seconds (+ (get-internal-real-time)
                                    (* seconds internal-time-units-per-second)))
        while (bt:thread-alive-p thread)
        when (and end (>= (get-internal-real-time) end)) return nil
        do (sleep 1/100)
        finally (return t)))

;;; CCL uses _exit. Leave the exit status alone even if the driver is stuck.
(defun stop-at-exit (thread lock stop seconds)
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop while (< (get-internal-real-time) end)
          when (bt:acquire-lock lock nil)
            do (unwind-protect (funcall stop) (bt:release-lock lock))
               (return (end-of-thread thread (/ (- end (get-internal-real-time))
                                                internal-time-units-per-second)))
          do (sleep 1/100))))

;;; Until CLIM3-RUNTIME provides ON-EXIT.
(defun on-exit (function)
  (pushnew function ccl:*lisp-cleanup-functions*))
