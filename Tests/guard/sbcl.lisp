(cl:in-package #:clim3-test-guard)

;;; EXIT takes a lock before it unwinds, and with :ABORT it does not unwind, so it must not
;;; begin.
(defun refuse-exit (exit &rest arguments)
  (cond ((not *guarded-p*)
         (apply exit arguments))
        (t
         (setf *exit-called-p* t)
         (if (eq sb-thread:*current-thread* (sb-thread:main-thread))
             (throw 'outside nil)
             (sb-thread:abort-thread)))))

(sb-int:encapsulate 'sb-ext:exit 'guard #'refuse-exit)
