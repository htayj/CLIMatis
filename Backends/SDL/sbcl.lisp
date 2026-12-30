(cl:in-package #:clim3-sdl)

(deftype memory-fault () 'sb-sys:memory-fault-error)

(defun exiting-p ()
  (not (null sb-impl::*exit-in-progress*)))

(defmacro with-float-traps-masked (&body body)
  `(sb-int:with-float-traps-masked
       (:invalid :divide-by-zero :overflow :underflow :inexact)
     ,@body))

(defun error-number () (sb-alien:get-errno))
(defun error-text (number) (sb-int:strerror number))

(defun end-of-thread (thread seconds)
  (not (eq (sb-thread:join-thread thread :default :failed :timeout seconds) :failed)))

;;; SBCL kills other threads before calling C exit. A driver interrupted
;;; inside a library could leave a lock behind that exit would wait for.
(defun stop-at-exit (thread lock stop seconds)
  ;; SIGTERM can run EXIT in the driver itself. It owns SBCL's exit lock
  ;; and cannot join itself; a client reporting the lost connection may
  ;; already be waiting for that lock in a second EXIT.
  (unless (eq thread (bt:current-thread))
    (bt:with-lock-held (lock) (funcall stop))
    (when (or (end-of-thread thread seconds) (not (bt:thread-alive-p thread)))
      (return-from stop-at-exit)))
  ;; mallet:disable no-ignore-errors -- the process ends in any case
  (ignore-errors (finish-output *standard-output*))
  (ignore-errors (finish-output *error-output*))
  ;; mallet:enable no-ignore-errors
  (sb-ext:exit :code sb-impl::*exit-in-progress* :abort t))

;;; Other functions come first, because this one may not return.
(defun on-exit (function)
  (unless (member function sb-ext:*exit-hooks*)
    (setf sb-ext:*exit-hooks* (append sb-ext:*exit-hooks* (list function)))))
