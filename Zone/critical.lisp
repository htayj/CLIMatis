(cl:in-package #:clim3-zone)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Critical sections.
;;;
;;; While a thread is inside of one, something that other threads of the
;;; session look at is half done.  If the debugger is entered there, the
;;; thread keeps its turn, so the other applications of the session stop
;;; until the debugger is left.  Everywhere else they go on.

;;; The number of critical sections that the current thread is inside of.
(defvar clim3-ext:*critical-sections* 0)

(defmacro clim3:with-critical-section (&body body)
  `(let ((clim3-ext:*critical-sections* (1+ clim3-ext:*critical-sections*)))
     ,@body))

;;; A function that tests set.  It is called with :TAKE or :RELEASE and the
;;; name of a lock of the library, before the lock is taken and after it
;;; has been released.
(defvar clim3-ext:*lock-observer* nil)

(defun call-observing-lock (name function)
  (funcall clim3-ext:*lock-observer* :take name)
  (unwind-protect (funcall function)
    (funcall clim3-ext:*lock-observer* :release name)))

;;; Evaluate BODY, which takes the lock of the library that NAME names
;;; and releases it.  That is a critical section: a thread that enters the
;;; debugger with such a lock must not let others run, who would wait for
;;; the lock while it waits for its turn.
(defmacro clim3-ext:in-library-lock ((name) &body body)
  `(flet ((body () ,@body))
     (declare (dynamic-extent #'body))
     (let ((clim3-ext:*critical-sections* (1+ clim3-ext:*critical-sections*)))
       (if (null clim3-ext:*lock-observer*)
	   (body)
	   (call-observing-lock ,name #'body)))))
