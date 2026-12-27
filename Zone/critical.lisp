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
