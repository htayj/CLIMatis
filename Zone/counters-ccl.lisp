;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Counters.
;;;
;;; Somebody remembers the value of a counter, and concludes from the same
;;; value that nothing has happened since then.  Several ports can run in
;;; threads of their own, so none of them may lose what another one counts.

(cl:in-package #:clim3-zone)

(defun make-counter ()
  (bt2:make-atomic-integer))

(declaim (inline counter-value))
(defun counter-value (counter)
  (bt2:atomic-integer-value counter))

(defun (setf counter-value) (value counter)
  (setf (bt2:atomic-integer-value counter) value))

;;; COUNT-UP returns the value from before the increment.
(defun count-up (counter)
  (1- (bt2:atomic-integer-incf counter)))
