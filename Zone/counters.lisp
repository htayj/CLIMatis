;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Counters.
;;;
;;; Somebody remembers the value of a counter, and concludes from the same
;;; value that nothing has happened since then.  Several ports can run in
;;; threads of their own, so none of them may lose what another one counts.

(cl:in-package #:clim3-zone)

(defstruct (counter (:copier nil) (:predicate nil))
  (value 0 :type sb-ext:word))

(defun count-up (counter)
  (sb-ext:atomic-incf (counter-value counter)))
