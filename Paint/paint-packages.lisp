(cl:in-package #:common-lisp-user)

(defpackage #:clim3-paint
  (:use #:common-lisp)
  (:export
   #:thin-p
   #:look-count
   #:zone-kind #:compute-kind #:most-specific-method-position
   #:*transparent-classes*
   #:call-with-lowest-child))
