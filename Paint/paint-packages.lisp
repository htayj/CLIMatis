(cl:in-package #:common-lisp-user)

(defpackage #:clim3-paint
  (:use #:common-lisp)
  (:export
   #:thin-p
   #:look-count
   #:zone-kind #:compute-kind #:answers-for-paint-p #:paints-only-children-p
   #:*transparent-classes*
   #:call-with-lowest-child))
