(cl:in-package #:common-lisp-user)

(defpackage #:clim3-characters
  (:use #:common-lisp)
  (:export
   #:combining-p
   #:boundary-p
   #:next-boundary
   #:previous-boundary
   #:break-allowed-p))
