(cl:in-package #:common-lisp-user)

(defpackage #:clim3-characters
  (:use #:common-lisp)
  (:export
   #:general-category
   #:bidi-class
   #:mirrored-p
   #:bidi-mirroring-glyph
   #:default-ignorable-p
   #:combining-class
   #:normalized-pair
   #:combining-p
   #:boundary-p
   #:next-boundary
   #:previous-boundary
   #:break-allowed-p))
