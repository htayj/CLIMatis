(cl:in-package #:common-lisp-user)

(defpackage #:clim3-outline
  (:use #:common-lisp)
  (:export
   #:open-font
   #:call-with-open-font
   #:font
   #:pathname-of
   #:index
   #:units/em
   #:glyph-index
   #:glyph-outline
   #:outline
   #:make-outline
   #:outline-advance
   #:outline-contours
   #:outline-bounds
   #:bad-font))
