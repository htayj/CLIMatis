(cl:in-package #:common-lisp-user)

(defpackage #:clim3-bidi
  (:use #:common-lisp)
  (:export
   #:simple-ltr-p
   #:resolve-paragraph
   #:paragraph-level
   #:resolve-line
   #:line-start
   #:line-end
   #:level-at
   #:visual-length
   #:visual-position
   #:logical-index
   #:caret-edges
   #:logical-edges
   #:map-runs
   #:mirrored-character
   #:map-visual-characters
   #:visual-string))
