(cl:in-package #:common-lisp-user)

(asdf:defsystem :clim3-rendering
  :depends-on (:climatis-packages :cl-vectors)
  :serial t
  :components
  ((:file "packages")
   (:file "fill")
   (:file "path-rendering")))
