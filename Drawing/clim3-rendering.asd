(cl:in-package #:common-lisp-user)

(asdf:defsystem :clim3-rendering
  :depends-on (:climatis-packages)
  :serial t
  :components
  ((:file "packages")
   (:file "fill")
   (:file "path")
   (:file "line-style")
   (:file "stroke")))
