(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-rendering"
  :depends-on ("climatis-packages")
  :serial t
  :components
  ((:file "packages")
   (:file "fill")
   (:file "path")
   (:file "transformation")
   (:file "line-style")
   (:file "stroke")
   (:file "regions")))
