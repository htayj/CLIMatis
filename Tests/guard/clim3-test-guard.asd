(cl:in-package #:asdf-user)

(defsystem "clim3-test-guard"
  :depends-on ("fiveam")
  :components
  ((:file "guard")
   (:file "sbcl" :if-feature :sbcl :depends-on ("guard"))))
