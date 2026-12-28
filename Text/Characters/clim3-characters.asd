(cl:in-package #:asdf-user)

(defsystem "clim3-characters"
  :depends-on ((:feature :ccl "cffi"))
  :serial t
  :components
  ((:file "packages")
   (:file "sbcl" :if-feature :sbcl)
   (:file "ccl" :if-feature :ccl)
   (:file "characters")))
