(cl:in-package #:asdf-user)

(defsystem "clim3-runtime"
  :depends-on ("closer-mop" "trivial-garbage" "bordeaux-threads")
  :serial t
  :components
  ((:file "package")
   (:file "sbcl" :if-feature :sbcl)
   (:file "ccl" :if-feature :ccl)))
