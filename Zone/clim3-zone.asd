(in-package #:asdf-user)

(defsystem "clim3-zone"
  :depends-on ("climatis-packages" "clim3-sprawl" "clim3-runtime")
  :serial t
  :components
  ((:file "zone-packages")
   (:file "counters" :if-feature :sbcl)
   (:file "counters-ccl" :if-feature :ccl)
   (:file "critical")
   (:file "protocol-class")
   (:file "parent")
   (:file "children")
   (:file "client")
   (:file "position")
   (:file "size")
   (:file "depth")
   (:file "sprawls")
   (:file "layout")
   (:file "update")
   (:file "zone")
   (:file "marks")
   (:file "noted")
   (:file "layout-mixins")))
