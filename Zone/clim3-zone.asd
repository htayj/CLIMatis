(in-package #:asdf-user)

(defsystem :clim3-zone
  :depends-on ("closer-mop" "trivial-garbage" :climatis-packages :clim3-sprawl)
  :serial t
  :components
  ((:file "zone-packages")
   (:file "counters")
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
