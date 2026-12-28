(cl:in-package #:asdf-user)

(defsystem "clim3-update"
  :depends-on ("climatis-packages"
	       "clim3-sprawl" "clim3-zone" "clim3-color" "clim3-rendering"
	       "clim3-port" "clim3-input" "clim3-paint" "alexandria")
  :serial t
  :components
  ((:file "update-packages")
   (:file "values")
   (:file "classes")
   (:file "visit")
   (:file "places")
   (:file "commit")
   (:file "memo")
   (:file "update")))
