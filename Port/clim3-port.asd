(in-package #:asdf-user)

(defsystem "clim3-port"
  :depends-on ("climatis-packages" "clim3-zone" "clim3-color" "clim3-rendering"
	       "bordeaux-threads" "clim3-runtime")
  :serial t
  :components
  ((:file "port-packages")
   (:file "port")
   (:file "counters")
   (:file "clipping")
   (:file "events")
   (:file "queue")
   (:file "clipboard")
   (:file "paint")))
