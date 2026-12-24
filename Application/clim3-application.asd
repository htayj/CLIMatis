(cl:in-package #:asdf-user)

(defsystem :clim3-application
  :depends-on (:climatis-packages :clim3-port :clim3-layout
	       :clim3-command :bordeaux-threads)
  :serial t
  :components
  ((:file "application-packages")
   (:file "application")
   (:file "run")))
