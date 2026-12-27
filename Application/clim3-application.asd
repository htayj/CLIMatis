(cl:in-package #:asdf-user)

(defsystem :clim3-application
  :depends-on (:climatis-packages :clim3-port :clim3-layout
	       :clim3-command :clim3-presentation :clim3-input
	       :clim3-text :clim3-gadgets :clim3-gadgets-default
	       :clim3-update :bordeaux-threads)
  :serial t
  :components
  ((:file "application-packages")
   (:file "application")
   (:file "run")
   (:file "modal")
   (:file "panes")
   (:file "typeout")
   (:file "typed-field")
   (:file "history")
   (:file "interactor")
   (:file "help")
   (:file "possibilities")
   (:file "typein")
   (:file "dialog")
   (:file "changes")))
