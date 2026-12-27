(cl:in-package #:asdf-user)

(defsystem "clim3-presentation"
  :depends-on ("climatis-packages" "clim3-command-table"
	       "clim3-zone" "clim3-port" "clim3-input" "clim3-layout" "clim3-update"
	       "clim3-color" "clim3-graphics" "clim3-text-style" "clim3-text")
  :serial t
  :components
  ((:file "presentation-packages")
   (:file "ptype")
   (:file "standard-types")
   (:file "parse")
   (:file "syntax")
   (:file "form")
   (:file "context")
   (:file "translator")
   (:file "presentation")
   (:file "pointer-documentation")
   (:file "presentation-menu")
   (:file "drag")
   (:file "present")
   (:file "stream")
   (:file "accept")
   (:file "typing")))
