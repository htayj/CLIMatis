(cl:in-package #:asdf-user)

(defsystem "clim3-gadgets"
  :depends-on ("alexandria"
	       "clim3-zone"
	       "clim3-input"
	       "clim3-port"
	       "clim3-update"
	       "clim3-presentation"
	       "clim3-command"
	       "clim3-layout"
	       "clim3-text"
	       "clim3-characters"
	       "clim3-edit"
	       "clim3-graphics")
  :serial t
  :components
  ((:file "packages")
   (:file "theme")
   (:file "gadgets")
   (:file "raise-sink")
   (:file "protocol")
   (:file "action")
   (:file "button")
   (:file "butcon")
   (:file "text")
   (:file "borders")
   (:file "bars")
   (:file "scroller")
   (:file "slider")
   (:file "split")
   (:file "choice")
   (:file "list")
   (:file "transient")
   (:file "menu")
   (:file "translator-menu")
   (:file "option")
   (:file "menu-bar")
   (:file "edit-line")
   (:file "text-control")
   (:file "text-field")
   (:file "text-editor")
   (:file "output-selection")
   (:file "output-keys")
   (:file "output-edits")
   (:file "output-pointer")
   (:file "update")
   (:file "changes")))
