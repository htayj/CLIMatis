(cl:in-package #:asdf-user)

(defsystem "clim3-application"
  :depends-on ("climatis-packages" "clim3-port" "clim3-layout"
	       "clim3-command" "clim3-presentation" "clim3-input"
	       "clim3-text" "clim3-gadgets" "clim3-gadgets-default"
	       "clim3-update" "bordeaux-threads" (:feature :sbcl "sb-introspect"))
  :serial t
  :components
  ((:file "application-packages")
   (:file "application")
   (:file "registry")
   (:file "run")
   (:file "modal")
   (:file "panes")
   (:file "edge-column")
   (:file "typeout")
   (:file "typed-field")
   (:file "picker")
   (:file "history")
   (:file "interactor")
   (:file "pane-transcript")
   (:file "prompt")
   (:file "sbcl" :if-feature :sbcl)
   (:file "ccl" :if-feature :ccl)
   (:file "help")
   (:file "possibilities")
   (:file "typein")
   (:file "prompt-place")
   (:file "field-style")
   (:file "dialog-place")
   (:file "dialog")
   (:file "command-dialog")
   (:file "layouts")
   (:file "theme")
   (:file "standard-panes")
   (:file "define")
   (:file "changes")))
