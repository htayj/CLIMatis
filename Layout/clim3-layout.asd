(in-package #:common-lisp-user)

(asdf:defsystem "clim3-layout"
  :depends-on ("climatis-packages" "2-3-tree" "clim3-sprawl" "clim3-zone"
	       "clim3-port" "clim3-input" "clim3-update")
  :components
  ((:file "layout-packages" :depends-on ())
   (:file "place" :depends-on ("layout-packages"))
   (:file "layout" :depends-on ("layout-packages" "place"))
   (:file "table" :depends-on ("layout"))
   (:file "flow" :depends-on ("table"))
   (:file "trees" :depends-on ("layout"))
   (:file "scrolling" :depends-on ("layout"))
   (:file "scaled" :depends-on ("layout" "scrolling"))
   (:file "scrollbar" :depends-on ("layout" "scrolling"))
   (:file "window" :depends-on ("layout"))
   (:file "layer" :depends-on ("window" "scrolling"))))
