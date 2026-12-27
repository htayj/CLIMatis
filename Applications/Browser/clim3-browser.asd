(cl:in-package #:asdf-user)

(defsystem "clim3-browser"
  :depends-on ("climatis" "sb-introspect")
  :serial t
  :components
  ((:file "packages")
   (:file "browser")))
