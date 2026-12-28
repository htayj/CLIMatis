(cl:in-package #:asdf-user)

(defsystem "clim3-browser"
  :depends-on ("climatis" "closer-mop")
  :serial t
  :components
  ((:file "packages")
   (:file "browser")))
