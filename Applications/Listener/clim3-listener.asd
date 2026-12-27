(cl:in-package #:asdf-user)

(defsystem "clim3-listener"
  :depends-on ("climatis")
  :serial t
  :components
  ((:file "package")
   (:file "listener")
   (:file "inspector")
   (:file "commands")))
