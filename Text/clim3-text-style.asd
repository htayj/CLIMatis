(cl:in-package #:asdf-user)

(defsystem "clim3-text-style"
  :depends-on ("climatis-packages" "clim3-runtime")
  :serial t
  :components
  ((:file "text-style-packages")
   (:file "text-style")))
