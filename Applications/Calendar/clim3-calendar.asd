(cl:in-package #:asdf-user)

(defsystem "clim3-calendar"
  :depends-on ("climatis" "clim3-icons")
  :serial t
  :components
  ((:file "calendar-packages")
   (:file "calendar")))
