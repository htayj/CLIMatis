(cl:in-package #:asdf-user)

(defsystem "clim3-image-files"
  :depends-on ("climatis-packages" "clim3-color"
	       "cl-jpeg" "flexi-streams" "salza2" "skippy" "zpng")
  :serial t
  :components
  ((:file "packages")
   (:file "read")
   (:file "inflate")
   (:file "png")
   (:file "jpeg")
   (:file "gif")
   (:file "pnm")
   (:file "write")))
