(cl:in-package #:asdf-user)

(defsystem "clim3-inspect"
  :depends-on ("clim3-application" "clim3-framebuffer")
  :serial t
  :components
  ((:file "package")
   (:file "snapshot")
   (:file "click")))
