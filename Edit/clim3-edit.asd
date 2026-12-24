(cl:in-package #:asdf-user)

(defsystem :clim3-edit
  :serial t
  :components
  ((:file "packages")
   (:file "buffer")
   (:file "commands")
   (:file "table")))
