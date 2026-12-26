(cl:in-package #:asdf-user)

(defsystem "clim3-outline"
  :serial t
  :components
  ((:file "packages")
   (:file "file")
   (:file "glyf")
   (:file "variation")
   (:file "cff")
   (:file "font")))
