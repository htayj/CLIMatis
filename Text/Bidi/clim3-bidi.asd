(cl:in-package #:asdf-user)

(defsystem "clim3-bidi"
  :serial t
  :components
  ((:file "package")
   (:file "explicit")
   (:file "paragraph")
   (:file "line")))
