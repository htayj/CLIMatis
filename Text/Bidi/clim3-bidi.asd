(cl:in-package #:asdf-user)

(defsystem "clim3-bidi"
  :depends-on ("clim3-characters")
  :serial t
  :components
  ((:file "package")
   (:file "explicit")
   (:file "paragraph")
   (:file "line")))
