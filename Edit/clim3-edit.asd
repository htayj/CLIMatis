(cl:in-package #:asdf-user)

(defsystem "clim3-edit"
  :depends-on ("clim3-characters")
  :serial t
  :components
  ((:file "packages")
   (:file "buffer")
   (:file "commands")
   (:file "expressions")
   (:file "words")
   (:file "table")))
