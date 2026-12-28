(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-command-table"
  :depends-on ("climatis-packages")
  :components
  ((:file "command-packages" :depends-on ())
   (:file "command-table" :depends-on ("command-packages"))))
