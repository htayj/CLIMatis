(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-command"
  :depends-on ("climatis-packages" "clim3-input" "clim3-port"
	       "clim3-command-table" "clim3-presentation")
  :components
  ((:file "parameters" :depends-on ())
   (:file "command" :depends-on ("parameters"))
   (:file "command-type" :depends-on ("command"))
   (:file "evaluate" :depends-on ("command"))
   (:file "key-processor" :depends-on ("command"))))
