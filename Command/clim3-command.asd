(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-command"
  :depends-on ("climatis-packages" "clim3-input" "clim3-port"
	       "clim3-presentation")
  :components
  ((:file "command-packages" :depends-on ())
   (:file "command-table" :depends-on ("command-packages"))
   (:file "parameters" :depends-on ("command-packages"))
   (:file "command" :depends-on ("command-packages" "command-table"
				 "parameters"))
   (:file "command-type" :depends-on ("command-packages" "command"))
   (:file "evaluate" :depends-on ("command-packages" "command"))
   (:file "key-processor" :depends-on ("command-packages" "command"))))
