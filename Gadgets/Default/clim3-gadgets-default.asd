(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-gadgets-default"
  :depends-on ("clim3-gadgets"
	       "clim3-color"
	       "clim3-text-style")
  :components
  ((:file "packages")
   (:file "theme" :depends-on ("packages"))
   (:file "scrollbar" :depends-on ("packages" "theme"))
   (:file "slider" :depends-on ("packages" "scrollbar"))
   (:file "indicators" :depends-on ("packages"))
   (:file "profiles" :depends-on ("theme" "scrollbar" "slider" "indicators"))
   (:file "changes" :depends-on ("theme" "scrollbar" "slider" "indicators"))))

