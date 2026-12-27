(in-package #:common-lisp-user)

(asdf:defsystem "clim3-input"
  :depends-on ("climatis-packages" "clim3-zone" "clim3-port")
  :components
  ((:file "input-packages" :depends-on ())
   (:file "input" :depends-on ("input-packages"))
   (:file "path" :depends-on ("input-packages" "input"))
   (:file "cursor" :depends-on ("input-packages"))
   (:file "gestures" :depends-on ("input-packages"))
   (:file "focus" :depends-on ("input-packages" "gestures"))
   (:file "tracking" :depends-on ("input-packages"))
   (:file "sensitivity" :depends-on ("input-packages" "input"))
   (:file "targets" :depends-on ("input-packages" "gestures"))))

