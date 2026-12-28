(in-package #:common-lisp-user)

(asdf:defsystem "clim3-color"
  :depends-on ("climatis-packages" "clim3-runtime")
  :components
  ((:file "packages" :depends-on ())
   (:file "ink" :depends-on ("packages"))
   (:file "color" :depends-on ("packages" "ink"))
   (:file "pixel" :depends-on ("packages" "color"))
   (:file "image" :depends-on ("packages" "pixel"))
   (:file "tile" :depends-on ("packages" "image"))
   (:file "contrast" :depends-on ("packages" "image"))
   (:file "names" :depends-on ("packages" "image"))
   (:file "constants" :depends-on ("packages" "names"))))
