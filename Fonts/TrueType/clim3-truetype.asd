(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-truetype"
  :depends-on ("climatis-packages" "clim3-runtime" "zpb-ttf" "clim3-rendering" "clim3-outline")
  :components
  ((:file "packages" :depends-on ())
   (:file "truetype" :depends-on ("packages"))))
