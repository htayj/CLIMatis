(cl:in-package #:common-lisp-user)

(asdf:defsystem "clim3-truetype"
  :depends-on ("closer-mop" "bordeaux-threads" "climatis-packages" "zpb-ttf" "clim3-rendering" "clim3-outline")
  :components
  ((:file "packages" :depends-on ())
   (:file "truetype" :depends-on ("packages"))))
