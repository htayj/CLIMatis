(in-package #:common-lisp-user)

(asdf:defsystem "clim3-graphics"
  :depends-on ("climatis-packages" "clim3-zone" "clim3-color" "clim3-port" "clim3-paint"
	       "clim3-input" "clim3-rendering" "clim3-sprawl" "clim3-update")
  :components
  ((:file "graphics-packages" :depends-on ())
   (:file "graphics" :depends-on ("graphics-packages"))
   (:file "figures" :depends-on ("graphics"))
   (:file "graph" :depends-on ("graphics"))))
