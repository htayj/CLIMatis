(cl:in-package #:asdf-user)

(defsystem "clim3-framebuffer"
  :depends-on ("climatis-packages"
	       "clim3-port" "clim3-zone" "clim3-layout" "clim3-graphics"
	       "clim3-paint" "clim3-color" "clim3-input" "clim3-text-style"
	       "clim3-text" "clim3-rendering" "clim3-fonts" "clim3-font-port"
	       "clim3-truetype" "camfer" "alexandria" "bordeaux-threads" "global-vars")
  :serial t
  :components
  ((:file "packages")
   (:file "baton")
   (:file "framebuffer-port")
   (:file "region")
   (:file "sbcl" :if-feature :sbcl)
   (:file "ccl" :if-feature :ccl)
   (:file "array")
   (:file "paint")
   (:file "damage")
   (:file "moves")
   (:file "cover")
   (:file "port")
   (:file "pixels")
   (:file "targets")
   (:file "hints")
   (:file "input")
   (:file "loop")))
