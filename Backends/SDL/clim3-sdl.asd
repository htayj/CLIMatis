(cl:in-package #:asdf-user)

;;; Key and button decoding needs neither the SDL library nor a display.
(defsystem "clim3-sdl/keys"
  :depends-on ("climatis-packages" "clim3-port")
  :serial t
  :components ((:file "packages")
               (:file "keys")))

(defsystem "clim3-sdl"
  :depends-on ("climatis-packages" "clim3-framebuffer" "alexandria" "cffi" "bordeaux-threads"
               "clim3-runtime" "clim3-sdl/keys")
  :serial t
  :components
  ((:file "sbcl" :if-feature :sbcl)
   (:file "ccl" :if-feature :ccl)
   (:file "library")
   (:file "copy")
   (:file "outputs")
   (:file "wayland")
   (:file "driver")
   (:file "port")))
