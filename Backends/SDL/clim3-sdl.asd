(cl:in-package #:asdf-user)

(defsystem "clim3-sdl"
  :depends-on ("climatis-packages" "clim3-framebuffer" "alexandria" "cffi" "bordeaux-threads")
  :serial t
  :components
  ((:file "packages")
   (:file "keys")
   (:file "library")
   (:file "copy")
   (:file "outputs")
   (:file "wayland")
   (:file "driver")
   (:file "port")))
