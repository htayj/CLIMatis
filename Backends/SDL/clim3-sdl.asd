(cl:in-package #:asdf-user)

(defsystem :clim3-sdl
  :depends-on (:climatis-packages :clim3-framebuffer :alexandria :cffi :bordeaux-threads)
  :serial t
  :components
  ((:file "packages")
   (:file "mailbox")
   (:file "keys")
   (:file "library")
   (:file "driver")
   (:file "port")))
