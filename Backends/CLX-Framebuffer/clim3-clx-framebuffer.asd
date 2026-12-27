(in-package #:common-lisp-user)

(asdf:defsystem "clim3-clx-framebuffer"
  :depends-on ("climatis-packages" "clim3-framebuffer" "clx" "sb-posix")
  :serial t
  :components
  ((:file "clx-framebuffer-packages")
   (:file "connection")
   (:file "clx-framebuffer")))
