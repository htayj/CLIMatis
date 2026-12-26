(in-package #:common-lisp-user)

(asdf:defsystem "clim3-clx-framebuffer"
  :depends-on ("climatis-packages" "clim3-framebuffer" "clx")
  :serial t
  :components
  ((:file "clx-framebuffer-packages")
   (:file "clx-framebuffer")))
