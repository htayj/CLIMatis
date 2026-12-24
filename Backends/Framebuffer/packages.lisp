(cl:in-package #:common-lisp-user)

(defpackage #:clim3-framebuffer
  (:use #:common-lisp)
  (:export
   #:framebuffer-port
   #:zone-entries
   #:zone-entry
   #:port
   #:zone
   #:width
   #:height
   #:pixel-array
   #:make-zone-entry
   #:realize-zone-entry
   #:destroy-zone-entry
   #:entry-size
   #:present
   #:find-zone-entry
   #:update-entry
   #:update-entries
   #:handle-pointer-position
   #:handle-pointer-leave
   #:refresh-pointer
   #:handle-close-request
   #:call-posted-function
   #:render-zone))
