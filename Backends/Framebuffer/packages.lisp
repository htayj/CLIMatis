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
   #:handle-button-press
   #:handle-button-release
   #:handle-scroll
   #:handle-key-press
   #:handle-key-release
   #:handle-resize
   #:handle-focus-in
   #:handle-focus-out
   #:decode-modifiers
   #:handle-close-request
   #:lost-p
   #:call-posted-function
   #:wait-for-event
   #:attended-p
   #:close-port
   #:render-zone))
