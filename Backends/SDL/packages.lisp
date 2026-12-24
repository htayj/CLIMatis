(cl:in-package #:common-lisp-user)

(defpackage #:clim3-sdl
  (:use #:common-lisp)
  (:export
   #:sdl-port
   #:process-events
   #:sdl-error
   #:driver-unresponsive
   #:make-mailbox
   #:mailbox-push
   #:mailbox-pop
   #:mailbox-count
   #:decode-key
   #:decode-button
   #:modifier-names
   #:read-window-pixels
   #:inject-event
   #:resize-window
   #:driver-statistics))
