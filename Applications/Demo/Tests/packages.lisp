(cl:in-package #:common-lisp-user)

(defpackage #:clim3-demo-test
  (:use #:common-lisp #:fiveam)
  (:export
   ;; Running scripts.
   #:run-script
   #:current-frame
   #:commands-run
   ;; Finding zones.
   #:click-on
   #:click-action
   #:zone-origin
   #:find-zones-if
   #:find-action-zone
   ;; Pixels.
   #:pixel
   #:count-pixels
   #:color-pixel
   #:write-png
   ;; Tests.
   #:define-standard-tests
   #:main
   #:suite-names))
