(cl:in-package #:common-lisp-user)

(defpackage #:clim3-presentation
  (:use #:common-lisp)
  (:export
   #:type-description
   #:current-application
   #:more-tokens-p
   #:default-view
   #:secret-type
   #:display-text
   #:default-text
   #:document-supply
   #:write-abbreviated
   #:state-of-port
   #:panes
   #:pane-limit
   #:*other-requests*
   #:*requests-behind-menu*
   #:requests-of
   #:note-requests
   #:note-display))
