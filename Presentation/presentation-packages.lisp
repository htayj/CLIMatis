(cl:in-package #:common-lisp-user)

(defpackage #:clim3-presentation
  (:use #:common-lisp)
  (:export
   #:type-description
   #:parse-name
   #:complete-names
   #:more-tokens-p
   #:default-view
   #:document-supply
   #:write-abbreviated
   #:state-of-port
   #:panes
   #:pane-limit
   #:*other-requests*
   #:requests-of
   #:note-requests
   #:note-display))
