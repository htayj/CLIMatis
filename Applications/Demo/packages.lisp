(cl:in-package #:common-lisp-user)

(defpackage #:clim3-demo
  (:use #:common-lisp)
  (:export
   ;; The registry of demos.
   #:demo
   #:title
   #:group
   #:commands
   #:keystrokes
   #:make-zone
   #:keystroke-action
   #:*demos*
   #:define-demo
   ;; The application.
   #:current-demo
   #:start
   #:back
   #:quit
   #:show-message
   #:*catch-errors*
   ;; Widgets.
   #:label
   #:heading
   #:panel
   #:command-button
   #:toolbar
   #:hsnug
   #:vsnug
   #:*ink*
   #:*paper*
   #:*accent*
   #:*label-style*
   #:*heading-style*))

(defpackage #:clim3-demo-boxes
  (:use #:common-lisp #:clim3-demo)
  (:export #:boxes))

(defpackage #:clim3-demo-table
  (:use #:common-lisp #:clim3-demo)
  (:export #:table))

(defpackage #:clim3-demo-scrolling
  (:use #:common-lisp #:clim3-demo)
  (:export #:scrolling))

(defpackage #:clim3-demo-colors
  (:use #:common-lisp #:clim3-demo)
  (:export #:colors))

(defpackage #:clim3-demo-shapes
  (:use #:common-lisp #:clim3-demo)
  (:export #:shapes))

(defpackage #:clim3-demo-images
  (:use #:common-lisp #:clim3-demo)
  (:export #:images))

(defpackage #:clim3-demo-text
  (:use #:common-lisp #:clim3-demo)
  (:export #:text))

(defpackage #:clim3-demo-transcript
  (:use #:common-lisp #:clim3-demo)
  (:export #:transcript))

(defpackage #:clim3-demo-events
  (:use #:common-lisp #:clim3-demo)
  (:export #:events))

(defpackage #:clim3-demo-calculator
  (:use #:common-lisp #:clim3-demo)
  (:export #:calculator))

(defpackage #:clim3-demo-fifteen
  (:use #:common-lisp #:clim3-demo)
  (:export #:fifteen))

(defpackage #:clim3-demo-pegs
  (:use #:common-lisp #:clim3-demo)
  (:export #:pegs))
