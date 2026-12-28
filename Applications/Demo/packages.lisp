(cl:in-package #:common-lisp-user)

(defpackage #:clim3-demo
  (:use #:common-lisp)
  (:import-from #:clim3 #:quit)
  (:export
   ;; The registry of demos.
   #:demo
   #:title
   #:group
   #:commands
   #:keystrokes
   #:make-zone
   #:page-width
   #:page-height
   #:keystroke-action
   #:action-useful-p
   #:start-activity
   #:stop-activity
   #:*demos*
   #:define-demo
   ;; The application.
   #:current-demo
   #:start
   #:back
   #:quit
   #:show-message
   #:show-state
   #:*catch-errors*
   ;; Widgets.
   #:label
   #:heading
   #:panel
   #:command-button
   #:toolbar
   ;; Threads that produce something.
   #:start-producer
   #:stop-producer
   ;; Rows of which the last one remains visible.
   #:follow-scroll
   #:rows-of
   #:contents-of
   #:selectable-rows
   #:following-p
   #:unseen-count
   #:scroll-down
   #:bottom-position
   #:*clock*
   #:append-row
   #:remove-oldest-row
   #:remove-all-rows
   #:follow-zone
   #:follower
   #:view-lines
   #:view-pages
   #:view-oldest
   #:view-sideways
   #:jump-to-bottom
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

(defpackage #:clim3-demo-panes
  (:use #:common-lisp #:clim3-demo)
  (:export #:panes))

(defpackage #:clim3-demo-scrolling
  (:use #:common-lisp #:clim3-demo)
  (:export #:scrolling))

(defpackage #:clim3-demo-colors
  (:use #:common-lisp #:clim3-demo)
  (:export #:colors))

(defpackage #:clim3-demo-shapes
  (:use #:common-lisp #:clim3-demo)
  (:export #:shapes))

(defpackage #:clim3-demo-chart
  (:use #:common-lisp #:clim3-demo)
  (:export #:chart))

(defpackage #:clim3-demo-images
  (:use #:common-lisp #:clim3-demo)
  (:export #:images))

(defpackage #:clim3-demo-text
  (:use #:common-lisp #:clim3-demo)
  (:export #:text))

(defpackage #:clim3-demo-scaling
  (:use #:common-lisp #:clim3-demo)
  (:export #:scaling))

(defpackage #:clim3-demo-transcript
  (:use #:common-lisp #:clim3-demo)
  (:export #:transcript))

(defpackage #:clim3-demo-events
  (:use #:common-lisp #:clim3-demo)
  (:export #:events))

(defpackage #:clim3-demo-gadgets
  (:use #:common-lisp #:clim3-demo)
  (:export #:gadgets))

(defpackage #:clim3-demo-fields
  (:use #:common-lisp #:clim3-demo)
  (:export #:fields))

(defpackage #:clim3-demo-presentations
  (:use #:common-lisp #:clim3-demo)
  (:export #:presentations))

(defpackage #:clim3-demo-typed-input
  (:use #:common-lisp #:clim3-demo)
  (:export
   #:typed-input
   ;; For the demo Booking.
   #:member-of-staff #:calendar-day #:day-number #:shown-people
   #:shown-days))

(defpackage #:clim3-demo-booking
  (:use #:common-lisp #:clim3-demo)
  (:import-from #:clim3-demo-typed-input
   #:member-of-staff #:calendar-day #:day-number #:shown-people
   #:shown-days)
  (:export #:booking))

(defpackage #:clim3-demo-typeout
  (:use #:common-lisp #:clim3-demo)
  (:export #:typeout))

(defpackage #:clim3-demo-dialogs
  (:use #:common-lisp #:clim3-demo)
  (:export #:dialogs))

(defpackage #:clim3-demo-menus
  (:use #:common-lisp #:clim3-demo)
  (:export #:menus))

(defpackage #:clim3-demo-calculator
  (:use #:common-lisp #:clim3-demo)
  (:export #:calculator))

(defpackage #:clim3-demo-fifteen
  (:use #:common-lisp #:clim3-demo)
  (:export #:fifteen))

(defpackage #:clim3-demo-pegs
  (:use #:common-lisp #:clim3-demo)
  (:export #:pegs))

(defpackage #:clim3-demo-stream
  (:use #:common-lisp #:clim3-demo)
  (:shadow #:stream)
  (:export #:stream))

(defpackage #:clim3-demo-chat
  (:use #:common-lisp #:clim3-demo)
  (:export #:chat))
