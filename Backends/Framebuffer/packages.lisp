(cl:in-package #:common-lisp-user)

(defpackage #:clim3-framebuffer
  (:use #:common-lisp)
  (:import-from #:clim3-port
		#:*hpos* #:*vpos* #:*hstart* #:*vstart* #:*hend* #:*vend*
		#:*zone-hpos* #:*zone-vpos*
		#:*exact-hstart* #:*exact-vstart* #:*exact-hend* #:*exact-vend*
		#:call-with-clipped-area #:with-entire-array
		#:layout-visible-zones #:lay-out-zone
		#:map-over-children-in-place #:connected-port
		#:edge #:painted-rows #:call-with-pixel-area #:with-root #:covering-units
		#:scale-place #:unit-position #:count-work #:work-counters #:copy-counters
		#:counters-layouts #:counters-nodes-built #:counters-nodes-compared
		#:counters-zones-examined
		#:counters-zones-painted #:counters-masks-painted
		#:counters-pixels-filled
		#:counters-areas-painted-again
		#:counters-pixels-moved #:counters-moves-rejected)
  (:import-from #:clim3-zone
		#:mark #:unmark #:marked-p #:changed-p
		#:+layout-needed+ #:+look-changed+ #:+new-zone+ #:+listed+
		#:has-marks-p #:forget-listed-children #:children-noted-p #:node #:revision
		#:listed-children #:take-listed-children
		#:*moves* #:*moves-count-p* #:*sprawls-set* #:*marks-set*
		#:*attachments* #:make-counter #:counter-value #:count-up
		#:display-environment)
  (:export
   #:framebuffer-port
   #:zone-entries
   #:zone-entry
   #:port
   #:zone
   #:width
   #:height
   #:window-scale
   #:change-window-scale
   #:pixel-array
   #:make-zone-entry
   #:realize-zone-entry
   #:request-window-size
   #:destroy-zone-entry
   #:entry-size
   #:update-entry-attributes
   #:present
   #:present-damage
   #:add-area
   #:area-size
   #:*complete-repaints-p*
   #:*hidden-zones-painted-p*
   #:*pixels-moved-p*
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
   #:handle-text-input
   #:handle-composition
   #:handle-resize
   #:handle-focus-in
   #:handle-focus-out
   #:decode-modifiers
   #:handle-close-request
   #:lost-p
   #:call-posted-function
   #:wait-for-event
   #:event-entry
   #:decode-event
   #:attended-p
   #:close-port
   #:render-zone))
