(cl:in-package #:common-lisp-user)

(defpackage #:clim3
  (:use #:common-lisp)
  (:shadow #:abort)
  (:export
   #:zone #:children #:child #:hpos #:vpos #:depth #:width #:height
   #:zone-p
   #:standard-zone
   #:hsprawl #:vsprawl
   #:natural-size
   #:frame #:hframe #:vframe
   #:brick #:hbrick #:vbrick
   #:sponge #:hsponge #:vsponge
   #:hbox #:hbox* #:vbox #:vbox* #:grid
   #:vtree #:htree #:insert-zone #:delete-zone #:zone-count
   #:find-zone #:offset
   #:bboard #:bboard*
   #:wrap #:border
   #:pile #:pile*
   #:center #:top #:bottom #:left #:right
   #:top-left #:top-right #:bottom-left #:bottom-right
   #:scroll #:vscroll #:hscroll
   #:scrollbar #:vscrollbar #:hscrollbar
   #:color #:make-color #:make-pixel #:red #:green #:blue #:find-color #:name-color
   #:make-hsv-color #:color-hsv
   #:+black+ #:+white+ #:+gray+ #:+red+ #:+green+
   #:+blue+ #:+yellow+ #:+cyan+ #:+magenta+ #:+orange+
   #:pixel #:opacity
   #:ink #:ink-argb #:argb-ink
   #:monochrome
   #:opaque
   #:translucent #:lighten #:darken
   #:masked #:opacities
   #:image #:pixels
   #:figure #:figure-contains-p
   #:line #:polyline #:polygon #:rectangle #:ellipse #:circle #:arrow
   #:connect #:disconnect
   #:event-loop
   #:input
   #:visit
   #:enter
   #:leave
   #:clickable #:attention #:at-ease
   #:action
   #:inside-p
   #:motion
   #:handler
   #:port
   #:make-port
   #:close-requested
   #:event-loop
   #:connect
   #:disconnect
   #:text-ascent
   #:text-descent
   #:text-width
   #:text-prefix-length
   #:text-style-ascent
   #:text-style-descent
   #:with-zone
   #:with-area
   #:with-position
   #:paint-pixel
   #:paint-mask
   #:paint-image
   #:paint-text
   #:fill-path #:stroke-path
   #:path #:make-path #:combine-paths
   #:line-path #:polyline-path #:polygon-path #:rectangle-path #:ellipse-path
   #:path-bounds #:path-contains-p
   #:transformation #:make-transformation
   #:translation #:scaling #:rotation #:fit #:compose #:invert
   #:singular-transformation
   #:transform-point #:transform-path
   #:line-style #:thickness #:dashes #:dash-phase #:joint #:cap
   #:paint-rectangle
   #:paint-opaque
   #:paint-translucent
   #:paint-trapezoids
   #:paint-polygons
   #:paint-paths
   #:*port*
   #:standard-key-decoder
   #:standard-button-decoder
   #:key-handler
   #:*key-handler*
   #:handle-key-press
   #:handle-key-release
   #:null-key-handler
   #:*null-key-handler*
   #:read-keystroke
   #:read-keystroke-key-handler
   #:button-handler
   #:*button-handler*
   #:handle-button-press
   #:handle-button-release
   #:button-press
   #:button-release
   #:null-button-handler
   #:*null-button-handler*
   #:text-style
   #:foundry
   #:family
   #:face
   #:size
   #:highlight #:unhighlight
   #:presentation #:gem
   #:ptypep
   #:zone-button-handler
   #:define-command
   #:command-name
   #:command-table
   #:command-name-in-table-p
   #:hashed-command-table
   #:list-command-table
   #:command-loop
   #:command-loop-iteration
   #:acquire-action
   #:active-command-p
   #:abort
   #:?
   #:application
   #:view
   #:current-view
   #:key-processor
   #:key-processor-key-handler
   #:submit-keystroke
   #:*application*
  ))

(defpackage #:clim3-ext
  (:use #:common-lisp)
  (:export
   #:hpos #:vpos
   #:hsprawl #:vsprawl
   #:width #:height
   #:depth
   #:set-clients
   #:atomic-mixin
   #:compound-mixin
   #:simple-children-mixin
   #:parent-mixin
   #:position-mixin
   #:size-mixin
   #:depth-mixin
   #:sprawls-mixin
   #:client-mixin
   #:at-most-one-child-mixin
   #:several-children-mixin
   #:list-children-mixin
   #:vector-children-mixin
   #:matrix-children-mixin
   #:map-over-children
   #:map-over-children-top-to-bottom
   #:map-over-children-bottom-to-top
   #:notify-child-position-changed
   #:notify-child-depth-changed
   #:notify-child-hsprawl-changed
   #:notify-child-vsprawl-changed
   #:changing-child-hsprawl-changes-hsprawl-mixin
   #:changing-child-hsprawl-changes-nothing-mixin
   #:changing-child-vsprawl-changes-vsprawl-mixin
   #:changing-child-vsprawl-changes-nothing-mixin
   #:changing-children-changes-hsprawl-mixin
   #:changing-children-changes-vsprawl-mixin
   #:changing-children-changes-both-sprawls-mixin
   #:changing-children-changes-nothing-mixin
   #:changing-child-position-not-allowed-mixin
   #:changing-child-position-changes-nothing-mixin
   #:changing-child-position-changes-hsprawl-mixin
   #:changing-child-position-changes-vsprawl-mixin
   #:changing-child-position-changes-both-sprawls-mixin
   #:horizontally-very-elastic-mixin
   #:vertically-very-elastic-mixin
   #:child-depth-insignificant-mixin
   #:child-depth-significant-mixin
   #:ensure-hsprawl-valid
   #:ensure-vsprawl-valid
   #:ensure-child-layouts-valid
   #:impose-child-layouts
   #:impose-size
   #:compute-hsprawl
   #:compute-vsprawl
   #:client
   #:parent
   #:call-with-zone #:call-with-area #:call-with-position
   #:paint
   #:appearance
   #:paint-pixel
   #:paint-mask
   #:paint-image
   #:paint-text
   #:paint-rectangle
   #:fill-path
   #:stroke-path
   #:path-segments
   #:line-style-components
   #:+miter-limit+
   #:repaint
   #:standard-key-decoder
   #:standard-button-decoder
   #:*input-context*
   #:register-display-server
   #:*command-table*
   ))
