(cl:in-package #:common-lisp-user)

(defpackage #:clim3
  (:use #:common-lisp)
  (:shadow #:abort)
  (:export
   #:zone #:children #:child #:hpos #:vpos #:depth #:width #:height
   #:zone-p
   #:standard-zone
   #:key #:keyed #:update #:memo-zone #:missing-key
   #:hsprawl #:vsprawl
   #:natural-size #:natural-width #:natural-height
   #:frame #:hframe #:vframe
   #:brick #:hbrick #:vbrick
   #:sponge #:hsponge #:vsponge
   #:hbox #:hbox* #:vbox #:vbox* #:grid
   #:table #:item-list
   #:flow #:flow*
   #:vtree #:htree #:insert-zone #:delete-zone #:zone-count #:zone-index
   #:find-zone #:offset
   #:bboard #:bboard* #:at
   #:scaled #:scale-factor
   #:wrap #:border
   #:window #:title #:icon
   #:hsnug #:vsnug
   #:pile #:pile*
   #:center #:top #:bottom #:left #:right
   #:top-left #:top-right #:bottom-left #:bottom-right
   #:scroll #:vscroll #:hscroll #:following-vscroll
   #:scroll-to #:scroll-by #:scroll-by-units
   #:scroll-into-view #:scroll-step
   #:scrollbar #:vscrollbar #:hscrollbar
   #:color #:make-color #:make-pixel #:red #:green #:blue #:find-color #:name-color
   #:make-hsv-color #:color-hsv
   #:+black+ #:+white+ #:+gray+ #:+red+ #:+green+
   #:+blue+ #:+yellow+ #:+cyan+ #:+magenta+ #:+orange+
   #:pixel #:opacity
   #:ink #:ink-argb #:argb-ink
   #:tile #:hatch
   #:contrasting-colors #:contrasting-dashes
   #:monochrome
   #:opaque
   #:translucent #:lighten #:darken
   #:masked #:opacities
   #:image #:pixels
   #:read-image #:write-image #:image-file-error
   #:zone-pixels
   #:figure #:figure-contains-p
   #:graph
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
   #:make-port #:find-port #:destroy-port #:map-over-ports #:with-port
   #:close-requested
   #:connection-lost
   #:event-loop
   #:call-in-event-loop
   #:connect
   #:disconnect
   #:event #:event-window #:event-timestamp
   #:key-event #:event-keystroke #:event-repeat-p
   #:key-press-event #:key-release-event
   #:text-input-event #:composition-event #:event-text #:event-cursor
   #:accepts-text-p #:text-cursor-area
   #:pointer-event #:event-hpos #:event-vpos
   #:event-modifiers #:event-buttons
   #:motion-event
   #:button-event #:event-button #:event-click-count
   #:button-press-event #:button-release-event
   #:scroll-event #:event-dx #:event-dy
   #:window-event
   #:resize-event #:event-width #:event-height
   #:capture-lost-event
   #:gesture-table #:*gesture-table* #:define-gesture
   #:event-matches-p #:event-gestures
   #:cursor
   #:clipboard #:clipboard-text #:clipboard-refused
   #:timer-event #:event-tag
   #:timer #:schedule #:cancel
   #:process-events
   #:with-critical-section
   #:with-baton #:with-baton-released
   #:give-up-command
   #:focus-in-event #:focus-out-event
   #:focusable #:focus #:focused-zone #:accepts-focus-p
   #:focus-gained #:focus-lost
   #:focus-next #:focus-previous
   #:captured-zone #:release-capture
   #:track-pointer
   #:handle-event
   #:event-position
   #:text-ascent
   #:text-descent
   #:text-positions
   #:text-ink-extents
   #:text-width
   #:text-prefix-length
   #:text-style-ascent
   #:text-style-descent
   #:with-zone
   #:with-area
   #:with-position
   #:with-pixels
   #:paint-pixel
   #:paint-mask
   #:paint-image
   #:paint-text
   #:fill-path #:stroke-path
   #:path #:make-path #:combine-paths
   #:line-path #:polyline-path #:polygon-path #:rectangle-path #:ellipse-path
   #:path-bounds #:path-contains-p
   #:region #:empty-region #:rectangle-region #:path-region
   #:region-union #:region-intersection #:region-difference
   #:region-empty-p #:region-bounds #:region-contains-p
   #:region-hit-test #:region-mask
   #:transformation #:make-transformation
   #:translation #:scaling #:rotation #:fit #:compose #:invert
   #:singular-transformation
   #:transform-point #:transform-path #:transform-region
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
   #:make-text-style
   #:merge-text-styles
   #:text-style-equal
   #:*default-text-style*
   #:decoration #:make-decoration #:decoration-ink #:decoration-thickness
   #:decoration-style
   #:rendition #:make-rendition #:merge-renditions #:find-rendition
   #:define-rendition #:with-rendition #:unknown-rendition #:rendition-cycle
   #:rendition-text-style #:rendition-foreground-ink #:rendition-background-ink
   #:rendition-underline #:rendition-overline #:rendition-strike-through
   #:rendition-outline #:rendition-inverse-video #:rendition-baseline-offset
   #:ordinary-text #:emphasis #:strong-emphasis #:heading #:subheading
   #:fixed-pitch #:command-prompt #:error-message #:warning-message
   #:informational-message #:presentation-highlight #:presentation-selection
   #:gadget-label #:button-label #:menu-item #:menu-heading #:editable-field
   #:read-only-field #:pane-label #:mode-line #:pointer-documentation-label
   #:application-background
   #:family
   #:face
   #:size
   #:paragraph
   #:transcript
   #:clear-transcript
   #:selectable-output #:output-selection-string #:*output-primary-limit*
   #:copy-output-selection #:clear-output-selection
   #:make-text-output-stream
   #:with-text-style
   #:with-text-color
   #:with-output-as-zone
   #:with-output-to-zone
   #:with-output-as-table #:with-table-row #:with-table-cell
   #:with-output-as-item-list #:with-list-item
   #:with-margins
   #:with-filled-output
   #:tab-to
   #:*fill-width*
   #:highlight #:unhighlight
   #:presentation #:gem #:presentation-label
   #:presentation-type #:define-presentation-type
   #:ptype #:ptype-of #:ptypep #:ptype-admits-p #:describe-type
   #:class-type #:universal-type #:empty-type
   #:real-type #:rational-type #:integer-type #:float-type
   #:character-type #:string-type #:path-type
   #:symbol-type #:keyword-type #:null-type #:boolean-type
   #:subset #:satisfying
   #:member-type #:subset-type #:sequence-type
   #:or-type #:and-type #:satisfying-type
   #:command #:command-type #:command-name-type
   #:blank-area #:blank-area-type
   #:low #:high #:choices #:element-type #:types
   #:present #:present-to-string #:unparse #:presentation-content
   #:standard-presentation
   #:with-output-as-presentation
   #:*presentation-highlight-color* #:*presentation-text-color*
   #:accept #:accept-from-string
   #:typed-input #:typed-input-text #:typed-input-parts
   #:history-key #:input-history #:clear-input-history
   #:*input-history-length*
   #:parse #:completions
   #:parse-name #:complete-names #:describe-wrong-name
   #:parse-part
   #:finish-object
   #:form #:form-type #:form-text #:form-text-string #:form-text-objects
   #:read-form-text
   #:describe-expected
   #:common-completion
   #:parse-error* #:parse-error-position #:parse-error-message
   #:expected-type #:expected-types
   #:input-incomplete #:signal-parse-error
   #:input-buffer #:make-input-buffer #:buffer-object #:buffer-position
   #:read-token #:read-text-token #:expect-part
   #:signal-missing-part #:write-token #:peek-element
   #:skip-whitespace #:skip-character
   #:input-context #:input-context-type #:input-context-prompt
   #:with-input-context #:supply
   #:translator #:translator-name #:translator-gesture
   #:translator-priority #:translator-menu-p
   #:define-translator #:find-translator #:remove-translator
   #:applicable-translators #:call-translator
   #:menu-translator #:define-presentation-menu
   #:drag-translator #:define-drag-translator
   #:pointer-documentation #:note-pointer-documentation #:current-prompt
   #:sensitive-p
   #:define-command
   #:command-name
   #:command-table
   #:command-name-in-table-p
   #:command-typable-p
   #:hashed-command-table
   #:list-command-table
   #:make-command-table
   #:map-over-command-names
   #:lookup-keystrokes #:action-keystrokes
   #:command-table-menu
   #:command-label
   #:command-loop
   #:command-loop-iteration
   #:evaluate-form
   #:acquire-action
   #:active-command-p
   #:command-enabled
   #:command-enabled-p
   #:abort
   #:?
   #:application
   #:view
   #:current-view
   #:key-processor
   #:key-processor-key-handler
   #:submit-keystroke
   #:standard-key-processor
   #:unbound-keystrokes
   #:*application*
   #:standard-application
   #:make-application-window
   #:run-application
   #:application-theme #:set-application-theme
   #:map-over-applications #:find-application #:call-in-application
   #:define-application
   #:paned-application #:application-title #:application-status
   #:find-pane #:application-panes #:no-such-pane #:pane-name #:redisplay-pane
   #:current-layout #:application-layouts #:no-such-layout #:layout-name
   #:exit-application
   #:open-window #:close-window #:window-close-requested
   #:handle-command-error
   #:redisplay-application
   #:quit
   #:menu-choose #:with-modal-zone #:notify-user
   #:pointer-documentation-pane
   #:status-pane #:title-pane #:menu-bar-pane #:prompt-pane
   #:command-pane
   #:output-pane
   #:interactor-pane
   #:interactor-stream
   #:typed-field #:typed-field-object
   #:accepting-values #:accept-values #:field #:fields #:field-value
   #:finish-dialog #:cancel-dialog #:dialog-place
   #:field-style #:unsuitable-style
   #:make-picker #:*show-pickers*
   #:no-dialog #:duplicate-field #:dialog-effect-in-body
   #:dialog-does-not-settle
   #:with-typeout
  ))

(defpackage #:clim3-ext
  (:use #:common-lisp)
  (:export
   #:hpos #:vpos
   #:hsprawl #:vsprawl
   #:width #:height
   #:depth
   #:set-clients
   #:scale #:child-scale #:window-scale #:window-scale-changed #:text-dimensions-changed #:*scale* #:with-scale-of
   #:atomic-mixin
   #:compound-mixin
   #:simple-children-mixin
   #:parent-mixin
   #:position-mixin
   #:size-mixin
   #:depth-mixin
   #:sprawls-mixin
   #:client-mixin
   #:update-mixin
   #:event-physical-key #:event-base-key #:event-shifted-key
   #:event-held-modifiers #:event-key-press
   #:note-changed #:declare-changes-noted #:changes-noted-p #:methods-noted-p
   #:child-noted-p #:object-noted-p #:definition-count
   #:*critical-sections* #:*lock-observer* #:in-library-lock
   #:*check-noted-changes-p* #:change-not-noted #:change-not-noted-zone
   #:change-not-noted-aspect
   #:call-update
   #:slot-roles #:same-value-p #:same-contents-p #:stateful-p
   #:described-children #:sibling-groups #:own-children-p
   #:positions-described-p #:places-itself-p
   #:visit-children #:install-children #:take-over
   #:successor #:successor-for #:set-tree-zones
   #:at-most-one-child-mixin
   #:several-children-mixin
   #:list-children-mixin
   #:vector-children-mixin
   #:matrix-children-mixin
   #:check-unconnected
   #:map-over-children
   #:map-over-children-top-to-bottom
   #:map-over-children-bottom-to-top
   #:map-over-children-at-position
   #:attentive-p
   #:find-sensitive-zone
   #:note-sensitive-zone
   #:accepts-press-p #:press-parts #:pressed-part #:press-effect #:same-effect-p
   #:areas-to-read #:*rows-in-view*
   #:preview-event #:offer-unclaimed-key
   #:*pointed-zone*
   #:request-rank
   #:press-gestures #:key-gestures
   #:key-target-p #:key-object #:key-action
   #:first-key-target #:next-key-target
   #:show-hints #:argument-wanted-p
   #:documented-gestures #:*menu-anchor*
   #:reserved-type
   #:register-presentation-type
   #:type-matches-p
   #:call-with-input-context
   #:supply-default
   #:part-request-p #:current-request
   #:wait-for-answer #:await-answer #:note-answer
   #:command-parameters #:parameter-name #:parameter-kind #:parameter-type
   #:parameter-prompt #:parameter-documentation #:parameter-keyword
   #:parameter-default #:complete-command-in-dialog
   #:argument-style #:accept-command
   #:make-field-control
   #:add-translator #:perform-translator
   #:*default-translator-table* #:*check-translators-p*
   #:presentation-menu-entries #:choose-from-presentation-menu
   #:refresh-pointer
   #:layers #:layer #:add-layer #:remove-layer #:add-overlay #:takes-space-p
   #:floating #:float-zone #:sink-zone #:move-floating #:floating-at-p #:fitting-scroll
   #:note-disconnected
   #:capture-pointer #:pointer-position
   #:add-gesture
   #:system-clipboard-text
   #:text-of-contents
   #:destroyed-p
   #:set-cursor
   #:event-queue #:post-event #:next-event
   #:focused-zone #:press-gives-focus-p #:focus-in-place #:show-focus
   #:show-focus-area
   #:window-focused-p #:set-text-input #:cancel-composition
   #:map-over-zones-at-position
   #:root-zone
   #:unit-at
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
   #:ensure-layout-valid
   #:scroll-area-into-view
   #:scroll-mixin
   #:scroll-position #:scroll-limit #:scrollable-p
   #:impose-child-layouts
   #:impose-size
   #:compute-hsprawl
   #:compute-vsprawl
   #:vsprawl-for-width #:compute-vsprawl-for-width
   #:height-depends-on-width-p #:compute-height-depends-on-width-p
   #:client
   #:parent
   #:call-with-zone #:call-with-area #:call-with-position
   #:call-with-pixels #:paints-pixels-p
   #:paint
   #:appearance
   #:covers-p
   #:looks-the-same-anywhere-p
   #:paint-pixel
   #:paint-mask
   #:paint-image
   #:paint-text
   #:paint-rectangle
   #:fill-path
   #:stroke-path
   #:shade-path
   #:path-segments
   #:line-style-components
   #:+miter-limit+
   #:repaint #:update-display #:*window-context* #:pointer-window #:pressed-buttons
   #:standard-key-decoder
   #:standard-button-decoder
   #:*input-context*
   #:register-display-server
   #:text-style-font
   #:baseline
   #:paragraph-lines #:paragraph-index-at #:paragraph-index-position
   #:append-text
   #:append-zone
   #:append-block
   #:append-tab
   #:zone-copy-text #:output-content
   #:end-line
   #:clear-sink
   #:sink-column
   #:sink-start-line-p
   #:sink-defaults
   #:rendition-theme #:current-theme #:theme-rendition #:effective-rendition
   #:refresh-rendition #:rendition-specified-p #:text-rendition
   #:call-with-text-style
   #:call-with-text-color
   #:call-with-output-as-zone
   #:call-with-output-to-zone
   #:call-with-output-as-table #:call-with-table-row #:call-with-table-cell
   #:call-with-output-as-item-list #:call-with-list-item
   #:call-with-output-as-presentation #:presented-line
   #:graph-node
   #:call-with-margins
   #:call-with-filled-output
   #:sink-line-format
   #:make-line-format #:line-format-left #:line-format-right
   #:line-format-wrap #:line-format-width
   #:register-font-family
   #:register-image-reader #:*maximum-image-size* #:image-source #:cause
   #:*command-table* #:*disabled-commands-count-p*
   #:pane-names #:layout-names #:make-pane #:make-layout #:pane-slot
   ))
