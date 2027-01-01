(cl:in-package #:common-lisp-user)

(defpackage #:clim3-gadgets
  (:use #:common-lisp)
  (:import-from #:clim3 #:selectable-output #:output-selection-string
		#:copy-output-selection #:clear-output-selection)
  (:export
   #:theme #:make-theme #:theme-profile #:theme-metric #:theme-treatment
   #:themed-pane #:surround #:themed-background #:initial-workspace
   #:*theme* #:with-theme
   #:foreground-color #:background-color
   #:highlight-opacity #:highlight-color
   #:raise-border-thickness #:raise-border-opacity
   #:sink-border-thickness #:sink-border-opacity
   #:gadget-text-style #:gadget-text-color
   #:icon-border-thickness
   #:vscrollbar-class #:hscrollbar-class
   #:vscrollbar #:hscrollbar
   #:raise #:sink
   #:outline-color #:outline-thickness
   #:focus-color #:focus-thickness
   #:outline #:framed #:shadowed #:labelled
   #:gadget #:enabled-p #:active-p
   #:value-gadget #:value #:value-changed #:value-dragged
   #:on-change #:on-drag
   #:disabled-opacity #:selection-color
   #:slider-class #:check-mark-class #:radio-mark-class
   #:button #:butcon
   #:scroller #:viewport
   #:toggle
   #:choice #:items #:radio-box #:check-box #:list-box #:option-pane
   #:slider
   #:split #:hsplit #:vsplit #:panes
   #:field-color #:read-only-color #:prompt-color #:error-color
   #:object-color
   #:text-control #:text-field #:text-editor
   #:editable-p #:wrap-p #:prompt #:hidden-p #:wrong-range #:edit-table
   #:replaces-marked-text-p
   #:annotations
   #:on-activate #:activated
   #:selected-text #:selection-range #:caret-index
   #:on-selection-change #:selection-changed
   #:insert-object #:text-elements
   #:*text-field-table* #:*text-editor-table*
   #:next-page #:previous-page
   ;; For the classes of a theme.
   #:draggable-scrollbar #:track #:orientation
   #:slider-parts
   #:selected-p #:selection-mark
   #:text
   #:transient-layer #:call-with-transient-layer #:transient-window
   #:show-transient-zone #:hide-transient-zone #:transient-zone
   #:show-edge-zone #:hide-edge-zone #:note-window-closed
   #:leave-layer #:dismiss
   #:menu-bar #:command-menu #:command-table-items #:keystroke-text
   ))

