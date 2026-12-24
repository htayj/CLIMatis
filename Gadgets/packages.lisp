(cl:in-package #:common-lisp-user)

(defpackage #:clim3-gadgets
  (:use #:common-lisp)
  (:export
   #:theme
   #:*theme*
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
   #:outline #:framed #:shadowed #:labelled
   #:gadget #:enabled-p #:active-p
   #:value-gadget #:value #:value-changed #:value-dragged
   #:on-change #:on-drag
   #:disabled-opacity #:selection-color
   #:slider-class #:check-mark-class #:radio-mark-class
   #:button #:butcon
   #:scroller #:viewport
   #:toggle
   #:choice #:items #:radio-box #:check-box #:list-box
   #:slider
   ;; For the classes of a theme.
   #:draggable-scrollbar #:track #:orientation
   #:slider-parts
   #:selected-p #:selection-mark
   #:text
   #:transient-layer #:call-with-transient-layer #:transient-window
   #:show-transient-zone #:hide-transient-zone
   #:leave-layer #:dismiss
   #:menu-bar #:command-menu #:command-table-items #:keystroke-text
   ))

