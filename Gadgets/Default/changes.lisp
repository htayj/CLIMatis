(cl:in-package #:clim3-gadgets-default)

;;; See the file changes.lisp of the system CLIM3-GADGETS.

(clim3-ext:declare-changes-noted
 '(vbar hbar vditch hditch vscrollbar hscrollbar slider)
 :any-function-p t)

(clim3-ext:declare-changes-noted
 '(theme) :functions clim3-gadgets::*theme-readers*)
