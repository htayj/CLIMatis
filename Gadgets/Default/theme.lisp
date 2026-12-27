(cl:in-package #:clim3-gadgets-default)

(defclass theme (clim3-gadgets:theme)
  ()
  (:default-initargs
   :background-color (clim3:make-color 0.7 0.7 0.8)
   :foreground-color (clim3:make-color 0.8 0.8 0.9)
   :highlight-opacity 0.3
   :highlight-color (clim3:make-color 1.0 1.0 1.0)
   :raise-border-thickness 3
   :raise-border-opacity 0.3
   :sink-border-thickness 2
   :sink-border-opacity 0.3
   :gadget-text-style (clim3:make-text-style nil nil nil)
   :gadget-text-color (clim3:make-color 0.0 0.0 0.0)
   :icon-border-thickness 5
   :outline-color (clim3:make-color 0.4 0.4 0.5)
   :outline-thickness 1
   :focus-color (clim3:make-color 0.15 0.42 0.88)
   :focus-thickness 2
   :vscrollbar-class 'vscrollbar
   :hscrollbar-class 'hscrollbar
   :slider-class 'slider
   :check-mark-class 'check-mark
   :radio-mark-class 'radio-mark
   :disabled-opacity 0.6
   :selection-color (clim3:make-color 0.45 0.6 0.95)
   :field-color (clim3:make-color 1.0 1.0 1.0)
   :read-only-color (clim3:make-color 0.93 0.93 0.95)
   :prompt-color (clim3:make-color 0.5 0.5 0.55)
   :error-color (clim3:make-color 0.8 0.1 0.1)
   :object-color (clim3:make-color 0.85 0.91 0.98)))

(setf clim3-gadgets:*theme* (make-instance 'theme))

