(cl:in-package #:clim3-gadgets)

(defclass theme ()
  ((%background-color
    :initarg :background-color
    :accessor background-color)
   (%foreground-color
    :initarg :foreground-color
    :accessor foreground-color)
   (%highlight-opacity
    :initarg :highlight-opacity
    :accessor highlight-opacity)
   (%highlight-color
    :initarg :highlight-color
    :accessor highlight-color)
   (%raise-border-thickness
    :initarg :raise-border-thickness
    :accessor raise-border-thickness)
   (%raise-border-opacity
    :initarg :raise-border-opacity
    :accessor raise-border-opacity)
   (%sink-border-thickness
    :initarg :sink-border-thickness
    :accessor sink-border-thickness)
   (%sink-border-opacity
    :initarg :sink-border-opacity
    :accessor sink-border-opacity)
   (%gadget-text-style
    :initarg :gadget-text-style
    :accessor gadget-text-style)
   (%gadget-text-color
    :initarg :gadget-text-color
    :accessor gadget-text-color)
   (%icon-border-thickness
    :initarg :icon-border-thickness
    :accessor icon-border-thickness)
   (%outline-color
    :initarg :outline-color
    :accessor outline-color)
   (%outline-thickness
    :initarg :outline-thickness
    :accessor outline-thickness)
   ;; The band along the edges of the gadget that has the focus.
   (%focus-color
    :initarg :focus-color
    :accessor focus-color)
   (%focus-thickness
    :initarg :focus-thickness
    :accessor focus-thickness)
   (%vscrollbar-class
    :initarg :vscrollbar-class
    :accessor vscrollbar-class)
   (%hscrollbar-class
    :initarg :hscrollbar-class
    :accessor hscrollbar-class)
   (%slider-class
    :initarg :slider-class
    :accessor slider-class)
   ;; The marks of a check box and of a radio box.
   (%check-mark-class
    :initarg :check-mark-class
    :accessor check-mark-class)
   (%radio-mark-class
    :initarg :radio-mark-class
    :accessor radio-mark-class)
   ;; How much of a gadget that is not active is covered with the
   ;; background color.
   (%disabled-opacity
    :initarg :disabled-opacity
    :accessor disabled-opacity)
   (%selection-color
    :initarg :selection-color
    :accessor selection-color)
   ;; What is behind the text that the user can edit.
   (%field-color
    :initarg :field-color
    :accessor field-color)
   ;; The same for text that the user can only read and copy.
   (%read-only-color
    :initarg :read-only-color
    :accessor read-only-color)
   (%prompt-color
    :initarg :prompt-color
    :accessor prompt-color)
   ;; This color marks something that the user has to correct.
   (%error-color
    :initarg :error-color
    :accessor error-color)
   ;; The background of a part of a text that stands for an object.
   (%object-color
    :initarg :object-color
    :accessor object-color)))

(defvar *theme*)

(defmacro with-theme ((theme) &body body)
  "WITH-THEME is for the whole run of an application.
Bind *THEME* to the value of THEME while evaluating BODY.  For example:
  (clim3-gadgets:with-theme (dark)
    (clim3:run-application (make-instance 'editor)))
RUN-APPLICATION carries the theme into a new process as well.  Binding it
just around BUTTON would choose the base color but not the color and
opacity of the highlight, which the button gets later."
  `(let ((*theme* ,theme))
     ,@body))

