(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which gadgets need not be asked whether they have changed.  See
;;; DECLARE-CHANGES-NOTED.

;;; A zone can look at the theme at any time.

(defvar *theme-version* 0)

(macrolet ((define-theme-writers (&rest names)
	     `(progn
		,@(loop for name in names
			collect `(defmethod (setf ,name) :after
				     (new-value (theme theme))
				   (declare (ignore new-value))
				   (incf *theme-version*))))))
  (define-theme-writers
    background-color foreground-color highlight-opacity highlight-color
    raise-border-thickness raise-border-opacity
    sink-border-thickness sink-border-opacity
    gadget-text-style gadget-text-color icon-border-thickness
    outline-color outline-thickness disabled-opacity selection-color
    field-color read-only-color prompt-color error-color object-color))

(defparameter *theme-readers*
  (list #'background-color #'foreground-color
	#'highlight-opacity #'highlight-color
	#'raise-border-thickness #'raise-border-opacity
	#'sink-border-thickness #'sink-border-opacity
	#'gadget-text-style #'gadget-text-color #'icon-border-thickness
	#'outline-color #'outline-thickness #'disabled-opacity
	#'selection-color #'field-color #'read-only-color #'prompt-color
	#'error-color #'object-color))

;;; A theme with methods of its own can answer something else each time.
(defun theme-state ()
  (cond ((not (boundp '*theme*))
	 nil)
	((apply #'clim3-ext:methods-noted-p *theme* *theme-readers*)
	 (list *theme* *theme-version*))
	(t
	 (list (gensym)))))

(clim3-ext:declare-changes-noted '(theme) :functions *theme-readers*)

(clim3-ext:declare-changes-noted
 '(raise sink outline decorated shadowed labelled-vbox labelled-hbox
   cover backdrop focus-mark button butcon toggle
   clim3:standard-presentation)
 :variables (list #'theme-state))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The parts of a gadget show its state.  If the application decides about
;;; that state, by means of a method or because the gadget supplies a
;;; command, then the parts must be asked.

(clim3-ext:declare-changes-noted
 '(button butcon toggle slider)
 :functions (list #'active-p #'actions #'enabled-p #'clim3:action
		  #'on-change #'on-drag
		  #'backdrop-opacity #'highlighted-p #'marked-p #'focused-p))

(defun part-noted-p (part &rest functions)
  (let ((gadget (gadget part)))
    (and (eq (clim3-ext:parent part) gadget)
	 (apply #'clim3-ext:methods-noted-p gadget functions))))

(defmethod clim3-ext:changes-noted-p ((zone cover))
  (and (call-next-method)
       (part-noted-p zone #'active-p #'actions #'enabled-p #'clim3:action
		     #'on-change #'on-drag)
       (every (lambda (action) (null (action-command-name action)))
	      (actions (gadget zone)))))

(defmethod clim3-ext:changes-noted-p ((zone backdrop))
  (and (call-next-method)
       (part-noted-p zone #'backdrop-opacity #'highlighted-p)))

(defmethod clim3-ext:changes-noted-p ((zone focus-mark))
  (and (call-next-method)
       (part-noted-p zone #'marked-p #'focused-p)))

(defun note-parts-changed (gadget)
  (when (typep gadget 'clim3-ext:compound-mixin)
    (clim3-ext:map-over-children
     (lambda (child)
       (when (typep child 'part)
	 (clim3-ext:note-changed child)))
     gadget)))

(defmethod clim3-ext:note-changed :after ((zone gadget))
  (note-parts-changed zone))

(macrolet ((define-state-writers (&rest specifications)
	     `(progn
		,@(loop for (name class) in specifications
			collect `(defmethod (setf ,name) :after
				     (new-value (gadget ,class))
				   (declare (ignore new-value))
				   (note-parts-changed gadget))))))
  (define-state-writers
    (enabled-p gadget) (on-change value-gadget) (on-drag value-gadget)
    (highlighted-p highlight-mixin) (focused-p focus-mixin)))

(defmethod (setf content) :after (new-content (zone decorated))
  (declare (ignore new-content))
  (clim3-ext:note-changed zone))
