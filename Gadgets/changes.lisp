(cl:in-package #:clim3-gadgets)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Which gadgets need not be asked whether they have changed.  See
;;; DECLARE-CHANGES-NOTED.

;;; A zone can look at the theme at any time.

(defvar *theme-version* (clim3-zone::make-counter))

(macrolet ((define-theme-writers (&rest names)
	     `(progn
		,@(loop for name in names
			collect `(defmethod (setf ,name) :after
				     (new-value (theme theme))
				   (declare (ignore new-value))
                                   (clim3-zone::count-up *theme-version*)
                                   (clim3::renditions-changed theme))))))
  (define-theme-writers
    background-color foreground-color highlight-opacity highlight-color
    raise-border-thickness raise-border-opacity
    sink-border-thickness sink-border-opacity
    gadget-text-style gadget-text-color icon-border-thickness
    outline-color outline-thickness focus-color focus-thickness
    disabled-opacity selection-color
    field-color read-only-color prompt-color error-color object-color
    slider-class vscrollbar-class hscrollbar-class check-mark-class radio-mark-class))

(defparameter *theme-readers*
  (list #'background-color #'foreground-color
	#'highlight-opacity #'highlight-color
	#'raise-border-thickness #'raise-border-opacity
	#'sink-border-thickness #'sink-border-opacity
	#'gadget-text-style #'gadget-text-color #'icon-border-thickness
	#'outline-color #'outline-thickness #'focus-color #'focus-thickness
	#'disabled-opacity #'selection-color #'field-color #'read-only-color
	#'prompt-color #'error-color #'object-color))

(defmethod reinitialize-instance :after ((theme theme) &key)
  (clim3-zone::count-up *theme-version*)
  (clim3::renditions-changed theme))

(defmethod update-instance-for-different-class :after
    ((previous theme) current &key)
  (declare (ignore current))
  (clim3-zone::count-up *theme-version*))

(clim3-ext:declare-changes-noted '(theme) :functions *theme-readers*)

;;; A theme need not have a value for everything.
(defun theme-values (theme)
  (loop for reader in *theme-readers*
	collect (handler-case (funcall reader theme)
		  (unbound-slot () nil))))

(defun theme-noted-p (theme)
  (and (apply #'clim3-ext:methods-noted-p theme *theme-readers*)
       (every (lambda (value)
		(or (realp value) (clim3-ext:object-noted-p value)))
	      (theme-values theme))))

;;; What the most recent state of a theme that need not be asked was found
;;; out for: the count of definitions, followed by that state.
(defvar *known-theme* '(nil nil nil))

;;; The text controls are measured with the style of the theme.  One that an
;;; application has made can return a new object each time.
(defun theme-text-measures ()
  (if (not (boundp '*theme*))
      nil
      (let ((style (handler-case (gadget-text-style *theme*)
		     (unbound-slot () nil))))
	(if (null style)
	    nil
            (list (clim3:family style) (clim3:face style) (clim3:size style)
                  (theme-profile *theme*) (metrics *theme*))))))

(pushnew 'theme-text-measures clim3-zone::*measure-functions*)

;;; Return an object that is EQUAL to the previous one if and only if the
;;; theme says the same as before.  A theme that an application has made can
;;; say something else each time, so it is asked for everything.
(defun theme-state ()
  (if (not (boundp '*theme*))
      nil
      (let ((theme *theme*)
	    (definition-count (clim3-ext:definition-count)))
	(destructuring-bind (count known-theme version) *known-theme*
	  (cond ((and (eq theme known-theme)
		      (eql version (clim3-zone::counter-value *theme-version*))
		      (eql count definition-count))
		 (rest *known-theme*))
		((theme-noted-p theme)
		 (setf *known-theme*
		       (list definition-count theme
			     (clim3-zone::counter-value *theme-version*)))
		 (rest *known-theme*))
		(t
		 (loop for value in (theme-values theme)
		       collect (if (typep value 'clim3:ink)
				   (clim3-color:ink-appearance value)
				   value))))))))

(clim3-ext:declare-changes-noted
 '(raise sink outline decorated shadowed labelled-vbox labelled-hbox
   metric-border metric-hframe metric-vframe theme-fill title-strip
   chrome-pair initial-frame menu-title-divider
   gadget-text scrollbar-holder mark-holder button-feedback
   cover backdrop focus-mark button-edges button butcon toggle
   choice item-zone box radio-box check-box list-box option-pane option-label
   menu-bar menu-heading menu-entry menu-panel bar-action
   scroller automatic-scroller filling-viewport
   split hsplit vsplit divider divider-line
   text-control text-field text-editor text-rows
   output-surface output-wash output-strip
   clim3:standard-presentation clim3-presentation::presented-block)
 :variables (list #'theme-state)
 :any-function-p t)

;;; A floating zone at an edge has no anchor, so its place only depends on the
;;; size of the window and on the zones in the same overlay.
(clim3-ext:declare-changes-noted '(overlay) :any-function-p t)

(defmethod clim3-ext:changes-noted-p ((zone overlay))
  (and (call-next-method)
       (every (lambda (floating)
		(member (clim3-layout::side floating) '(:top :bottom)))
	      (clim3:children zone))))

(defmethod clim3-ext:changes-noted-p ((zone outline))
  (and (call-next-method)
       (clim3-ext:object-noted-p (slot-value zone '%color))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The parts of a gadget show its state.  If the application decides about
;;; that state, by means of a method or because the gadget supplies a
;;; command, then the parts must be asked.  The methods for the items of a
;;; choice and for the entries of a menu depend on what they are a part of.

(clim3-ext:declare-changes-noted
 '(button butcon toggle slider)
 :functions (list #'active-p #'actions #'enabled-p #'clim3:action
		  #'on-change #'on-drag
		  #'backdrop-opacity #'highlighted-p #'marked-p #'focused-p))

(clim3-ext:declare-changes-noted
 '(button butcon)
 :functions (list #'pressed-p #'armed-button #'entered-p))

;;; The track is not told when a slider gets another range, so it is one of
;;; the parts that are marked together with the slider.
(defmethod distant-parts ((gadget slider))
  (list (track gadget)))

(clim3-ext:declare-changes-noted '(slider-track))

(clim3-ext:declare-changes-noted
 '(slider)
 :functions (list #'value #'min-value #'max-value #'value-step
		  #'orientation))

(clim3-ext:declare-changes-noted
 '(split divider)
 :functions (list #'active-p #'actions #'enabled-p #'on-change #'on-drag
		  #'value #'backdrop-opacity #'highlighted-p #'marked-p
		  #'focused-p #'orientation))

;;; Whether a divider is dimmed also depends on the split.
(defun decided-by (gadget)
  (if (typep gadget 'divider)
      (remove nil (list gadget (divided-split gadget)))
      (list gadget)))

(defun part-noted-p (part &rest functions)
  (let ((gadget (gadget part)))
    (and (or (eq (clim3-ext:parent part) gadget)
	     (member part (distant-parts gadget) :test #'eq))
	 (every (lambda (gadget)
		  (apply #'clim3-ext:methods-noted-p gadget functions))
		(decided-by gadget)))))

(defmethod clim3-ext:changes-noted-p ((zone cover))
  (and (call-next-method)
       (part-noted-p zone #'active-p #'actions #'enabled-p #'clim3:action
		     #'on-change #'on-drag)
       (every (lambda (action) (null (action-command-name action)))
	      (actions (gadget zone)))))

(defmethod clim3-ext:changes-noted-p ((zone backdrop))
  (and (call-next-method)
       (part-noted-p zone #'backdrop-opacity #'highlighted-p)))

(defmethod clim3-ext:changes-noted-p ((zone slider-track))
  (and (call-next-method)
       (clim3-ext:methods-noted-p (track-slider zone)
				  #'value #'min-value #'max-value #'value-step
				  #'orientation)))

(defmethod clim3-ext:changes-noted-p ((zone focus-mark))
  (and (call-next-method)
       (part-noted-p zone #'marked-p #'focused-p)))

(defmethod clim3-ext:changes-noted-p ((zone button-edges))
  (and (call-next-method)
       (part-noted-p zone #'pressed-p #'armed-button #'entered-p)))

(defun map-over-parts (function gadget)
  (mapc function (distant-parts gadget))
  (when (typep gadget 'clim3-ext:compound-mixin)
    (clim3-ext:map-over-children
     (lambda (child)
       (when (typep child 'part)
	 (funcall function child)))
     gadget)))

;;; Whether a part must be asked depends on the class of the gadget.
(defmethod update-instance-for-different-class :after
    (previous (current gadget) &key)
  (declare (ignore previous))
  (map-over-parts #'clim3-zone::mark-changed current))

(defmethod clim3-ext:note-changed :after ((zone gadget))
  (map-over-parts #'clim3-ext:note-changed zone))

(macrolet ((define-state-writers (&rest specifications)
	     `(progn
		,@(loop for (name class) in specifications
			collect `(defmethod (setf ,name) :after
				     (new-value (gadget ,class))
				   (declare (ignore new-value))
				   (map-over-parts #'clim3-zone::mark-changed
						   gadget))))))
  (define-state-writers
    (enabled-p gadget) (on-change value-gadget) (on-drag value-gadget)
    (highlighted-p highlight-mixin) (focused-p focus-mixin)))

;;; The pointer goes over many buttons without pressing them.
(defun mark-edges (button)
  (map-over-parts (lambda (part)
		    (when (typep part 'button-edges)
		      (clim3-zone::mark-changed part)))
		  button))

(defmethod (setf armed-button) :after (new-value (button release-action))
  (declare (ignore new-value))
  (mark-edges button))

(defmethod (setf entered-p) :after (new-value (button release-action))
  (declare (ignore new-value))
  (unless (null (armed-button button))
    (mark-edges button)))

(defmethod (setf content) :after (new-content (zone decorated))
  (declare (ignore new-content))
  (clim3-zone::mark-changed zone))
