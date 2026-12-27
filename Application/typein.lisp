(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPEIN.
;;;
;;; An application without an INTERACTOR-PANE has no place for what ACCEPT
;;; asks for.  A typein is such a place, at the bottom edge of the window,
;;; for as long as the request is there.  The command loop does not get one,
;;; because it always asks for something.

(defclass typein (clim3-gadgets:transient-zone) ())

(defclass typein-pane (clim3:interactor-pane) ())

(defparameter *typein-margin* 4)

;;; Put ZONE at the bottom of WINDOW, and return the typein.  LAYER is as for
;;; SHOW-EDGE-ZONE.
(defun show-typein (window zone layer)
  (clim3-gadgets:show-edge-zone
   window (clim3:border *typein-margin* zone) :bottom 'typein layer))

;;; Return a new pane in a typein for SESSION, or NIL if there is no window
;;; for it.
(defun open-typein (session)
  (let ((window (current-window (application session) (layer session))))
    (if (null window)
	nil
	(let ((pane (make-instance 'typein-pane)))
	  (setf (typein session) (show-typein window pane (layer session)))
	  pane))))

;;; Return true if the text of some member of TYPE can be typed.  The
;;; default method for PARSE finds nothing but objects in the text.
(defun typable-p (type)
  (loop while (typep type '(or clim3:and-type clim3:satisfying-type))
	do (setf type (clim3-presentation::leading-type type)))
  (let ((method (find-if (lambda (method)
			   (null (method-qualifiers method)))
			 (compute-applicable-methods
			  #'clim3:parse (list type nil nil)))))
    (not (eq (first (sb-mop:method-specializers method))
	     (find-class 'clim3:presentation-type)))))

;;; Return true if the user sees the prompt in WINDOW anyway.
(defun prompt-shown-p (window)
  (loop for pane in (documentation-panes clim3:*port*)
	  thereis (eq (clim3-ext:root-zone pane) window)))

(defun prompt-zone (context)
  (clim3:vbrick *prompt-height*
		(line-of-text (or (clim3:input-context-prompt context) ""))))

;;; For something that can only be pointed at, there is no field.  Call THUNK
;;; while the user sees the prompt of CONTEXT in a window of APPLICATION.
;;; Return what THUNK returns.
(defun call-with-prompt (application context thunk)
  (let ((port clim3:*port*)
	(layer (input-layer))
	(window nil)
	(typein nil))
    (labels ((hide ()
	       (unless (null typein)
		 (clim3-gadgets:hide-edge-zone (shiftf typein nil))))
	     (show ()
	       (unless (or (not (eq port clim3:*port*))
			   (connected-window-p window))
		 (hide)
		 (setf window (current-window application layer))
		 (unless (or (null window) (prompt-shown-p window))
		   (setf typein (show-typein window (prompt-zone context)
					     layer))))))
      (let ((*prompt-movers* (cons #'show *prompt-movers*)))
	(unwind-protect
	     (progn
	       (show)
	       (funcall thunk))
	  (hide))))))
