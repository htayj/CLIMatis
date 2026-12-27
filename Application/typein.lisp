(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class TYPEIN.
;;;
;;; An application without an INTERACTOR-PANE has no place for what ACCEPT
;;; asks for.  A typein is such a place, at the bottom edge of the window,
;;; for as long as the request is there.  The command loop does not get one,
;;; because it always asks for something.

(defclass typein (clim3-gadgets:transient-zone)
  (;; A function without parameters that is called when the window has been
   ;; closed, or NIL.  See also PLACE-LOST-SESSIONS.
   (%on-close :initform nil :accessor on-close)))

(defclass typein-pane (clim3:interactor-pane) ())

(defparameter *typein-margin* 4)

(defmethod clim3-gadgets:note-window-closed ((typein typein) port)
  (unless (null (on-close typein))
    (clim3-ext:post-event port (list :call nil (on-close typein)))))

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

;;; Call THUNK while a zone that MAKE-ZONE returns is at the bottom of a
;;; window of APPLICATION.  If that window is closed, there is one in another
;;; window.
(defun call-with-typein (application make-zone thunk)
  (let ((typein nil)
	(layer (input-layer)))
    (labels ((show ()
	       (let ((window (current-window application layer)))
		 (unless (null window)
		   (setf typein (show-typein window (funcall make-zone) layer))
		   (setf (on-close typein) #'move))))
	     (hide ()
	       (unless (null typein)
		 (clim3-gadgets:hide-edge-zone (shiftf typein nil))))
	     (move ()
	       (unless (null typein)
		 (hide)
		 (show))))
      (unwind-protect
	   (progn
	     (show)
	     (funcall thunk))
	(hide)))))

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

;;; Return true if the user sees the prompt anyway.
(defun prompt-shown-p (application)
  (let ((window (current-window application)))
    (loop for pane in (documentation-panes clim3:*port*)
	    thereis (eq (clim3-ext:root-zone pane) window))))

;;; For something that can only be pointed at, there is no field.
(defun prompt-zone (context)
  (clim3:vbrick *prompt-height*
		(line-of-text (or (clim3:input-context-prompt context) ""))))

(defun call-with-prompt (application context thunk)
  (if (prompt-shown-p application)
      (funcall thunk)
      (call-with-typein application (lambda () (prompt-zone context)) thunk)))
