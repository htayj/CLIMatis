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
   ;; closed.
   (%on-close :accessor on-close)))

(defclass typein-pane (clim3:interactor-pane) ())

(defparameter *typein-margin* 4)

(defmethod clim3-gadgets:note-window-closed ((typein typein) port)
  (clim3-ext:post-event port (list :call nil (on-close typein))))

;;; Call THUNK while ZONE is at the bottom of a window of APPLICATION.  If
;;; that window is closed, ZONE goes to another one, and then ON-MOVE is
;;; called.
(defun call-with-typein (application zone thunk &optional (on-move #'list))
  (let ((zone (clim3:border *typein-margin* zone))
	(typein nil))
    (labels ((show ()
	       (let ((window (current-window application)))
		 (unless (null window)
		   (setf typein (clim3-gadgets:show-edge-zone
				 window zone :bottom 'typein))
		   (setf (on-close typein) #'move))))
	     (hide ()
	       (unless (null typein)
		 (clim3-gadgets:hide-edge-zone (shiftf typein nil))))
	     (move ()
	       (unless (null typein)
		 (hide)
		 (show)
		 (funcall on-move))))
      (show)
      (unwind-protect (funcall thunk)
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

(defun call-with-typein-for (application context field-thunk plain-thunk)
  (cond ((typable-p (clim3:input-context-type context))
	 (let ((pane (make-instance 'typein-pane)))
	   (call-with-typein application pane
			     (lambda () (funcall field-thunk pane))
			     (lambda ()
			       (unless (null (session pane))
				 (clim3-ext:focus-in-place
				  (field (session pane))))))))
	((prompt-shown-p application)
	 (funcall plain-thunk))
	(t
	 (call-with-typein application (prompt-zone context) plain-thunk))))
