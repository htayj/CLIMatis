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

(defclass typein-pane (clim3:interactor-pane)
  ((%application :initform (current-application) :initarg :application
		 :reader application)))

(defmethod clim3-ext:slot-roles append ((zone typein-pane))
  '((%application :derived)))

(defmethod taken-p ((pane typein-pane) application)
  (not (eq (application pane) application)))

(defparameter *typein-margin* 4)

;;; Put ZONE at the bottom of WINDOW, and return the typein.  LAYER is as for
;;; SHOW-EDGE-ZONE.
(defun show-typein (window zone layer)
  (clim3-gadgets:show-edge-zone
   window (clim3:border *typein-margin* zone) :bottom 'typein :layer layer))

;;; Return a new pane in a typein for SESSION, or NIL if there is no window
;;; for it.
(defun open-typein (session)
  (let ((window (current-window (application session) (layer session))))
    (if (null window)
	nil
	(let ((pane (make-instance 'typein-pane
		      :application (application session))))
	  (setf (typein session) (show-typein window (edge-column pane)
					       (layer session)))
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
    (not (eq (first (closer-mop:method-specializers method))
	     (find-class 'clim3:presentation-type)))))

;;; Return true if the user sees the prompt of APPLICATION in WINDOW anyway.
(defun prompt-shown-p (window application)
  (not (null (pane-for-prompt window application))))

(defun prompt-zone (context)
  (clim3:vbrick *prompt-height*
		(line-of-text (or (clim3:input-context-prompt context) ""))))

;;; For something that can only be pointed at, there is no field.
(defclass pointing-question (question)
  ((%context :initarg :context :reader context)
   ;; The window where the user sees the prompt, or NIL.
   (%prompt-window :initform nil :accessor prompt-window)))

;;; There is a line if and only if no pane shows the prompt.  A pane can come
;;; and go while its window stays.
(defun prompt-placed-p (question)
  (let ((window (prompt-window question)))
    (and (connected-window-p window)
	 (eq (null (typein question))
	     (prompt-shown-p window (application question))))))

(defmethod place-if-lost ((question pointing-question))
  (unless (prompt-placed-p question)
    (hide-typein question)
    (when (connected-window-p (prompt-window question))
      (give-focus-back question))
    (setf (focused-before question) nil)
    (let* ((layer (layer question))
	   (window (current-window (application question) layer)))
      (setf (prompt-window question) window)
      (unless (or (null window) (prompt-shown-p window (application question)))
	(setf (typein question)
	      (show-typein window
			   (edge-column (prompt-zone (context question)))
			   layer))))))

;;; Call THUNK while the user sees the prompt of CONTEXT in a window of
;;; APPLICATION.  Return what THUNK returns.
(defun call-with-prompt (application context thunk)
  (let* ((question (make-instance 'pointing-question
		     :application application :context context))
	 (*questions* (cons question *questions*))
	 (clim3-gadgets::*question-window*
	   (lambda () (question-window question))))
    (unwind-protect
	 (progn
	   (place-if-lost question)
	   (arrange-typeins)
	   (funcall thunk))
      (pop *questions*)
      (hide-typein question)
      (arrange-typeins)
      (give-focus-back question))))

;;; The user can have given the focus to something else meanwhile, and another
;;; prompt can have come between this one and the field.
(defun give-focus-back (question)
  (let ((focused (focused-before question)))
    (unless (or (null focused) (not (null (focused-zone-of focused))))
      (focus-field focused))))
