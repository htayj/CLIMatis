(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input contexts.
;;;
;;; An input context is a request for an object of some type.  Requests
;;; are nested: while the command loop waits for an argument, it still
;;; waits for an action.  An object that answers an outer request makes
;;; the inner ones go away.

(defclass clim3:input-context ()
  ((%type :initarg :type :reader clim3:input-context-type)
   ;; A string that says what is asked for, or NIL.
   (%prompt :initform nil :initarg :prompt :reader clim3:input-context-prompt)
   ;; A list of the default, or NIL if there is no default.
   (%default :initform '() :initarg :default :reader default)
   (%tag :initarg :tag :reader tag)))

;;; A list of the requests that can be answered, innermost first.  Bind
;;; this variable to NIL around code that is not part of any of them.
(defvar clim3-ext:*input-context* '())

;;; An association list with the value that *INPUT-CONTEXT* has for each
;;; application around the current one in the same thread.
(defvar *other-requests* '())

;;; Return the requests of APPLICATION, innermost first.
(defun requests-of (application)
  (if (and (boundp 'clim3:*application*)
	   (eq application (symbol-value 'clim3:*application*)))
      clim3-ext:*input-context*
      (cdr (assoc application *other-requests*))))

;;; This function is called when *INPUT-CONTEXT* has been bound.
(defgeneric note-input-context (context))

;;; The tag of the outermost request is :ACCEPT, so that throwing an
;;; object to that tag answers it.  SUPPLY is preferable, because it
;;; finds the request that the object is for.
(defun clim3-ext:call-with-input-context
    (thunk type &key prompt default override)
  (let* ((outer (if override '() clim3-ext:*input-context*))
	 (tag (if (null outer) :accept (list 'request)))
	 (context (make-instance 'clim3:input-context
		    :type (clim3:ptype type) :prompt prompt
		    :default default :tag tag)))
    (block nil
      (multiple-value-bind (object label gesture)
	  (catch tag
	    (return
	      (let ((clim3-ext:*input-context* (cons context outer)))
		(note-input-context context)
		(funcall thunk))))
	(values object (or label (clim3:ptype-of object)) gesture)))))

;;; Evaluate FORMS while an object of type TYPE is asked for.  Return
;;; what the last form returns, or, if such an object is supplied before
;;; that, the object, its label, and the gesture that supplied it, or NIL
;;; if there was no gesture.
;;;
;;; If OVERRIDE is true, then the requests that are already there can
;;; not be answered meanwhile.
(defmacro clim3:with-input-context
    ((type &key prompt override) &body forms)
  `(clim3-ext:call-with-input-context
    (lambda () ,@forms) ,type :prompt ,prompt :override ,override))

(defun supply-to (context object label gesture)
  (throw (tag context) (values object label gesture)))

;;; Return true if CONTEXT asks for a part of the answer to another request
;;; that is there, too.  The user has not been asked for that part alone.
(defgeneric clim3-ext:part-request-p (context))

(defmethod clim3-ext:part-request-p ((context clim3:input-context))
  nil)

;;; Answer the innermost request that OBJECT is good for.  If LABEL is
;;; given, OBJECT counts as a presentation with that label, and
;;; otherwise its class does not matter as long as it is a member of the
;;; type.  In particular, an action must be supplied with the label
;;; COMMAND, so that it is not taken to be an argument.  Return NIL if
;;; there is no such request.
(defun clim3:supply (object &optional label gesture)
  (let* ((label (if (null label) nil (clim3:ptype label)))
	 (context
	   (find-if (lambda (context)
		      (let ((type (clim3:input-context-type context)))
			(if (null label)
			    (clim3:ptypep object type)
			    (clim3-ext:type-matches-p type object label))))
		    clim3-ext:*input-context*)))
    (if (null context)
	nil
	(supply-to context object label gesture))))

;;; Answer the innermost request with its default.  Return NIL if it has
;;; none.
(defun clim3-ext:supply-default ()
  (let ((context (first clim3-ext:*input-context*)))
    (if (or (null context) (null (default context)))
	nil
	(supply-to context (first (default context)) nil nil))))
