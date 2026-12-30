(cl:in-package #:clim3-presentation)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Input contexts.
;;;
;;; An input context is a request for an object of some type.  Requests
;;; are nested: while the command loop waits for an argument, it still
;;; waits for an action.  An object that answers an outer request makes
;;; the inner ones go away.  The requests for the parts of an outer answer
;;; are not there meanwhile, because the user does not see that answer.

(defclass clim3:input-context ()
  ((%type :initarg :type :reader clim3:input-context-type)
   ;; A string that says what is asked for, or NIL.
   (%prompt :initform nil :initarg :prompt :reader clim3:input-context-prompt)
   ;; A list of the default, or NIL if there is no default.
   (%default :initform '() :initarg :default :reader default)
   ;; As for ACCEPT.
   (%history :initform t :initarg :history :reader history)
   (%tag :initarg :tag :reader tag)))

;;; A list of the requests that can be answered, innermost first.  Bind
;;; this variable to NIL around code that is not part of any of them.
(defvar clim3-ext:*input-context* '())

;;; A zone can offer choices for a particular field instead of answering
;;; any of the requests of the application.
(defgeneric requests-for-zone (zone))

(defmethod requests-for-zone (zone)
  (declare (ignore zone))
  clim3-ext:*input-context*)

(defvar *supply-source* nil)

;;; Remember where a callback can supply objects before it changes the
;;; zone hierarchy.  The requests at that destination can still change.
(defgeneric supply-source (zone))

(defmethod supply-source (zone)
  zone)

;;; An association list with the value that *INPUT-CONTEXT* has for each
;;; application around the current one in the same thread.
(defvar *other-requests* '())

;;; What *INPUT-CONTEXT* was when a menu was opened, as long as that is open.
;;; None of these requests can be answered now, but the user must still see
;;; what the menu is for.
(defvar *requests-behind-menu* '())

;;; Return the requests of APPLICATION that the user is to see, innermost
;;; first.
(defun requests-of (application)
  (if (and (boundp 'clim3:*application*)
	   (eq application (symbol-value 'clim3:*application*)))
      (or clim3-ext:*input-context* *requests-behind-menu*)
      (cdr (assoc application *other-requests*))))

;;; This function is called when *INPUT-CONTEXT* has been bound.
(defgeneric note-input-context (context))

;;; The tag of the outermost request is :ACCEPT, so that throwing an
;;; object to that tag answers it.  SUPPLY is preferable, because it
;;; finds the request that the object is for.
(defun requests-for-inner-one ()
  (remove-if #'clim3-ext:part-request-p clim3-ext:*input-context*))

;;; A suspended request can belong to a field that no longer has the
;;; focus.  On a non-local exit only restore the destinations, silently.
(defgeneric resume-input-context (context returned-p))

(defmethod resume-input-context (context returned-p)
  (declare (ignore context returned-p)))

(defun clim3-ext:call-with-input-context
    (thunk type &key prompt default override (history t))
  (let* ((outer (if override '() (requests-for-inner-one)))
	 (tag (if (null outer) :accept (list 'request)))
	 (context (make-instance 'clim3:input-context
		    :type (clim3:ptype type) :prompt prompt
		    :default default :history history :tag tag)))
    (let ((previous (clim3-ext:current-request))
	  (returned-p nil))
      (unwind-protect
	   (multiple-value-prog1
	       (block nil
		 (multiple-value-bind (object label gesture)
		     (catch tag
		       (return
			 (let ((*supply-source* nil)
			       (clim3-ext:*input-context* (cons context outer)))
			   (note-input-context context)
			   (funcall thunk))))
		   (values object (or label (clim3:ptype-of object)) gesture)))
	     (setf returned-p t))
	(when previous
	  (resume-input-context previous returned-p))))))

;;; This function is called in the dynamic extent of the innermost request
;;; when there is nothing to do but to wait for its answer.  A method can
;;; give the user other means to answer it than the event loop does.  If
;;; INCOMPLETE-COMMAND-P is true, then arguments can be missing in an action.
(defgeneric clim3-ext:wait-for-answer
    (application context &key incomplete-command-p))

(defmethod clim3-ext:wait-for-answer
    (application context &key incomplete-command-p)
  (declare (ignore application context incomplete-command-p))
  (clim3:event-loop clim3:*port*))

(defun clim3-ext:await-answer (&rest options)
  (apply #'clim3-ext:wait-for-answer
	 (current-application)
	 (first clim3-ext:*input-context*)
	 options))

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

;;; This function returns only if something else is asked for after that,
;;; and then it returns true.
(defgeneric supply-to (context object label gesture))

(defmethod supply-to ((context clim3:input-context) object label gesture)
  (throw (tag context) (values object label gesture)))

;;; Return true if CONTEXT asks for a part of the answer to another request
;;; that is there, too.  The user has not been asked for that part alone.
(defgeneric clim3-ext:part-request-p (context))

(defmethod clim3-ext:part-request-p ((context clim3:input-context))
  nil)

;;; Return the innermost request that is not for a part, or NIL.
(defun clim3-ext:current-request ()
  (find-if-not #'clim3-ext:part-request-p clim3-ext:*input-context*))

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
		    (requests-for-zone *supply-source*))))
    (if (null context)
	nil
	(supply-to context object label gesture))))

;;; Answer the innermost request with its default.  Return NIL if it has
;;; none.
(defun clim3-ext:supply-default ()
  (let ((context (clim3-ext:current-request)))
    (if (or (null context) (null (default context)))
	nil
	(supply-to context (first (default context)) nil nil))))

(defmethod clim3-ext:argument-wanted-p :around ()
  (let ((context (clim3-ext:current-request)))
    (and (not (null context))
	 (not (typep (clim3:input-context-type context)
		     'clim3:command-type)))))
