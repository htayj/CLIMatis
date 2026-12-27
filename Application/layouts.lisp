(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class PANED-APPLICATION.
;;;
;;; A paned application has panes and layouts, and both have names.  A pane
;;; is a zone that is made once.  A layout is a hierarchy of zones with a
;;; slot for each pane that it shows.  It is also made once, and one of the
;;; layouts is the current one.  When another one becomes the current one,
;;; the panes are moved from the slots of the old one to the slots of the
;;; new one, so that they keep their state.
;;;
;;; Panes and layouts are made when they are needed for the first time.  The
;;; application keeps them when it exits, and shows them again when it runs
;;; again.

(defclass clim3:paned-application (clim3:standard-application)
  ((%title :initform nil :initarg :title :reader clim3:application-title)
   (%icon :initform nil :initarg :icon :reader icon)
   (%status :initform nil :reader clim3:application-status)
   ;; Weak pointers to the panes that follow the application.
   (%follower-pointers :initform '() :accessor follower-pointers)
   ;; A list of the width and the height that the main window has if nothing
   ;; else is wanted, or NIL if the layout determines that.
   (%size :initform nil :initarg :size :reader size)
   ;; The color behind the layout, or NIL for the one of the theme.
   (%background :initform nil :initarg :background :reader background)
   ;; The name of the layout, or NIL for the first one of the class.
   (%layout-name :initform nil :initarg :layout :accessor layout-name)
   ;; Association lists with the names of what has been made.
   (%panes :initform '() :accessor panes)
   (%layouts :initform '() :accessor layouts)
   ;; The layout that is in the holder, or NIL.
   (%shown-layout :initform nil :accessor shown-layout)
   ;; The parent of the root of that layout, a new one for each run.
   (%holder :initform (clim3:wrap) :accessor holder)))

(define-condition clim3:no-such-pane (error)
  ((%pane-name :initarg :pane-name :reader clim3:pane-name)
   (%application :initarg :application :reader clim3:application))
  (:report (lambda (condition stream)
	     (format stream "The application ~s has no pane with the name ~s."
		     (clim3:application condition)
		     (clim3:pane-name condition)))))

(define-condition clim3:no-such-layout (error)
  ((%layout-name :initarg :layout-name :reader clim3:layout-name)
   (%application :initarg :application :reader clim3:application))
  (:report (lambda (condition stream)
	     (format stream "The application ~s has no layout with the name ~s."
		     (clim3:application condition)
		     (clim3:layout-name condition)))))

;;; A method on each of these functions returns the names of the panes or of
;;; the layouts that its class defines.
(defgeneric clim3-ext:pane-names (application)
  (:method-combination append))

(defmethod clim3-ext:pane-names append ((application clim3:paned-application))
  '())

(defgeneric clim3-ext:layout-names (application)
  (:method-combination append))

(defmethod clim3-ext:layout-names append
    ((application clim3:paned-application))
  '())

;;; Return the names of the panes of APPLICATION, those of its own class
;;; first.
(defun clim3:application-panes (application)
  (remove-duplicates (clim3-ext:pane-names application) :from-end t))

;;; Return the names of the layouts of APPLICATION, those of its own class
;;; first.  If no class defines any, there is one with the name :DEFAULT,
;;; which shows all panes below each other.
(defun clim3:application-layouts (application)
  (or (remove-duplicates (clim3-ext:layout-names application) :from-end t)
      '(:default)))

;;; Return a new zone, which is the pane of APPLICATION with that name.
(defgeneric clim3-ext:make-pane (application pane-name))

(defmethod clim3-ext:make-pane (application pane-name)
  (error 'clim3:no-such-pane :pane-name pane-name :application application))

;;; Return a new zone, which is the root of the layout of APPLICATION with
;;; that name.  A method puts what the function PANE-SLOT returns where a
;;; pane is to be.
(defgeneric clim3-ext:make-layout (application layout-name))

(defmethod clim3-ext:make-layout (application layout-name)
  (error 'clim3:no-such-layout
	 :layout-name layout-name :application application))

(defmethod clim3-ext:make-layout
    ((application clim3:paned-application) (layout-name (eql :default)))
  (clim3:vbox (mapcar #'clim3-ext:pane-slot
		      (clim3:application-panes application))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Making panes and layouts.
;;;
;;; This calls client code, which can transfer control, so nothing is
;;; remembered before it has returned.

;;; The applications that are calling client code that makes a zone.
(defvar *busy-applications* '())

(defun call-client (function application &rest arguments)
  (let ((clim3:*application* application)
	(*busy-applications* (cons application *busy-applications*)))
    (apply function application arguments)))

(defun check-new-root (zone what name)
  (unless (and (clim3:zone-p zone) (null (clim3-ext:parent zone)))
    (error "The ~a ~s must be a zone without a parent, but it is ~s."
	   what name zone)))

(defun make-known-pane (application pane-name)
  (unless (member pane-name (clim3:application-panes application))
    (error 'clim3:no-such-pane
	   :pane-name pane-name :application application))
  (let ((pane (call-client #'clim3-ext:make-pane application pane-name)))
    (check-new-root pane "pane" pane-name)
    pane))

;;; Return the pane of APPLICATION with that name.  It is always the same
;;; zone.
(defun clim3:find-pane (pane-name &optional (application clim3:*application*))
  (let ((known (assoc pane-name (panes application))))
    (if (null known)
	(let ((pane (make-known-pane application pane-name)))
	  (push (cons pane-name pane) (panes application))
	  pane)
	(cdr known))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DISPLAY-PANE.
;;;
;;; What a display pane shows is computed by a function of the application,
;;; which returns a zone or NIL.  See the macro UPDATE for what stays from
;;; one time to the next.  The function is only called for a pane of the
;;; current layout, or of one that is about to become the current one.  Other
;;; panes are only noted as stale.

(defclass display-pane (clim3:wrap)
  ((%display-function :initarg :display-function :reader display-function)
   ;; :COMMAND if the pane is stale after each command, or :EXPLICIT.
   (%redisplay :initarg :redisplay :reader redisplay-time)
   (%stale-p :initform t :accessor stale-p)))

(defmethod clim3-ext:slot-roles append ((zone display-pane))
  '((%display-function :invisible) (%redisplay :invisible)
    (%stale-p :derived)))

;;; An update of a zone around the pane leaves its contents alone.
(defmethod clim3-ext:own-children-p ((zone display-pane))
  t)

(clim3-ext:declare-changes-noted '(display-pane))

;;; An error leaves the pane as it was, and stale.
(defun redisplay (application pane)
  (clim3-ext:call-update
   pane (lambda () (call-client (display-function pane) application)))
  (setf (stale-p pane) nil))

(defun note-commands-executed (application)
  (loop for (nil . pane) in (panes application)
	do (when (and (typep pane 'display-pane)
		      (eq (redisplay-time pane) :command))
	     (setf (stale-p pane) t))))

;;; SLOTS is an association list with the name of a pane for each slot.
(defstruct (layout (:copier nil) (:constructor make-layout (root slots)))
  (root nil :read-only t)
  (slots '() :read-only t))

(defun redisplay-stale-panes (application layout)
  (loop for (pane-name) in (layout-slots layout)
	for pane = (clim3:find-pane pane-name application)
	do (when (and (typep pane 'display-pane) (stale-p pane))
	     (redisplay application pane))))

;;; An association list with the slot for each pane name, while a layout is
;;; being made.
(defvar *slots*)

;;; Return the zone that shows the pane with that name in the layout that is
;;; being made.  There is only one, so it can only have one place.
(defun clim3-ext:pane-slot (pane-name)
  (let ((slot (cdr (assoc pane-name *slots*))))
    (when (null slot)
      (setf slot (clim3:wrap))
      (push (cons pane-name slot) *slots*))
    slot))

(defun check-layout-name (application layout-name)
  (unless (member layout-name (clim3:application-layouts application))
    (error 'clim3:no-such-layout
	   :layout-name layout-name :application application)))

(defun find-layout (application layout-name)
  (check-layout-name application layout-name)
  (let ((known (assoc layout-name (layouts application))))
    (if (null known)
	(let* ((*slots* '())
	       (root (call-client #'clim3-ext:make-layout
				  application layout-name))
	       (slots (remove root *slots*
			      :key (lambda (slot)
				     (nth-value 0 (clim3-ext:root-zone
						   (cdr slot))))
			      :test-not #'eq))
	       (layout (make-layout root slots)))
	  (check-new-root root "layout" layout-name)
	  (loop for (pane-name) in slots
		do (clim3:find-pane pane-name application))
	  (push (cons layout-name layout) (layouts application))
	  layout)
	(cdr known))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The current layout.

(defun slot-of-pane (layout pane-name)
  (if (null layout)
      nil
      (cdr (assoc pane-name (layout-slots layout)))))

;;; Client code can have put a pane into some other zone.
(defun check-panes-movable (application layout)
  (loop for (pane-name) in (layout-slots layout)
	for parent = (clim3-ext:parent (clim3:find-pane pane-name application))
	do (unless (or (null parent)
		       (eq parent (slot-of-pane (shown-layout application)
						pane-name)))
	     (error "The pane ~s of ~s is already somewhere else, in ~s."
		    pane-name application parent))))

;;; Put LAYOUT into HOLDER, and the panes into its slots.  This calls no
;;; client code.
(defun move-panes (application layout holder)
  (let ((old (shown-layout application)))
    (unless (null old)
      (loop for (nil . slot) in (layout-slots old)
	    do (setf (clim3:child slot) nil))
      (setf (clim3:child (holder application)) nil))
    (setf (shown-layout application) layout)
    (setf (holder application) holder)
    (setf (clim3:child holder) (layout-root layout))
    (loop for (pane-name . slot) in (layout-slots layout)
	  do (setf (clim3:child slot) (cdr (assoc pane-name
						  (panes application)))))))

;;; Give up the drag of a zone that is in the shown layout.  Other windows,
;;; also those of other applications, can be on the same port.
(defun end-drag-in-layout (application)
  (let ((port (port application)))
    (when (loop for zone = (clim3:captured-zone port)
		  then (clim3-ext:parent zone)
		while (clim3:zone-p zone)
		  thereis (eq zone (holder application)))
      (clim3:release-capture port))))

;;; Show the layout with that name in HOLDER.  If this fails, nothing has
;;; changed.  A drag is given up while its zone is still there.
(defun show-layout (application layout-name holder)
  (let ((layout (find-layout application layout-name)))
    (check-panes-movable application layout)
    (redisplay-stale-panes application layout)
    (end-drag-in-layout application)
    (check-panes-movable application layout)
    (move-panes application layout holder)
    (setf (layout-name application) layout-name)))

;;; Return the name of the layout that APPLICATION shows, or would show if it
;;; were running.
(defun clim3:current-layout (application)
  (or (layout-name application)
      (first (clim3:application-layouts application))))

(defun showing-p (application)
  (not (or (null (port application)) (null (shown-layout application)))))

;;; Show the layout with the name LAYOUT-NAME.  The focus stays in the same
;;; pane if the layout has that pane.  If APPLICATION is running, only its own
;;; thread can call this function.  A function that makes a pane or a layout
;;; can not call it.
(defun (setf clim3:current-layout) (layout-name application)
  (when (member application *busy-applications*)
    (error "The layout of ~s can not be changed while something that it shows ~
	    is being made."
	   application))
  (check-layout-name application layout-name)
  (cond ((eq layout-name (clim3:current-layout application))
	 nil)
	((showing-p application)
	 (show-layout application layout-name (holder application))
	 (unless (null *questions*)
	   (place-lost-questions-later (port application))))
	(t
	 (setf (layout-name application) layout-name)))
  layout-name)

;;; Bring the pane with that name up to date.  If the current layout does not
;;; show it, that is done when some layout does.  Return the child of the
;;; pane.
(defun clim3:redisplay-pane
    (pane-name &optional (application clim3:*application*))
  (let ((pane (clim3:find-pane pane-name application)))
    (check-type pane display-pane)
    (setf (stale-p pane) t)
    (when (and (showing-p application)
	       (not (null (slot-of-pane (shown-layout application) pane-name))))
      (redisplay application pane))
    (clim3:child pane)))

(defmethod clim3:redisplay-application
    ((application clim3:paned-application))
  (note-commands-executed application)
  (redisplay-stale-panes application (shown-layout application))
  (call-next-method))

(defmethod (setf clim3:application-title)
    (new-title (application clim3:paned-application))
  (check-type new-title (or null string))
  (setf (slot-value application '%title) new-title)
  (let ((window (main-window application)))
    (unless (null window)
      (setf (clim3:title window) new-title)))
  new-title)

;;; The background is behind everything in the layout.
(defun background-zone (application)
  (let ((zone (clim3:opaque
	       (or (background application)
		   (clim3-gadgets:background-color clim3-gadgets:*theme*)))))
    (setf (clim3:depth zone) 100)
    zone))

(defmethod clim3:make-application-window
    ((application clim3:paned-application))
  (let ((holder (clim3:wrap)))
    (note-commands-executed application)
    (show-layout application (clim3:current-layout application) holder)
    (let ((contents (clim3:pile* holder (background-zone application))))
      (clim3:window (if (null (size application))
			contents
			(destructuring-bind (width height) (size application)
			  (clim3:frame 0 width nil 0 height nil contents)))
		    :title (clim3:application-title application)
		    :icon (icon application)))))
