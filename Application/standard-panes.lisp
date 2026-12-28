(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Panes that follow their application.
;;;
;;; A following pane shows something that its application knows.  It is told
;;; when that can have changed, whether or not it is in a window.  The
;;; application has weak pointers to the panes.

(defclass following-pane (clim3:wrap)
  ((%application :initform clim3:*application* :reader application-of)
   ;; What the pane shows, or this unbound slot.
   (%shown :accessor shown)))

(defmethod clim3-ext:slot-roles append ((zone following-pane))
  '((%application :derived) (%shown :derived)))

;;; Return everything that determines what PANE is to show, which includes
;;; what an update can change in PANE.  Nothing is done if that is the same as
;;; before according to SAME-CONTENTS-P.
(defgeneric pane-contents (pane))

(defgeneric same-contents-p (pane old new))

(defmethod same-contents-p (pane old new)
  (declare (ignore pane))
  (equal old new))

(defgeneric make-contents-zone (pane contents))

(defun follow (pane)
  (let ((contents (pane-contents pane)))
    (unless (and (slot-boundp pane '%shown)
		 (same-contents-p pane (shown pane) contents))
      (setf (clim3:child pane) (make-contents-zone pane contents))
      (setf (shown pane) contents))))

(defun followers (application)
  (loop for pointer in (follower-pointers application)
	for pane = (trivial-garbage:weak-pointer-value pointer)
	unless (null pane)
	  collect pane))

(defun have-followers-look (application)
  (mapc #'follow (followers application)))

(defmethod initialize-instance :after ((pane following-pane) &key)
  (let ((application (application-of pane)))
    (check-type application clim3:paned-application)
    (follow pane)
    (setf (follower-pointers application)
	  (mapcar #'trivial-garbage:make-weak-pointer
		  (cons pane (followers application))))))

;;; An update leaves the contents alone.
(defmethod clim3-ext:own-children-p ((zone following-pane))
  t)

(defmethod clim3-ext:take-over ((old following-pane) new)
  (declare (ignore new))
  (follow old))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The status and the title.

(defclass status-pane (following-pane)
  ((%default :initarg :default :reader default-text)))

(defmethod pane-contents ((pane status-pane))
  (or (clim3:application-status (application-of pane)) (default-text pane)))

(defmethod make-contents-zone ((pane status-pane) contents)
  (text-line-zone (clim3-gadgets:text contents)))

;;; Return a pane that shows the status of the application, or DEFAULT if
;;; that is NIL.
(defun clim3:status-pane (&key (default ""))
  (check-type default string)
  (make-instance 'status-pane :default default))

(defmethod (setf clim3:application-status)
    (new-status (application clim3:paned-application))
  (check-type new-status (or null string))
  (setf (slot-value application '%status) new-status)
  (have-followers-look application)
  new-status)

(defclass title-pane (following-pane)
  ((%style :initarg :style :reader style)))

(defmethod pane-contents ((pane title-pane))
  (list (or (clim3:application-title (application-of pane)) "")
	(style pane)))

(defmethod make-contents-zone ((pane title-pane) contents)
  (destructuring-bind (title style) contents
    (text-line-zone
     (clim3-text:text title
		      (or style
			  (clim3-gadgets:gadget-text-style
			   clim3-gadgets:*theme*))
		      (clim3-gadgets:gadget-text-color
		       clim3-gadgets:*theme*)))))

;;; Return a pane that shows the title of the application.  STYLE is a text
;;; style, or NIL for the one of the theme.
(defun clim3:title-pane (&key style)
  (make-instance 'title-pane :style style))

(defmethod (setf clim3:application-title) :after
    (new-title (application clim3:paned-application))
  (declare (ignore new-title))
  (have-followers-look application))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The menu bar.

(defclass menu-bar-pane (following-pane)
  ((%enabled-p :initarg :enabled-p :reader enabled-p)))

(defmethod pane-contents ((pane menu-bar-pane))
  (list (clim3:command-table (clim3:current-view (application-of pane)))
	(enabled-p pane)))

;;; A command table is never modified.
(defmethod same-contents-p ((pane menu-bar-pane) old new)
  (every #'eq old new))

(defmethod make-contents-zone ((pane menu-bar-pane) contents)
  (destructuring-bind (command-table enabled-p) contents
    (clim3-gadgets:menu-bar command-table :enabled-p enabled-p)))

;;; Return a pane with the menu bar for the command table of the current
;;; view, whichever that is.
(defun clim3:menu-bar-pane (&key (enabled-p t))
  (make-instance 'menu-bar-pane :enabled-p enabled-p))

(defmethod (setf clim3:current-view) :after
    (new-view (application clim3:paned-application))
  (declare (ignore new-view))
  (have-followers-look application))

(clim3-ext:declare-changes-noted '(status-pane title-pane menu-bar-pane))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Typed commands and their output.
;;;
;;; Other applications can run on the same port.  Even a question that
;;; comes by way of CALL-IN-APPLICATION belongs in its own application.

(defclass application-pane ()
  ((%application :initform clim3:*application* :reader application-of)))

(defmethod clim3-ext:slot-roles append ((zone application-pane))
  '((%application :derived)))

(defmethod taken-p ((pane application-pane) application)
  (not (eq (application-of pane) application)))

(defclass command-pane (application-pane clim3:interactor-pane) ())

;;; When a command pane is available, the pointer in another application
;;; must not lead a question into an interactor there.  Within our own
;;; windows the pointer still decides, as it does without a command pane.
(defun prefer-local-interactors (application panes)
  (if (some (lambda (pane) (typep pane 'command-pane)) panes)
      (loop for pane in panes
	    when (or (typep pane 'command-pane)
		     (member (clim3-ext:root-zone pane) (windows application)))
	      collect pane)
      panes))

;;; An interactor for this application alone, with the focus at first.
(defun clim3:command-pane
    (&key (prompt "Command") (columns *default-columns*) (focused-p t)
       transcript-lines grow-transcript-p (transcript-limit 2000))
  (check-type clim3:*application* clim3:paned-application)
  (make-interactor-pane 'command-pane prompt columns focused-p
			transcript-lines grow-transcript-p transcript-limit))

(defclass output-pane (application-pane listed-pane clim3:frame)
  ((%transcript :initarg :transcript :reader transcript)
   (%transcript-stream :initarg :stream :reader transcript-stream)))

(defmethod clim3-ext:slot-roles append ((zone output-pane))
  '((%transcript :derived) (%transcript-stream :derived)))

;;; An update leaves the transcript and the position in it alone.
(defmethod clim3-ext:own-children-p ((zone output-pane))
  t)

(defmethod clim3-ext:take-over ((old output-pane) new)
  (clim3-text::change-transcript-limit (transcript old)
				       (clim3-text::limit (transcript new))))

;;; LINES is the natural height, not a maximum.
(defun clim3:output-pane (&key (lines 12) (limit 2000))
  (check-type clim3:*application* clim3:paned-application)
  (check-type lines (integer 1))
  (let ((transcript (make-pane-transcript limit)))
    (make-instance 'output-pane
      :transcript transcript
      :stream (clim3:make-text-output-stream transcript)
      :hsprawl (clim3-sprawl:sprawl 0 400 nil)
      :vsprawl (clim3-sprawl:sprawl 0 (* lines *transcript-line-height*) nil)
      :children (transcript-area (make-transcript-scroller transcript)))))

;;; The first pane listed that is still in a window of APPLICATION.
(defun output-pane-stream (application)
  (unless (null clim3:*port*)
    (loop for pane in (reverse (listed-panes clim3:*port*))
	  when (and (typep pane 'output-pane)
		    (not (taken-p pane application))
		    (member (clim3-ext:root-zone pane) (windows application)))
	    return (transcript-stream pane))))

;;; Only the output goes here.  NOTE-ANSWER still uses the interactor.
(defmethod clim3:interactor-stream ((application clim3:paned-application))
  (or (output-pane-stream application) (call-next-method)))

(clim3-ext:declare-changes-noted '(command-pane output-pane) :any-function-p t)
