(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Where a dialog is.
;;;
;;; A dialog that is not modal leaves the rest of the application alone.
;;; What the user clicks on can still answer a request, one of a field or one
;;; outside of the dialog, and the latter ends the dialog.

;;; A zone for the layout of an application.  It shows a dialog while there is
;;; one with this zone as its place, and nothing otherwise.
(defclass clim3:dialog-place (clim3:wrap)
  (;; The zones of the dialogs that are here, innermost first.
   (%dialog-zones :initform '() :accessor dialog-zones)))

(defmethod clim3-ext:slot-roles append ((zone clim3:dialog-place))
  '((%dialog-zones :derived)))

;;; An update of a zone around the place leaves the dialog alone.
(defmethod clim3-ext:own-children-p ((zone clim3:dialog-place))
  t)

(defun clim3:dialog-place ()
  (make-instance 'clim3:dialog-place))

(clim3-ext:declare-changes-noted '(clim3:dialog-place))

;;; The dialog is lost when its place is.
(defmethod (setf clim3-ext:parent) :after
    ((new-parent null) (zone clim3:dialog-place))
  (unless (or (null (dialog-zones zone)) (null clim3:*port*))
    (place-lost-questions-later clim3:*port*)))

(defclass dialog-window (clim3:window) ())

;;; To close the window is to cancel the dialog.  The application is not asked,
;;; because it has not opened the window.
(defmethod clim3:window-close-requested :around
    (application (window dialog-window))
  (clim3:close-window application window))

(defclass placed-dialog (question)
  ((%place :initarg :place :reader place)
   (%zone :initarg :zone :reader zone)
   (%title :initarg :title :reader title)
   ;; Functions without parameters.  The first one gives the focus to the
   ;; field that had it last, and the other one does not return.
   (%on-placed :initarg :on-placed :reader on-placed)
   (%on-lost :initarg :on-lost :reader on-lost)
   ;; What is around the zone in a typein, or NIL.
   (%holder :initform nil :accessor holder)
   ;; The window that was opened for the dialog, or NIL.
   (%own-window :initform nil :accessor own-window)))

;;; Return the place to use when the client says PLACE.  A zone that gets no
;;; input is as good as none.
(defun usable-place (place)
  (etypecase place
    ((member :modal :edge)
     place)
    ((eql :window)
     (if (null (input-layer)) place :modal))
    (clim3:dialog-place
     (if (and (in-window-of-p place clim3:*port*)
	      (eq (layer-around place) (input-layer)))
	 place
	 :modal))))

(defgeneric dialog-placed-p (question place))

(defmethod dialog-placed-p (question (place (eql :edge)))
  (let ((typein (typein question)))
    (and (not (null typein))
	 (in-window-of-p typein clim3:*port*))))

(defmethod dialog-placed-p (question (place (eql :window)))
  (connected-window-p (own-window question)))

(defmethod dialog-placed-p (question (place clim3:dialog-place))
  (and (member (zone question) (dialog-zones place) :test #'eq)
       (in-window-of-p place clim3:*port*)))

;;; Show the dialog of QUESTION in PLACE.  Return true if that is possible.
(defgeneric put-dialog (question place))

(defmethod put-dialog (question (place (eql :edge)))
  (let* ((layer (layer question))
	 (window (current-window (application question) layer)))
    (cond ((null window)
	   nil)
	  (t
	   (setf (focused-before question) (clim3:focused-zone window))
	   (setf (holder question) (clim3:wrap (zone question)))
	   (setf (typein question)
		 (show-typein window (holder question) layer))
	   t))))

;;; A window that has been closed is not opened again.
(defmethod put-dialog (question (place (eql :window)))
  (cond ((null (own-window question))
	 (setf (own-window question)
	       (make-instance 'dialog-window
		 :child (zone question) :title (title question) :icon nil))
	 (clim3:open-window (application question) (own-window question))
	 t)
	(t
	 nil)))

(defun show-innermost-dialog (place)
  (setf (clim3:child place) (first (dialog-zones place))))

(defmethod put-dialog (question (place clim3:dialog-place))
  (cond ((member (zone question) (dialog-zones place) :test #'eq)
	 nil)
	(t
	 (setf (focused-before question) (focused-zone-of place))
	 (push (zone question) (dialog-zones place))
	 (show-innermost-dialog place)
	 t)))

(defgeneric remove-dialog (question place))

(defmethod remove-dialog (question (place (eql :edge)))
  (hide-typein question)
  (let ((holder (shiftf (holder question) nil)))
    (unless (null holder)
      (setf (clim3:child holder) nil))))

(defmethod remove-dialog (question (place (eql :window)))
  (let ((window (own-window question)))
    (unless (null window)
      (clim3:close-window (application question) window)
      (setf (clim3:child window) nil))))

(defmethod remove-dialog (question (place clim3:dialog-place))
  (setf (dialog-zones place)
	(remove (zone question) (dialog-zones place) :test #'eq))
  (show-innermost-dialog place))

(defmethod place-if-lost ((question placed-dialog))
  (let ((place (place question)))
    (unless (dialog-placed-p question place)
      (when (eq place :edge)
	(remove-dialog question place))
      (cond ((put-dialog question place)
	     (arrange-typeins)
	     (funcall (on-placed question)))
	    (t
	     (funcall (on-lost question)))))))

;;; Something around the place can go away, and nobody tells the place.
(defmethod misplaced-p ((question placed-dialog))
  (not (dialog-placed-p question (place question))))

;;; Call THUNK while ZONE is in PLACE, which is not :MODAL.  Return what THUNK
;;; returns.
(defun call-with-placed-dialog (thunk place zone title on-placed on-lost)
  (let* ((application (clim3-presentation:current-application))
	 (question (make-instance 'placed-dialog
		     :application application
		     :place place :zone zone :title title
		     :on-placed on-placed :on-lost on-lost))
	 (*questions* (cons question *questions*)))
    (clim3:release-capture clim3:*port*)
    (unwind-protect
	 (progn
	   (place-if-lost question)
	   (funcall thunk))
      (pop *questions*)
      ;; Let ACCEPT-VALUES resume an outer dialog.  Giving its field
      ;; the focus here must not run the parser during an unwind.
      (let ((clim3-ext:*input-context*
	      (unless (typep (clim3-ext:current-request) 'dialog-request)
		clim3-ext:*input-context*)))
	(remove-dialog question place)
	(arrange-typeins)
	(give-focus-back question)))))
