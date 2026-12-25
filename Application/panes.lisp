(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A pane that shows what the buttons of the pointer would do.
;;;
;;; The pane shows a line of text, which is kept up to date no matter in
;;; which window the pane is.  See the function POINTER-DOCUMENTATION.

(defclass clim3:pointer-documentation-pane (clim3:wrap)
  (;; What to show when the buttons do nothing, and nothing is asked for.
   (%default :initform "" :initarg :default :reader default-text)
   (%shown-text :initform nil :accessor shown-text)))

(defmethod clim3-ext:slot-roles append
    ((zone clim3:pointer-documentation-pane))
  '((%shown-text :derived)))

;;; All panes that there are.
(defvar *panes*
  (make-hash-table :test #'eq #+sbcl :weakness #+sbcl :key
			      #+sbcl :synchronized #+sbcl t))

(defparameter *button-names*
  '((:button-1 . "Left button") (:button-2 . "Middle button")
    (:button-3 . "Right button")))

(defparameter *modifier-names*
  '((:control . "Ctrl+") (:meta . "Alt+") (:super . "Super+")
    (:hyper . "Hyper+") (:shift . "Shift+")))

;;; Return the name of the button for GESTURE, or NIL if there is none.
(defun gesture-text (gesture)
  (let ((event (cdr (assoc gesture (clim3-ext:press-gestures)))))
    (if (null event)
	nil
	(format nil "~{~a~}~a"
		(loop for (modifier . name) in *modifier-names*
		      when (member modifier (clim3:event-modifiers event))
			collect name)
		(let ((button (clim3:event-button event)))
		  (or (cdr (assoc button *button-names*))
		      (string-capitalize button)))))))

;;; Return the text for ENTRIES, which is what POINTER-DOCUMENTATION
;;; returns, or NIL if there is nothing to say.
(defun documentation-text (entries)
  (if (listp entries)
      (if (null entries)
	  nil
	  (format nil "~{~a~^.   ~}"
		  (loop for (gesture string) in entries
			collect (format nil "~a: ~a"
					(or (gesture-text gesture) "Any button")
					string))))
      entries))

;;; The space beside the text is as wide as in a menu bar.
(defparameter *pane-margin* 9)

(defun show-documentation (pane entries)
  (let ((text (or (documentation-text entries) (default-text pane))))
    (unless (equal text (shown-text pane))
      (setf (shown-text pane) text)
      (setf (clim3:child pane)
	    (clim3:hbox*
	     (clim3:hbrick *pane-margin*)
	     (clim3:hscroll (clim3:left (clim3-gadgets:text text)))
	     (clim3:hbrick *pane-margin*))))))

(defun current-documentation ()
  (if (null clim3:*port*) '() (clim3:pointer-documentation)))

(defmethod initialize-instance :after
    ((pane clim3:pointer-documentation-pane) &key)
  (check-type (default-text pane) string)
  (show-documentation pane (current-documentation))
  (setf (gethash pane *panes*) t))

;;; Return a pane that shows the documentation.  DEFAULT is a string that is
;;; shown when there is none.
(defun clim3:pointer-documentation-pane (&key (default ""))
  (make-instance 'clim3:pointer-documentation-pane :default default))

(defmethod clim3:note-pointer-documentation :after (application view entries)
  (declare (ignore application view))
  (loop for pane in (loop for pane being the hash-keys of *panes*
			  collect pane)
	for port = (clim3-ext:client pane)
	do (when (or (null port) (eq port clim3:*port*))
	     (show-documentation pane entries))))

;;; An update leaves the text alone, because it follows the pointer.
(defmethod clim3-ext:own-children-p ((zone clim3:pointer-documentation-pane))
  t)

(defmethod clim3-ext:take-over
    ((old clim3:pointer-documentation-pane) new)
  (declare (ignore new))
  (show-documentation old (current-documentation)))
