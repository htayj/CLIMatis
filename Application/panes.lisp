(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class LISTED-PANE.
;;;
;;; A zone that is found by means of the port of its window, wherever it is
;;; in that window.  See the function LISTED-PANES.

(defclass listed-pane ()
  (;; The port that has the pane in its list, or NIL.
   (%listing-port :initform nil :accessor listing-port)))

(defmethod clim3-ext:slot-roles append ((zone listed-pane))
  '((%listing-port :derived)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; A pane that shows what the buttons of the pointer would do.
;;;
;;; The pane shows a line of text, which is kept up to date while the pane
;;; is in a window, no matter in which one.  See the function
;;; POINTER-DOCUMENTATION.

(defclass clim3:pointer-documentation-pane (listed-pane clim3:wrap)
  (;; What to show when the buttons do nothing, and nothing is asked for.
   (%default :initform "" :initarg :default :accessor default-text)
   (%shown-text :initform nil :accessor shown-text)))

(defmethod clim3-ext:slot-roles append
    ((zone clim3:pointer-documentation-pane))
  '((%shown-text :derived)))

(defparameter *button-names*
  '((:button-1 . "Left button") (:button-2 . "Middle button")
    (:button-3 . "Right button")))

(defparameter *modifier-names*
  '((:control . "Ctrl+") (:meta . "Alt+") (:super . "Super+")
    (:hyper . "Hyper+") (:shift . "Shift+")))

(defun button-text (event)
  (format nil "~{~a~}~a"
	  (loop for (modifier . name) in *modifier-names*
		when (member modifier (clim3:event-modifiers event))
		  collect name)
	  (let ((button (clim3:event-button event)))
	    (or (cdr (assoc button *button-names*))
		(string-capitalize button)))))

;;; Return the name of the button or of the key for GESTURE.
(defun gesture-text (gesture)
  (let* ((gestures (clim3-ext:documented-gestures))
	 (event (cdr (or (assoc gesture gestures)
			 (assoc gesture (clim3-ext:press-gestures))))))
    (cond ((typep event 'clim3:key-event)
	   (clim3-gadgets:keystroke-text (list (clim3:event-keystroke event))))
	  ((not (null event))
	   (button-text event))
	  ((typep (cdr (first gestures)) 'clim3:key-event)
	   (gesture-text (car (first gestures))))
	  (t
	   "Any button"))))

;;; Return a list of strings for ENTRIES, which is what POINTER-DOCUMENTATION
;;; returns.
(defun entry-texts (entries)
  (if (listp entries)
      (loop for (gesture string) in entries
	    collect (format nil "~a: ~a"
			    (gesture-text gesture)
			    string))
      (list entries)))

;;; Return the text for ENTRIES and for PROMPT, which comes first because the
;;; user has to know what is asked for before looking at anything else.
;;; Return NIL if there is nothing to say.
(defun documentation-text (entries prompt)
  (let ((texts (entry-texts entries)))
    (unless (or (null prompt) (equal entries prompt))
      (push prompt texts))
    (if (null texts)
	nil
	(format nil "~{~a~^.   ~}" texts))))

;;; The space beside the text is as wide as in a menu bar.
(defparameter *pane-margin* 9)

(defun text-line-zone (text)
  (clim3:hbox*
   (clim3:hbrick *pane-margin*)
   (clim3:hscroll (clim3:left text))
   (clim3:hbrick *pane-margin*)))

(defun show-documentation (pane entries prompt)
  (let ((text (or (documentation-text entries prompt) (default-text pane))))
    (unless (equal text (shown-text pane))
      (setf (shown-text pane) text)
      (setf (clim3:child pane)
	    (text-line-zone (clim3-gadgets:text text))))))

(defun show-current-documentation (pane)
  (let ((clim3:*port* (listing-port pane)))
    (if (null clim3:*port*)
	(show-documentation pane '() nil)
	(show-documentation pane (clim3:pointer-documentation)
			    (clim3:current-prompt)))))

(defmethod initialize-instance :after
    ((pane clim3:pointer-documentation-pane) &key)
  (check-type (default-text pane) string)
  (show-current-documentation pane))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The panes of a port.
;;;
;;; A pane gets into the list when it is told that the port is its client.
;;; Nobody tells it when it, or some zone around it, is detached, so that is
;;; found out when the list is used.  The pane is then told again, and takes
;;; the documentation of that time, when it gets back into a window.

(defun in-window-of-p (pane port)
  (eq (clim3-ext:parent (clim3-ext:root-zone pane)) port))

;;; Return the panes that are in the windows of PORT.
(defun listed-panes (port)
  (let ((state (clim3-presentation:state-of-port port))
	 (panes '())
	 (pointers '()))
    (loop for pointer in (clim3-presentation:panes state)
	  for pane = (sb-ext:weak-pointer-value pointer)
	  do (cond ((or (null pane) (not (eq (listing-port pane) port)))
		    nil)
		   ((in-window-of-p pane port)
		    (push pane panes)
		    (push pointer pointers))
		   (t
		    (setf (listing-port pane) nil)
		    (clim3-zone::tell-again pane))))
    (setf (clim3-presentation:panes state) (nreverse pointers))
    (nreverse panes)))

(defun list-pane (pane port)
  (let ((state (clim3-presentation:state-of-port port)))
    (setf (listing-port pane) port)
    (push (sb-ext:make-weak-pointer pane) (clim3-presentation:panes state))
    (when (> (length (clim3-presentation:panes state))
	     (clim3-presentation:pane-limit state))
      (setf (clim3-presentation:pane-limit state)
	    (max 16 (* 2 (length (listed-panes port))))))))

(defmethod (setf clim3-ext:client) :after
    ((new-client clim3:port) (pane listed-pane))
  (cond ((not (in-window-of-p pane new-client))
	 (clim3-zone::tell-again pane))
	((not (eq (listing-port pane) new-client))
	 (list-pane pane new-client))))

(defmethod (setf clim3-ext:client) :after
    ((new-client clim3:port) (pane clim3:pointer-documentation-pane))
  (show-current-documentation pane))

(defun documentation-panes (port)
  (remove-if-not (lambda (pane)
		   (typep pane 'clim3:pointer-documentation-pane))
		 (listed-panes port)))

;;; Return a pane that shows the documentation.  DEFAULT is a string that is
;;; shown when there is none.
(defun clim3:pointer-documentation-pane (&key (default ""))
  (make-instance 'clim3:pointer-documentation-pane :default default))

(defmethod clim3:note-pointer-documentation :after (application view entries)
  (declare (ignore application view))
  (loop for pane in (documentation-panes clim3:*port*)
	do (show-documentation pane entries (clim3:current-prompt))))

;;; An update leaves the text alone, because it follows the pointer.
(defmethod clim3-ext:own-children-p ((zone clim3:pointer-documentation-pane))
  t)

(defmethod clim3-ext:take-over
    ((old clim3:pointer-documentation-pane) new)
  (declare (ignore new))
  (show-current-documentation old))
