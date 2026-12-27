(cl:in-package #:clim3-application)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class POSSIBILITIES.
;;;
;;; All names that can be typed at the caret, in a typeout beside the pane,
;;; and above them the help if the user has asked for it.
;;; The list follows what the user does to the text, and nothing else.  A key
;;; is not delayed by it, because the list is only changed when the display
;;; has been updated for the key.

(defclass possibilities ()
  ((%session :initarg :session :reader session)
   (%flow :initform (clim3:flow '() :hspacing 8 :vspacing 2)
	  :reader flow)
   (%help-wrap :initform (clim3:wrap) :reader help-wrap)
   (%help-p :initarg :help-p :accessor help-p)
   ;; The lines of the help that are shown.
   (%help-lines :initform '() :accessor help-lines)
   (%typeout :initform nil :accessor typeout)
   ;; What is to be shown, and an element (CANDIDATE . ZONE) for each name that
   ;; is shown.
   (%candidates :initarg :candidates :accessor candidates)
   (%shown :initform '() :accessor shown)
   ;; The timer for the next change of the list, or NIL.
   (%timer :initform nil :accessor timer)))

(defclass possibility (clim3:standard-presentation)
  ((%candidate :initarg :candidate :reader candidate)
   (%possibilities :initarg :possibilities :reader possibilities)))

(defmethod clim3-ext:slot-roles append ((zone possibility))
  '((%candidate :derived) (%possibilities :derived)))

(defmethod being-asked-p ((asker session))
  (current-session-p asker))

(defun list-shown-p (possibilities)
  (and (not (null possibilities)) (shown-p (typeout possibilities))))

(defun possible-now (session)
  (multiple-value-bind (elements indices caret) (contents (field session))
    (declare (ignore indices))
    (clim3-presentation::candidates-at
     (clim3-presentation::read-contents (request-type session) elements)
     caret)))

;;; The names can change while the list stays as it is.
(defun still-possible-p (possibility)
  (member (candidate possibility)
	  (possible-now (session (possibilities possibility)))
	  :test #'same-candidate-p))

(defun chosen-p (possibility event)
  (and (eq possibility clim3-ext:*pointed-zone*)
       (clim3:event-matches-p event :select)
       (being-asked-p (session (possibilities possibility)))))

(defmethod clim3:sensitive-p ((zone possibility))
  (or (being-asked-p (session (possibilities zone)))
      (call-next-method)))

(defmethod clim3-ext:request-rank ((zone possibility) gestures)
  (declare (ignore gestures))
  (or (call-next-method)
      (if (being-asked-p (session (possibilities zone))) 0 nil)))

(defmethod clim3-ext:accepts-press-p ((zone possibility) event)
  (or (chosen-p zone event)
      (call-next-method)))

(defmethod clim3:handle-event
    ((zone possibility) (event clim3:button-press-event))
  (cond ((and (chosen-p zone event) (not (still-possible-p zone)))
	 (show-status
	  (pane (session (possibilities zone)))
	  (list :error
		(format nil "~a can not be chosen any more."
			(clim3-presentation::candidate-name
			 (candidate zone)))))
	 t)
	(t
	 (call-next-method))))

(defun possibility (candidate possibilities)
  (make-instance 'possibility
    :candidate candidate
    :possibilities possibilities
    :gem (clim3-presentation::candidate-object candidate)
    :type (shown-type candidate)
    :content (clim3:border 3 (clim3-gadgets:text
			      (clim3-presentation::candidate-name
			       candidate)))))

;;; A name that stays keeps its zone.
(defun show-names (possibilities)
  (let ((before (make-hash-table :test #'equal)))
    (loop for entry in (shown possibilities)
	  do (push entry (gethash (clim3-presentation::candidate-name
				   (car entry))
				  before)))
    (flet ((entry (candidate)
	     (let* ((name (clim3-presentation::candidate-name candidate))
		    (known (find candidate (gethash name before)
				 :key #'car :test #'same-candidate-p)))
	       (cond ((null known)
		      (cons candidate (possibility candidate possibilities)))
		     (t
		      (setf (gethash name before)
			    (remove known (gethash name before) :test #'eq))
		      known)))))
      (setf (shown possibilities) (mapcar #'entry (candidates possibilities)))
      (setf (clim3:children (flow possibilities))
	    (if (and (null (shown possibilities)) (not (help-p possibilities)))
		(list (clim3-gadgets:text "There are no names to choose from."))
		(mapcar #'cdr (shown possibilities)))))))

(defun help-line (line)
  (clim3:paragraph line
		   :style (clim3-gadgets:gadget-text-style
			   clim3-gadgets:*theme*)
		   :color (clim3-gadgets:gadget-text-color
			   clim3-gadgets:*theme*)))

(defun show-help (possibilities)
  (let ((lines (if (help-p possibilities)
		   (help-for (session possibilities))
		   '())))
    (unless (equal lines (shiftf (help-lines possibilities) lines))
      (setf (clim3:child (help-wrap possibilities))
	    (clim3:vbox (mapcar #'help-line lines))))))

(defun show-contents-of-list (possibilities)
  (show-help possibilities)
  (show-names possibilities))

(defun hide-possibilities (session)
  (let ((possibilities (shiftf (possibilities session) nil)))
    (unless (null possibilities)
      (unless (null (timer possibilities))
	(clim3:cancel (timer possibilities)))
      (hide-typeout (typeout possibilities)))))

(defun show-possibilities (session &optional help-p)
  (let ((window (clim3-ext:root-zone (pane session)))
	(possibilities (make-instance 'possibilities
			 :session session
			 :help-p help-p
			 :candidates (possible-now session))))
    (hide-possibilities session)
    (loop for typeout in (shown-typeouts clim3:*port*)
	  do (when (eq (clim3-ext:root-zone typeout) window)
	       (hide-typeout typeout)))
    (show-contents-of-list possibilities)
    (setf (typeout possibilities)
	  (show-typeout window :below (clim3:vbox* (help-wrap possibilities)
						   (flow possibilities))
			       :anchor (pane session)
			       :asker session))
    (setf (possibilities session) possibilities)))

(defun toggle-possibilities (session)
  (cond ((null (pane session)) nil)
	((list-shown-p (possibilities session)) (hide-possibilities session))
	(t (show-possibilities session))))

;;; The help is added to a list that is there already.
(defun toggle-help (session)
  (let ((possibilities (possibilities session)))
    (cond ((null (pane session)) nil)
	  ((not (list-shown-p possibilities)) (show-possibilities session t))
	  ((help-p possibilities) (hide-possibilities session))
	  (t
	   (setf (help-p possibilities) t)
	   (show-contents-of-list possibilities)))))

(defun follow-possibilities (session candidates)
  (let ((possibilities (possibilities session)))
    (when (list-shown-p possibilities)
      (setf (candidates possibilities) candidates)
      (when (null (timer possibilities))
	(setf (timer possibilities)
	      (clim3:schedule possibilities 0 :port (port session)))))))

(defmethod clim3:handle-event
    ((possibilities possibilities) (event clim3:timer-event))
  (setf (timer possibilities) nil)
  (when (list-shown-p possibilities)
    (show-contents-of-list possibilities)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; What the last line of a pane shows for the names that have no room in it.
;;; A click on it shows all of them.  A dialog has such a line as well, but no
;;; list, so there it is only a text.

(defclass more-names (clim3:standard-presentation)
  ()
  (:default-initargs :type t))

(defun more-names (pane count)
  (let ((text (clim3:border 3 (clim3-gadgets:text
			       (format nil "and ~d more" count)))))
    (if (typep pane 'clim3:interactor-pane)
	(make-instance 'more-names :gem pane :content text)
	text)))

(defun asking-session (zone)
  (let ((session (session (clim3:gem zone))))
    (if (being-asked-p session) session nil)))

(defmethod clim3:sensitive-p ((zone more-names))
  (not (null (asking-session zone))))

(defmethod clim3-ext:request-rank ((zone more-names) gestures)
  (declare (ignore gestures))
  (if (null (asking-session zone)) nil 0))

(defmethod clim3-ext:accepts-press-p ((zone more-names) event)
  (and (eq zone clim3-ext:*pointed-zone*)
       (clim3:event-matches-p event :select)
       (not (null (asking-session zone)))))

(defmethod clim3:handle-event
    ((zone more-names) (event clim3:button-press-event))
  (when (clim3-ext:accepts-press-p zone event)
    (toggle-possibilities (asking-session zone))
    t))
