;;; Names for what the user does with the keys and the buttons.

(cl:in-package #:clim3-input)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Gesture tables.
;;;
;;; A gesture table maps the name of a gesture to a list of
;;; specifications.  An event matches the gesture if it matches any one of
;;; them.  A name that a table does not define is looked up in its
;;; parents.
;;;
;;; A specification is a list.  Its first element is the kind of event,
;;; which is :KEY for the press of a key, :KEY-RELEASE, :BUTTON-PRESS, or
;;; :BUTTON-RELEASE.  The second element is the key, as in a keystroke, or
;;; the name of the button.  The rest are the names of modifiers, in any
;;; order, and for a button possibly :CLICKS followed by a click count.
;;; The modifiers of the event must be exactly those.  Without :CLICKS,
;;; any click count will do.

(defclass clim3:gesture-table ()
  ((%parents :initform '() :initarg :parents :reader parents)
   (%specifications :initform (make-hash-table :test #'eq)
		    :reader specifications)))

(defclass specification ()
  ((%event-class :initarg :event-class :reader event-class)
   (%key :initarg :key :reader key)
   (%modifiers :initarg :modifiers :reader modifiers)
   (%clicks :initform nil :initarg :clicks :reader clicks)))

(defparameter *modifier-names* '(:shift :control :meta :super :hyper))

(defun parse-specification (list)
  (flet ((fail (message)
	   (error "The gesture specification ~s ~a." list message)))
    (unless (and (consp list) (consp (rest list)))
      (fail "is not a list of a kind of event and a key or a button"))
    (destructuring-bind (kind key &rest rest) list
      (let* ((event-class
	       (case kind
		 (:key 'clim3:key-press-event)
		 (:key-release 'clim3:key-release-event)
		 (:button-press 'clim3:button-press-event)
		 (:button-release 'clim3:button-release-event)
		 (t (fail "has an unknown kind of event"))))
	     (clicks (second (member :clicks rest)))
	     (modifiers (if (null clicks)
			    rest
			    (append (ldiff rest (member :clicks rest))
				    (cddr (member :clicks rest))))))
	(unless (or (keywordp key) (characterp key))
	  (fail "has neither a character nor a keyword as its key"))
	(when (and (not (null clicks))
		   (not (and (member kind '(:button-press :button-release))
			     (typep clicks '(integer 1)))))
	  (fail "has a click count that makes no sense"))
	(unless (subsetp modifiers *modifier-names*)
	  (fail "has an unknown modifier"))
	(make-instance 'specification
	  :event-class event-class :key key
	  :modifiers modifiers :clicks clicks)))))

;;; The table that is used unless some other one is given.
(defvar clim3:*gesture-table* (make-instance 'clim3:gesture-table))

;;; Define the gesture NAME in TABLE.  The definitions of NAME that TABLE
;;; inherits no longer count.  If SPECIFICATIONS is empty, no event
;;; matches the gesture.
(defun clim3-ext:add-gesture
    (name specifications &optional (table clim3:*gesture-table*))
  (check-type name symbol)
  (setf (gethash name (specifications table))
	(mapcar #'parse-specification specifications))
  name)

;;; Define the gesture NAME.  NAME is a symbol, or a list of a symbol and
;;; a form that gives the table.
(defmacro clim3:define-gesture (name &rest specifications)
  (destructuring-bind (name &optional (table 'clim3:*gesture-table*))
      (if (listp name) name (list name))
    `(clim3-ext:add-gesture ',name ',specifications ,table)))

;;; Return the specifications of NAME, and as a second value true if
;;; TABLE or one that it inherits from defines NAME.
(defun find-gesture (name table)
  (multiple-value-bind (specifications defined-p)
      (gethash name (specifications table))
    (if defined-p
	(values specifications t)
	(loop for parent in (parents table)
	      do (multiple-value-bind (specifications defined-p)
		     (find-gesture name parent)
		   (when defined-p
		     (return (values specifications t))))
	      finally (return (values '() nil))))))

(defun event-key-and-modifiers (event)
  (etypecase event
    (clim3:key-event
     (values (first (clim3:event-keystroke event))
	     (rest (clim3:event-keystroke event))))
    (clim3:button-event
     (values (clim3:event-button event) (clim3:event-modifiers event)))))

;;; The state of a key that locks is reported as the modifier :LOCK by
;;; some ports.
(defun matches-p (event specification)
  (and (typep event (event-class specification))
       (multiple-value-bind (key modifiers) (event-key-and-modifiers event)
	 (and (eql key (key specification))
	      (null (set-exclusive-or (remove :lock modifiers)
				      (modifiers specification)))))
       (or (null (clicks specification))
	   (= (clicks specification) (clim3:event-click-count event)))))

(defun clim3:event-matches-p
    (event name &optional (table clim3:*gesture-table*))
  (some (lambda (specification) (matches-p event specification))
	(find-gesture name table)))

(defun gesture-names (table)
  (let ((names '()))
    (labels ((collect (table)
	       (loop for name being the hash-keys of (specifications table)
		     do (pushnew name names :test #'eq))
	       (mapc #'collect (parents table))))
      (collect table))
    (nreverse names)))

;;; Return a list of the names of all gestures that EVENT matches.
(defun clim3:event-gestures (event &optional (table clim3:*gesture-table*))
  (remove-if-not (lambda (name) (clim3:event-matches-p event name table))
		 (gesture-names table)))

;;; Return a list with an element (NAME . EVENT) for each way to make a
;;; gesture by pressing a button.  EVENT is such a press.  It does not
;;; have a position.
(defun clim3-ext:press-gestures (&optional (table clim3:*gesture-table*))
  (loop for name in (gesture-names table)
	append (loop for specification in (find-gesture name table)
		     when (eq (event-class specification)
			      'clim3:button-press-event)
		       collect (cons name
				     (make-instance 'clim3:button-press-event
				       :button (key specification)
				       :modifiers (modifiers specification)
				       :click-count (or (clicks specification)
							1))))))

;;; Return a list with an element (NAME . EVENT) for each way to make a
;;; gesture by pressing a key, provided that it can also be made by pressing
;;; a button.
(defun clim3-ext:key-gestures (&optional (table clim3:*gesture-table*))
  (loop for (name) in (remove-duplicates (clim3-ext:press-gestures table)
					 :key #'car :from-end t)
	append (loop for specification in (find-gesture name table)
		     when (eq (event-class specification)
			      'clim3:key-press-event)
		       collect (cons name
				     (make-instance 'clim3:key-press-event
				       :keystroke
				       (cons (key specification)
					     (modifiers specification)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The standard gestures.
;;;
;;; The key of a gesture that also has a button is for the target of the
;;; keys.

(clim3:define-gesture :select (:button-press :button-1) (:key #\Return))
(clim3:define-gesture :describe (:button-press :button-2))
(clim3:define-gesture :menu
  (:button-press :button-3) (:key :menu) (:key :f10 :shift))
(clim3:define-gesture :edit (:button-press :button-1 :meta))
(clim3:define-gesture :delete (:button-press :button-2 :shift))
(clim3:define-gesture :create (:button-press :button-2 :meta))
(clim3:define-gesture :abort (:key #\Escape) (:key #\g :control))
(clim3:define-gesture :help (:key :f1) (:key #\/ :control))
(clim3:define-gesture :complete (:key #\Tab))
(clim3:define-gesture :possibilities (:key #\? :control))
(clim3:define-gesture :yank-from-history (:key #\y :control :meta))
(clim3:define-gesture :show-history (:key #\Escape :meta))
(clim3:define-gesture :command-dialog (:key #\Return :meta))
(clim3:define-gesture :picker (:key :f4))
(clim3:define-gesture :clear-input (:key #\u :control))
(clim3:define-gesture :newline (:key #\Return))
(clim3:define-gesture :cut (:key #\x :control))
(clim3:define-gesture :copy (:key #\c :control))
(clim3:define-gesture :paste (:key #\v :control))
