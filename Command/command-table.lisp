(cl:in-package #:clim3-command)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Protocol.

(defgeneric clim3:command-name-in-table-p (command-name command-table))

;;; True if COMMAND-NAME is in COMMAND-TABLE and can be typed when enabled.
(defgeneric clim3:command-typable-p (command-name command-table))

;;; Call FUNCTION once with each command name in COMMAND-TABLE.
(defgeneric clim3:map-over-command-names (function command-table))

;;; SEQUENCE is a list of keystrokes.  Return the action that it
;;; stands for, or :PREFIX if it is the beginning of a sequence that
;;; stands for an action, or NIL.
(defgeneric clim3:lookup-keystrokes (command-table sequence))

;;; Return the shortest way to type ACTION, which is a list of keystrokes,
;;; or NIL if there is none.
(defgeneric clim3:action-keystrokes (command-table action))

(defmethod clim3:action-keystrokes (command-table action)
  (declare (ignore command-table action))
  nil)

;;; Return a list of menu items.
(defgeneric clim3:command-table-menu (command-table))

(defgeneric clim3:command-label (command-name))

(defmethod clim3:command-label ((command-name symbol))
  (string-capitalize (substitute #\Space #\- (symbol-name command-name))))

(defclass clim3:command-table ()
  ((%commands-names :initarg :command-names :reader command-names)
   ;; Elements (NAME PRIORITY TRANSLATOR) in definition order.
   (%translators :initform '() :accessor own-translators)
   (%translator-cache :initform nil :accessor translator-cache)
   ;; Tables that used this one to compute their cache.
   (%dependents :initform nil :accessor dependents)))

(defmethod clim3:command-typable-p
    (command-name (command-table clim3:command-table))
  (clim3:command-name-in-table-p command-name command-table))

(defmethod clim3:lookup-keystrokes ((command-table clim3:command-table) sequence)
  (declare (ignore sequence))
  nil)

(defmethod clim3:command-table-menu ((command-table clim3:command-table))
  '())

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tables that contain only names.

(defclass clim3:hashed-command-table (clim3:command-table) ())

(defmethod clim3:command-name-in-table-p
    (command-name (command-table clim3:hashed-command-table))
  (gethash command-name (command-names command-table)))

(defmethod clim3:map-over-command-names
    (function (command-table clim3:hashed-command-table))
  (maphash (lambda (command-name present-p)
	     (when present-p
	       (funcall function command-name)))
	   (command-names command-table)))

(defclass clim3:list-command-table (clim3:command-table) ())

(defmethod clim3:command-name-in-table-p
    (command-name (command-table clim3:list-command-table))
  (member command-name (command-names command-table)))

(defmethod clim3:map-over-command-names
    (function (command-table clim3:list-command-table))
  (mapc function (remove-duplicates (command-names command-table))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Actions.

(defun action-command-name (action)
  (if (consp action) (first action) action))

(defun action-p (object)
  (let ((command-name (action-command-name object)))
    (and (symbolp command-name)
	 (not (null command-name))
	 (not (keywordp command-name)))))

(defun copy-action (action)
  (if (consp action) (copy-list action) action))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Tables with inheritance, keystrokes, and a menu.
;;;
;;; Only translators can be changed after the table has been created.
;;; It can only inherit from tables that already exist, so there are no
;;; cycles.

(defclass standard-command-table (clim3:list-command-table)
  (;; The tables that this one inherits from, directly or indirectly,
   ;; without duplicates and with the nearest one first.
   (%ancestors :initarg :ancestors :reader ancestors)
   (%parents :initarg :parents :reader parents)
   (%untypable-commands :initarg :untypable-commands :reader untypable-commands)
   ;; A list of elements of the form (SEQUENCE ACTION).
   (%keystrokes :initarg :keystrokes :reader keystrokes)
   (%menu :initarg :menu :reader menu)))

(defmethod parents ((command-table clim3:command-table))
  '())

(defmethod ancestors ((command-table clim3:command-table))
  '())

(defun compute-ancestors (parents)
  (loop with ancestors = '()
	for level = parents then (mapcan (lambda (table)
					   (copy-list (parents table)))
					 level)
	until (null level)
	do (setf level (remove-if (lambda (table)
				    (member table ancestors :test #'eq))
				  (remove-duplicates level :test #'eq
							   :from-end t)))
	   (setf ancestors (append ancestors level))
	finally (return ancestors)))

;;; The nearest table that has the command itself decides whether it can
;;; be typed.  An inherited name in an earlier parent does not count yet.
(defun defining-table (command-name command-table)
  (if (member command-name (command-names command-table))
      command-table
      (find-if (lambda (table)
		 (if (typep table 'standard-command-table)
		     (member command-name (command-names table))
		     (clim3:command-name-in-table-p command-name table)))
	       (ancestors command-table))))

(defmethod clim3:command-name-in-table-p
    (command-name (command-table standard-command-table))
  (defining-table command-name command-table))

(defmethod clim3:command-typable-p
    (command-name (command-table standard-command-table))
  (let ((table (defining-table command-name command-table)))
    (cond ((null table) nil)
	  ((typep table 'standard-command-table)
	   (not (member command-name (untypable-commands table))))
	  (t (clim3:command-typable-p command-name table)))))

(defmethod clim3:map-over-command-names
    (function (command-table standard-command-table))
  (let ((seen (make-hash-table :test #'eq)))
    (flet ((visit (command-name)
	     (unless (gethash command-name seen)
	       (setf (gethash command-name seen) t)
	       (funcall function command-name))))
      (mapc #'visit (command-names command-table))
      (dolist (table (ancestors command-table))
	(clim3:map-over-command-names #'visit table)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Translators.
;;;
;;; Only a change or a cache miss takes the lock.  No translator code
;;; runs with the lock held, not even the readers of name and priority.

(defvar *translator-lock* (sb-thread:make-mutex :name "Translators"))

(defun forget-translators (table)
  (setf (translator-cache table) nil)
  (unless (null (dependents table))
    (maphash (lambda (dependent present-p)
	       (declare (ignore present-p))
	       (setf (translator-cache dependent) nil))
	     (dependents table))
    (clrhash (dependents table))))

;;; A replacement keeps its place.  NIL removes only a local definition.
(defun set-translator (table name translator &optional priority)
  (sb-thread:with-mutex (*translator-lock*)
    (let* ((own (own-translators table))
	   (old (assoc name own :test #'eq))
	   (new (list name priority translator))
	   (updated (cond ((null translator) (remove old own :test #'eq))
			  ((null old) (append own (list new)))
			  (t (substitute new old own :test #'eq)))))
      ;; Even an interruption must not leave a cache of an old definition.
      (forget-translators table)
      (setf (own-translators table) updated))))

;;; A nearer name hides a farther one even if the gestures differ.
;;; Remember all ancestors, including those with no translators yet.
(defun compute-translators (table identity)
  (let ((seen (make-hash-table :test #'eq))
	(entries '()))
    (dolist (other (cons table (ancestors table)))
      (unless (eq other table)
	(when (null (dependents other))
	  (setf (dependents other) (make-hash-table :test #'eq :weakness :key)))
	(setf (gethash table (dependents other)) t))
      (dolist (entry (own-translators other))
	(unless (gethash (first entry) seen)
	  (setf (gethash (first entry) seen) t)
	  (push entry entries))))
    (setf entries (nreverse entries))
    (unless (gethash :identity seen)
      (push (list :identity 0 identity) entries))
    (mapcar #'third (stable-sort entries #'> :key #'second))))

;;; The returned list always contains at least the identity translator.
;;; Never modify a list that a reader can be using.
(defun table-translators (table identity)
  (or (translator-cache table)
      (sb-thread:with-mutex (*translator-lock*)
	(or (translator-cache table)
	    (setf (translator-cache table)
		  (compute-translators table identity))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Keystrokes.

(defun proper-prefix-p (sequence1 sequence2)
  (and (< (length sequence1) (length sequence2))
       (null (mismatch sequence1 sequence2
		       :end2 (length sequence1) :test #'equal))))

;;; Like LOOKUP-KEYSTROKES, but without the inherited keystrokes.
(defgeneric lookup-own-keystrokes (command-table sequence))

(defmethod lookup-own-keystrokes (command-table sequence)
  (clim3:lookup-keystrokes command-table sequence))

(defmethod lookup-own-keystrokes
    ((command-table standard-command-table) sequence)
  (let ((entry (assoc sequence (keystrokes command-table) :test #'equal)))
    (cond ((not (null entry))
	   (second entry))
	  ((member sequence (keystrokes command-table)
		   :key #'first :test #'proper-prefix-p)
	   :prefix)
	  (t
	   nil))))

;;; A binding is ignored if it is in conflict with one of a nearer
;;; table.  Therefore, the beginning of SEQUENCE must not stand for
;;; anything on its own.
(defmethod clim3:lookup-keystrokes
    ((command-table standard-command-table) sequence)
  (loop with tables = (cons command-table (ancestors command-table))
	for length from 1 to (length sequence)
	for start = (subseq sequence 0 length)
	for result = (some (lambda (table)
			     (lookup-own-keystrokes table start))
			   tables)
	when (= length (length sequence))
	  return result
	while (eq result :prefix)))

;;; A binding that a nearer table hides does not count.
(defmethod clim3:action-keystrokes
    ((command-table standard-command-table) action)
  (let ((best nil))
    (loop for table in (cons command-table (ancestors command-table))
	  do (when (typep table 'standard-command-table)
	       (loop for (sequence other-action) in (keystrokes table)
		     do (when (and (equal action other-action)
				   (or (null best)
				       (< (length sequence) (length best)))
				   (equal (clim3:lookup-keystrokes
					   command-table sequence)
					  action))
			  (setf best sequence)))))
    best))

(defun copy-keystrokes (keystrokes)
  (loop for entry in keystrokes
	do (unless (and (typep entry '(cons cons (cons t null)))
			(every #'consp (first entry))
			(action-p (second entry)))
	     (error "~s is not a list of a sequence of keystrokes ~
		     and an action."
		    entry))
	collect (list (copy-tree (first entry)) (copy-action (second entry)))))

(defun check-keystrokes (keystrokes)
  (loop for ((sequence1) . rest) on keystrokes
	do (loop for (sequence2) in rest
		 do (when (or (equal sequence1 sequence2)
			      (proper-prefix-p sequence1 sequence2)
			      (proper-prefix-p sequence2 sequence1))
		      (error "The keystrokes ~s and ~s are in conflict."
			     sequence1 sequence2)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Menus.
;;;
;;; A menu item is either :DIVIDER, or a list of a label and an
;;; action, or a list of a label followed by the items of a submenu.

(defmethod clim3:command-table-menu ((command-table standard-command-table))
  (append (menu command-table)
	  (loop for table in (ancestors command-table)
		append (if (typep table 'standard-command-table)
			   (menu table)
			   (clim3:command-table-menu table)))))

(defun action-item-p (item)
  (and (typep item '(cons t (cons t null)))
       (action-p (second item))))

(defun copy-menu-item (item)
  (cond ((eq item :divider)
	 item)
	((not (and (consp item) (stringp (first item))))
	 (error "~s is not a menu item." item))
	((action-item-p item)
	 (list (first item) (copy-action (second item))))
	(t
	 (cons (first item) (mapcar #'copy-menu-item (rest item))))))

(defun menu-actions (items)
  (loop for item in items
	append (cond ((eq item :divider) '())
		     ((action-item-p item) (rest item))
		     (t (menu-actions (rest item))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Creation.

(defun clim3:make-command-table
    (&key commands untypable-commands inherit-from keystrokes menu)
  (dolist (command-name untypable-commands)
    (when (member command-name commands)
      (error "~s is in both COMMANDS and UNTYPABLE-COMMANDS." command-name)))
  (setf untypable-commands (copy-list untypable-commands)
	commands (append commands untypable-commands))
  (dolist (command-name commands)
    (unless (and (action-p command-name) (symbolp command-name))
      (error "~s is not the name of a command." command-name)))
  (dolist (table inherit-from)
    (check-type table clim3:command-table))
  (let* ((keystrokes (copy-keystrokes keystrokes))
	 (menu (mapcar #'copy-menu-item menu))
	 (table (make-instance 'standard-command-table
		  :command-names commands
		  :untypable-commands untypable-commands
		  :parents (copy-list inherit-from)
		  :ancestors (compute-ancestors inherit-from)
		  :keystrokes keystrokes
		  :menu menu)))
    (check-keystrokes keystrokes)
    (dolist (action (append (mapcar #'second keystrokes) (menu-actions menu)))
      (unless (clim3:command-name-in-table-p
	       (action-command-name action) table)
	(error "The action ~s uses a command that is not in the table."
	       action)))
    table))
