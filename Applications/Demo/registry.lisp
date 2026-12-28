(cl:in-package #:clim3-demo)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Class DEMO.
;;;
;;; A demo is a view of the demo application.  Its class has the model
;;; of the demo in its slots.  A new instance is made each time the
;;; demo is started.

(defclass demo (clim3:view)
  ((%command-table :initarg :command-table :reader clim3:command-table)))

;;; Return a string to be shown on the button that starts the demo and
;;; in the header while the demo is running.  This function and GROUP
;;; are also called with an instance that has no slot initialized.
(defgeneric title (demo))

;;; Return one of the keyword symbols in *GROUPS*.
(defgeneric group (demo))

;;; Return the names of the commands that are specific to DEMO.
(defgeneric commands (demo))

;;; Return false if ACTION, which is that of a button, would not change
;;; anything right now.  DEMO is NIL if the launcher is shown.
(defgeneric action-useful-p (demo action)
  (:method (demo action) (declare (ignore demo action)) t))

;;; Return a list of elements of the form (KEYSTROKE ACTION).
(defgeneric keystrokes (demo))

;;; The largest width of the header.
(defparameter *header-width* 1600)

;;; Return the largest width in pixels of what VIEW shows.  A wider window
;;; has empty space on both sides.
(defgeneric page-width (view)
  (:method (view) (declare (ignore view)) *header-width*))

;;; Return the height in pixels that what VIEW shows needs, or NIL if any
;;; height is enough.  In a lower window it can be scrolled.
(defgeneric page-height (view)
  (:method (view) (declare (ignore view)) nil))

;;; Return a new zone hierarchy for DEMO.  The hierarchy must accept
;;; any size.
(defgeneric make-zone (demo))

;;; This function is called when VIEW is shown in a window.  A demo that
;;; has threads starts them here.
(defgeneric start-activity (view)
  (:method (view) (declare (ignore view)) nil))

;;; This function is called when VIEW is no longer shown, because the
;;; user went elsewhere, or because the window is closed.  When it
;;; returns, no thread of VIEW is left.  It can be called several times
;;; in a row, and also if START-ACTIVITY was not called.
(defgeneric stop-activity (view)
  (:method (view) (declare (ignore view)) nil))

;;; Return the action that KEYSTROKE stands for, or NIL if it does not
;;; stand for any.  This function is only called for a keystroke that
;;; is not in the command table of VIEW.
(defgeneric keystroke-action (view keystroke))

(defmethod keystroke-action (view keystroke)
  (declare (ignore view))
  (cond ((equal keystroke '(:page-up)) '(scroll-page -1))
	((equal keystroke '(:page-down)) '(scroll-page 1))
	(t nil)))

;;; The commands that are available in every demo.
(defparameter *common-command-table*
  (clim3:make-command-table
   :commands '(back quit scroll-page)
   :keystrokes '((((:left :meta)) back))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The registry.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *groups*
    '((:layout "Layout")
      (:graphics "Graphics")
      (:input "Input")
      (:games "Games")
      (:live "Live"))))

;;; The names of the demo classes, in the order of definition.
(defvar *demos* '())

(defun register-demo (name)
  (unless (member name *demos* :test #'eq)
    (setf *demos* (append *demos* (list name))))
  name)

;;; Return an instance of the demo class NAME that is only good for
;;; asking for its title and its group.
(defun demo-prototype (name)
  (allocate-instance (find-class name)))

(defun make-demo-command-table (commands keystrokes menu)
  (clim3:make-command-table
   :commands commands
   :inherit-from (list *common-command-table*)
   :keystrokes (loop for (keystroke action) in keystrokes
		     collect (list (list keystroke) action))
   :menu menu))

;;; Define a class NAME that is a subclass of DEMO, and add it to the
;;; demos that the launcher shows.  SLOTS is a list of slot specifiers
;;; as for DEFCLASS.  COMMAND-TABLE, if given, names a variable for the
;;; command table, for instance to define translators in it.
;;; COMMANDS is a list of names of commands to which
;;; BACK and QUIT are added.  KEYSTROKES is a list of elements of the
;;; form (KEYSTROKE ACTION).  MENU is what the command table of the demo
;;; has as its menu.  COMMANDS, KEYSTROKES, and MENU are not evaluated.
;;; PAGE-WIDTH and PAGE-HEIGHT are what the functions of these names return.
;;; The first line of DOCUMENTATION is shown in the header
;;; while the demo is running.
(defmacro define-demo (name slots
		       &key (title (string-capitalize name)) group command-table
			 documentation commands keystrokes menu
			 (page-width '*header-width*) page-height)
  (unless (member group *groups* :key #'first)
    (error "The group ~s of the demo ~s does not exist." group name))
  `(progn
     ,@(when command-table
	 `((defparameter ,command-table
	     (make-demo-command-table ',commands ',keystrokes ',menu))))
     (defclass ,name (demo)
       ,slots
       (:default-initargs
	:command-table ,(or command-table
			    `(load-time-value
			      (make-demo-command-table
			       ',commands ',keystrokes ',menu))))
       ,@(if (null documentation) '() `((:documentation ,documentation))))
     (defmethod title ((demo ,name)) ,title)
     (defmethod group ((demo ,name)) ,group)
     (defmethod page-width ((demo ,name)) ,page-width)
     (defmethod page-height ((demo ,name)) ,page-height)
     (defmethod commands ((demo ,name)) ',commands)
     (defmethod keystrokes ((demo ,name)) ',keystrokes)
     (register-demo ',name)))
